/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU General Public License as published by the Free Software
 * Foundation; either version 3 of the License, or (at your option) any later
 * version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
 * details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51
 * Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.marketdata.service/app/adapter_tick_translator.hpp"
#include "ores.analytics.quant/domain/rounding_convention.hpp"
#include "ores.analytics.quant/service/fx_rate_normaliser.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include <charconv>
#include <cmath>
#include <map>
#include <optional>
#include <system_error>
#include <utility>

namespace ores::marketdata::service::app {

std::string_view to_string(adapter_tick_drop reason) {
    switch (reason) {
        case adapter_tick_drop::unmapped:
            return "unmapped";
        case adapter_tick_drop::not_a_number:
            return "not_a_number";
        case adapter_tick_drop::out_of_range:
            return "out_of_range";
        case adapter_tick_drop::stale:
            return "stale";
        case adapter_tick_drop::out_of_order:
            return "out_of_order";
        case adapter_tick_drop::no_convention:
            return "no_convention";
        case adapter_tick_drop::not_normalisable:
            return "not_normalisable";
    }
    return "unmapped";
}

namespace {

/// The pair a tick states in its id, such as =IDR/CAD=, or nothing when the id is no pair.
std::optional<std::pair<std::string, std::string>> pair_of_id(std::string_view id) {
    if (id.size() != 7 || id[3] != '/')
        return std::nullopt;
    const auto letters = [](std::string_view text) {
        return std::ranges::all_of(text, [](char c) { return c >= 'A' && c <= 'Z'; });
    };
    if (!letters(id.substr(0, 3)) || !letters(id.substr(4, 3)))
        return std::nullopt;
    return std::pair<std::string, std::string>{std::string(id.substr(0, 3)),
                                               std::string(id.substr(4, 3))};
}

/// @p value as plain decimal text at @p decimal_places places, which is how a rate is stored.
std::optional<std::string> fixed_text(double value, int decimal_places) {
    char buffer[64];
    const auto written = std::to_chars(
        buffer, buffer + sizeof(buffer), value, std::chars_format::fixed, decimal_places);
    if (written.ec != std::errc{})
        return std::nullopt;
    return std::string(buffer, written.ptr);
}

}

adapter_tick_translator::adapter_tick_translator(
    std::vector<domain::feed> sources,
    std::vector<domain::market_data_vendor_instrument> instruments,
    std::vector<domain::market_data_mapping> mappings,
    rate_conventions conventions)
    : conventions_(std::move(conventions)) {
    for (auto& source : sources) {
        auto name = source.name;
        sources_.emplace(std::move(name), std::move(source));
    }

    std::map<boost::uuids::uuid, instrument_key> keys_by_id;
    for (const auto& instrument : instruments) {
        keys_by_id.emplace(instrument.id,
                           instrument_key{instrument.provider_code,
                                          instrument.id_scheme,
                                          instrument.external_id,
                                          instrument.field});
    }
    for (auto& mapping : mappings) {
        const auto found = keys_by_id.find(mapping.vendor_instrument_id);
        if (found == keys_by_id.end())
            continue;
        if (datum::oresmd_uri_codec::read_index(mapping.oresmd_uri))
            fixing_items_.insert(mapping.oresmd_uri);
        mappings_[found->second].push_back(std::move(mapping));
    }
}

std::expected<translated_tick, adapter_tick_drop>
adapter_tick_translator::translate(std::string_view adapter_id,
                                   const messaging::adapter_tick& tick,
                                   std::chrono::system_clock::time_point now) {
    auto checked = check(adapter_id, tick, now);
    if (!checked)
        count(adapter_id, checked.error());
    return checked;
}

std::expected<translated_tick, adapter_tick_drop>
adapter_tick_translator::check(std::string_view adapter_id,
                               const messaging::adapter_tick& tick,
                               std::chrono::system_clock::time_point now) {
    const auto source = sources_.find(std::string(adapter_id));
    if (source == sources_.end())
        return std::unexpected(adapter_tick_drop::unmapped);

    const auto candidates = mappings_.find(instrument_key{
        source->second.publisher_code, tick.id_scheme, tick.external_id, tick.field});
    if (candidates == mappings_.end())
        return std::unexpected(adapter_tick_drop::unmapped);

    const domain::market_data_mapping* held = nullptr;
    for (const auto& mapping : candidates->second) {
        if (mapping.effective_from <= now &&
            (!mapping.effective_to || now < *mapping.effective_to) &&
            (held == nullptr || mapping.effective_from > held->effective_from))
            held = &mapping;
    }
    if (held == nullptr)
        return std::unexpected(adapter_tick_drop::unmapped);

    const auto value = ores::platform::numeric::parse_double(tick.value);
    if (!value || !std::isfinite(*value))
        return std::unexpected(adapter_tick_drop::not_a_number);
    if (std::fabs(*value) > max_abs_value)
        return std::unexpected(adapter_tick_drop::out_of_range);

    const auto kind =
        fixing_items_.contains(held->oresmd_uri) ? tick_class::fixing : tick_class::quote;
    if (kind == tick_class::quote &&
        now - tick.vendor_time > domain::adapter_limits::max_quote_age(source->second.service))
        return std::unexpected(adapter_tick_drop::stale);

    if (kind == tick_class::quote) {
        std::lock_guard lock(mu_);
        auto& newest = newest_[{source->second.name, held->oresmd_uri}];
        if (newest != std::chrono::system_clock::time_point{} && tick.vendor_time < newest)
            return std::unexpected(adapter_tick_drop::out_of_order);
        newest = tick.vendor_time;
    }

    std::string stored_value = tick.value;
    if (kind == tick_class::fixing) {
        auto normalised = normalised_value(held->oresmd_uri, tick);
        if (!normalised)
            return std::unexpected(normalised.error());
        stored_value = std::move(*normalised);
    }

    translated_tick out;
    out.kind = kind;
    out.tick.oresmd_uri = held->oresmd_uri;
    out.tick.value = std::move(stored_value);
    out.tick.observation_time = tick.vendor_time;
    out.tick.source = source->second.name;
    out.provider_code = source->second.publisher_code;
    out.feed_id = source->second.id;
    return out;
}

std::expected<std::string, adapter_tick_drop>
adapter_tick_translator::normalised_value(const std::string& item,
                                          const messaging::adapter_tick& tick) const {
    const auto published = pair_of_id(tick.external_id);
    if (!published)
        return tick.value;

    const auto index = datum::oresmd_uri_codec::read_index(item);
    if (!index || index->family() != datum::index_family::fx)
        return tick.value;
    const auto* quote = index->get("ccy");
    if (quote == nullptr)
        return tick.value;

    const auto type = conventions_.rounding_types.find(*quote);
    if (type == conventions_.rounding_types.end())
        return std::unexpected(adapter_tick_drop::no_convention);
    const auto method = ores::analytics::quant::domain::rounding_convention_named(type->second);
    if (!method)
        return std::unexpected(adapter_tick_drop::no_convention);

    const auto rate = ores::platform::numeric::parse_double(tick.value);
    if (!rate || !std::isfinite(*rate))
        return std::unexpected(adapter_tick_drop::not_a_number);
    if (std::fabs(*rate) > max_abs_value)
        return std::unexpected(adapter_tick_drop::out_of_range);

    const ores::analytics::quant::service::fx_rate_convention convention{
        .base_code = index->subject(),
        .quote_code = *quote,
        .rounding = *method,
        .decimal_places = rate_places(index->subject(), *quote),
    };
    const auto normalised = ores::analytics::quant::service::fx_rate_normaliser::normalise(
        ores::analytics::quant::service::published_fx_rate{
            .base_code = published->first,
            .quote_code = published->second,
            .rate = *rate,
        },
        convention);
    if (!normalised)
        return std::unexpected(adapter_tick_drop::not_normalisable);
    // A rate the publisher states in the item's direction is stored as the publisher wrote it.
    if (!normalised->inverted)
        return tick.value;
    // The limit binds the value the pipeline stores, and an inversion can carry a rate past it.
    if (std::fabs(normalised->rate) > max_abs_value)
        return std::unexpected(adapter_tick_drop::out_of_range);
    // A rate the writer cannot state is refused rather than written as a value no reader could
    // use.
    auto text = fixed_text(normalised->rate, normalised->decimal_places);
    if (!text)
        return std::unexpected(adapter_tick_drop::not_normalisable);
    return std::move(*text);
}

int adapter_tick_translator::rate_places(const std::string& base, const std::string& quote) const {
    // An item names the pivot first, such as fx/CAD against the rupiah, and the reference data may
    // name the same pair the other way round, because a pair convention is the market's and an
    // item is the pivot's. Either row states the places a rate of the pair carries: the seed gives
    // a pair one place count for both directions, so a row found by its reverse is the same
    // answer. A pair whose two directions ever needed different counts would need a row each.
    if (const auto direct = conventions_.pair_places.find(base + "/" + quote);
        direct != conventions_.pair_places.end())
        return direct->second;
    if (const auto reverse = conventions_.pair_places.find(quote + "/" + base);
        reverse != conventions_.pair_places.end())
        return reverse->second;
    return rate_conventions::default_places;
}

std::chrono::milliseconds
adapter_tick_translator::max_quote_age(std::string_view source_name) const {
    const auto source = sources_.find(std::string(source_name));
    return domain::adapter_limits::max_quote_age(
        source == sources_.end() ? std::string_view{} : std::string_view{source->second.service});
}

void adapter_tick_translator::count(std::string_view adapter_id, adapter_tick_drop reason) {
    std::lock_guard lock(mu_);
    ++drops_[{std::string(adapter_id), reason}];
}

std::uint64_t adapter_tick_translator::drops(std::string_view adapter_id,
                                             adapter_tick_drop reason) const {
    std::lock_guard lock(mu_);
    const auto found = drops_.find({std::string(adapter_id), reason});
    return found == drops_.end() ? 0 : found->second;
}

}
