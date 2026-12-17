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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/series_stream.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/build_message_recorder.hpp"
#include "ores.marketdata.service/app/fx_vol_surface_calibration_service.hpp"
#include "ores.marketdata.service/app/health_propagation.hpp"
#include "ores.marketdata.service/app/ir_vol_surface_calibration_service.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.core/repository/party_repository.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <array>
#include <cctype>
#include <limits>
#include <map>
#include <optional>
#include <set>
#include <stdexcept>
#include <tuple>
#include <utility>

namespace ores::marketdata::service::app {

using namespace ores::logging;

/**
 * @brief The read's own helpers, in a named namespace because the service's
 * units build into one translation unit.
 */
namespace produced_objects {

[[nodiscard]] auto& produced_object_reader_lg() {
    static auto instance = make_logger("ores.marketdata.service.produced_object_reader");
    return instance;
}

using row = std::vector<std::optional<std::string>>;

constexpr std::size_t col_name = 0;
constexpr std::size_t col_subject_id = 1;
constexpr std::size_t col_publish_id = 2;
constexpr std::size_t col_party_id = 3;
constexpr std::size_t col_series_id = 4;
constexpr std::size_t col_series_uri = 5;
constexpr std::size_t col_as_of = 6;
constexpr std::size_t col_built_at = 7;
constexpr std::size_t col_converged = 8;
constexpr std::size_t col_max_error = 9;
constexpr std::size_t col_fits = 10;
constexpr std::size_t col_violations = 11;
constexpr std::size_t col_missing = 12;
constexpr std::size_t col_first_input = 13;
constexpr std::size_t col_second_input = 14;

/// The most sets in use one read grades. A read that reaches it is refused,
/// because a page cut from part of the sets states a total that is not true.
constexpr std::size_t read_bound = 5000;

/// The most objects one page holds.
constexpr std::uint32_t most_rows = 500;

constexpr std::string_view health_none = "none";

/**
 * @brief The statement that reads the sets in use of one kind.
 *
 * Every statement answers the same fifteen columns, in the order of the column
 * constants above. The last two are the subjects of the produced objects the
 * set reads, and a kind that reads none answers them empty. A set is in use
 * when it is published and neither superseded nor withdrawn.
 */
constexpr const char* curve_sql =
    "select coalesce(b.name, s.oresmd_uri, ''), cp.bootstrap_config_id::text, cp.id::text,"
    " cp.party_id::text, cp.output_series_id::text, coalesce(s.oresmd_uri, ''),"
    " cp.as_of::text, cp.published_at::text, '', '', cp.health_pillars::text, '', '', '', ''"
    " from ores_marketdata_curve_publishes_tbl cp"
    " left join ores_marketdata_market_series_tbl s"
    "   on s.tenant_id = cp.tenant_id and s.id = cp.output_series_id"
    "  and s.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_refdata_ir_curve_bootstrap_configs_tbl b"
    "   on b.tenant_id = cp.tenant_id and b.id = cp.bootstrap_config_id"
    "  and b.valid_to = ores_utility_infinity_timestamp_fn()"
    " where cp.tenant_id = $1::uuid"
    "   and cp.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and cp.published_at is not null and cp.superseded_at is null"
    "   and cp.withdrawn_at is null"
    "   and ($2::uuid is null or cp.party_id = $2::uuid)"
    " limit $3::bigint";

constexpr const char* fx_forward_sql =
    "select fp.pair_code, fp.pair_code, fp.id::text, fp.party_id::text, '', '',"
    " fp.as_of::text, fp.published_at::text, '', '', '', '', '',"
    " coalesce((select c.bootstrap_config_id::text from ores_marketdata_curve_publishes_tbl c"
    "   where c.tenant_id = fp.tenant_id and c.id = fp.base_curve_publish_id limit 1), ''),"
    " coalesce((select c.bootstrap_config_id::text from ores_marketdata_curve_publishes_tbl c"
    "   where c.tenant_id = fp.tenant_id and c.id = fp.quote_curve_publish_id limit 1), '')"
    " from ores_marketdata_fx_forward_publishes_tbl fp"
    " where fp.tenant_id = $1::uuid"
    "   and fp.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and fp.published_at is not null and fp.superseded_at is null"
    "   and fp.change_reason_code <> 'system.forward_withdrawn'"
    "   and ($2::uuid is null or fp.party_id = $2::uuid)"
    " limit $3::bigint";

constexpr const char* fx_vol_surface_sql =
    "select coalesce(b.name, ''), sp.blueprint_id::text, sp.id::text, sp.party_id::text,"
    " sp.output_series_id::text, coalesce(s.oresmd_uri, ''), sp.as_of::text,"
    " sp.published_at::text, sp.converged::text, sp.max_abs_error::text,"
    " coalesce(c.pillar_fits::text, ''), coalesce(c.violations::text, ''),"
    " coalesce(c.missing_pillars::text, ''),"
    " coalesce((select f.pair_code from ores_marketdata_fx_forward_publishes_tbl f"
    "   where f.tenant_id = sp.tenant_id and f.id = c.forward_publish_id limit 1), ''), ''"
    " from ores_marketdata_fx_vol_surface_publishes_tbl sp"
    " left join ores_refdata_fx_vol_surface_blueprints_tbl b"
    "   on b.tenant_id = sp.tenant_id and b.id = sp.blueprint_id"
    "  and b.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_market_series_tbl s"
    "   on s.tenant_id = sp.tenant_id and s.id = sp.output_series_id"
    "  and s.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_fx_vol_surface_calibrations_tbl c"
    "   on c.tenant_id = sp.tenant_id and c.id = sp.calibration_id"
    "  and c.version = sp.calibration_version"
    " where sp.tenant_id = $1::uuid"
    "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and sp.published_at is not null and sp.superseded_at is null"
    "   and sp.change_reason_code <> 'system.surface_withdrawn'"
    "   and ($2::uuid is null or sp.party_id = $2::uuid)"
    " limit $3::bigint";

constexpr const char* ir_vol_surface_sql =
    "select coalesce(b.name, ''), sp.blueprint_id::text, sp.id::text, sp.party_id::text,"
    " sp.output_series_id::text, coalesce(s.oresmd_uri, ''), sp.as_of::text,"
    " sp.published_at::text, '', sp.max_cell_error::text,"
    " coalesce(c.cell_fits::text, ''), coalesce(c.violations::text, ''),"
    " coalesce(c.missing_cells::text, ''), '', ''"
    " from ores_marketdata_ir_vol_surface_publishes_tbl sp"
    " left join ores_refdata_ir_vol_surface_blueprints_tbl b"
    "   on b.tenant_id = sp.tenant_id and b.id = sp.blueprint_id"
    "  and b.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_market_series_tbl s"
    "   on s.tenant_id = sp.tenant_id and s.id = sp.output_series_id"
    "  and s.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_ir_vol_surface_calibrations_tbl c"
    "   on c.tenant_id = sp.tenant_id and c.id = sp.calibration_id"
    "  and c.version = sp.calibration_version"
    " where sp.tenant_id = $1::uuid"
    "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and sp.published_at is not null and sp.superseded_at is null"
    "   and ($2::uuid is null or sp.party_id = $2::uuid)"
    " limit $3::bigint";

/**
 * @brief The messages of the last attempt to build each subject.
 *
 * An attempt writes one row for a subject, so the last attempt of a subject is
 * the row that carries its latest instant.
 *
 * A row also names its subject, for the object that has no set in use: a curve
 * by its output series or its configuration, a surface by its blueprint. A
 * pair is its own name. A subject is what a party holds a configuration or a
 * blueprint of, so the messages of a curve, a pair or a surface whose
 * configuration or blueprint is gone, or was never there, are not read.
 *
 * A message that is about a curve names the curve too, by the output series of
 * its configuration, with the party the curve is of. The join reads the
 * reference in the form to_stored writes it: the kind, a colon and the key.
 */
constexpr const char* build_message_sql =
    "select m.kind_code, m.party_id::text, m.subject_key, m.valid_from::text, m.code, m.message,"
    " m.as_of::text, coalesce(cb.name, fb.name, ib.name, m.subject_key),"
    " coalesce(s.oresmd_uri, ''), m.about, coalesce(abs.oresmd_uri, ''),"
    " coalesce(acb.party_id::text, '')"
    " from ores_marketdata_build_messages_tbl m"
    " left join ores_refdata_ir_curve_bootstrap_configs_tbl cb"
    "   on m.kind_code = 'curve' and cb.tenant_id = m.tenant_id"
    "  and cb.id::text = m.subject_key"
    "  and cb.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_market_series_tbl s"
    "   on s.tenant_id = m.tenant_id and s.id = cb.output_series_id"
    "  and s.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_refdata_fx_vol_surface_blueprints_tbl fb"
    "   on m.kind_code = 'fx_vol_surface' and fb.tenant_id = m.tenant_id"
    "  and fb.id::text = m.subject_key"
    "  and fb.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_refdata_ir_vol_surface_blueprints_tbl ib"
    "   on m.kind_code = 'ir_vol_surface' and ib.tenant_id = m.tenant_id"
    "  and ib.id::text = m.subject_key"
    "  and ib.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_refdata_fx_forward_blueprints_tbl wb"
    "   on m.kind_code = 'fx_forward' and wb.tenant_id = m.tenant_id"
    "  and wb.party_id = m.party_id"
    "  and wb.base_currency_code || '/' || wb.quote_currency_code = m.subject_key"
    "  and wb.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_refdata_ir_curve_bootstrap_configs_tbl acb"
    "   on acb.tenant_id = m.tenant_id and m.about = 'curve:' || acb.id::text"
    "  and acb.valid_to = ores_utility_infinity_timestamp_fn()"
    " left join ores_marketdata_market_series_tbl abs"
    "   on abs.tenant_id = m.tenant_id and abs.id = acb.output_series_id"
    "  and abs.valid_to = ores_utility_infinity_timestamp_fn()"
    " where m.tenant_id = $1::uuid"
    "   and m.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and ($2::uuid is null or m.party_id = $2::uuid)"
    "   and (wb.id is not null or cb.id is not null or fb.id is not null"
    "        or ib.id is not null)"
    "   and m.valid_from = (select max(l.valid_from) from ores_marketdata_build_messages_tbl l"
    "     where l.tenant_id = m.tenant_id and l.party_id = m.party_id"
    "       and l.kind_code = m.kind_code and l.subject_key = m.subject_key"
    "       and l.valid_to = ores_utility_infinity_timestamp_fn())"
    " order by m.valid_from desc"
    " limit $3::bigint";

/**
 * @brief The spots the forward ladders in use read, one row for each leg.
 *
 * A row names the ladder by its party and pair, and the spot by its pair and
 * series. The provider and the address of the series are what the stream of
 * its ticks is derived from.
 */
constexpr const char* forward_spot_sql =
    "select fp.party_id::text, fp.pair_code, sp.pair_code, sp.series_id::text,"
    " coalesce(ms.provider_code, ''), coalesce(ms.oresmd_uri, '')"
    " from ores_marketdata_fx_forward_publish_spots_tbl sp"
    " join ores_marketdata_fx_forward_publishes_tbl fp"
    "   on fp.tenant_id = sp.tenant_id and fp.id = sp.publish_id"
    "  and fp.valid_to = ores_utility_infinity_timestamp_fn()"
    "  and fp.published_at is not null and fp.superseded_at is null"
    "  and fp.change_reason_code <> 'system.forward_withdrawn'"
    " left join ores_marketdata_market_series_tbl ms"
    "   on ms.tenant_id = sp.tenant_id and ms.id = sp.series_id"
    "  and ms.valid_to = ores_utility_infinity_timestamp_fn()"
    " where sp.tenant_id = $1::uuid"
    "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
    "   and ($2::uuid is null or fp.party_id = $2::uuid)"
    " limit $3::bigint";

constexpr std::size_t spot_party = 0;
constexpr std::size_t spot_ladder = 1;
constexpr std::size_t spot_pair = 2;
constexpr std::size_t spot_series = 3;
constexpr std::size_t spot_provider = 4;
constexpr std::size_t spot_uri = 5;

/**
 * @brief The newest observations of each series of a list, the newest first.
 *
 * The first parameter is the tenant. The second, third and fourth are the
 * series, the stream and the party of each spot, in one order. The fifth is
 * the most observations answered for one spot.
 *
 * An observation is a tick of the stream or a row of the observation table.
 * The party is stated because the index of the observation table that orders
 * a series by time starts with it. The ticks are read one coordinate at a
 * time, so the index of the tick table gives the newest without a sort of the
 * stream. A row of the observation table whose value is no number is left out.
 */
constexpr const char* spot_tick_sql =
    "select u.series_id::text, x.ts::text, x.value::text, u.party_id::text"
    " from unnest($2::uuid[], $3::uuid[], $4::uuid[]) as u(series_id, stream_id, party_id)"
    " cross join lateral ("
    "   select p.ts, p.value from ("
    "     (select t.ts, t.value from ores_marketdata_tick_coords_tbl c"
    "       cross join lateral (select k.ts, k.value from ores_marketdata_ticks_tbl k"
    "         where k.stream_id = c.stream_id and k.coord = c.coord"
    "         order by k.ts desc limit $5::bigint) t"
    "       where c.stream_id = u.stream_id)"
    "     union all"
    "     (select o.observation_datetime, o.value::double precision"
    "       from ores_marketdata_market_observations_tbl o"
    "       where o.tenant_id = $1::uuid and o.party_id = u.party_id"
    "         and o.series_id = u.series_id"
    "         and o.valid_to = ores_utility_infinity_timestamp_fn()"
    "         and o.value ~ '^-?[0-9]+[.]?[0-9]*([eE][-+]?[0-9]+)?$'"
    "       order by o.observation_datetime desc limit $5::bigint)"
    "   ) p order by p.ts desc limit $5::bigint) x"
    " order by u.series_id, x.ts desc";

constexpr std::size_t msg_kind = 0;
constexpr std::size_t msg_party = 1;
constexpr std::size_t msg_subject = 2;
constexpr std::size_t msg_at = 3;
constexpr std::size_t msg_code = 4;
constexpr std::size_t msg_text = 5;
constexpr std::size_t msg_as_of = 6;
constexpr std::size_t msg_name = 7;
constexpr std::size_t msg_series_uri = 8;
constexpr std::size_t msg_about = 9;
constexpr std::size_t msg_about_uri = 10;
constexpr std::size_t msg_about_party = 11;

constexpr const char* sql_of(derived_kind kind) {
    switch (kind) {
        case derived_kind::curve:
            return curve_sql;
        case derived_kind::fx_forward:
            return fx_forward_sql;
        case derived_kind::fx_vol_surface:
            return fx_vol_surface_sql;
        case derived_kind::ir_vol_surface:
            return ir_vol_surface_sql;
    }
    return curve_sql;
}

std::string text_at(const row& r, std::size_t column) {
    if (column >= r.size() || !r[column])
        return {};
    return *r[column];
}

std::chrono::system_clock::time_point instant_at(const row& r, std::size_t column) {
    const auto value = text_at(r, column);
    if (value.empty())
        throw std::runtime_error("the store holds no instant where one is required");
    return ores::platform::time::datetime::from_db_string(value);
}

/**
 * The kind of produced object a kind reads: a forward ladder reads curves, and
 * an FX volatility surface reads a forward ladder. The other kinds store no
 * produced input.
 */
std::optional<derived_kind> input_kind_of(derived_kind kind) {
    if (kind == derived_kind::fx_forward)
        return derived_kind::curve;
    if (kind == derived_kind::fx_vol_surface)
        return derived_kind::fx_forward;
    return std::nullopt;
}

std::vector<produced_object_facts::input> inputs_of(derived_kind kind, const row& r) {
    std::vector<produced_object_facts::input> inputs;
    const auto input_kind = input_kind_of(kind);
    if (!input_kind)
        return inputs;
    for (const auto column : {col_first_input, col_second_input}) {
        auto subject = text_at(r, column);
        const bool stated = !subject.empty();
        const bool repeated =
            std::ranges::find(inputs, subject, &produced_object_facts::input::subject_id) !=
            inputs.end();
        if (stated && !repeated)
            inputs.push_back({.kind = *input_kind, .subject_id = std::move(subject)});
    }
    return inputs;
}

produced_object_facts facts_of(derived_kind kind, const row& r) {
    const auto max_error = text_at(r, col_max_error);
    const auto converged = text_at(r, col_converged);
    const auto series_uri = text_at(r, col_series_uri);
    // A curve is named as the list of published curves names it, so the name
    // opens its page.
    const auto curve = kind == derived_kind::curve && !series_uri.empty();
    return {.kind = kind,
            .name = curve ? curve_name_of(series_uri) : text_at(r, col_name),
            .subject_id = text_at(r, col_subject_id),
            .publish_id = text_at(r, col_publish_id),
            .party_id = text_at(r, col_party_id),
            .series = {.id = text_at(r, col_series_id), .uri = series_uri},
            .as_of = instant_at(r, col_as_of),
            .built_at = instant_at(r, col_built_at),
            .converged = converged == "t" || converged == "true",
            .max_error = max_error.empty() ? 0.0 : std::stod(max_error),
            .fits = text_at(r, col_fits),
            .violations = text_at(r, col_violations),
            .missing = text_at(r, col_missing),
            .inputs = inputs_of(kind, r)};
}

/// The name an object is known by among the objects of a tenant, from the word
/// of its kind. A spot has a word and no kind of the lifecycle.
std::string
key_of(std::string_view kind_code, const std::string& party_id, const std::string& subject_id) {
    return std::string(kind_code) + "|" + party_id + "|" + subject_id;
}

/// The name a produced object is known by among the objects of a tenant.
std::string key_of(derived_kind kind, const std::string& party_id, const std::string& subject_id) {
    return key_of(produced_kind_code(kind), party_id, subject_id);
}

/// The number a text states. A text that states none is no number, which the
/// grading reads as a fault of the value and not of the read.
double number_of(const std::string& text) {
    try {
        return std::stod(text);
    } catch (const std::exception&) {
        return std::numeric_limits<double>::quiet_NaN();
    }
}

/// A list of identifiers as the text of an array the store reads.
std::string array_of(const std::vector<std::string>& ids) {
    std::string text = "{";
    for (const auto& id : ids) {
        if (text.size() > 1)
            text += ',';
        text += id;
    }
    return text + "}";
}

/**
 * @brief The spots the forward ladders read, with their newest observations.
 *
 * Each ladder of the facts is told the series of its spots. A spot is one
 * series of one party, whatever number of ladders read it. A read that reaches
 * the bound is refused, as a read of a kind is.
 */
std::vector<produced_spot_facts> read_spots(const ores::database::context& ctx,
                                            const std::vector<std::optional<std::string>>& params,
                                            std::vector<produced_object_facts>& facts) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx, forward_spot_sql, params, produced_object_reader_lg(), "Reading the spots in use");
    if (rows.size() >= read_bound)
        throw std::runtime_error(
            "the tenant holds more spots in use than one read grades; name a party");

    std::map<std::string, std::vector<std::string>> series_of_ladder;
    std::vector<produced_spot_facts> spots;
    std::map<std::string, std::size_t> spot_of_series;
    std::vector<std::string> series;
    std::vector<std::string> streams;
    std::vector<std::string> parties;
    for (const auto& r : rows) {
        const auto party = text_at(r, spot_party);
        const auto id = text_at(r, spot_series);
        series_of_ladder[key_of(derived_kind::fx_forward, party, text_at(r, spot_ladder))]
            .push_back(id);
        if (!spot_of_series.emplace(key_of(spot_kind_code, party, id), spots.size()).second)
            continue;
        const auto uri = text_at(r, spot_uri);
        const auto provider = text_at(r, spot_provider);
        spots.push_back({.pair_code = text_at(r, spot_pair),
                         .party_id = party,
                         .series = {.id = id, .uri = uri, .provider = provider},
                         .ticks = {}});
        series.push_back(id);
        parties.push_back(party);
        streams.push_back(boost::uuids::to_string(datum::stream_id(provider, uri)));
    }
    for (auto& fact : facts) {
        if (fact.kind != derived_kind::fx_forward)
            continue;
        const auto found = series_of_ladder.find(key_of(fact.kind, fact.party_id, fact.subject_id));
        if (found != series_of_ladder.end())
            fact.spot_series = found->second;
    }
    if (spots.empty())
        return spots;

    const std::vector<std::optional<std::string>> tick_params{params.front(),
                                                              array_of(series),
                                                              array_of(streams),
                                                              array_of(parties),
                                                              std::to_string(spot_window)};
    const auto ticks = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        spot_tick_sql,
        tick_params,
        produced_object_reader_lg(),
        "Reading the newest observations of the spots in use");
    for (const auto& r : ticks) {
        const auto found =
            spot_of_series.find(key_of(spot_kind_code, text_at(r, 3), text_at(r, 0)));
        if (found != spot_of_series.end())
            spots[found->second].ticks.push_back(
                {.at = instant_at(r, 1), .value = number_of(text_at(r, 2))});
    }
    return spots;
}

std::optional<derived_kind> kind_of_code(const std::string& code) {
    for (const auto kind : {derived_kind::curve,
                            derived_kind::fx_forward,
                            derived_kind::fx_vol_surface,
                            derived_kind::ir_vol_surface})
        if (produced_kind_code(kind) == code)
            return kind;
    return std::nullopt;
}

/// The data a message is about, as a screen links it. A curve is named by its
/// output series and is of the party of its configuration. A spot is named by
/// its pair and is of the party of the message.
messaging::produced_message_about about_of_row(const row& r) {
    const auto about = data_ref_of(text_at(r, msg_about));
    if (about.kind.empty())
        return {};
    if (about.kind != "curve")
        return {.kind = about.kind,
                .key = about.key,
                .name = about.key,
                .party_id = text_at(r, msg_party)};
    const auto uri = text_at(r, msg_about_uri);
    return {.kind = about.kind,
            .key = about.key,
            .name = uri.empty() ? std::string{} : curve_name_of(uri),
            .party_id = text_at(r, msg_about_party)};
}

/// The last attempts, each message as the protocol states it, by the name of
/// the object it is about.
std::map<std::string, last_attempt> attempts_by_object(const std::vector<row>& rows) {
    std::map<std::string, last_attempt> by_object;
    for (const auto& r : rows) {
        const auto kind = kind_of_code(text_at(r, msg_kind));
        if (!kind)
            continue;
        const auto party = text_at(r, msg_party);
        const auto subject = text_at(r, msg_subject);
        const auto series_uri = text_at(r, msg_series_uri);
        const auto [at, added] = by_object.try_emplace(key_of(*kind, party, subject));
        if (added) {
            at->second.kind = *kind;
            at->second.party_id = party;
            at->second.subject_id = subject;
            at->second.name = series_uri.empty() ? text_at(r, msg_name) : curve_name_of(series_uri);
        }
        // A stored code names the step and what it did, as in apply_refused.
        const auto stored = text_at(r, msg_code);
        const auto cut = stored.find('_');
        const auto did = cut == std::string::npos ? stored : stored.substr(cut + 1);
        at->second.messages.push_back(
            {.message = {.severity = did == "deferred" ? "warning" : "error",
                         .at = instant_at(r, msg_at),
                         .step = cut == std::string::npos ? std::string{} : stored.substr(0, cut),
                         .code = did,
                         .text = text_at(r, msg_text),
                         .about = about_of_row(r)},
             .as_of = instant_at(r, msg_as_of)});
    }
    return by_object;
}

build_measure measure_of(const messaging::produced_measure& measure) {
    health_grade grade = health_grade::green;
    if (measure.grade == "amber")
        grade = health_grade::amber;
    else if (measure.grade == "red")
        grade = health_grade::red;
    return {.code = measure.code, .grade = grade};
}

std::vector<messaging::produced_measure> measures_of(const build_health& health) {
    std::vector<messaging::produced_measure> measures;
    measures.reserve(health.measures.size());
    for (const auto& measure : health.measures)
        measures.push_back(
            {.code = measure.code,
             .value = measure.value,
             .limit = measure.limit,
             .sense = measure.sense == measure_sense::at_most ? "at_most" : "at_least",
             .unit = measure.unit,
             .grade = std::string(to_string(measure.grade)),
             .where = measure.where});
    return measures;
}

/**
 * @brief The measure an object carries when the facts of its build cannot be read.
 */
build_health illegible_record() {
    return {.grade = health_grade::red,
            .measures = {{.code = "calibration_record_legible",
                          .value = 0.0,
                          .limit = 1.0,
                          .sense = measure_sense::at_least,
                          .unit = "record",
                          .grade = health_grade::red,
                          .where = {}}}};
}

template <typename T>
std::optional<std::vector<T>> list_of(const std::string& text) {
    if (text.empty())
        return std::nullopt;
    // A stored fit written before a member was added still reads, with that member at its default.
    auto read = ores::utility::codec::json::read_lenient<std::vector<T>>(text);
    if (!read)
        return std::nullopt;
    return std::move(*read);
}

/**
 * @brief Whether the read returned no calibration record for a surface.
 *
 * The record is isolated by party and the publish by tenant, so a session of
 * another party reads the publish and not its record. That is no fault of the
 * surface, so the object states no health.
 *
 * The three columns of a record are not null, so a record the read returned
 * has text in each. All three are empty only when the join found no row.
 */
bool record_unseen(const produced_object_facts& facts) {
    return facts.fits.empty() && facts.violations.empty() && facts.missing.empty();
}

std::optional<build_health> health_of(const produced_object_facts& facts) {
    const auto surface =
        facts.kind == derived_kind::fx_vol_surface || facts.kind == derived_kind::ir_vol_surface;
    if (surface && record_unseen(facts))
        return std::nullopt;
    if (facts.kind == derived_kind::fx_vol_surface) {
        const auto pillars = list_of<messaging::fx_vol_pillar_fit>(facts.fits);
        const auto violations = list_of<messaging::fx_vol_violation>(facts.violations);
        const auto missing = list_of<messaging::fx_vol_missing_pillar>(facts.missing);
        if (!pillars || !violations || !missing)
            return illegible_record();
        return fx_vol_surface_health(facts.converged,
                                     facts.max_error,
                                     fx_vol_surface_calibration_service::pillar_tolerance,
                                     *pillars,
                                     *violations,
                                     *missing);
    }
    if (facts.kind == derived_kind::ir_vol_surface) {
        const auto cells = list_of<messaging::ir_vol_cell_fit>(facts.fits);
        const auto violations = list_of<messaging::ir_vol_violation>(facts.violations);
        const auto missing = list_of<messaging::ir_vol_missing_cell>(facts.missing);
        if (!cells || !violations || !missing)
            return illegible_record();
        return ir_vol_surface_health(facts.max_error,
                                     ir_vol_surface_calibration_service::cell_tolerance,
                                     *cells,
                                     *violations,
                                     *missing);
    }
    if (facts.kind == derived_kind::curve) {
        if (facts.fits.empty())
            return std::nullopt;
        const auto pillars = list_of<curve_pillar>(facts.fits);
        if (!pillars)
            return illegible_record();
        if (pillars->empty())
            return std::nullopt;
        return curve_health(*pillars);
    }
    return std::nullopt;
}

/// The order of concern: the object a person must look at first comes first.
int rank_of(const std::string& health) {
    if (health == "red")
        return 0;
    if (health == "amber")
        return 1;
    if (health == health_none)
        return 2;
    return 3;
}

std::string lowered(std::string text) {
    std::ranges::transform(
        text, text.begin(), [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
    return text;
}

void name_parties(const ores::database::context& ctx,
                  std::vector<messaging::produced_object>& objects,
                  std::vector<messaging::produced_lack>& lacks) {
    std::vector<std::string> ids;
    const auto note = [&](const std::string& id) {
        if (!id.empty() && std::ranges::find(ids, id) == ids.end())
            ids.push_back(id);
    };
    for (const auto& object : objects)
        note(object.party_id);
    for (const auto& lack : lacks)
        note(lack.party_id);
    if (ids.empty())
        return;

    std::map<std::string, std::string> code_of;
    ores::refdata::repository::party_repository repo;
    for (const auto& party : repo.read_latest(ctx, ids))
        code_of.emplace(boost::uuids::to_string(party.id), party.short_code);

    for (auto& object : objects) {
        const auto found = code_of.find(object.party_id);
        if (found != code_of.end())
            object.party = found->second;
    }
    for (auto& lack : lacks) {
        const auto found = code_of.find(lack.party_id);
        if (found != code_of.end())
            lack.party = found->second;
    }
}

}

std::string_view produced_kind_code(derived_kind kind) {
    switch (kind) {
        case derived_kind::curve:
            return "curve";
        case derived_kind::fx_forward:
            return "fx_forward";
        case derived_kind::fx_vol_surface:
            return "fx_vol_surface";
        case derived_kind::ir_vol_surface:
            return "ir_vol_surface";
    }
    return "curve";
}

std::string_view produced_asset_class(derived_kind kind) {
    const bool fx = kind == derived_kind::fx_forward || kind == derived_kind::fx_vol_surface;
    return fx ? "fx" : "rates";
}

std::vector<messaging::produced_build_message>
messages_after(std::span<const recorded_build_message> attempt_messages,
               std::chrono::system_clock::time_point built_at,
               std::chrono::system_clock::time_point as_of) {
    std::vector<messaging::produced_build_message> out;
    for (const auto& recorded : attempt_messages)
        if (recorded.message.at > built_at && recorded.as_of >= as_of)
            out.push_back(recorded.message);
    return out;
}

messaging::produced_object produced_spot_of(const produced_spot_facts& facts,
                                            std::chrono::system_clock::time_point now) {
    messaging::produced_object object;
    object.kind = std::string(spot_kind_code);
    object.asset_class = "fx";
    object.name = facts.pair_code;
    object.subject_id = facts.series.id;
    object.party_id = facts.party_id;
    object.series = facts.series;
    if (!facts.ticks.empty()) {
        object.as_of = facts.ticks.front().at;
        object.built_at = facts.ticks.front().at;
    }
    const auto health = spot_health(facts.ticks, now);
    object.own_health = std::string(to_string(health.grade));
    object.health = object.own_health;
    object.measures = produced_objects::measures_of(health);
    return object;
}

produced_object_facts never_built_of(const last_attempt& attempt) {
    produced_object_facts facts{.kind = attempt.kind,
                                .name = attempt.name,
                                .subject_id = attempt.subject_id,
                                .party_id = attempt.party_id};
    for (const auto& recorded : attempt.messages) {
        facts.as_of = std::max(facts.as_of, recorded.as_of);
        facts.messages.push_back(recorded.message);
    }
    return facts;
}

bool lacks_setup(const last_attempt& attempt) {
    return !attempt.messages.empty() &&
           std::ranges::all_of(attempt.messages, [](const auto& recorded) {
               const auto& kind = recorded.message.about.kind;
               return kind == "fx_spot" || kind == "funding_curve";
           });
}

std::vector<messaging::produced_lack>
lacks_of(std::span<const last_attempt> not_set_up,
         const messaging::list_produced_objects_request& request) {
    const auto search = produced_objects::lowered(request.search);
    std::map<std::tuple<std::string, std::string, std::string, std::string>, std::set<std::string>>
        stopped;
    for (const auto& attempt : not_set_up) {
        const auto object_kind = std::string(produced_kind_code(attempt.kind));
        if (!request.asset_class.empty() &&
            produced_asset_class(attempt.kind) != request.asset_class)
            continue;
        if (!request.kind.empty() && object_kind != request.kind)
            continue;
        for (const auto& recorded : attempt.messages) {
            const auto& about = recorded.message.about;
            const bool found =
                search.empty() ||
                produced_objects::lowered(attempt.name).find(search) != std::string::npos ||
                produced_objects::lowered(about.key).find(search) != std::string::npos;
            if (found)
                stopped[{about.kind, about.key, attempt.party_id, object_kind}].insert(
                    attempt.name);
        }
    }

    std::vector<messaging::produced_lack> lacks;
    for (const auto& [key, names] : stopped) {
        const auto kind = produced_objects::kind_of_code(std::get<3>(key));
        lacks.push_back(
            {.kind = std::get<0>(key),
             .key = std::get<1>(key),
             .object_kind = std::get<3>(key),
             .asset_class = kind ? std::string(produced_asset_class(*kind)) : std::string{},
             .party_id = std::get<2>(key),
             .party = {},
             .objects = {names.begin(), names.end()}});
    }
    return lacks;
}

messaging::produced_object produced_object_of(const produced_object_facts& facts) {
    messaging::produced_object object;
    object.kind = std::string(produced_kind_code(facts.kind));
    object.asset_class = std::string(produced_asset_class(facts.kind));
    object.name = facts.name;
    object.subject_id = facts.subject_id;
    object.publish_id = facts.publish_id;
    object.party_id = facts.party_id;
    object.series = facts.series;
    object.as_of = facts.as_of;
    object.built_at = facts.built_at;

    auto health = produced_objects::health_of(facts);
    // A build that moved no set leaves the object on an older set, and that is a
    // fact of its health: red when the build was refused, amber when it waits.
    // An object with no set at all gives its readers nothing, so it is red
    // whatever its last attempt came to.
    if (!facts.messages.empty()) {
        const bool refused = std::ranges::any_of(
            facts.messages, [](const auto& message) { return message.severity == "error"; });
        const bool unbuilt = facts.publish_id.empty();
        const auto grade = refused || unbuilt ? health_grade::red : health_grade::amber;
        if (!health)
            health = build_health{};
        health->grade = std::max(health->grade, grade);
        health->measures.push_back({.code = std::string(last_build_measure),
                                    .value = 0.0,
                                    .limit = 1.0,
                                    .sense = measure_sense::at_least,
                                    .unit = "",
                                    .grade = grade,
                                    .where = {}});
    }
    object.own_health =
        health ? std::string(to_string(health->grade)) : std::string(produced_objects::health_none);
    object.health = object.own_health;
    if (health)
        object.measures = produced_objects::measures_of(*health);
    const auto graded = std::ranges::find_if(
        object.measures, [](const auto& measure) { return measure.code == last_build_measure; });
    if (graded != object.measures.end())
        graded->messages = facts.messages;
    return object;
}

std::vector<messaging::produced_object>
produced_objects_of(std::span<const produced_object_facts> facts,
                    std::span<const derived_kind> readable_kinds,
                    std::span<const messaging::produced_object> spots) {
    std::vector<messaging::produced_object> objects;
    objects.reserve(facts.size() + spots.size());
    std::vector<health_node> nodes;
    std::map<std::string, messaging::produced_object_ref> ref_of;
    std::map<std::string, std::size_t> node_of;
    std::vector<std::string> keys;

    // A spot is given graded. It is observed, so it is in use as it stands.
    for (const auto& spot : spots) {
        auto key = produced_objects::key_of(spot.kind, spot.party_id, spot.subject_id);
        if (!node_of.emplace(key, nodes.size()).second)
            continue;
        ref_of.insert_or_assign(key,
                                messaging::produced_object_ref{.kind = spot.kind,
                                                               .subject_id = spot.subject_id,
                                                               .party_id = spot.party_id,
                                                               .name = spot.name,
                                                               .in_use = true,
                                                               .series = spot.series});
        health_node node{.id = key, .name = spot.name};
        for (const auto& measure : spot.measures)
            node.measures.push_back(produced_objects::measure_of(measure));
        nodes.push_back(std::move(node));
        keys.push_back(std::move(key));
        objects.push_back(spot);
    }

    for (const auto& fact : facts) {
        auto object = produced_object_of(fact);
        auto key = produced_objects::key_of(fact.kind, fact.party_id, fact.subject_id);
        if (node_of.emplace(key, nodes.size()).second) {
            ref_of.insert_or_assign(
                key,
                messaging::produced_object_ref{.kind = object.kind,
                                               .subject_id = fact.subject_id,
                                               .party_id = fact.party_id,
                                               .name = fact.name,
                                               .in_use = !fact.publish_id.empty()});
            health_node node{.id = key, .name = fact.name};
            for (const auto& measure : object.measures)
                node.measures.push_back(produced_objects::measure_of(measure));
            for (const auto& input : fact.inputs) {
                if (std::ranges::find(readable_kinds, input.kind) == readable_kinds.end())
                    continue;
                auto input_key =
                    produced_objects::key_of(input.kind, fact.party_id, input.subject_id);
                ref_of.try_emplace(input_key,
                                   messaging::produced_object_ref{
                                       .kind = std::string(produced_kind_code(input.kind)),
                                       .subject_id = input.subject_id,
                                       .party_id = fact.party_id,
                                       .name = input.subject_id,
                                       .in_use = false});
                node.inputs.push_back(std::move(input_key));
            }
            for (const auto& series : fact.spot_series) {
                auto spot_key = produced_objects::key_of(spot_kind_code, fact.party_id, series);
                const bool given = node_of.contains(spot_key);
                const bool repeated = std::ranges::find(node.inputs, spot_key) != node.inputs.end();
                if (given && !repeated)
                    node.inputs.push_back(std::move(spot_key));
            }
            nodes.push_back(std::move(node));
        }
        keys.push_back(std::move(key));
        objects.push_back(std::move(object));
    }

    const auto propagated = propagate_health(nodes);
    for (std::size_t i = 0; i < objects.size(); ++i) {
        const auto at = node_of.at(keys[i]);
        const auto& health = propagated.objects[at];
        auto& object = objects[i];
        for (const auto& input : nodes[at].inputs)
            object.inputs.push_back(ref_of.at(input));
        for (const auto& issue : health.inherited) {
            messaging::produced_inherited_issue inherited{.source = ref_of.at(issue.source_id),
                                                          .measure = issue.measure,
                                                          .grade =
                                                              std::string(to_string(issue.grade))};
            for (const auto& step : issue.chain)
                inherited.chain.push_back(ref_of.at(step));
            object.inherited.push_back(std::move(inherited));
        }
        health_grade trusted = health_grade::green;
        for (const auto& measure : object.measures)
            trusted = std::max(trusted, produced_objects::measure_of(measure).grade);
        for (const auto& issue : health.inherited)
            trusted = std::max(trusted, issue.grade);
        const bool states_nothing = object.measures.empty() && object.inherited.empty();
        object.health = states_nothing ? std::string(produced_objects::health_none) :
                                         std::string(to_string(trusted));
    }
    return objects;
}

messaging::list_produced_objects_response
page_of_produced_objects(std::vector<messaging::produced_object> objects,
                         const messaging::list_produced_objects_request& request) {
    const auto search = produced_objects::lowered(request.search);
    std::erase_if(objects, [&](const messaging::produced_object& object) {
        if (!request.asset_class.empty() && object.asset_class != request.asset_class)
            return true;
        if (!request.kind.empty() && object.kind != request.kind)
            return true;
        return !search.empty() &&
               produced_objects::lowered(object.name).find(search) == std::string::npos;
    });

    // The counts are taken before the health filter, so a screen that shows one
    // health still states how many objects have each of the others.
    messaging::list_produced_objects_response response;
    std::map<std::tuple<std::string, std::string, std::string>, std::uint32_t> by_health;
    std::map<std::pair<std::string, std::string>, std::pair<std::uint32_t, std::uint32_t>>
        by_measure;
    for (const auto& object : objects) {
        ++by_health[{object.asset_class, object.kind, object.health}];
        for (const auto& measure : object.measures) {
            auto& [stated, not_green] = by_measure[{measure.code, object.asset_class}];
            ++stated;
            if (measure.grade != "green")
                ++not_green;
        }
    }
    for (const auto& [key, count] : by_health)
        response.health_counts.push_back({.asset_class = std::get<0>(key),
                                          .kind = std::get<1>(key),
                                          .health = std::get<2>(key),
                                          .count = count});
    for (const auto& [key, counts] : by_measure)
        response.measure_counts.push_back({.code = key.first,
                                           .asset_class = key.second,
                                           .stated = counts.first,
                                           .not_green = counts.second});

    std::erase_if(objects, [&](const messaging::produced_object& object) {
        return !request.health.empty() && object.health != request.health;
    });

    std::ranges::sort(objects, [](const auto& a, const auto& b) {
        const auto left = produced_objects::rank_of(a.health);
        const auto right = produced_objects::rank_of(b.health);
        if (left != right)
            return left < right;
        if (a.name != b.name)
            return a.name < b.name;
        if (a.party_id != b.party_id)
            return a.party_id < b.party_id;
        return a.publish_id < b.publish_id;
    });

    response.total = static_cast<std::uint32_t>(objects.size());
    const auto first = std::min<std::size_t>(request.offset, objects.size());
    const auto asked = std::clamp(request.limit, 1U, produced_objects::most_rows);
    const auto count = std::min<std::size_t>(asked, objects.size() - first);
    response.objects.assign(
        std::make_move_iterator(objects.begin() + static_cast<long>(first)),
        std::make_move_iterator(objects.begin() + static_cast<long>(first + count)));
    response.success = true;
    return response;
}

messaging::list_produced_objects_response
list_produced_objects(const ores::database::context& ctx,
                      const messaging::list_produced_objects_request& request,
                      std::span<const derived_kind> readable_kinds,
                      bool spots_readable) {
    const std::optional<std::string> party =
        request.party_id.empty() ? std::nullopt : std::optional{request.party_id};
    const std::vector<std::optional<std::string>> params{
        ctx.tenant_id().to_string(), party, std::to_string(produced_objects::read_bound)};

    std::vector<produced_object_facts> facts;
    for (const auto kind : readable_kinds) {
        const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            produced_objects::sql_of(kind),
            params,
            produced_objects::produced_object_reader_lg(),
            "Reading the produced objects of one kind");
        if (rows.size() >= produced_objects::read_bound)
            throw std::runtime_error("the tenant holds more " +
                                     std::string(produced_kind_code(kind)) +
                                     " sets in use than one read grades; name a party");
        for (const auto& r : rows)
            facts.push_back(produced_objects::facts_of(kind, r));
    }

    const auto message_rows =
        ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            produced_objects::build_message_sql,
            params,
            produced_objects::produced_object_reader_lg(),
            "Reading the messages of the last builds");
    if (message_rows.size() >= produced_objects::read_bound)
        throw std::runtime_error(
            "the tenant holds more build messages than one read grades; name a party");
    const auto attempts = produced_objects::attempts_by_object(message_rows);
    std::set<std::string> in_use;
    for (auto& fact : facts) {
        const auto key = produced_objects::key_of(fact.kind, fact.party_id, fact.subject_id);
        in_use.insert(key);
        const auto found = attempts.find(key);
        if (found != attempts.end())
            fact.messages = messages_after(found->second.messages, fact.built_at, fact.as_of);
    }
    // A subject with no set in use is a fault, and it is an object: red, with
    // the messages of its last attempt. The party holds its blueprint, so the
    // party wants it. One that lacks only an input is also named under that
    // input, so a reader sees what one missing input stops.
    std::vector<last_attempt> lacking;
    for (const auto& [key, attempt] : attempts) {
        const bool readable =
            std::ranges::find(readable_kinds, attempt.kind) != readable_kinds.end();
        if (!readable || in_use.contains(key))
            continue;
        facts.push_back(never_built_of(attempt));
        if (lacks_setup(attempt))
            lacking.push_back(attempt);
    }

    std::vector<messaging::produced_object> spots;
    const bool ladders_readable =
        std::ranges::find(readable_kinds, derived_kind::fx_forward) != readable_kinds.end();
    if (spots_readable && ladders_readable) {
        const auto now = std::chrono::system_clock::now();
        for (const auto& spot : produced_objects::read_spots(ctx, params, facts))
            spots.push_back(produced_spot_of(spot, now));
    }

    auto objects = produced_objects_of(facts, readable_kinds, spots);
    auto response = page_of_produced_objects(std::move(objects), request);
    response.lacks = lacks_of(lacking, request);
    produced_objects::name_parties(ctx, response.objects, response.lacks);
    ORES_LOG_SEV(produced_objects::produced_object_reader_lg(), debug)
        << "Read " << response.objects.size() << " produced object(s) of " << response.total;
    return response;
}

}
