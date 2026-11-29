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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_protocol.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_MARKETDATA_API_MESSAGING_FIXING_READ_OPERATIONS_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_FIXING_READ_OPERATIONS_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstddef>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::marketdata::messaging {

/**
 * @brief Asks for the latest fixing of an item on or before a date.
 */
struct get_fixing_request {
    using response_type = struct get_fixing_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.get_fixing";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The fixing's oresmd URI, which names the ORE index.
     */
    std::string item;
    /**
     * @brief The provider to read, or empty for the one provider that carries the item.
     *
     * Two providers can deliver one ORE index, the ECB rate from the ECB itself and from
     * a vendor. An item that more than one provider carries is refused as ambiguous
     * unless the request names one.
     */
    std::string provider_code;
    /**
     * @brief Whose fixing to read, or empty for the parties the caller can see.
     *
     * A fixing is entitled by party, so a read that names none reads across every
     * party the session sees, and a session that sees none is refused. A service
     * holds no party of its own and names the party whose data it needs, which is
     * the party of the record it works for; a session that sees parties narrows to
     * the one it names and is refused when it cannot see it.
     */
    std::string party_id;
    /**
     * @brief The last date the fixing may fall on.
     */
    std::chrono::year_month_day on_or_before;

    friend bool operator==(const get_fixing_request&, const get_fixing_request&) = default;
};

struct get_fixing_response {
    /**
     * @brief How the call ended: a session with no party and an item that names the
     * series of more than one party are refused here.
     */
    ores::utility::domain::result result;
    /**
     * @brief The provider that published the item.
     */
    std::string provider_code;
    /**
     * @brief The scheme of the vendor id, or empty when no mapping names the item.
     */
    std::string vendor_scheme;
    /**
     * @brief The provider's own id of the item, or empty when no mapping names it.
     */
    std::string vendor_id;
    /**
     * @brief The date of the fixing, which is the publisher's own time for a daily
     * fixing; absent when the item has no fixing on or before the date.
     */
    std::optional<std::chrono::year_month_day> fixing_date;
    /**
     * @brief The value as stored, in decimal text.
     */
    std::string value;
    /**
     * @brief The source the fixing came through.
     */
    std::string source;
    /**
     * @brief When the service stored the fixing.
     */
    std::optional<std::chrono::system_clock::time_point> received_at;

    friend bool operator==(const get_fixing_response&, const get_fixing_response&) = default;
};

/**
 * @brief Asks for every fixing of an item in the days up to a date.
 */
struct get_fixing_window_request {
    using response_type = struct get_fixing_window_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.get_fixing_window";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The fixing's oresmd URI, which names the ORE index.
     */
    std::string item;
    /**
     * @brief The provider to read, or empty for the one provider that carries the item.
     *
     * Two providers can deliver one ORE index, the ECB rate from the ECB itself and from
     * a vendor. An item that more than one provider carries is refused as ambiguous
     * unless the request names one.
     */
    std::string provider_code;
    /**
     * @brief Whose fixings to read, or empty for the parties the caller can see.
     *
     * A fixing is entitled by party, so a read that names none reads across every
     * party the session sees, and a session that sees none is refused. A service
     * holds no party of its own and names the party whose data it needs, which is
     * the party of the record it works for; a session that sees parties narrows to
     * the one it names and is refused when it cannot see it.
     */
    std::string party_id;
    /**
     * @brief The last date of the window, included.
     */
    std::chrono::year_month_day to;
    /**
     * @brief How many calendar days the window spans, ending on the last date.
     */
    int days = 0;

    friend bool operator==(const get_fixing_window_request&,
                           const get_fixing_window_request&) = default;
};

struct get_fixing_window_response {
    /**
     * @brief How the call ended: a session with no party, an ambiguous item, and a
     * window that is empty or over the ceiling are refused here.
     */
    ores::utility::domain::result result;
    /**
     * @brief The provider that published the item.
     */
    std::string provider_code;
    /**
     * @brief The scheme of the vendor id, or empty when no mapping names the item.
     */
    std::string vendor_scheme;
    /**
     * @brief The provider's own id of the item, or empty when no mapping names it.
     */
    std::string vendor_id;
    /**
     * @brief How many calendar days the window spans.
     */
    int days = 0;
    /**
     * @brief How many of those days hold a fixing; the days without one are skipped.
     */
    int used = 0;
    /**
     * @brief The date of each fixing, oldest first.
     */
    std::vector<std::chrono::year_month_day> dates;
    /**
     * @brief The value of each fixing, in decimal text.
     */
    std::vector<std::string> values;
    /**
     * @brief The source of each fixing.
     */
    std::vector<std::string> sources;
    /**
     * @brief When the service stored each fixing.
     */
    std::vector<std::chrono::system_clock::time_point> received_at;

    friend bool operator==(const get_fixing_window_response&,
                           const get_fixing_window_response&) = default;
};

/**
 * @brief Asks for a pair's daily levels over a window of days, composed from the
 * fixings a party holds.
 *
 * The caller names the pair, not the fixings: the service chooses the source that
 * quotes both currencies, reads its fixings and composes the pair through that
 * source's own base, so a rate never mixes two publishers.
 */
struct get_pair_levels_request {
    using response_type = struct get_pair_levels_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.get_pair_levels";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief Whose fixings to compose the pair from.
     */
    std::string party_id;
    /**
     * @brief The currency the level prices: one unit of it is the level in the quote.
     */
    std::string base_currency_code;
    /**
     * @brief The currency the level is stated in.
     */
    std::string quote_currency_code;
    /**
     * @brief The last date of the window, included.
     */
    std::chrono::year_month_day to;
    /**
     * @brief How many calendar days the window spans, ending on the last date.
     */
    int days = 0;

    friend bool operator==(const get_pair_levels_request&,
                           const get_pair_levels_request&) = default;
};

struct get_pair_levels_response {
    /**
     * @brief How the call ended: a pair no source of the party can express is refused
     * here, by name, as is a window the fixings read refuses.
     */
    ores::utility::domain::result result;
    /**
     * @brief The provider whose fixings the pair was composed from.
     */
    std::string provider_code;
    /**
     * @brief The base that provider quotes every currency against, which the pair
     * composes through.
     */
    std::string pivot_currency_code;
    /**
     * @brief Each day the pair could be read on, oldest first: a day the provider did
     * not fix both currencies is left out.
     */
    std::vector<std::chrono::year_month_day> dates;
    /**
     * @brief The pair's level on each of those days.
     */
    std::vector<double> levels;

    friend bool operator==(const get_pair_levels_response&,
                           const get_pair_levels_response&) = default;
};

/**
 * @brief Asks for the coverage of a set of series in one read: the first and the
 * last date each one holds and how many values it carries.
 *
 * The set is the batch. A caller that holds thousands of series sends them in
 * batches it can afford rather than asking for one series at a time: the
 * aggregate is the database's, and a set costs one plan whatever its size.
 */
struct get_fixing_coverage_request {
    using response_type = struct get_fixing_coverage_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.get_fixing_coverage";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The series to read, in one batch.
     */
    std::vector<boost::uuids::uuid> series_ids;

    friend bool operator==(const get_fixing_coverage_request&,
                           const get_fixing_coverage_request&) = default;
};

struct get_fixing_coverage_response {
    /**
     * @brief How the call ended: a batch over the ceiling, or a set the caller may
     * not see, is refused here.
     */
    ores::utility::domain::result result;
    /**
     * @brief The series that hold at least one value, ordered by id.
     */
    std::vector<boost::uuids::uuid> series_ids;
    /**
     * @brief The earliest date each of those series holds, in the same order.
     */
    std::vector<std::chrono::year_month_day> first_dates;
    /**
     * @brief The latest date each of those series holds, in the same order.
     */
    std::vector<std::chrono::year_month_day> last_dates;
    /**
     * @brief How many values each of those series holds, in the same order.
     */
    std::vector<std::uint32_t> counts;

    friend bool operator==(const get_fixing_coverage_response&,
                           const get_fixing_coverage_response&) = default;
};

/**
 * @brief One fixing series as a screen lists it: what it fixes, where the value
 * came from, and the value it holds now.
 */
struct fixing_series_summary {
    /**
     * @brief The series' own id, as text.
     */
    std::string series_id;
    /**
     * @brief The series' address, which the series page it opens reads.
     */
    std::string oresmd_uri;
    /**
     * @brief The address's scheme host, =fx= or =ir=.
     */
    std::string asset_class;
    /**
     * @brief What the series fixes, in the words a screen shows: a pair such as
     * =EUR/USD=, or an index such as =USD SOFR 1M=.
     */
    std::string index_label;
    /**
     * @brief Where the values came from, as the fixings state it: the source of the
     * observation, or the generator that computed it. Empty for a series that holds
     * no value.
     */
    std::string source;
    /**
     * @brief The provider the series belongs to, by the code a store and a URL use.
     */
    std::string provider_code;
    /**
     * @brief The administrator's own name, which is what a screen shows: "WM/Reuters
     * FX Benchmarks" rather than =wmr=. Empty for a provider the catalogue does not
     * hold.
     */
    std::string provider_name;
    /**
     * @brief The value of the latest day, as decimal text. Empty for a series that
     * holds no value.
     */
    std::string latest_value;
    /**
     * @brief The latest day the series holds, or nothing for one that holds none.
     */
    std::optional<std::chrono::year_month_day> latest_date;
    /**
     * @brief How many days the series holds, which is zero for one that holds none.
     */
    std::uint32_t days = 0;
    /**
     * @brief How the value was made, which is OBSERVED for one a source stated and
     * the derivation's own name for one the run computed.
     */
    std::string derivation_kind = "OBSERVED";

    friend bool operator==(const fixing_series_summary&, const fixing_series_summary&) = default;
};

/**
 * @brief Asks for every fixing series the store holds, as a screen lists them.
 *
 * The summary is the database's, one aggregate over the series and their
 * fixings: reading the fixings of every series to count them would carry
 * hundreds of thousands of rows to a screen that shows a line each.
 */
struct list_fixing_series_summaries_request {
    using response_type = struct list_fixing_series_summaries_response;
    static constexpr std::string_view nats_subject =
        "marketdata.v1.ops.list_fixing_series_summaries";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The asset class to list, or empty for every one.
     */
    std::string asset_class;
    /**
     * @brief The currency to list, or empty for every one. An FX series is listed
     * under either of its currencies.
     */
    std::string currency;
    /**
     * @brief The source to list, or empty for every one.
     */
    std::string source;

    friend bool operator==(const list_fixing_series_summaries_request&,
                           const list_fixing_series_summaries_request&) = default;
};

/**
 * @brief One summary for every series the filters admit, ordered by address.
 */
struct list_fixing_series_summaries_response {
    /**
     * @brief Whether the series were read.
     */
    ores::utility::domain::result result;
    /**
     * @brief The summaries, ordered by address. A series that holds no value is one
     * of them, with a count of zero.
     */
    std::vector<fixing_series_summary> series;

    friend bool operator==(const list_fixing_series_summaries_response&,
                           const list_fixing_series_summaries_response&) = default;
};

/**
 * @brief The members of get_fixing_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"item", &get_fixing_request::item},
        ::ores::utility::codec::field{"provider_code", &get_fixing_request::provider_code},
        ::ores::utility::codec::field{"party_id", &get_fixing_request::party_id},
        ::ores::utility::codec::field{"on_or_before", &get_fixing_request::on_or_before},
    };
}

/**
 * @brief The members of get_fixing_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_fixing_response::result},
        ::ores::utility::codec::field{"provider_code", &get_fixing_response::provider_code},
        ::ores::utility::codec::field{"vendor_scheme", &get_fixing_response::vendor_scheme},
        ::ores::utility::codec::field{"vendor_id", &get_fixing_response::vendor_id},
        ::ores::utility::codec::field{"fixing_date", &get_fixing_response::fixing_date},
        ::ores::utility::codec::field{"value", &get_fixing_response::value},
        ::ores::utility::codec::field{"source", &get_fixing_response::source},
        ::ores::utility::codec::field{"received_at", &get_fixing_response::received_at},
    };
}

/**
 * @brief The members of get_fixing_window_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_window_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"item", &get_fixing_window_request::item},
        ::ores::utility::codec::field{"provider_code", &get_fixing_window_request::provider_code},
        ::ores::utility::codec::field{"party_id", &get_fixing_window_request::party_id},
        ::ores::utility::codec::field{"to", &get_fixing_window_request::to},
        ::ores::utility::codec::field{"days", &get_fixing_window_request::days},
    };
}

/**
 * @brief The members of get_fixing_window_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_window_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_fixing_window_response::result},
        ::ores::utility::codec::field{"provider_code", &get_fixing_window_response::provider_code},
        ::ores::utility::codec::field{"vendor_scheme", &get_fixing_window_response::vendor_scheme},
        ::ores::utility::codec::field{"vendor_id", &get_fixing_window_response::vendor_id},
        ::ores::utility::codec::field{"days", &get_fixing_window_response::days},
        ::ores::utility::codec::field{"used", &get_fixing_window_response::used},
        ::ores::utility::codec::field{"dates", &get_fixing_window_response::dates},
        ::ores::utility::codec::field{"values", &get_fixing_window_response::values},
        ::ores::utility::codec::field{"sources", &get_fixing_window_response::sources},
        ::ores::utility::codec::field{"received_at", &get_fixing_window_response::received_at},
    };
}

/**
 * @brief The members of get_pair_levels_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_pair_levels_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &get_pair_levels_request::party_id},
        ::ores::utility::codec::field{"base_currency_code",
                                      &get_pair_levels_request::base_currency_code},
        ::ores::utility::codec::field{"quote_currency_code",
                                      &get_pair_levels_request::quote_currency_code},
        ::ores::utility::codec::field{"to", &get_pair_levels_request::to},
        ::ores::utility::codec::field{"days", &get_pair_levels_request::days},
    };
}

/**
 * @brief The members of get_pair_levels_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_pair_levels_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_pair_levels_response::result},
        ::ores::utility::codec::field{"provider_code", &get_pair_levels_response::provider_code},
        ::ores::utility::codec::field{"pivot_currency_code",
                                      &get_pair_levels_response::pivot_currency_code},
        ::ores::utility::codec::field{"dates", &get_pair_levels_response::dates},
        ::ores::utility::codec::field{"levels", &get_pair_levels_response::levels},
    };
}

/**
 * @brief The members of get_fixing_coverage_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_coverage_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"series_ids", &get_fixing_coverage_request::series_ids},
    };
}

/**
 * @brief The members of get_fixing_coverage_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_fixing_coverage_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &get_fixing_coverage_response::result},
        ::ores::utility::codec::field{"series_ids", &get_fixing_coverage_response::series_ids},
        ::ores::utility::codec::field{"first_dates", &get_fixing_coverage_response::first_dates},
        ::ores::utility::codec::field{"last_dates", &get_fixing_coverage_response::last_dates},
        ::ores::utility::codec::field{"counts", &get_fixing_coverage_response::counts},
    };
}

/**
 * @brief The members of fixing_series_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<fixing_series_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"series_id", &fixing_series_summary::series_id},
        ::ores::utility::codec::field{"oresmd_uri", &fixing_series_summary::oresmd_uri},
        ::ores::utility::codec::field{"asset_class", &fixing_series_summary::asset_class},
        ::ores::utility::codec::field{"index_label", &fixing_series_summary::index_label},
        ::ores::utility::codec::field{"source", &fixing_series_summary::source},
        ::ores::utility::codec::field{"provider_code", &fixing_series_summary::provider_code},
        ::ores::utility::codec::field{"provider_name", &fixing_series_summary::provider_name},
        ::ores::utility::codec::field{"latest_value", &fixing_series_summary::latest_value},
        ::ores::utility::codec::field{"latest_date", &fixing_series_summary::latest_date},
        ::ores::utility::codec::field{"days", &fixing_series_summary::days},
        ::ores::utility::codec::field{"derivation_kind", &fixing_series_summary::derivation_kind},
    };
}

/**
 * @brief The members of list_fixing_series_summaries_request, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_fixing_series_summaries_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"asset_class",
                                      &list_fixing_series_summaries_request::asset_class},
        ::ores::utility::codec::field{"currency", &list_fixing_series_summaries_request::currency},
        ::ores::utility::codec::field{"source", &list_fixing_series_summaries_request::source},
    };
}

/**
 * @brief The members of list_fixing_series_summaries_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_fixing_series_summaries_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &list_fixing_series_summaries_response::result},
        ::ores::utility::codec::field{"series", &list_fixing_series_summaries_response::series},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::get_fixing_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_fixing_request& v);
    static ores::marketdata::messaging::get_fixing_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::get_fixing_request& v);
    static ores::marketdata::messaging::get_fixing_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::get_fixing_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_fixing_response& v);
    static ores::marketdata::messaging::get_fixing_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::get_fixing_response& v);
    static ores::marketdata::messaging::get_fixing_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fixing_window_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_fixing_window_request& v);
    static ores::marketdata::messaging::get_fixing_window_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_fixing_window_request& v);
    static ores::marketdata::messaging::get_fixing_window_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fixing_window_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_fixing_window_response& v);
    static ores::marketdata::messaging::get_fixing_window_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_fixing_window_response& v);
    static ores::marketdata::messaging::get_fixing_window_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_pair_levels_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_pair_levels_request& v);
    static ores::marketdata::messaging::get_pair_levels_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::get_pair_levels_request& v);
    static ores::marketdata::messaging::get_pair_levels_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_pair_levels_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::get_pair_levels_response& v);
    static ores::marketdata::messaging::get_pair_levels_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_pair_levels_response& v);
    static ores::marketdata::messaging::get_pair_levels_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fixing_coverage_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_fixing_coverage_request& v);
    static ores::marketdata::messaging::get_fixing_coverage_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_fixing_coverage_request& v);
    static ores::marketdata::messaging::get_fixing_coverage_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::get_fixing_coverage_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::get_fixing_coverage_response& v);
    static ores::marketdata::messaging::get_fixing_coverage_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::get_fixing_coverage_response& v);
    static ores::marketdata::messaging::get_fixing_coverage_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::fixing_series_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::fixing_series_summary& v);
    static ores::marketdata::messaging::fixing_series_summary read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::fixing_series_summary& v);
    static ores::marketdata::messaging::fixing_series_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_fixing_series_summaries_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_fixing_series_summaries_request& v);
    static ores::marketdata::messaging::list_fixing_series_summaries_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_fixing_series_summaries_request& v);
    static ores::marketdata::messaging::list_fixing_series_summaries_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_fixing_series_summaries_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_fixing_series_summaries_response& v);
    static ores::marketdata::messaging::list_fixing_series_summaries_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_fixing_series_summaries_response& v);
    static ores::marketdata::messaging::list_fixing_series_summaries_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
