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
#ifndef ORES_REPORTING_API_MESSAGING_REPORT_TRADE_MARKET_READINESS_PROTOCOL_HPP
#define ORES_REPORTING_API_MESSAGING_REPORT_TRADE_MARKET_READINESS_PROTOCOL_HPP

#include "ores.reporting.api/domain/report_trade_market_readiness_codec.hpp"
#include "ores.reporting.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.utility/domain/protocol_codec.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <tuple>
#include <vector>

namespace ores::reporting::messaging {

struct report_trade_market_readiness_key {
    boost::uuids::uuid id;

    friend bool operator==(const report_trade_market_readiness_key&,
                           const report_trade_market_readiness_key&) = default;
};

struct report_trade_market_readiness_write {
    boost::uuids::uuid id;
    boost::uuids::uuid party_id;
    boost::uuids::uuid report_instance_id;
    std::string book_id;
    std::string trade_id;
    bool complete{};
    int gap_count{};

    friend bool operator==(const report_trade_market_readiness_write&,
                           const report_trade_market_readiness_write&) = default;
};

struct report_trade_market_readiness_change {
    report_trade_market_readiness_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const report_trade_market_readiness_change&,
                           const report_trade_market_readiness_change&) = default;
};

struct report_trade_market_readiness_removal {
    report_trade_market_readiness_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const report_trade_market_readiness_removal&,
                           const report_trade_market_readiness_removal&) = default;
};

struct report_trade_market_readiness_lookup {
    report_trade_market_readiness_key key;
    std::optional<ores::reporting::domain::report_trade_market_readiness>
        report_trade_market_readiness;

    friend bool operator==(const report_trade_market_readiness_lookup&,
                           const report_trade_market_readiness_lookup&) = default;
};

struct report_trade_market_readinesses_filter {
    std::optional<boost::uuids::uuid> report_instance_id;
    std::optional<std::string> book_id;
    std::optional<std::string> trade_id;
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;
    std::optional<std::vector<boost::uuids::uuid>> report_instance_id_one_of;
    std::optional<std::vector<std::string>> book_id_one_of;
    std::optional<std::vector<std::string>> trade_id_one_of;

    friend bool operator==(const report_trade_market_readinesses_filter&,
                           const report_trade_market_readinesses_filter&) = default;
};

struct report_trade_market_readiness_event {
    boost::uuids::uuid event_id;
    report_trade_market_readiness_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const report_trade_market_readiness_event&,
                           const report_trade_market_readiness_event&) = default;
};

struct report_trade_market_readiness_version_key {
    report_trade_market_readiness_key report_trade_market_readiness;
    std::uint32_t version{};

    friend bool operator==(const report_trade_market_readiness_version_key&,
                           const report_trade_market_readiness_version_key&) = default;
};

struct report_trade_market_readiness_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const report_trade_market_readiness_versions_filter&,
                           const report_trade_market_readiness_versions_filter&) = default;
};

struct list_report_trade_market_readinesses_request {
    using response_type = struct list_report_trade_market_readinesses_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<report_trade_market_readinesses_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_report_trade_market_readinesses_request&,
                           const list_report_trade_market_readinesses_request&) = default;
};

struct list_report_trade_market_readinesses_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::report_trade_market_readiness> trade_readinesses;
    std::uint64_t total{};

    friend bool operator==(const list_report_trade_market_readinesses_response&,
                           const list_report_trade_market_readinesses_response&) = default;
};

struct get_report_trade_market_readiness_request {
    using response_type = struct get_report_trade_market_readiness_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    report_trade_market_readiness_key key;

    friend bool operator==(const get_report_trade_market_readiness_request&,
                           const get_report_trade_market_readiness_request&) = default;
};

struct get_report_trade_market_readiness_response {
    ores::utility::domain::result result;
    std::optional<ores::reporting::domain::report_trade_market_readiness>
        report_trade_market_readiness;

    friend bool operator==(const get_report_trade_market_readiness_response&,
                           const get_report_trade_market_readiness_response&) = default;
};

struct get_many_report_trade_market_readinesses_request {
    using response_type = struct get_many_report_trade_market_readinesses_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<report_trade_market_readiness_key> keys;

    friend bool operator==(const get_many_report_trade_market_readinesses_request&,
                           const get_many_report_trade_market_readinesses_request&) = default;
};

struct get_many_report_trade_market_readinesses_response {
    ores::utility::domain::result result;
    std::vector<report_trade_market_readiness_lookup> entries;

    friend bool operator==(const get_many_report_trade_market_readinesses_response&,
                           const get_many_report_trade_market_readinesses_response&) = default;
};

struct put_report_trade_market_readiness_request {
    using response_type = struct put_report_trade_market_readiness_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    report_trade_market_readiness_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_report_trade_market_readiness_request&,
                           const put_report_trade_market_readiness_request&) = default;
};

struct put_report_trade_market_readiness_response {
    ores::utility::domain::result result;
    std::optional<ores::reporting::domain::report_trade_market_readiness>
        report_trade_market_readiness;

    friend bool operator==(const put_report_trade_market_readiness_response&,
                           const put_report_trade_market_readiness_response&) = default;
};

struct put_many_report_trade_market_readinesses_request {
    using response_type = struct put_many_report_trade_market_readinesses_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<report_trade_market_readiness_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_report_trade_market_readinesses_request&,
                           const put_many_report_trade_market_readinesses_request&) = default;
};

struct put_many_report_trade_market_readinesses_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::report_trade_market_readiness> trade_readinesses;

    friend bool operator==(const put_many_report_trade_market_readinesses_response&,
                           const put_many_report_trade_market_readinesses_response&) = default;
};

struct delete_report_trade_market_readiness_request {
    using response_type = struct delete_report_trade_market_readiness_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    report_trade_market_readiness_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_report_trade_market_readiness_request&,
                           const delete_report_trade_market_readiness_request&) = default;
};

struct delete_report_trade_market_readiness_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_report_trade_market_readiness_response&,
                           const delete_report_trade_market_readiness_response&) = default;
};

struct delete_many_report_trade_market_readinesses_request {
    using response_type = struct delete_many_report_trade_market_readinesses_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<report_trade_market_readiness_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_report_trade_market_readinesses_request&,
                           const delete_many_report_trade_market_readinesses_request&) = default;
};

struct delete_many_report_trade_market_readinesses_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_report_trade_market_readinesses_response&,
                           const delete_many_report_trade_market_readinesses_response&) = default;
};

struct list_report_trade_market_readiness_versions_request {
    using response_type = struct list_report_trade_market_readiness_versions_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    report_trade_market_readiness_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<report_trade_market_readiness_versions_filter> filter;

    friend bool operator==(const list_report_trade_market_readiness_versions_request&,
                           const list_report_trade_market_readiness_versions_request&) = default;
};

struct list_report_trade_market_readiness_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::reporting::domain::report_trade_market_readiness> versions;
    std::uint64_t total{};

    friend bool operator==(const list_report_trade_market_readiness_versions_response&,
                           const list_report_trade_market_readiness_versions_response&) = default;
};

struct get_report_trade_market_readiness_version_request {
    using response_type = struct get_report_trade_market_readiness_version_response;
    static constexpr std::string_view nats_subject =
        "reporting.v1.report_trade_market_readinesses_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    report_trade_market_readiness_version_key key;

    friend bool operator==(const get_report_trade_market_readiness_version_request&,
                           const get_report_trade_market_readiness_version_request&) = default;
};

struct get_report_trade_market_readiness_version_response {
    ores::utility::domain::result result;
    std::optional<ores::reporting::domain::report_trade_market_readiness> version;

    friend bool operator==(const get_report_trade_market_readiness_version_response&,
                           const get_report_trade_market_readiness_version_response&) = default;
};

struct report_unvalued_address {
    /** @brief The address the market did not answer. */
    std::string oresmd_uri;
    /**
     * @brief Why the market does not answer it: no series, no point at the
     * as-of, or a series the run could not read.
     */
    std::string gap_cause;

    friend bool operator==(const report_unvalued_address&,
                           const report_unvalued_address&) = default;
};

struct report_unvalued_trade {
    /** @brief The trade the run did not value. */
    std::string trade_id;
    /**
     * @brief The addresses that stopped it, in ascending address order.
     *
     * A trade is left out for every address it named and the market did not
     * answer, so a reader sees the whole of the reason and not the first of it.
     */
    std::vector<report_unvalued_address> addresses;

    friend bool operator==(const report_unvalued_trade&, const report_unvalued_trade&) = default;
};

struct report_book_trade_readiness {
    /** @brief The book these counts are of. */
    std::string book_id;
    /** @brief How many trades the run's scope held in this book. */
    std::int64_t booked = 0;
    /** @brief How many the market answered in full, which are the ones the run valued. */
    std::int64_t valued = 0;
    /** @brief How many the run left out, which is @c booked less @c valued. */
    std::int64_t not_valued = 0;
    /**
     * @brief The trades the run left out of this book, in ascending trade order,
     * and no entry when it left none out.
     */
    std::vector<report_unvalued_trade> unvalued;

    friend bool operator==(const report_book_trade_readiness&,
                           const report_book_trade_readiness&) = default;
};

/**
 * @brief Asks what one run lost, per book.
 *
 * The caller names the run and no party: the session scopes the answer through
 * the row-level security on the rows, exactly as the run's own reads do.
 */
struct get_report_book_readiness_request {
    using response_type = struct get_report_book_readiness_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.get_report_book_readiness";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /** @brief The run to state. */
    std::string report_instance_id;

    friend bool operator==(const get_report_book_readiness_request&,
                           const get_report_book_readiness_request&) = default;
};

struct get_report_book_readiness_response {
    ores::utility::domain::result result;
    /**
     * @brief One entry per book the run's scope held, in ascending book order.
     *
     * A run whose scope held no trade has no entry, which is what a reader draws
     * as nothing to value rather than as every book having valued nothing.
     */
    std::vector<report_book_trade_readiness> books;

    friend bool operator==(const get_report_book_readiness_response&,
                           const get_report_book_readiness_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace report_trade_market_readiness_event_subjects {
inline constexpr std::string_view created =
    "reporting.v1.events.report_trade_market_readinesses.created";
inline constexpr std::string_view updated =
    "reporting.v1.events.report_trade_market_readinesses.updated";
inline constexpr std::string_view deleted =
    "reporting.v1.events.report_trade_market_readinesses.deleted";
}
/**
 * @brief The members of report_trade_market_readiness_key, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_trade_market_readiness_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &report_trade_market_readiness_key::id},
    };
}

/**
 * @brief The members of report_trade_market_readiness_write, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_trade_market_readiness_write>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"id", &report_trade_market_readiness_write::id},
        utility::codec::field{"party_id", &report_trade_market_readiness_write::party_id},
        utility::codec::field{"report_instance_id",
                              &report_trade_market_readiness_write::report_instance_id},
        utility::codec::field{"book_id", &report_trade_market_readiness_write::book_id},
        utility::codec::field{"trade_id", &report_trade_market_readiness_write::trade_id},
        utility::codec::field{"complete", &report_trade_market_readiness_write::complete},
        utility::codec::field{"gap_count", &report_trade_market_readiness_write::gap_count},
    };
}

/**
 * @brief The members of report_trade_market_readiness_change, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_trade_market_readiness_change>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"write", &report_trade_market_readiness_change::write},
        utility::codec::field{"precondition", &report_trade_market_readiness_change::precondition},
    };
}

/**
 * @brief The members of report_trade_market_readiness_removal, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<report_trade_market_readiness_removal>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &report_trade_market_readiness_removal::key},
        utility::codec::field{"precondition", &report_trade_market_readiness_removal::precondition},
    };
}

/**
 * @brief The members of report_trade_market_readiness_lookup, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_trade_market_readiness_lookup>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &report_trade_market_readiness_lookup::key},
        utility::codec::field{"report_trade_market_readiness",
                              &report_trade_market_readiness_lookup::report_trade_market_readiness},
    };
}

/**
 * @brief The members of report_trade_market_readinesses_filter, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<report_trade_market_readinesses_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"report_instance_id",
                              &report_trade_market_readinesses_filter::report_instance_id},
        utility::codec::field{"book_id", &report_trade_market_readinesses_filter::book_id},
        utility::codec::field{"trade_id", &report_trade_market_readinesses_filter::trade_id},
        utility::codec::field{"id_one_of", &report_trade_market_readinesses_filter::id_one_of},
        utility::codec::field{"report_instance_id_one_of",
                              &report_trade_market_readinesses_filter::report_instance_id_one_of},
        utility::codec::field{"book_id_one_of",
                              &report_trade_market_readinesses_filter::book_id_one_of},
        utility::codec::field{"trade_id_one_of",
                              &report_trade_market_readinesses_filter::trade_id_one_of},
    };
}

/**
 * @brief The members of report_trade_market_readiness_event, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_trade_market_readiness_event>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"event_id", &report_trade_market_readiness_event::event_id},
        utility::codec::field{"key", &report_trade_market_readiness_event::key},
        utility::codec::field{"action", &report_trade_market_readiness_event::action},
        utility::codec::field{"version", &report_trade_market_readiness_event::version},
        utility::codec::field{"occurred_at", &report_trade_market_readiness_event::occurred_at},
        utility::codec::field{"correlation_id",
                              &report_trade_market_readiness_event::correlation_id},
    };
}

/**
 * @brief The members of report_trade_market_readiness_version_key, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<report_trade_market_readiness_version_key>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{
            "report_trade_market_readiness",
            &report_trade_market_readiness_version_key::report_trade_market_readiness},
        utility::codec::field{"version", &report_trade_market_readiness_version_key::version},
    };
}

/**
 * @brief The members of report_trade_market_readiness_versions_filter, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<report_trade_market_readiness_versions_filter>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"version", &report_trade_market_readiness_versions_filter::version},
        utility::codec::field{"from_version",
                              &report_trade_market_readiness_versions_filter::from_version},
        utility::codec::field{"to_version",
                              &report_trade_market_readiness_versions_filter::to_version},
    };
}

/**
 * @brief The members of list_report_trade_market_readinesses_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_report_trade_market_readinesses_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"offset", &list_report_trade_market_readinesses_request::offset},
        utility::codec::field{"limit", &list_report_trade_market_readinesses_request::limit},
        utility::codec::field{"order", &list_report_trade_market_readinesses_request::order},
        utility::codec::field{"filter", &list_report_trade_market_readinesses_request::filter},
        utility::codec::field{"as_of", &list_report_trade_market_readinesses_request::as_of},
    };
}

/**
 * @brief The members of list_report_trade_market_readinesses_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_report_trade_market_readinesses_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &list_report_trade_market_readinesses_response::result},
        utility::codec::field{"trade_readinesses",
                              &list_report_trade_market_readinesses_response::trade_readinesses},
        utility::codec::field{"total", &list_report_trade_market_readinesses_response::total},
    };
}

/**
 * @brief The members of get_report_trade_market_readiness_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_report_trade_market_readiness_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_report_trade_market_readiness_request::key},
    };
}

/**
 * @brief The members of get_report_trade_market_readiness_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_report_trade_market_readiness_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_report_trade_market_readiness_response::result},
        utility::codec::field{
            "report_trade_market_readiness",
            &get_report_trade_market_readiness_response::report_trade_market_readiness},
    };
}

/**
 * @brief The members of get_many_report_trade_market_readinesses_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_report_trade_market_readinesses_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"keys", &get_many_report_trade_market_readinesses_request::keys},
    };
}

/**
 * @brief The members of get_many_report_trade_market_readinesses_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_many_report_trade_market_readinesses_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_many_report_trade_market_readinesses_response::result},
        utility::codec::field{"entries",
                              &get_many_report_trade_market_readinesses_response::entries},
    };
}

/**
 * @brief The members of put_report_trade_market_readiness_request, named as the wire names them and
 * in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_report_trade_market_readiness_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"change", &put_report_trade_market_readiness_request::change},
        utility::codec::field{"intent", &put_report_trade_market_readiness_request::intent},
    };
}

/**
 * @brief The members of put_report_trade_market_readiness_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_report_trade_market_readiness_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_report_trade_market_readiness_response::result},
        utility::codec::field{
            "report_trade_market_readiness",
            &put_report_trade_market_readiness_response::report_trade_market_readiness},
    };
}

/**
 * @brief The members of put_many_report_trade_market_readinesses_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_report_trade_market_readinesses_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"changes",
                              &put_many_report_trade_market_readinesses_request::changes},
        utility::codec::field{"intent", &put_many_report_trade_market_readinesses_request::intent},
    };
}

/**
 * @brief The members of put_many_report_trade_market_readinesses_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<put_many_report_trade_market_readinesses_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &put_many_report_trade_market_readinesses_response::result},
        utility::codec::field{
            "trade_readinesses",
            &put_many_report_trade_market_readinesses_response::trade_readinesses},
    };
}

/**
 * @brief The members of delete_report_trade_market_readiness_request, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_report_trade_market_readiness_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removal", &delete_report_trade_market_readiness_request::removal},
        utility::codec::field{"intent", &delete_report_trade_market_readiness_request::intent},
    };
}

/**
 * @brief The members of delete_report_trade_market_readiness_response, named as the wire names them
 * and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_report_trade_market_readiness_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &delete_report_trade_market_readiness_response::result},
    };
}

/**
 * @brief The members of delete_many_report_trade_market_readinesses_request, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_report_trade_market_readinesses_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"removals",
                              &delete_many_report_trade_market_readinesses_request::removals},
        utility::codec::field{"intent",
                              &delete_many_report_trade_market_readinesses_request::intent},
    };
}

/**
 * @brief The members of delete_many_report_trade_market_readinesses_response, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<delete_many_report_trade_market_readinesses_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result",
                              &delete_many_report_trade_market_readinesses_response::result},
    };
}

/**
 * @brief The members of list_report_trade_market_readiness_versions_request, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_report_trade_market_readiness_versions_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &list_report_trade_market_readiness_versions_request::key},
        utility::codec::field{"offset",
                              &list_report_trade_market_readiness_versions_request::offset},
        utility::codec::field{"limit", &list_report_trade_market_readiness_versions_request::limit},
        utility::codec::field{"order", &list_report_trade_market_readiness_versions_request::order},
        utility::codec::field{"filter",
                              &list_report_trade_market_readiness_versions_request::filter},
    };
}

/**
 * @brief The members of list_report_trade_market_readiness_versions_response, named as the wire
 * names them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<list_report_trade_market_readiness_versions_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result",
                              &list_report_trade_market_readiness_versions_response::result},
        utility::codec::field{"versions",
                              &list_report_trade_market_readiness_versions_response::versions},
        utility::codec::field{"total",
                              &list_report_trade_market_readiness_versions_response::total},
    };
}

/**
 * @brief The members of get_report_trade_market_readiness_version_request, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_report_trade_market_readiness_version_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"key", &get_report_trade_market_readiness_version_request::key},
    };
}

/**
 * @brief The members of get_report_trade_market_readiness_version_response, named as the wire names
 * them and in the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto
wire_fields(std::type_identity<get_report_trade_market_readiness_version_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result",
                              &get_report_trade_market_readiness_version_response::result},
        utility::codec::field{"version",
                              &get_report_trade_market_readiness_version_response::version},
    };
}

/**
 * @brief The members of report_unvalued_address, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_unvalued_address>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"oresmd_uri", &report_unvalued_address::oresmd_uri},
        utility::codec::field{"gap_cause", &report_unvalued_address::gap_cause},
    };
}

/**
 * @brief The members of report_unvalued_trade, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_unvalued_trade>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"trade_id", &report_unvalued_trade::trade_id},
        utility::codec::field{"addresses", &report_unvalued_trade::addresses},
    };
}

/**
 * @brief The members of report_book_trade_readiness, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<report_book_trade_readiness>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"book_id", &report_book_trade_readiness::book_id},
        utility::codec::field{"booked", &report_book_trade_readiness::booked},
        utility::codec::field{"valued", &report_book_trade_readiness::valued},
        utility::codec::field{"not_valued", &report_book_trade_readiness::not_valued},
        utility::codec::field{"unvalued", &report_book_trade_readiness::unvalued},
    };
}

/**
 * @brief The members of get_report_book_readiness_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_report_book_readiness_request>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"report_instance_id",
                              &get_report_book_readiness_request::report_instance_id},
    };
}

/**
 * @brief The members of get_report_book_readiness_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_report_book_readiness_response>) {
    return ::ores::utility::codec::field_list{
        utility::codec::field{"result", &get_report_book_readiness_response::result},
        utility::codec::field{"books", &get_report_book_readiness_response::books},
    };
}


}
namespace ores::utility::codec {

template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_key& v);
    static ores::reporting::messaging::report_trade_market_readiness_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_key& v);
    static ores::reporting::messaging::report_trade_market_readiness_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_write> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_write& v);
    static ores::reporting::messaging::report_trade_market_readiness_write
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_write& v);
    static ores::reporting::messaging::report_trade_market_readiness_write
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_change> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_change& v);
    static ores::reporting::messaging::report_trade_market_readiness_change
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_change& v);
    static ores::reporting::messaging::report_trade_market_readiness_change
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_removal> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_removal& v);
    static ores::reporting::messaging::report_trade_market_readiness_removal
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_removal& v);
    static ores::reporting::messaging::report_trade_market_readiness_removal
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_lookup> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_lookup& v);
    static ores::reporting::messaging::report_trade_market_readiness_lookup
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_lookup& v);
    static ores::reporting::messaging::report_trade_market_readiness_lookup
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readinesses_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readinesses_filter& v);
    static ores::reporting::messaging::report_trade_market_readinesses_filter
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readinesses_filter& v);
    static ores::reporting::messaging::report_trade_market_readinesses_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_event> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_event& v);
    static ores::reporting::messaging::report_trade_market_readiness_event
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_event& v);
    static ores::reporting::messaging::report_trade_market_readiness_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_version_key> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_version_key& v);
    static ores::reporting::messaging::report_trade_market_readiness_version_key
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_trade_market_readiness_version_key& v);
    static ores::reporting::messaging::report_trade_market_readiness_version_key
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_trade_market_readiness_versions_filter> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::report_trade_market_readiness_versions_filter& v);
    static ores::reporting::messaging::report_trade_market_readiness_versions_filter
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::report_trade_market_readiness_versions_filter& v);
    static ores::reporting::messaging::report_trade_market_readiness_versions_filter
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::list_report_trade_market_readinesses_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::list_report_trade_market_readinesses_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_report_trade_market_readinesses_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::list_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::list_report_trade_market_readinesses_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::list_report_trade_market_readinesses_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::get_many_report_trade_market_readinesses_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::get_many_report_trade_market_readinesses_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_many_report_trade_market_readinesses_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::get_many_report_trade_market_readinesses_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::get_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::get_many_report_trade_market_readinesses_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::put_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::put_report_trade_market_readiness_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::put_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::put_report_trade_market_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::put_report_trade_market_readiness_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::put_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::put_report_trade_market_readiness_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::put_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::put_report_trade_market_readiness_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::put_many_report_trade_market_readinesses_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::put_many_report_trade_market_readinesses_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::put_many_report_trade_market_readinesses_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::put_many_report_trade_market_readinesses_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::put_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::put_many_report_trade_market_readinesses_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::delete_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::delete_report_trade_market_readiness_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::delete_report_trade_market_readiness_request& v);
    static ores::reporting::messaging::delete_report_trade_market_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::delete_report_trade_market_readiness_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::delete_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::delete_report_trade_market_readiness_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::delete_report_trade_market_readiness_response& v);
    static ores::reporting::messaging::delete_report_trade_market_readiness_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::delete_many_report_trade_market_readinesses_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_request& v);
    static ores::reporting::messaging::delete_many_report_trade_market_readinesses_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::delete_many_report_trade_market_readinesses_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::delete_many_report_trade_market_readinesses_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::delete_many_report_trade_market_readinesses_response& v);
    static ores::reporting::messaging::delete_many_report_trade_market_readinesses_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_request& v);
    static ores::reporting::messaging::list_report_trade_market_readiness_versions_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_request& v);
    static ores::reporting::messaging::list_report_trade_market_readiness_versions_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::list_report_trade_market_readiness_versions_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_response& v);
    static ores::reporting::messaging::list_report_trade_market_readiness_versions_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::list_report_trade_market_readiness_versions_response& v);
    static ores::reporting::messaging::list_report_trade_market_readiness_versions_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_request& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_version_request
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_request& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_version_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_trade_market_readiness_version_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_response& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_version_response
    read_json(std::string_view text);
    static std::string write_msgpack(
        const ores::reporting::messaging::get_report_trade_market_readiness_version_response& v);
    static ores::reporting::messaging::get_report_trade_market_readiness_version_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::report_unvalued_address> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::report_unvalued_address& v);
    static ores::reporting::messaging::report_unvalued_address read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::report_unvalued_address& v);
    static ores::reporting::messaging::report_unvalued_address
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::report_unvalued_trade> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::report_unvalued_trade& v);
    static ores::reporting::messaging::report_unvalued_trade read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::report_unvalued_trade& v);
    static ores::reporting::messaging::report_unvalued_trade
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::report_book_trade_readiness> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::report_book_trade_readiness& v);
    static ores::reporting::messaging::report_book_trade_readiness read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::report_book_trade_readiness& v);
    static ores::reporting::messaging::report_book_trade_readiness
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_book_readiness_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_report_book_readiness_request& v);
    static ores::reporting::messaging::get_report_book_readiness_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_report_book_readiness_request& v);
    static ores::reporting::messaging::get_report_book_readiness_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::get_report_book_readiness_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::get_report_book_readiness_response& v);
    static ores::reporting::messaging::get_report_book_readiness_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::get_report_book_readiness_response& v);
    static ores::reporting::messaging::get_report_book_readiness_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
