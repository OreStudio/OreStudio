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
#ifndef ORES_REPORTING_API_MESSAGING_RUN_COMPARISON_PROTOCOL_HPP
#define ORES_REPORTING_API_MESSAGING_RUN_COMPARISON_PROTOCOL_HPP

#include "ores.reporting.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::reporting::messaging {

struct run_input_difference {
    std::string input;
    std::string subject;
    std::optional<std::string> baseline;
    std::optional<std::string> candidate;

    friend bool operator==(const run_input_difference&, const run_input_difference&) = default;
};

struct run_comparison_row {
    std::string section;
    std::string group_key;
    std::string store;
    std::string family;
    std::string measure;
    std::string currency;
    std::string scenario;
    std::string factor;
    std::string detail;
    std::optional<double> baseline_value;
    std::optional<double> candidate_value;
    std::optional<std::string> baseline_text;
    std::optional<std::string> candidate_text;
    std::optional<double> change;
    std::optional<double> change_pct;
    std::int64_t moved = 0;
    std::int64_t unchanged = 0;
    std::int64_t baseline_only = 0;
    std::int64_t candidate_only = 0;

    friend bool operator==(const run_comparison_row&, const run_comparison_row&) = default;
};

struct classified_difference {
    std::string class_code;
    std::optional<std::string> expected_change_id;
    std::string difference;
    std::string family;
    std::string measure;
    std::string trade_type;
    std::string subject_id;
    std::string currency;
    std::string scenario;
    std::string factor;
    std::string detail;
    std::optional<double> baseline_value;
    std::optional<double> candidate_value;
    std::optional<double> change;
    std::string description;

    friend bool operator==(const classified_difference&, const classified_difference&) = default;
};

struct compare_runs_request {
    using response_type = struct compare_runs_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.compare_runs";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string composite_instance_id;
    std::string baseline_id;
    std::string candidate_id;
    std::string level = "measure";
    double tolerance = 0;
    bool only_moved = true;
    bool check_inputs = true;
    bool classify = false;

    friend bool operator==(const compare_runs_request&, const compare_runs_request&) = default;
};

struct compare_runs_response {
    ores::utility::domain::result result;
    std::string baseline_id;
    std::string candidate_id;
    std::vector<run_input_difference> differences;
    std::vector<run_comparison_row> rows;
    std::vector<classified_difference> classified;

    friend bool operator==(const compare_runs_response&, const compare_runs_response&) = default;
};

struct raise_comparison_signoff_request {
    using response_type = struct raise_comparison_signoff_response;
    static constexpr std::string_view nats_subject = "reporting.v1.ops.raise_comparison_signoff";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::string composite_instance_id;
    std::string reason;
    double tolerance = 0;

    friend bool operator==(const raise_comparison_signoff_request&,
                           const raise_comparison_signoff_request&) = default;
};

struct raise_comparison_signoff_response {
    ores::utility::domain::result result;
    std::string request_id;
    int expected_count = 0;
    int unexpected_count = 0;
    int missing_count = 0;

    friend bool operator==(const raise_comparison_signoff_response&,
                           const raise_comparison_signoff_response&) = default;
};

/**
 * @brief The members of run_input_difference, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<run_input_difference>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"input", &run_input_difference::input},
        ::ores::utility::codec::field{"subject", &run_input_difference::subject},
        ::ores::utility::codec::field{"baseline", &run_input_difference::baseline},
        ::ores::utility::codec::field{"candidate", &run_input_difference::candidate},
    };
}

/**
 * @brief The members of run_comparison_row, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<run_comparison_row>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"section", &run_comparison_row::section},
        ::ores::utility::codec::field{"group_key", &run_comparison_row::group_key},
        ::ores::utility::codec::field{"store", &run_comparison_row::store},
        ::ores::utility::codec::field{"family", &run_comparison_row::family},
        ::ores::utility::codec::field{"measure", &run_comparison_row::measure},
        ::ores::utility::codec::field{"currency", &run_comparison_row::currency},
        ::ores::utility::codec::field{"scenario", &run_comparison_row::scenario},
        ::ores::utility::codec::field{"factor", &run_comparison_row::factor},
        ::ores::utility::codec::field{"detail", &run_comparison_row::detail},
        ::ores::utility::codec::field{"baseline_value", &run_comparison_row::baseline_value},
        ::ores::utility::codec::field{"candidate_value", &run_comparison_row::candidate_value},
        ::ores::utility::codec::field{"baseline_text", &run_comparison_row::baseline_text},
        ::ores::utility::codec::field{"candidate_text", &run_comparison_row::candidate_text},
        ::ores::utility::codec::field{"change", &run_comparison_row::change},
        ::ores::utility::codec::field{"change_pct", &run_comparison_row::change_pct},
        ::ores::utility::codec::field{"moved", &run_comparison_row::moved},
        ::ores::utility::codec::field{"unchanged", &run_comparison_row::unchanged},
        ::ores::utility::codec::field{"baseline_only", &run_comparison_row::baseline_only},
        ::ores::utility::codec::field{"candidate_only", &run_comparison_row::candidate_only},
    };
}

/**
 * @brief The members of classified_difference, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<classified_difference>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"class_code", &classified_difference::class_code},
        ::ores::utility::codec::field{"expected_change_id",
                                      &classified_difference::expected_change_id},
        ::ores::utility::codec::field{"difference", &classified_difference::difference},
        ::ores::utility::codec::field{"family", &classified_difference::family},
        ::ores::utility::codec::field{"measure", &classified_difference::measure},
        ::ores::utility::codec::field{"trade_type", &classified_difference::trade_type},
        ::ores::utility::codec::field{"subject_id", &classified_difference::subject_id},
        ::ores::utility::codec::field{"currency", &classified_difference::currency},
        ::ores::utility::codec::field{"scenario", &classified_difference::scenario},
        ::ores::utility::codec::field{"factor", &classified_difference::factor},
        ::ores::utility::codec::field{"detail", &classified_difference::detail},
        ::ores::utility::codec::field{"baseline_value", &classified_difference::baseline_value},
        ::ores::utility::codec::field{"candidate_value", &classified_difference::candidate_value},
        ::ores::utility::codec::field{"change", &classified_difference::change},
        ::ores::utility::codec::field{"description", &classified_difference::description},
    };
}

/**
 * @brief The members of compare_runs_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<compare_runs_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"composite_instance_id",
                                      &compare_runs_request::composite_instance_id},
        ::ores::utility::codec::field{"baseline_id", &compare_runs_request::baseline_id},
        ::ores::utility::codec::field{"candidate_id", &compare_runs_request::candidate_id},
        ::ores::utility::codec::field{"level", &compare_runs_request::level},
        ::ores::utility::codec::field{"tolerance", &compare_runs_request::tolerance},
        ::ores::utility::codec::field{"only_moved", &compare_runs_request::only_moved},
        ::ores::utility::codec::field{"check_inputs", &compare_runs_request::check_inputs},
        ::ores::utility::codec::field{"classify", &compare_runs_request::classify},
    };
}

/**
 * @brief The members of compare_runs_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<compare_runs_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &compare_runs_response::result},
        ::ores::utility::codec::field{"baseline_id", &compare_runs_response::baseline_id},
        ::ores::utility::codec::field{"candidate_id", &compare_runs_response::candidate_id},
        ::ores::utility::codec::field{"differences", &compare_runs_response::differences},
        ::ores::utility::codec::field{"rows", &compare_runs_response::rows},
        ::ores::utility::codec::field{"classified", &compare_runs_response::classified},
    };
}

/**
 * @brief The members of raise_comparison_signoff_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<raise_comparison_signoff_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"composite_instance_id",
                                      &raise_comparison_signoff_request::composite_instance_id},
        ::ores::utility::codec::field{"reason", &raise_comparison_signoff_request::reason},
        ::ores::utility::codec::field{"tolerance", &raise_comparison_signoff_request::tolerance},
    };
}

/**
 * @brief The members of raise_comparison_signoff_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<raise_comparison_signoff_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"result", &raise_comparison_signoff_response::result},
        ::ores::utility::codec::field{"request_id", &raise_comparison_signoff_response::request_id},
        ::ores::utility::codec::field{"expected_count",
                                      &raise_comparison_signoff_response::expected_count},
        ::ores::utility::codec::field{"unexpected_count",
                                      &raise_comparison_signoff_response::unexpected_count},
        ::ores::utility::codec::field{"missing_count",
                                      &raise_comparison_signoff_response::missing_count},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::run_input_difference> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::run_input_difference& v);
    static ores::reporting::messaging::run_input_difference read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::run_input_difference& v);
    static ores::reporting::messaging::run_input_difference
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::run_comparison_row> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::run_comparison_row& v);
    static ores::reporting::messaging::run_comparison_row read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::run_comparison_row& v);
    static ores::reporting::messaging::run_comparison_row
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::classified_difference> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::classified_difference& v);
    static ores::reporting::messaging::classified_difference read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::classified_difference& v);
    static ores::reporting::messaging::classified_difference
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::compare_runs_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::compare_runs_request& v);
    static ores::reporting::messaging::compare_runs_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::compare_runs_request& v);
    static ores::reporting::messaging::compare_runs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT wire_traits<ores::reporting::messaging::compare_runs_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::reporting::messaging::compare_runs_response& v);
    static ores::reporting::messaging::compare_runs_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::reporting::messaging::compare_runs_response& v);
    static ores::reporting::messaging::compare_runs_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::raise_comparison_signoff_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::raise_comparison_signoff_request& v);
    static ores::reporting::messaging::raise_comparison_signoff_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::raise_comparison_signoff_request& v);
    static ores::reporting::messaging::raise_comparison_signoff_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_REPORTING_API_EXPORT
    wire_traits<ores::reporting::messaging::raise_comparison_signoff_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::reporting::messaging::raise_comparison_signoff_response& v);
    static ores::reporting::messaging::raise_comparison_signoff_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::reporting::messaging::raise_comparison_signoff_response& v);
    static ores::reporting::messaging::raise_comparison_signoff_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
