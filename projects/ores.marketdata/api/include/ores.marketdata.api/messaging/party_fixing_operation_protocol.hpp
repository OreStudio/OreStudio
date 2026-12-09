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
#ifndef ORES_MARKETDATA_API_MESSAGING_PARTY_FIXING_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_PARTY_FIXING_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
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
 * @brief States the value a party fixes a day at, for a second person to authorise.
 *
 * The fixing is not in force when this answers: it waits on a decider who is
 * not the caller. A statement for a party, fixing and day that already has one
 * waiting is refused, and the refusal names the request that waits.
 */
struct state_party_fixing_request {
    using response_type = struct state_party_fixing_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.state_party_fixing";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The party the fixing is stated for, or empty for the session's party.
     */
    std::string party_id = "";
    /**
     * @brief The fixing the value is for, as the oresmd address a floating leg names.
     */
    std::string oresmd_uri;
    /**
     * @brief The day the value fixes.
     */
    std::chrono::year_month_day fixing_date;
    /**
     * @brief The value, as a decimal string.
     */
    std::string value;
    /**
     * @brief Why the party states the value: a change reason of the fixing category.
     */
    std::string reason_code;
    /**
     * @brief Where the value came from, in the person's own words.
     *
     * An empty explanation is refused: the person who authorises a value the
     * platform did not observe reads this to decide.
     */
    std::string explanation;

    friend bool operator==(const state_party_fixing_request&,
                           const state_party_fixing_request&) = default;
};

/**
 * @brief What the statement came to, in the words a screen shows.
 */
struct state_party_fixing_response {
    /**
     * @brief The approval request the statement raised, when it succeeded.
     */
    std::string request_id;
    /**
     * @brief The state the request was raised in, when it succeeded.
     *
     * It is waiting unless the tenant's approvals mode closed it as it was raised.
     */
    std::string state_code;
    bool success = false;
    /**
     * @brief The reason a statement was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const state_party_fixing_response&,
                           const state_party_fixing_response&) = default;
};

/**
 * @brief Asks for an authorised party fixing to be taken out of force.
 *
 * The fixing stays in force when this answers: the withdrawal waits on a
 * decider who is not the caller. A fixing that is not in force, or that a
 * withdrawal already names, is refused, and the refusal says which it found.
 */
struct withdraw_party_fixing_request {
    using response_type = struct withdraw_party_fixing_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.withdraw_party_fixing";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The approval request of the fixing to take out of force.
     */
    std::string fixing_request_id;
    /**
     * @brief Why the fixing leaves force: a change reason of the fixing category.
     */
    std::string reason_code;
    /**
     * @brief Why the fixing leaves force, in the person's own words.
     */
    std::string explanation;

    friend bool operator==(const withdraw_party_fixing_request&,
                           const withdraw_party_fixing_request&) = default;
};

/**
 * @brief What the withdrawal came to, in the words a screen shows.
 */
struct withdraw_party_fixing_response {
    /**
     * @brief The approval request the withdrawal raised, when it succeeded.
     */
    std::string request_id;
    /**
     * @brief The state the request was raised in, when it succeeded.
     */
    std::string state_code;
    bool success = false;
    /**
     * @brief The reason a withdrawal was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const withdraw_party_fixing_response&,
                           const withdraw_party_fixing_response&) = default;
};

/**
 * @brief The withdrawal that names a fixing, where one waits or was approved.
 */
struct party_fixing_withdrawal_state {
    /**
     * @brief The request that asks for the fixing to leave force, or empty.
     */
    std::string request_id;
    /**
     * @brief The state of that request: waiting, held or approved. Empty when none.
     */
    std::string state;

    friend bool operator==(const party_fixing_withdrawal_state&,
                           const party_fixing_withdrawal_state&) = default;
};

/**
 * @brief One fixing a party stated, with the state it stands in.
 *
 * The state is the database's, read where the day's own read decides which
 * statement is in force, so a list and a day never disagree.
 */
struct party_fixing_state {
    /**
     * @brief The approval request that states the fixing, which is its identity.
     */
    std::string request_id;
    /**
     * @brief The party the fixing is stated for.
     */
    std::string party_id;
    /**
     * @brief The fixing the value is for, as its oresmd address.
     */
    std::string oresmd_uri;
    /**
     * @brief The asset class the address names, such as fx or ir.
     */
    std::string asset_class;
    /**
     * @brief The day the value fixes.
     */
    std::chrono::year_month_day fixing_date;
    /**
     * @brief The value, as a decimal string.
     */
    std::string value;
    /**
     * @brief Why the party stated the value.
     */
    std::string reason_code;
    /**
     * @brief Where the value came from, in the person's own words.
     */
    std::string explanation;
    /**
     * @brief The person who stated the fixing.
     */
    std::string stated_by;
    /**
     * @brief When the fixing was stated.
     */
    std::chrono::system_clock::time_point stated_at;
    /**
     * @brief The state the fixing stands in.
     *
     * It is waiting or held while its request waits; in_force, overridden or
     * out_of_force once a second person authorised it; and otherwise the state
     * its request closed in, as the inbox names it.
     */
    std::string state;
    /**
     * @brief When a second person authorised the fixing, if one did.
     */
    std::optional<std::chrono::system_clock::time_point> authorised_at;
    /**
     * @brief The request that asks for the fixing to leave force, and its state.
     */
    party_fixing_withdrawal_state withdrawal;
    /**
     * @brief The platform's value of the same day, as a decimal string.
     *
     * Empty when no fixing the session reads holds the day, which is a day the party
     * fixed and the platform did not.
     */
    std::string platform_value;
    /**
     * @brief Why the platform's value is empty, or empty when nothing stands in its way.
     *
     * not_subscribed when the installation holds a series of the address and no
     * party the session sees subscribes to a source of it.
     */
    std::string platform_reason;
    /**
     * @brief The rule that approved the request without a person, or empty.
     *
     * A fixing a tenant's policy approved is in force and no second person read
     * it, so a screen says so.
     */
    std::string auto_approval_code;

    friend bool operator==(const party_fixing_state&, const party_fixing_state&) = default;
};

/**
 * @brief Asks for every fixing a party stated, with the state of each.
 */
struct list_party_fixing_states_request {
    using response_type = struct list_party_fixing_states_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.list_party_fixing_states";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The party to list, or empty for the session's party.
     */
    std::string party_id = "";
    /**
     * @brief The asset class to list, such as fx or ir, or empty for every one.
     *
     * An FX desk and a rates desk each work their own fixings, so a screen asks
     * for one class. The class is the address's own: the part after the scheme.
     */
    std::string asset_class = "";

    friend bool operator==(const list_party_fixing_states_request&,
                           const list_party_fixing_states_request&) = default;
};

/**
 * @brief The party's fixings, the latest day first.
 */
struct list_party_fixing_states_response {
    /**
     * @brief One row for every fixing the party stated.
     */
    std::vector<party_fixing_state> fixings;
    bool success = false;
    /**
     * @brief The reason the list was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_party_fixing_states_response&,
                           const list_party_fixing_states_response&) = default;
};

/**
 * @brief The fixing an approval request is about, as a decider reads it.
 *
 * A statement's request is about the fixing it states. A withdrawal's request is
 * about the fixing it asks to take out of force, and carries its own reason and
 * explanation beside that fixing's.
 */
struct party_fixing_subject {
    /**
     * @brief The approval request the subject answers.
     */
    std::string request_id;
    /**
     * @brief The fixing the request is about, as the list states it.
     *
     * For a statement its request is the one asked about. For a withdrawal it is
     * the request that states the fixing the withdrawal names.
     */
    party_fixing_state fixing;
    /**
     * @brief The name of the party the fixing belongs to.
     */
    std::string party_name;
    /**
     * @brief What the day reads for the party now. Empty when nothing holds it.
     */
    std::string reads_value;
    /**
     * @brief Whose value that is: party or platform. Empty when nothing holds the day.
     */
    std::string reads_source;
    /**
     * @brief Why the fixing is to leave force. Empty for a statement.
     */
    std::string withdrawal_reason_code;
    /**
     * @brief The withdrawal's explanation. Empty for a statement.
     */
    std::string withdrawal_explanation;

    friend bool operator==(const party_fixing_subject&, const party_fixing_subject&) = default;
};

/**
 * @brief Asks for the fixing each request of a page is about.
 *
 * One read answers a page. A request of another kind, or about a fixing the
 * session may not read, is answered no row.
 */
struct list_party_fixing_subjects_request {
    using response_type = struct list_party_fixing_subjects_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.list_party_fixing_subjects";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The approval requests to answer.
     */
    std::vector<std::string> request_ids;

    friend bool operator==(const list_party_fixing_subjects_request&,
                           const list_party_fixing_subjects_request&) = default;
};

/**
 * @brief The fixing of each request that has one.
 */
struct list_party_fixing_subjects_response {
    /**
     * @brief One row for every request that is about a party fixing.
     */
    std::vector<party_fixing_subject> subjects;
    bool success = false;
    /**
     * @brief The reason the read was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_party_fixing_subjects_response&,
                           const list_party_fixing_subjects_response&) = default;
};

/**
 * @brief The members of state_party_fixing_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<state_party_fixing_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &state_party_fixing_request::party_id},
        ::ores::utility::codec::field{"oresmd_uri", &state_party_fixing_request::oresmd_uri},
        ::ores::utility::codec::field{"fixing_date", &state_party_fixing_request::fixing_date},
        ::ores::utility::codec::field{"value", &state_party_fixing_request::value},
        ::ores::utility::codec::field{"reason_code", &state_party_fixing_request::reason_code},
        ::ores::utility::codec::field{"explanation", &state_party_fixing_request::explanation},
    };
}

/**
 * @brief The members of state_party_fixing_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<state_party_fixing_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &state_party_fixing_response::request_id},
        ::ores::utility::codec::field{"state_code", &state_party_fixing_response::state_code},
        ::ores::utility::codec::field{"success", &state_party_fixing_response::success},
        ::ores::utility::codec::field{"message", &state_party_fixing_response::message},
    };
}

/**
 * @brief The members of withdraw_party_fixing_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_party_fixing_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"fixing_request_id",
                                      &withdraw_party_fixing_request::fixing_request_id},
        ::ores::utility::codec::field{"reason_code", &withdraw_party_fixing_request::reason_code},
        ::ores::utility::codec::field{"explanation", &withdraw_party_fixing_request::explanation},
    };
}

/**
 * @brief The members of withdraw_party_fixing_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<withdraw_party_fixing_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &withdraw_party_fixing_response::request_id},
        ::ores::utility::codec::field{"state_code", &withdraw_party_fixing_response::state_code},
        ::ores::utility::codec::field{"success", &withdraw_party_fixing_response::success},
        ::ores::utility::codec::field{"message", &withdraw_party_fixing_response::message},
    };
}

/**
 * @brief The members of party_fixing_withdrawal_state, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_withdrawal_state>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &party_fixing_withdrawal_state::request_id},
        ::ores::utility::codec::field{"state", &party_fixing_withdrawal_state::state},
    };
}

/**
 * @brief The members of party_fixing_state, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_state>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &party_fixing_state::request_id},
        ::ores::utility::codec::field{"party_id", &party_fixing_state::party_id},
        ::ores::utility::codec::field{"oresmd_uri", &party_fixing_state::oresmd_uri},
        ::ores::utility::codec::field{"asset_class", &party_fixing_state::asset_class},
        ::ores::utility::codec::field{"fixing_date", &party_fixing_state::fixing_date},
        ::ores::utility::codec::field{"value", &party_fixing_state::value},
        ::ores::utility::codec::field{"reason_code", &party_fixing_state::reason_code},
        ::ores::utility::codec::field{"explanation", &party_fixing_state::explanation},
        ::ores::utility::codec::field{"stated_by", &party_fixing_state::stated_by},
        ::ores::utility::codec::field{"stated_at", &party_fixing_state::stated_at},
        ::ores::utility::codec::field{"state", &party_fixing_state::state},
        ::ores::utility::codec::field{"authorised_at", &party_fixing_state::authorised_at},
        ::ores::utility::codec::field{"withdrawal", &party_fixing_state::withdrawal},
        ::ores::utility::codec::field{"platform_value", &party_fixing_state::platform_value},
        ::ores::utility::codec::field{"platform_reason", &party_fixing_state::platform_reason},
        ::ores::utility::codec::field{"auto_approval_code",
                                      &party_fixing_state::auto_approval_code},
    };
}

/**
 * @brief The members of list_party_fixing_states_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_party_fixing_states_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &list_party_fixing_states_request::party_id},
        ::ores::utility::codec::field{"asset_class",
                                      &list_party_fixing_states_request::asset_class},
    };
}

/**
 * @brief The members of list_party_fixing_states_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_party_fixing_states_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"fixings", &list_party_fixing_states_response::fixings},
        ::ores::utility::codec::field{"success", &list_party_fixing_states_response::success},
        ::ores::utility::codec::field{"message", &list_party_fixing_states_response::message},
    };
}

/**
 * @brief The members of party_fixing_subject, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<party_fixing_subject>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_id", &party_fixing_subject::request_id},
        ::ores::utility::codec::field{"fixing", &party_fixing_subject::fixing},
        ::ores::utility::codec::field{"party_name", &party_fixing_subject::party_name},
        ::ores::utility::codec::field{"reads_value", &party_fixing_subject::reads_value},
        ::ores::utility::codec::field{"reads_source", &party_fixing_subject::reads_source},
        ::ores::utility::codec::field{"withdrawal_reason_code",
                                      &party_fixing_subject::withdrawal_reason_code},
        ::ores::utility::codec::field{"withdrawal_explanation",
                                      &party_fixing_subject::withdrawal_explanation},
    };
}

/**
 * @brief The members of list_party_fixing_subjects_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_party_fixing_subjects_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"request_ids",
                                      &list_party_fixing_subjects_request::request_ids},
    };
}

/**
 * @brief The members of list_party_fixing_subjects_response, named as the wire names them and in
 * the order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_party_fixing_subjects_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"subjects", &list_party_fixing_subjects_response::subjects},
        ::ores::utility::codec::field{"success", &list_party_fixing_subjects_response::success},
        ::ores::utility::codec::field{"message", &list_party_fixing_subjects_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::state_party_fixing_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::state_party_fixing_request& v);
    static ores::marketdata::messaging::state_party_fixing_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::state_party_fixing_request& v);
    static ores::marketdata::messaging::state_party_fixing_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::state_party_fixing_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::state_party_fixing_response& v);
    static ores::marketdata::messaging::state_party_fixing_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::state_party_fixing_response& v);
    static ores::marketdata::messaging::state_party_fixing_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::withdraw_party_fixing_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::withdraw_party_fixing_request& v);
    static ores::marketdata::messaging::withdraw_party_fixing_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::withdraw_party_fixing_request& v);
    static ores::marketdata::messaging::withdraw_party_fixing_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::withdraw_party_fixing_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::withdraw_party_fixing_response& v);
    static ores::marketdata::messaging::withdraw_party_fixing_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::withdraw_party_fixing_response& v);
    static ores::marketdata::messaging::withdraw_party_fixing_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::party_fixing_withdrawal_state> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::party_fixing_withdrawal_state& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_state
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::party_fixing_withdrawal_state& v);
    static ores::marketdata::messaging::party_fixing_withdrawal_state
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::party_fixing_state> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::party_fixing_state& v);
    static ores::marketdata::messaging::party_fixing_state read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::party_fixing_state& v);
    static ores::marketdata::messaging::party_fixing_state
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_states_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_states_request& v);
    static ores::marketdata::messaging::list_party_fixing_states_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_states_request& v);
    static ores::marketdata::messaging::list_party_fixing_states_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_states_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_states_response& v);
    static ores::marketdata::messaging::list_party_fixing_states_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_states_response& v);
    static ores::marketdata::messaging::list_party_fixing_states_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::party_fixing_subject> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::party_fixing_subject& v);
    static ores::marketdata::messaging::party_fixing_subject read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::party_fixing_subject& v);
    static ores::marketdata::messaging::party_fixing_subject
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_subjects_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_subjects_request& v);
    static ores::marketdata::messaging::list_party_fixing_subjects_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_subjects_request& v);
    static ores::marketdata::messaging::list_party_fixing_subjects_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_party_fixing_subjects_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_party_fixing_subjects_response& v);
    static ores::marketdata::messaging::list_party_fixing_subjects_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_party_fixing_subjects_response& v);
    static ores::marketdata::messaging::list_party_fixing_subjects_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
