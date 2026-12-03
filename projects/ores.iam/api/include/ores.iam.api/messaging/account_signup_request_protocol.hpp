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
#ifndef ORES_IAM_API_MESSAGING_ACCOUNT_SIGNUP_REQUEST_PROTOCOL_HPP
#define ORES_IAM_API_MESSAGING_ACCOUNT_SIGNUP_REQUEST_PROTOCOL_HPP

#include "ores.iam.api/domain/account_signup_request.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <boost/uuid/uuid.hpp>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::iam::messaging {

struct account_signup_request_key {
    boost::uuids::uuid id;

    friend bool operator==(const account_signup_request_key&,
                           const account_signup_request_key&) = default;
};

struct account_signup_request_write {
    boost::uuids::uuid id;
    boost::uuids::uuid account_id;

    friend bool operator==(const account_signup_request_write&,
                           const account_signup_request_write&) = default;
};

struct account_signup_request_change {
    account_signup_request_write write;
    ores::utility::domain::precondition precondition;

    friend bool operator==(const account_signup_request_change&,
                           const account_signup_request_change&) = default;
};

struct account_signup_request_removal {
    account_signup_request_key key;
    ores::utility::domain::precondition precondition = ores::utility::domain::removal_precondition;

    friend bool operator==(const account_signup_request_removal&,
                           const account_signup_request_removal&) = default;
};

struct account_signup_request_lookup {
    account_signup_request_key key;
    std::optional<ores::iam::domain::account_signup_request> account_signup_request;

    friend bool operator==(const account_signup_request_lookup&,
                           const account_signup_request_lookup&) = default;
};

struct account_signup_requests_filter {
    std::optional<std::vector<boost::uuids::uuid>> id_one_of;

    friend bool operator==(const account_signup_requests_filter&,
                           const account_signup_requests_filter&) = default;
};

struct account_signup_request_event {
    boost::uuids::uuid event_id;
    account_signup_request_key key;
    std::string action;
    std::uint32_t version{};
    std::chrono::system_clock::time_point occurred_at;
    std::optional<std::string> correlation_id;

    friend bool operator==(const account_signup_request_event&,
                           const account_signup_request_event&) = default;
};

struct account_signup_request_version_key {
    account_signup_request_key account_signup_request;
    std::uint32_t version{};

    friend bool operator==(const account_signup_request_version_key&,
                           const account_signup_request_version_key&) = default;
};

struct account_signup_request_versions_filter {
    std::optional<std::uint32_t> version;
    std::optional<std::uint32_t> from_version;
    std::optional<std::uint32_t> to_version;

    friend bool operator==(const account_signup_request_versions_filter&,
                           const account_signup_request_versions_filter&) = default;
};

struct list_account_signup_requests_request {
    using response_type = struct list_account_signup_requests_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.list";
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
    std::optional<account_signup_requests_filter> filter;
    std::optional<std::string> as_of;

    friend bool operator==(const list_account_signup_requests_request&,
                           const list_account_signup_requests_request&) = default;
};

struct list_account_signup_requests_response {
    ores::utility::domain::result result;
    std::vector<ores::iam::domain::account_signup_request> signups;
    std::uint64_t total{};

    friend bool operator==(const list_account_signup_requests_response&,
                           const list_account_signup_requests_response&) = default;
};

struct get_account_signup_request_request {
    using response_type = struct get_account_signup_request_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    account_signup_request_key key;

    friend bool operator==(const get_account_signup_request_request&,
                           const get_account_signup_request_request&) = default;
};

struct get_account_signup_request_response {
    ores::utility::domain::result result;
    std::optional<ores::iam::domain::account_signup_request> account_signup_request;

    friend bool operator==(const get_account_signup_request_response&,
                           const get_account_signup_request_response&) = default;
};

struct get_many_account_signup_requests_request {
    using response_type = struct get_many_account_signup_requests_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.get_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<account_signup_request_key> keys;

    friend bool operator==(const get_many_account_signup_requests_request&,
                           const get_many_account_signup_requests_request&) = default;
};

struct get_many_account_signup_requests_response {
    ores::utility::domain::result result;
    std::vector<account_signup_request_lookup> entries;

    friend bool operator==(const get_many_account_signup_requests_response&,
                           const get_many_account_signup_requests_response&) = default;
};

struct put_account_signup_request_request {
    using response_type = struct put_account_signup_request_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.put";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    account_signup_request_change change;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_account_signup_request_request&,
                           const put_account_signup_request_request&) = default;
};

struct put_account_signup_request_response {
    ores::utility::domain::result result;
    std::optional<ores::iam::domain::account_signup_request> account_signup_request;

    friend bool operator==(const put_account_signup_request_response&,
                           const put_account_signup_request_response&) = default;
};

struct put_many_account_signup_requests_request {
    using response_type = struct put_many_account_signup_requests_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.put_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<account_signup_request_change> changes;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const put_many_account_signup_requests_request&,
                           const put_many_account_signup_requests_request&) = default;
};

struct put_many_account_signup_requests_response {
    ores::utility::domain::result result;
    std::vector<ores::iam::domain::account_signup_request> signups;

    friend bool operator==(const put_many_account_signup_requests_response&,
                           const put_many_account_signup_requests_response&) = default;
};

struct delete_account_signup_request_request {
    using response_type = struct delete_account_signup_request_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.delete";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    account_signup_request_removal removal;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_account_signup_request_request&,
                           const delete_account_signup_request_request&) = default;
};

struct delete_account_signup_request_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_account_signup_request_response&,
                           const delete_account_signup_request_response&) = default;
};

struct delete_many_account_signup_requests_request {
    using response_type = struct delete_many_account_signup_requests_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests.delete_many";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    std::vector<account_signup_request_removal> removals;
    ores::utility::domain::change_intent intent;

    friend bool operator==(const delete_many_account_signup_requests_request&,
                           const delete_many_account_signup_requests_request&) = default;
};

struct delete_many_account_signup_requests_response {
    ores::utility::domain::result result;

    friend bool operator==(const delete_many_account_signup_requests_response&,
                           const delete_many_account_signup_requests_response&) = default;
};

struct list_account_signup_request_versions_request {
    using response_type = struct list_account_signup_request_versions_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests_versions.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    account_signup_request_key key;
    std::uint32_t offset = 0;
    std::uint32_t limit = 100;
    ores::utility::domain::order order;
    std::optional<account_signup_request_versions_filter> filter;

    friend bool operator==(const list_account_signup_request_versions_request&,
                           const list_account_signup_request_versions_request&) = default;
};

struct list_account_signup_request_versions_response {
    ores::utility::domain::result result;
    std::vector<ores::iam::domain::account_signup_request> versions;
    std::uint64_t total{};

    friend bool operator==(const list_account_signup_request_versions_response&,
                           const list_account_signup_request_versions_response&) = default;
};

struct get_account_signup_request_version_request {
    using response_type = struct get_account_signup_request_version_response;
    static constexpr std::string_view nats_subject = "iam.v1.account_signup_requests_versions.get";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    account_signup_request_version_key key;

    friend bool operator==(const get_account_signup_request_version_request&,
                           const get_account_signup_request_version_request&) = default;
};

struct get_account_signup_request_version_response {
    ores::utility::domain::result result;
    std::optional<ores::iam::domain::account_signup_request> version;

    friend bool operator==(const get_account_signup_request_version_response&,
                           const get_account_signup_request_version_response&) = default;
};

/**
 * @brief The subjects this resource's changes are announced on.
 *
 * An event reports what happened and no caller asked for it, so its last
 * segment is the action rather than a verb. One payload is therefore addressed
 * by three subjects, and a subscriber that wants one action subscribes to one
 * of them.
 */
namespace account_signup_request_event_subjects {
inline constexpr std::string_view created = "iam.v1.events.account_signup_requests.created";
inline constexpr std::string_view updated = "iam.v1.events.account_signup_requests.updated";
inline constexpr std::string_view deleted = "iam.v1.events.account_signup_requests.deleted";
}

}

#endif
