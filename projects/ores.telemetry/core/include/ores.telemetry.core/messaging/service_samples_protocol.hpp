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
#ifndef ORES_TELEMETRY_CORE_MESSAGING_SERVICE_SAMPLES_PROTOCOL_HPP
#define ORES_TELEMETRY_CORE_MESSAGING_SERVICE_SAMPLES_PROTOCOL_HPP

#include "ores.telemetry.core/domain/service_state.hpp"
#include "ores.telemetry.core/export.hpp"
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

namespace ores::telemetry::messaging {

/**
 * @brief The latest heartbeat recorded for one running service instance.
 */
struct service_sample {
    /**
     * @brief When the service last reported.
     */
    std::chrono::system_clock::time_point sampled_at;
    /**
     * @brief Canonical service name, for example @c ores.compute.service.
     */
    std::string service_name;
    /**
     * @brief Per-process identifier, so two instances of one service are told
     * apart.
     */
    std::string instance_id;
    /**
     * @brief The host the instance runs on, empty when the publisher does not
     * know it.
     */
    std::string host_id;
    /**
     * @brief Version the instance reports.
     */
    std::string version;

    friend bool operator==(const service_sample&, const service_sample&) = default;
};

/**
 * @brief One service instance reporting that it is alive.
 *
 * The service publishes it on a timer, and the telemetry service timestamps
 * the receipt and stores it. It carries no response, so the publisher does
 * not wait for one.
 */
struct service_heartbeat_message {
    static constexpr std::string_view nats_subject = "telemetry.v1.ops.service_heartbeat";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief Canonical service name, for example @c ores.compute.service.
     */
    std::string service_name;
    /**
     * @brief Per-process identifier, generated once at startup.
     */
    std::string instance_id;
    /**
     * @brief The host the instance runs on, empty when the publisher does not
     * know it.
     */
    std::string host_id;
    /**
     * @brief Version the instance reports.
     */
    std::string version;

    friend bool operator==(const service_heartbeat_message&,
                           const service_heartbeat_message&) = default;
};

/**
 * @brief Asks for the latest sample of every running instance.
 *
 * It carries no fields: the reply covers every service the caller may see.
 */
struct get_service_samples_request {
    using response_type = struct get_service_samples_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.services.list";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const get_service_samples_request&,
                           const get_service_samples_request&) = default;
};

/**
 * @brief The latest sample of every running instance.
 */
struct get_service_samples_response {
    /**
     * @brief Whether the samples were read.
     */
    bool success = false;
    /**
     * @brief Why they were not, when they were not.
     */
    std::string message;
    /**
     * @brief One sample per running instance, in no particular order.
     */
    std::vector<service_sample> samples;

    friend bool operator==(const get_service_samples_response&,
                           const get_service_samples_response&) = default;
};

/**
 * @brief One expected instance of one service, and its last report.
 *
 * A service expects as many slots as the registry gives it replicas. The
 * newest reporting instances fill the slots, newest first; a slot no
 * instance fills is missing, and its report fields are empty.
 */
struct service_roster_slot {
    /**
     * @brief Canonical service name, for example @c ores.iam.service.
     */
    std::string service_name;
    /**
     * @brief The name a person reads, for example @c Analytics @c Service.
     */
    std::string display_name;
    /**
     * @brief What the service does, in one sentence from the service registry.
     */
    std::string description;
    /**
     * @brief The IAM service account the process signs in as, empty for a process
     * that signs in as no account of its own.
     */
    std::optional<std::string> service_account;
    /**
     * @brief Which expected instance this is, from 1 to the service's replicas.
     */
    int slot = 0;
    /**
     * @brief Running, lost or missing, read from the heartbeats.
     */
    ores::telemetry::domain::service_state state = ores::telemetry::domain::service_state::missing;
    /**
     * @brief The instance that fills the slot, empty when the slot is missing.
     */
    std::optional<std::string> instance_id;
    /**
     * @brief The host the instance last reported from, empty when the slot is
     * missing.
     */
    std::optional<std::string> host_id;
    /**
     * @brief The version the instance last reported, empty when the slot is
     * missing.
     */
    std::optional<std::string> version;
    /**
     * @brief When the instance last reported, at any age; empty when the slot is
     * missing.
     */
    std::optional<std::chrono::system_clock::time_point> sampled_at;

    friend bool operator==(const service_roster_slot&, const service_roster_slot&) = default;
};

/**
 * @brief Asks for the services roster: every expected instance and its state.
 *
 * It carries no fields: the roster covers the whole installation.
 */
struct get_service_roster_request {
    using response_type = struct get_service_roster_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.ops.get_service_roster";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const get_service_roster_request&,
                           const get_service_roster_request&) = default;
};

/**
 * @brief Every expected instance of every enabled service, with its state.
 */
struct get_service_roster_response {
    /**
     * @brief Whether the roster was read.
     */
    bool success = false;
    /**
     * @brief Why it was not, when it was not.
     */
    std::string message;
    /**
     * @brief One slot per expected instance, ordered by service name, then slot.
     */
    std::vector<service_roster_slot> slots;

    friend bool operator==(const get_service_roster_response&,
                           const get_service_roster_response&) = default;
};

/**
 * @brief One database prefix a service's role may reach, and why.
 */
struct service_grant {
    /**
     * @brief Which section named the prefix: dml, select or execute.
     */
    std::string grant_kind;
    /**
     * @brief The table or function prefix the role may reach.
     */
    std::string prefix;
    /**
     * @brief The registry's reason for the grant, empty when it states none.
     */
    std::string comment;

    friend bool operator==(const service_grant&, const service_grant&) = default;
};

/**
 * @brief The database-facing half of a service that holds a database.
 */
struct service_db_access {
    /**
     * @brief The psql variable that names the service's role.
     */
    std::string psql_var;
    /**
     * @brief The environment variable the process reads its password from.
     */
    std::string env_key;
    /**
     * @brief The IAM role the service's account holds.
     */
    std::string iam_role;
    /**
     * @brief The psql variable that names the account, empty when it states none.
     */
    std::optional<std::string> account_var;

    friend bool operator==(const service_db_access&, const service_db_access&) = default;
};

/**
 * @brief One secret a service reads, named and never valued.
 */
struct service_secret_ref {
    /**
     * @brief Whether it is a publisher key or a placed secret.
     */
    std::string ref_kind;
    /**
     * @brief The name the deployment resolves.
     */
    std::string name;

    friend bool operator==(const service_secret_ref&, const service_secret_ref&) = default;
};

/**
 * @brief One catalogue entry, with the rows the registry states for it.
 */
struct service_details {
    /**
     * @brief The registry's name for the service, which the logs also carry.
     */
    std::string service_name;
    /**
     * @brief The name a person reads.
     */
    std::string display_name;
    /**
     * @brief The short label, such as IAM.
     */
    std::string description;
    /**
     * @brief The sentence that says what the service does.
     */
    std::string summary;
    /**
     * @brief The address the service's account signs in with, empty when none.
     */
    std::string email;
    /**
     * @brief How many instances the installation expects, and at least one.
     */
    int replicas{};
    /**
     * @brief Whether the installation runs the service; a disabled entry expects no
     * instance.
     */
    bool enabled = true;
    /**
     * @brief How the process starts, empty for a compiled service.
     */
    std::string runtime;
    /**
     * @brief The path the runtime starts, empty for a compiled service.
     */
    std::string entry_point;
    /**
     * @brief The IAM username the process signs in as, empty when it signs in as no
     * account of its own.
     */
    std::optional<std::string> service_account;
    /**
     * @brief The consumer the unit proves itself to be at the vault, empty when it
     * asks nothing.
     */
    std::optional<std::string> vault_consumer;
    /**
     * @brief The secret holding the unit's own password, empty when it holds none.
     */
    std::optional<std::string> password_secret;
    /**
     * @brief The services this one starts after, in registry order.
     */
    std::vector<std::string> dependencies;
    /**
     * @brief The prefixes the service's role may reach, ordered by kind and prefix.
     */
    std::vector<service_grant> grants;
    /**
     * @brief The database-facing half, empty for a service that holds no database.
     */
    std::optional<service_db_access> db_access;
    /**
     * @brief The secrets the service reads, ordered by kind and name.
     */
    std::vector<service_secret_ref> secret_refs;

    friend bool operator==(const service_details&, const service_details&) = default;
};

/**
 * @brief Asks for one catalogue entry.
 */
struct get_service_details_request {
    using response_type = struct get_service_details_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.services.details";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The service to read, as the registry names it.
     */
    std::string service_name;

    friend bool operator==(const get_service_details_request&,
                           const get_service_details_request&) = default;
};

/**
 * @brief The catalogue entry asked for, or why it was not read.
 */
struct get_service_details_response {
    /**
     * @brief Whether the entry was read.
     */
    bool success = false;
    /**
     * @brief Why it was not, when it was not.
     */
    std::string message;
    /**
     * @brief The entry, empty when no catalogue row carries the name.
     */
    std::optional<service_details> service;

    friend bool operator==(const get_service_details_response&,
                           const get_service_details_response&) = default;
};

/**
 * @brief One catalogue entry named, before its details are asked for.
 */
struct service_summary {
    /**
     * @brief The registry's name for the service.
     */
    std::string service_name;
    /**
     * @brief The name a person reads.
     */
    std::string display_name;
    /**
     * @brief The short label, such as IAM.
     */
    std::string description;
    /**
     * @brief Whether the installation runs the service.
     */
    bool enabled = true;
    /**
     * @brief How many instances the installation expects.
     */
    int replicas{};

    friend bool operator==(const service_summary&, const service_summary&) = default;
};

/**
 * @brief Asks for every catalogue entry, enabled or not.
 *
 * It carries no fields: the catalogue covers the whole installation.
 */
struct get_service_catalogue_request {
    using response_type = struct get_service_catalogue_response;
    static constexpr std::string_view nats_subject = "telemetry.v1.services.catalogue";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;

    friend bool operator==(const get_service_catalogue_request&,
                           const get_service_catalogue_request&) = default;
};

/**
 * @brief Every catalogue entry, ordered by the name a person reads.
 */
struct get_service_catalogue_response {
    /**
     * @brief Whether the catalogue was read.
     */
    bool success = false;
    /**
     * @brief Why it was not, when it was not.
     */
    std::string message;
    /**
     * @brief One entry per catalogue service, ordered by display name.
     */
    std::vector<service_summary> services;

    friend bool operator==(const get_service_catalogue_response&,
                           const get_service_catalogue_response&) = default;
};

/**
 * @brief The members of service_sample, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_sample>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"sampled_at", &service_sample::sampled_at},
        ::ores::utility::codec::field{"service_name", &service_sample::service_name},
        ::ores::utility::codec::field{"instance_id", &service_sample::instance_id},
        ::ores::utility::codec::field{"host_id", &service_sample::host_id},
        ::ores::utility::codec::field{"version", &service_sample::version},
    };
}

/**
 * @brief The members of service_heartbeat_message, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_heartbeat_message>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"service_name", &service_heartbeat_message::service_name},
        ::ores::utility::codec::field{"instance_id", &service_heartbeat_message::instance_id},
        ::ores::utility::codec::field{"host_id", &service_heartbeat_message::host_id},
        ::ores::utility::codec::field{"version", &service_heartbeat_message::version},
    };
}

/**
 * @brief The members of get_service_samples_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_samples_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of get_service_samples_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_samples_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_service_samples_response::success},
        ::ores::utility::codec::field{"message", &get_service_samples_response::message},
        ::ores::utility::codec::field{"samples", &get_service_samples_response::samples},
    };
}

/**
 * @brief The members of service_roster_slot, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_roster_slot>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"service_name", &service_roster_slot::service_name},
        ::ores::utility::codec::field{"display_name", &service_roster_slot::display_name},
        ::ores::utility::codec::field{"description", &service_roster_slot::description},
        ::ores::utility::codec::field{"service_account", &service_roster_slot::service_account},
        ::ores::utility::codec::field{"slot", &service_roster_slot::slot},
        ::ores::utility::codec::field{"state", &service_roster_slot::state},
        ::ores::utility::codec::field{"instance_id", &service_roster_slot::instance_id},
        ::ores::utility::codec::field{"host_id", &service_roster_slot::host_id},
        ::ores::utility::codec::field{"version", &service_roster_slot::version},
        ::ores::utility::codec::field{"sampled_at", &service_roster_slot::sampled_at},
    };
}

/**
 * @brief The members of get_service_roster_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_roster_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of get_service_roster_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_roster_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_service_roster_response::success},
        ::ores::utility::codec::field{"message", &get_service_roster_response::message},
        ::ores::utility::codec::field{"slots", &get_service_roster_response::slots},
    };
}

/**
 * @brief The members of service_grant, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_grant>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"grant_kind", &service_grant::grant_kind},
        ::ores::utility::codec::field{"prefix", &service_grant::prefix},
        ::ores::utility::codec::field{"comment", &service_grant::comment},
    };
}

/**
 * @brief The members of service_db_access, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_db_access>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"psql_var", &service_db_access::psql_var},
        ::ores::utility::codec::field{"env_key", &service_db_access::env_key},
        ::ores::utility::codec::field{"iam_role", &service_db_access::iam_role},
        ::ores::utility::codec::field{"account_var", &service_db_access::account_var},
    };
}

/**
 * @brief The members of service_secret_ref, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_secret_ref>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"ref_kind", &service_secret_ref::ref_kind},
        ::ores::utility::codec::field{"name", &service_secret_ref::name},
    };
}

/**
 * @brief The members of service_details, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_details>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"service_name", &service_details::service_name},
        ::ores::utility::codec::field{"display_name", &service_details::display_name},
        ::ores::utility::codec::field{"description", &service_details::description},
        ::ores::utility::codec::field{"summary", &service_details::summary},
        ::ores::utility::codec::field{"email", &service_details::email},
        ::ores::utility::codec::field{"replicas", &service_details::replicas},
        ::ores::utility::codec::field{"enabled", &service_details::enabled},
        ::ores::utility::codec::field{"runtime", &service_details::runtime},
        ::ores::utility::codec::field{"entry_point", &service_details::entry_point},
        ::ores::utility::codec::field{"service_account", &service_details::service_account},
        ::ores::utility::codec::field{"vault_consumer", &service_details::vault_consumer},
        ::ores::utility::codec::field{"password_secret", &service_details::password_secret},
        ::ores::utility::codec::field{"dependencies", &service_details::dependencies},
        ::ores::utility::codec::field{"grants", &service_details::grants},
        ::ores::utility::codec::field{"db_access", &service_details::db_access},
        ::ores::utility::codec::field{"secret_refs", &service_details::secret_refs},
    };
}

/**
 * @brief The members of get_service_details_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_details_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"service_name", &get_service_details_request::service_name},
    };
}

/**
 * @brief The members of get_service_details_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_details_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_service_details_response::success},
        ::ores::utility::codec::field{"message", &get_service_details_response::message},
        ::ores::utility::codec::field{"service", &get_service_details_response::service},
    };
}

/**
 * @brief The members of service_summary, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<service_summary>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"service_name", &service_summary::service_name},
        ::ores::utility::codec::field{"display_name", &service_summary::display_name},
        ::ores::utility::codec::field{"description", &service_summary::description},
        ::ores::utility::codec::field{"enabled", &service_summary::enabled},
        ::ores::utility::codec::field{"replicas", &service_summary::replicas},
    };
}

/**
 * @brief The members of get_service_catalogue_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_catalogue_request>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of get_service_catalogue_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<get_service_catalogue_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &get_service_catalogue_response::success},
        ::ores::utility::codec::field{"message", &get_service_catalogue_response::message},
        ::ores::utility::codec::field{"services", &get_service_catalogue_response::services},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_sample> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_sample& v);
    static ores::telemetry::messaging::service_sample read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_sample& v);
    static ores::telemetry::messaging::service_sample read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::service_heartbeat_message> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_heartbeat_message& v);
    static ores::telemetry::messaging::service_heartbeat_message read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::service_heartbeat_message& v);
    static ores::telemetry::messaging::service_heartbeat_message
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_samples_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_service_samples_request& v);
    static ores::telemetry::messaging::get_service_samples_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_samples_request& v);
    static ores::telemetry::messaging::get_service_samples_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_samples_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_service_samples_response& v);
    static ores::telemetry::messaging::get_service_samples_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_samples_response& v);
    static ores::telemetry::messaging::get_service_samples_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_roster_slot> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_roster_slot& v);
    static ores::telemetry::messaging::service_roster_slot read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_roster_slot& v);
    static ores::telemetry::messaging::service_roster_slot
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_roster_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_service_roster_request& v);
    static ores::telemetry::messaging::get_service_roster_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_roster_request& v);
    static ores::telemetry::messaging::get_service_roster_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_roster_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_service_roster_response& v);
    static ores::telemetry::messaging::get_service_roster_response read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_roster_response& v);
    static ores::telemetry::messaging::get_service_roster_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_grant> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_grant& v);
    static ores::telemetry::messaging::service_grant read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_grant& v);
    static ores::telemetry::messaging::service_grant read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_db_access> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_db_access& v);
    static ores::telemetry::messaging::service_db_access read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_db_access& v);
    static ores::telemetry::messaging::service_db_access
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_secret_ref> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_secret_ref& v);
    static ores::telemetry::messaging::service_secret_ref read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_secret_ref& v);
    static ores::telemetry::messaging::service_secret_ref
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_details> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_details& v);
    static ores::telemetry::messaging::service_details read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_details& v);
    static ores::telemetry::messaging::service_details
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_details_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::get_service_details_request& v);
    static ores::telemetry::messaging::get_service_details_request read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_details_request& v);
    static ores::telemetry::messaging::get_service_details_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_details_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_service_details_response& v);
    static ores::telemetry::messaging::get_service_details_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_details_response& v);
    static ores::telemetry::messaging::get_service_details_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT wire_traits<ores::telemetry::messaging::service_summary> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::telemetry::messaging::service_summary& v);
    static ores::telemetry::messaging::service_summary read_json(std::string_view text);
    static std::string write_msgpack(const ores::telemetry::messaging::service_summary& v);
    static ores::telemetry::messaging::service_summary
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_catalogue_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_service_catalogue_request& v);
    static ores::telemetry::messaging::get_service_catalogue_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_catalogue_request& v);
    static ores::telemetry::messaging::get_service_catalogue_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_TELEMETRY_CORE_EXPORT
    wire_traits<ores::telemetry::messaging::get_service_catalogue_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::telemetry::messaging::get_service_catalogue_response& v);
    static ores::telemetry::messaging::get_service_catalogue_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::telemetry::messaging::get_service_catalogue_response& v);
    static ores::telemetry::messaging::get_service_catalogue_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
