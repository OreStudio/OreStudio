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
#ifndef ORES_COMPUTE_API_MESSAGING_WORK_PROTOCOL_HPP
#define ORES_COMPUTE_API_MESSAGING_WORK_PROTOCOL_HPP

#include "ores.compute.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::compute::messaging {

/**
 * @brief The job a node runs, as the wrapper builds it from a claim.
 *
 * It carries everything the wrapper needs to execute the job. It is not
 * published: the claim reply holds the same fields, and the wrapper copies
 * them into this payload to hand them to the code that runs the job.
 */
struct work_assignment_event {
    /**
     * @brief The tenant that owns the result the node must fill in.
     *
     * The node hands it back on submit. A wrapper fleet is shared across tenants,
     * so the work a node takes does not tell it which tenant it is serving, and
     * the result row is tenant-scoped.
     */
    std::string tenant_id;
    /**
     * @brief The result row the node must fill in.
     */
    std::string result_id;
    /**
     * @brief The workunit the result belongs to.
     */
    std::string workunit_id;
    /**
     * @brief Identifies the cached package.
     */
    std::string app_version_id;
    /**
     * @brief Engine bundle (.tar.gz) to download and cache.
     */
    std::string package_uri;
    /**
     * @brief Expected SHA256 of the downloaded package bundle.
     */
    std::string package_sha256;
    /**
     * @brief Job input data (HTTP GET).
     */
    std::string input_uri;
    /**
     * @brief Job config passed through to the engine (HTTP GET).
     */
    std::string config_uri;
    /**
     * @brief Pre-assigned upload location for the result (HTTP PUT).
     */
    std::string output_uri;
    /**
     * @brief Upload location under which each output file goes as its own object.
     *
     * A prefix, granted to the same claim as the archive: the node puts each file
     * the engine wrote at =<prefix>/<file>.gz= and the manifest that names them at
     * =<prefix>/manifest.json=, so a reader fetches the files it models by name.
     */
    std::string output_files_uri;
    /**
     * @brief Pre-assigned upload location for the canonical log rows.
     *
     * Beside the archive and granted to the same claim: the node writes what the
     * engine's log says here, and the reporting service reads it to fill the run's
     * log. An empty value means the job produces no log.
     */
    std::string logs_uri;
    /**
     * @brief The object capability the node presents to storage.
     *
     * Minted for this assignment alone: it names the package, the input and the
     * output, and nothing else. The node holds no standing storage credential, so
     * a node that serves many tenants reaches only the job it was handed.
     */
    std::string storage_token;

    friend bool operator==(const work_assignment_event&, const work_assignment_event&) = default;
};

/**
 * @brief A wrapper node's liveness signal.
 *
 * Fire-and-forget and unauthenticated: the handler registers the host on its
 * first heartbeat with the service context. It also carries what the computer
 * says about its hardware, which the handler writes to the host row only when
 * it differs from the row, so a known host's heartbeat still writes nothing.
 */
struct heartbeat_message {
    static constexpr std::string_view nats_subject = "compute.v1.ops.heartbeat";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief The node that is alive.
     */
    std::string host_id;
    /**
     * @brief Logical processors of the computer, 0 when the node could not read it.
     */
    int cpu_count = 0;
    /**
     * @brief Physical memory of the computer in MiB, 0 when the node could not read it.
     */
    std::int64_t ram_mb = 0;
    /**
     * @brief The OpenCL device the node prices on, as ORE names it, or empty when it has none.
     */
    std::string gpu_type = "";
    /**
     * @brief Whether that device prices in double precision as well as in single.
     */
    bool gpu_double = false;
    /**
     * @brief The result the node is running, or empty when it runs none.
     *
     * The service extends the lease of this one job and no other the host holds. A node runs one
     * job at a time, so a claim the node never reported, such as one whose reply was lost, is not
     * named here and its lease runs out.
     */
    std::string result_id = "";

    friend bool operator==(const heartbeat_message&, const heartbeat_message&) = default;
};

/**
 * @brief Asks the service to requeue the work of stale hosts.
 *
 * It carries no fields, because the stale threshold is the service's own.
 */
struct reap_work_message {
    static constexpr std::string_view nats_subject = "compute.v1.ops.reap_work";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;

    friend bool operator==(const reap_work_message&, const reap_work_message&) = default;
};

/**
 * @brief A free node asks the service for its next job.
 *
 * The node sends it when it has no job to run. The service takes the next
 * waiting job for one of the node's platforms from the work ledger, marks it as
 * taken under a lease, and replies with everything the node needs to run it. A
 * node therefore never holds a job it is not running. Like the heartbeat and the
 * submit, the channel is trusted at the transport layer, because a node holds
 * no user JWT.
 */
struct claim_work_request {
    using response_type = struct claim_work_response;
    static constexpr std::string_view nats_subject = "compute.v1.ops.claim_work";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief The node that asks, as its heartbeat names it.
     */
    std::string host_id;
    /**
     * @brief The platforms the node serves, the scarcest first, such as x64-linux-opencl-fp64,
     * x64-linux-opencl and x64-linux.
     *
     * The job named in the reply has a package for one of them. A job for an earlier
     * platform goes first, because fewer nodes can take it.
     */
    std::vector<std::string> platforms;

    friend bool operator==(const claim_work_request&, const claim_work_request&) = default;
};

/**
 * @brief The job the node is to run, or the fact that none waits.
 *
 * A reply with success and no work says the queue holds nothing for the node's
 * platform, and the node waits for its next poll. A reply with work carries the
 * same fields as a pushed assignment, and the storage token in it is minted at
 * the claim, so it lives from the moment the node takes the job and not from
 * the moment the job was queued.
 */
struct claim_work_response {
    /**
     * @brief Whether the claim was served, with or without work.
     */
    bool success = false;
    /**
     * @brief Whether the reply names a job.
     */
    bool has_work = false;
    /**
     * @brief Why the claim was not served, when it was not.
     */
    std::string message;
    /**
     * @brief The tenant that owns the result the node must fill in. The node hands it back on
     * submit.
     */
    std::string tenant_id;
    /**
     * @brief The result row the node must fill in.
     */
    std::string result_id;
    /**
     * @brief The workunit the result belongs to.
     */
    std::string workunit_id;
    /**
     * @brief Identifies the cached package.
     */
    std::string app_version_id;
    /**
     * @brief Engine bundle (.tar.gz) to download and cache.
     */
    std::string package_uri;
    /**
     * @brief Expected SHA256 of the downloaded package bundle.
     */
    std::string package_sha256;
    /**
     * @brief Input bundle of the job.
     */
    std::string input_uri;
    /**
     * @brief Optional configuration of the job.
     */
    std::string config_uri;
    /**
     * @brief Pre-assigned upload location for the result.
     */
    std::string output_uri;
    /**
     * @brief Upload location under which each output file goes as its own object.
     *
     * A prefix, granted to the same claim as the archive: the node puts each file
     * the engine wrote at =<prefix>/<file>.gz= and the manifest that names them at
     * =<prefix>/manifest.json=, so a reader fetches the files it models by name.
     */
    std::string output_files_uri;
    /**
     * @brief Pre-assigned upload location for the canonical log rows.
     *
     * Beside the archive and granted to the same claim: the node writes what the
     * engine's log says here, and the reporting service reads it to fill the run's
     * log. An empty value means the job produces no log.
     */
    std::string logs_uri;
    /**
     * @brief A capability for exactly the package, the input, the output and the
     * canonical rows and log rows of this job, minted at the claim.
     */
    std::string storage_token;
    /**
     * @brief The number of the attempt this claim starts, 1 for the first.
     */
    int attempt = 0;

    friend bool operator==(const claim_work_response&, const claim_work_response&) = default;
};

/**
 * @brief Tells idle nodes that work has been queued.
 *
 * A plain NATS notice with no persistence. It holds no job and no credential, so
 * it cannot go stale or be redelivered, and it is lost if no node listens. A node
 * that hears it asks for work at once. A node also asks every few seconds with
 * random jitter, so a lost notice costs seconds and nothing else.
 */
struct work_available_event {
    static constexpr std::string_view nats_subject = "compute.v1.ops.work_available";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief The number of results the sender queued, for a log line. A node does not act on it.
     */
    int queued = 0;

    friend bool operator==(const work_available_event&, const work_available_event&) = default;
};

/**
 * @brief Hands a finished job back from a wrapper node.
 *
 * This is the wrapper-to-service machine channel, kept distinct from the
 * generated save_result CRUD flow: wrapper nodes hold no user JWT, so the
 * user-session-gated save flow rejects them. Like the heartbeat, the submit
 * is trusted at the transport layer.
 */
struct submit_result_request {
    using response_type = struct submit_result_response;
    static constexpr std::string_view nats_subject = "compute.v1.ops.submit_result";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = false;
    /**
     * @brief The tenant that owns the result, echoed from the assignment.
     *
     * The service scopes the write to this tenant, so the node must return the
     * one it was given. Without it the tenant-scoped result row is invisible to
     * the service's own system context.
     */
    std::string tenant_id;
    /**
     * @brief The result row that finished.
     */
    std::string result_id;
    /**
     * @brief UUID string of the wrapper node that ran the job.
     */
    std::string host_id;
    /**
     * @brief Where the result archive was uploaded.
     */
    std::string output_uri;
    /**
     * @brief 1=Success, 3=ClientError, 4=NoReply.
     */
    int outcome = 0;
    /**
     * @brief Human-readable failure reason; empty on success.
     */
    std::string error_message;
    /**
     * @brief How long the engine ran, in milliseconds, by the node's monotonic clock.
     *
     * -1 when the node did not run the engine, as when the input could not be fetched, or did
     * not measure the time. The service stores nothing for -1, and a screen reads it as unknown.
     */
    std::int64_t duration_ms = -1;

    friend bool operator==(const submit_result_request&, const submit_result_request&) = default;
};

/**
 * @brief Whether the result was accepted.
 */
struct submit_result_response {
    /**
     * @brief Whether the result was accepted.
     */
    bool success = false;
    /**
     * @brief Why it was not, when it was not.
     */
    std::string message;

    friend bool operator==(const submit_result_response&, const submit_result_response&) = default;
};

/**
 * @brief The members of work_assignment_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<work_assignment_event>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"tenant_id", &work_assignment_event::tenant_id},
        ::ores::utility::codec::field{"result_id", &work_assignment_event::result_id},
        ::ores::utility::codec::field{"workunit_id", &work_assignment_event::workunit_id},
        ::ores::utility::codec::field{"app_version_id", &work_assignment_event::app_version_id},
        ::ores::utility::codec::field{"package_uri", &work_assignment_event::package_uri},
        ::ores::utility::codec::field{"package_sha256", &work_assignment_event::package_sha256},
        ::ores::utility::codec::field{"input_uri", &work_assignment_event::input_uri},
        ::ores::utility::codec::field{"config_uri", &work_assignment_event::config_uri},
        ::ores::utility::codec::field{"output_uri", &work_assignment_event::output_uri},
        ::ores::utility::codec::field{"output_files_uri", &work_assignment_event::output_files_uri},
        ::ores::utility::codec::field{"logs_uri", &work_assignment_event::logs_uri},
        ::ores::utility::codec::field{"storage_token", &work_assignment_event::storage_token},
    };
}

/**
 * @brief The members of heartbeat_message, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<heartbeat_message>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"host_id", &heartbeat_message::host_id},
        ::ores::utility::codec::field{"cpu_count", &heartbeat_message::cpu_count},
        ::ores::utility::codec::field{"ram_mb", &heartbeat_message::ram_mb},
        ::ores::utility::codec::field{"gpu_type", &heartbeat_message::gpu_type},
        ::ores::utility::codec::field{"gpu_double", &heartbeat_message::gpu_double},
        ::ores::utility::codec::field{"result_id", &heartbeat_message::result_id},
    };
}

/**
 * @brief The members of reap_work_message, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<reap_work_message>) {
    return ::ores::utility::codec::field_list{};
}

/**
 * @brief The members of claim_work_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<claim_work_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"host_id", &claim_work_request::host_id},
        ::ores::utility::codec::field{"platforms", &claim_work_request::platforms},
    };
}

/**
 * @brief The members of claim_work_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<claim_work_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &claim_work_response::success},
        ::ores::utility::codec::field{"has_work", &claim_work_response::has_work},
        ::ores::utility::codec::field{"message", &claim_work_response::message},
        ::ores::utility::codec::field{"tenant_id", &claim_work_response::tenant_id},
        ::ores::utility::codec::field{"result_id", &claim_work_response::result_id},
        ::ores::utility::codec::field{"workunit_id", &claim_work_response::workunit_id},
        ::ores::utility::codec::field{"app_version_id", &claim_work_response::app_version_id},
        ::ores::utility::codec::field{"package_uri", &claim_work_response::package_uri},
        ::ores::utility::codec::field{"package_sha256", &claim_work_response::package_sha256},
        ::ores::utility::codec::field{"input_uri", &claim_work_response::input_uri},
        ::ores::utility::codec::field{"config_uri", &claim_work_response::config_uri},
        ::ores::utility::codec::field{"output_uri", &claim_work_response::output_uri},
        ::ores::utility::codec::field{"output_files_uri", &claim_work_response::output_files_uri},
        ::ores::utility::codec::field{"logs_uri", &claim_work_response::logs_uri},
        ::ores::utility::codec::field{"storage_token", &claim_work_response::storage_token},
        ::ores::utility::codec::field{"attempt", &claim_work_response::attempt},
    };
}

/**
 * @brief The members of work_available_event, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<work_available_event>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"queued", &work_available_event::queued},
    };
}

/**
 * @brief The members of submit_result_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<submit_result_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"tenant_id", &submit_result_request::tenant_id},
        ::ores::utility::codec::field{"result_id", &submit_result_request::result_id},
        ::ores::utility::codec::field{"host_id", &submit_result_request::host_id},
        ::ores::utility::codec::field{"output_uri", &submit_result_request::output_uri},
        ::ores::utility::codec::field{"outcome", &submit_result_request::outcome},
        ::ores::utility::codec::field{"error_message", &submit_result_request::error_message},
        ::ores::utility::codec::field{"duration_ms", &submit_result_request::duration_ms},
    };
}

/**
 * @brief The members of submit_result_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<submit_result_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &submit_result_response::success},
        ::ores::utility::codec::field{"message", &submit_result_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::work_assignment_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::work_assignment_event& v);
    static ores::compute::messaging::work_assignment_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::work_assignment_event& v);
    static ores::compute::messaging::work_assignment_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::heartbeat_message> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::heartbeat_message& v);
    static ores::compute::messaging::heartbeat_message read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::heartbeat_message& v);
    static ores::compute::messaging::heartbeat_message
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::reap_work_message> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::reap_work_message& v);
    static ores::compute::messaging::reap_work_message read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::reap_work_message& v);
    static ores::compute::messaging::reap_work_message
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::claim_work_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::claim_work_request& v);
    static ores::compute::messaging::claim_work_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::claim_work_request& v);
    static ores::compute::messaging::claim_work_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::claim_work_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::claim_work_response& v);
    static ores::compute::messaging::claim_work_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::claim_work_response& v);
    static ores::compute::messaging::claim_work_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::work_available_event> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::work_available_event& v);
    static ores::compute::messaging::work_available_event read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::work_available_event& v);
    static ores::compute::messaging::work_available_event
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::submit_result_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::submit_result_request& v);
    static ores::compute::messaging::submit_result_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::submit_result_request& v);
    static ores::compute::messaging::submit_result_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_COMPUTE_API_EXPORT wire_traits<ores::compute::messaging::submit_result_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::compute::messaging::submit_result_response& v);
    static ores::compute::messaging::submit_result_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::compute::messaging::submit_result_response& v);
    static ores::compute::messaging::submit_result_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
