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
#ifndef ORES_DQ_API_MESSAGING_PUBLICATION_RUNS_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_PUBLICATION_RUNS_PROTOCOL_HPP

#include "ores.dq.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::dq::messaging {

/**
 * @brief Asks for a page of the runs this tenant's log holds.
 */
struct publication_runs_request {
    using response_type = struct publication_runs_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.publication_runs";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The most runs to answer.
     */
    int limit = 50;
    /**
     * @brief How many runs to skip before the ones answered.
     */
    int offset = 0;
    /**
     * @brief The one run to answer, or empty for a page of them.
     *
     * A run's own page names its instance and nothing else about it, so the read that
     * states a run takes the instance. Without it a page would read a page of runs and
     * search through it, which answers a different question and answers it wrongly for
     * a run older than the page.
     */
    std::string instance_id;

    friend bool operator==(const publication_runs_request&,
                           const publication_runs_request&) = default;
};

/**
 * @brief One act of publishing: the rows that share an instance, as one run.
 */
struct publication_run {
    /**
     * @brief The workflow instance the run ran under, which names its rows.
     */
    std::string instance_id;
    /**
     * @brief When the last dataset of the run finished, as the store states it.
     */
    std::string published_at;
    /**
     * @brief The person who asked for the run.
     */
    std::string published_by;
    /**
     * @brief How the run wrote its rows: upsert, insert_only or replace_all.
     */
    std::string mode;
    /**
     * @brief How many datasets the run dispatched.
     */
    std::int64_t dataset_count = 0;
    /**
     * @brief How many rows the run inserted, over every dataset it dispatched.
     */
    std::int64_t records_inserted = 0;
    /**
     * @brief How many rows the run updated.
     */
    std::int64_t records_updated = 0;
    /**
     * @brief How many rows the run chose not to write.
     */
    std::int64_t records_skipped = 0;
    /**
     * @brief How many rows the run deleted.
     */
    std::int64_t records_deleted = 0;
    /**
     * @brief How many of the run's datasets failed.
     *
     * A run whose steps failed is still a run: the steps before the failure stay
     * published, so the run is listed with the count rather than left out.
     */
    std::int64_t failed_count = 0;

    friend bool operator==(const publication_run&, const publication_run&) = default;
};

/**
 * @brief Reports the runs, or why they could not be read.
 */
struct publication_runs_response {
    /**
     * @brief Whether the runs were read.
     */
    bool success = false;
    /**
     * @brief Why they could not be read, when they could not.
     */
    std::string error_message;
    /**
     * @brief How many runs the tenant's log holds, so a page can say how many there are.
     */
    std::int64_t total = 0;
    /**
     * @brief The runs, newest first.
     */
    std::vector<publication_run> runs;

    friend bool operator==(const publication_runs_response&,
                           const publication_runs_response&) = default;
};

/**
 * @brief The members of publication_runs_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_runs_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"limit", &publication_runs_request::limit},
        ::ores::utility::codec::field{"offset", &publication_runs_request::offset},
        ::ores::utility::codec::field{"instance_id", &publication_runs_request::instance_id},
    };
}

/**
 * @brief The members of publication_run, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_run>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"instance_id", &publication_run::instance_id},
        ::ores::utility::codec::field{"published_at", &publication_run::published_at},
        ::ores::utility::codec::field{"published_by", &publication_run::published_by},
        ::ores::utility::codec::field{"mode", &publication_run::mode},
        ::ores::utility::codec::field{"dataset_count", &publication_run::dataset_count},
        ::ores::utility::codec::field{"records_inserted", &publication_run::records_inserted},
        ::ores::utility::codec::field{"records_updated", &publication_run::records_updated},
        ::ores::utility::codec::field{"records_skipped", &publication_run::records_skipped},
        ::ores::utility::codec::field{"records_deleted", &publication_run::records_deleted},
        ::ores::utility::codec::field{"failed_count", &publication_run::failed_count},
    };
}

/**
 * @brief The members of publication_runs_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<publication_runs_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &publication_runs_response::success},
        ::ores::utility::codec::field{"error_message", &publication_runs_response::error_message},
        ::ores::utility::codec::field{"total", &publication_runs_response::total},
        ::ores::utility::codec::field{"runs", &publication_runs_response::runs},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::publication_runs_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::publication_runs_request& v);
    static ores::dq::messaging::publication_runs_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::publication_runs_request& v);
    static ores::dq::messaging::publication_runs_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::publication_run> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::publication_run& v);
    static ores::dq::messaging::publication_run read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::publication_run& v);
    static ores::dq::messaging::publication_run read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::publication_runs_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::publication_runs_response& v);
    static ores::dq::messaging::publication_runs_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::publication_runs_response& v);
    static ores::dq::messaging::publication_runs_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
