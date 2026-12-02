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
#ifndef ORES_DQ_API_MESSAGING_BUNDLE_PUBLISH_PLAN_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_BUNDLE_PUBLISH_PLAN_PROTOCOL_HPP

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
 * @brief Asks what publishing a bundle would dispatch.
 */
struct bundle_publish_plan_request {
    using response_type = struct bundle_publish_plan_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.bundle_publish_plan";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The bundle whose run to plan.
     */
    std::string bundle_code;
    /**
     * @brief The optional members the caller would opt in to.
     *
     * An optional member runs only when it is named here, which is the same rule the
     * publish applies to the same list. Empty answers the plan of a run that takes
     * every always-included member and no optional one.
     */
    std::vector<std::string> opted_in_datasets;

    friend bool operator==(const bundle_publish_plan_request&,
                           const bundle_publish_plan_request&) = default;
};

/**
 * @brief One dataset of the run, or one the run leaves out.
 */
struct bundle_publish_plan_entry {
    /**
     * @brief Where the dataset sits in the run, counting from one, or zero.
     *
     * A dataset the run leaves out states zero: it has no place in an order it is
     * not part of, and a row that claimed one would read as a step that never runs.
     */
    int position = 0;
    /**
     * @brief The dataset the run names.
     */
    std::string dataset_code;
    /**
     * @brief The dataset's name, or empty when no dataset row names its code.
     */
    std::string dataset_name;
    /**
     * @brief The artefact type whose table the dataset stages into.
     */
    std::string artefact_type;
    /**
     * @brief The subject the step calls, or empty when no artefact type names one.
     */
    std::string target_subject;
    /**
     * @brief Whether the bundle lists the dataset, rather than depending on it.
     */
    bool is_member = false;
    /**
     * @brief Whether the dataset publishes only when a caller opts in.
     */
    bool optional = false;
    /**
     * @brief Whether a dataset row names the code.
     */
    bool has_dataset = false;
    /**
     * @brief Whether the dataset's artefact type is one the store holds.
     */
    bool has_artefact_type = false;
    /**
     * @brief How many rows the dataset has staged, ready to publish.
     */
    std::int64_t staged_count = 0;
    /**
     * @brief Whether this run dispatches the dataset.
     *
     * False for an optional member nobody opted in to, and false for a dataset whose
     * artefact type names no target subject: the publish drops both rather than
     * failing, so the plan states them instead of leaving a person to count.
     */
    bool in_run = false;

    friend bool operator==(const bundle_publish_plan_entry&,
                           const bundle_publish_plan_entry&) = default;
};

/**
 * @brief Reports the run a bundle publish would start, or why it would not.
 */
struct bundle_publish_plan_response {
    /**
     * @brief Whether the plan was read.
     */
    bool success = false;
    /**
     * @brief Why the plan could not be read, when it could not.
     *
     * A bundle that names a dataset the store does not hold is refused here in the
     * words the publish would refuse it in, because the publish resolves the same
     * members and would stop at the same one.
     */
    std::string error_message;
    /**
     * @brief The level the bundle publishes at: platform, world or tenant.
     */
    std::string level;
    /**
     * @brief Every dataset of the run in dispatch order, then the ones it leaves out.
     */
    std::vector<bundle_publish_plan_entry> entries;

    friend bool operator==(const bundle_publish_plan_response&,
                           const bundle_publish_plan_response&) = default;
};

/**
 * @brief The members of bundle_publish_plan_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<bundle_publish_plan_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"bundle_code", &bundle_publish_plan_request::bundle_code},
        ::ores::utility::codec::field{"opted_in_datasets",
                                      &bundle_publish_plan_request::opted_in_datasets},
    };
}

/**
 * @brief The members of bundle_publish_plan_entry, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<bundle_publish_plan_entry>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"position", &bundle_publish_plan_entry::position},
        ::ores::utility::codec::field{"dataset_code", &bundle_publish_plan_entry::dataset_code},
        ::ores::utility::codec::field{"dataset_name", &bundle_publish_plan_entry::dataset_name},
        ::ores::utility::codec::field{"artefact_type", &bundle_publish_plan_entry::artefact_type},
        ::ores::utility::codec::field{"target_subject", &bundle_publish_plan_entry::target_subject},
        ::ores::utility::codec::field{"is_member", &bundle_publish_plan_entry::is_member},
        ::ores::utility::codec::field{"optional", &bundle_publish_plan_entry::optional},
        ::ores::utility::codec::field{"has_dataset", &bundle_publish_plan_entry::has_dataset},
        ::ores::utility::codec::field{"has_artefact_type",
                                      &bundle_publish_plan_entry::has_artefact_type},
        ::ores::utility::codec::field{"staged_count", &bundle_publish_plan_entry::staged_count},
        ::ores::utility::codec::field{"in_run", &bundle_publish_plan_entry::in_run},
    };
}

/**
 * @brief The members of bundle_publish_plan_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<bundle_publish_plan_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &bundle_publish_plan_response::success},
        ::ores::utility::codec::field{"error_message",
                                      &bundle_publish_plan_response::error_message},
        ::ores::utility::codec::field{"level", &bundle_publish_plan_response::level},
        ::ores::utility::codec::field{"entries", &bundle_publish_plan_response::entries},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::bundle_publish_plan_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::bundle_publish_plan_request& v);
    static ores::dq::messaging::bundle_publish_plan_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::bundle_publish_plan_request& v);
    static ores::dq::messaging::bundle_publish_plan_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::bundle_publish_plan_entry> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::bundle_publish_plan_entry& v);
    static ores::dq::messaging::bundle_publish_plan_entry read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::bundle_publish_plan_entry& v);
    static ores::dq::messaging::bundle_publish_plan_entry
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::bundle_publish_plan_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::bundle_publish_plan_response& v);
    static ores::dq::messaging::bundle_publish_plan_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::bundle_publish_plan_response& v);
    static ores::dq::messaging::bundle_publish_plan_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
