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
#ifndef ORES_DQ_API_MESSAGING_DATASET_PREVIEW_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_DATASET_PREVIEW_PROTOCOL_HPP

#include "ores.dq.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::dq::messaging {

/**
 * @brief Asks what publishing one dataset would do.
 */
struct dataset_preview_request {
    using response_type = struct dataset_preview_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.dataset_preview";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The dataset to preview.
     */
    std::string dataset_code;

    friend bool operator==(const dataset_preview_request&,
                           const dataset_preview_request&) = default;
};

/**
 * @brief Reports what publishing the dataset would do, or why it cannot publish.
 */
struct dataset_preview_response {
    /**
     * @brief Whether the preview was read. False when no dataset row names the code.
     */
    bool success = false;
    /**
     * @brief Why the preview could not be read, when it could not.
     */
    std::string error_message;
    /**
     * @brief The dataset the preview names.
     */
    std::string dataset_code;
    /**
     * @brief The dataset's name, or empty when no row names its code.
     */
    std::string dataset_name;
    /**
     * @brief The artefact type whose table the dataset stages into.
     */
    std::string artefact_type;
    /**
     * @brief The table, or family of tables, the dataset stages into.
     */
    std::string artefact_table;
    /**
     * @brief The subject a publish writes to, or empty when it names none.
     */
    std::string target_subject;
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
     * @brief Whether the dataset has both a dataset row and a target subject.
     */
    bool is_publishable = false;
    /**
     * @brief The bundle that states the level, or empty when none carries the dataset.
     *
     * A dataset is published through the bundle that carries it, and the bundle's
     * level is what decides the tenant. A dataset may sit in more than one bundle and
     * those bundles may disagree about the level, so this names a bundle that states
     * the level the preview answers, and never the first carrier by code: naming one
     * that states another level would attribute the level to the wrong bundle.
     */
    std::string bundle_code;
    /**
     * @brief The most restrictive level the carrying bundles state: platform, world
     * or tenant.
     */
    std::string level;
    /**
     * @brief Whether that level admits the caller's tenant as a publisher.
     *
     * A tenant bundle writes where the caller works, and a platform or world bundle
     * writes into the system tenant once, so only the system tenant may publish it. A
     * screen that offered the publish and left the refusal to the verb would offer an
     * operation that cannot happen, and a screen that read the level alone would
     * refuse the system tenant the publish it alone may run.
     */
    bool caller_may_publish = false;

    friend bool operator==(const dataset_preview_response&,
                           const dataset_preview_response&) = default;
};

/**
 * @brief The members of dataset_preview_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_preview_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"dataset_code", &dataset_preview_request::dataset_code},
    };
}

/**
 * @brief The members of dataset_preview_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_preview_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &dataset_preview_response::success},
        ::ores::utility::codec::field{"error_message", &dataset_preview_response::error_message},
        ::ores::utility::codec::field{"dataset_code", &dataset_preview_response::dataset_code},
        ::ores::utility::codec::field{"dataset_name", &dataset_preview_response::dataset_name},
        ::ores::utility::codec::field{"artefact_type", &dataset_preview_response::artefact_type},
        ::ores::utility::codec::field{"artefact_table", &dataset_preview_response::artefact_table},
        ::ores::utility::codec::field{"target_subject", &dataset_preview_response::target_subject},
        ::ores::utility::codec::field{"has_dataset", &dataset_preview_response::has_dataset},
        ::ores::utility::codec::field{"has_artefact_type",
                                      &dataset_preview_response::has_artefact_type},
        ::ores::utility::codec::field{"staged_count", &dataset_preview_response::staged_count},
        ::ores::utility::codec::field{"is_publishable", &dataset_preview_response::is_publishable},
        ::ores::utility::codec::field{"bundle_code", &dataset_preview_response::bundle_code},
        ::ores::utility::codec::field{"level", &dataset_preview_response::level},
        ::ores::utility::codec::field{"caller_may_publish",
                                      &dataset_preview_response::caller_may_publish},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_preview_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_preview_request& v);
    static ores::dq::messaging::dataset_preview_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_preview_request& v);
    static ores::dq::messaging::dataset_preview_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_preview_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_preview_response& v);
    static ores::dq::messaging::dataset_preview_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_preview_response& v);
    static ores::dq::messaging::dataset_preview_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
