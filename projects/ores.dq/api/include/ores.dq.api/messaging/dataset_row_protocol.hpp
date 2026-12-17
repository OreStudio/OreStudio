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
#ifndef ORES_DQ_API_MESSAGING_DATASET_ROW_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_DATASET_ROW_PROTOCOL_HPP

#include "ores.dq.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <span>
#include <string>
#include <string_view>
#include <tuple>

namespace ores::dq::messaging {

/**
 * @brief Asks for one staged row, by the identity a page read hands out.
 */
struct dataset_row_request {
    using response_type = struct dataset_row_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.dataset_row";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The dataset whose row to read.
     */
    std::string dataset_code;
    /**
     * @brief The table the row is staged in, as the contents read named it.
     */
    std::string table_name;
    /**
     * @brief The row's identity, as the contents read answered it.
     */
    std::string row_id;

    friend bool operator==(const dataset_row_request&, const dataset_row_request&) = default;
};

/**
 * @brief Corrects one staged row, stating why it changed.
 *
 * The answer is the row as it now stands, so a caller reads back what the store
 * wrote rather than what it asked for.
 */
struct dataset_row_update_request {
    using response_type = struct dataset_row_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.dataset_row_update";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The dataset whose row to correct.
     */
    std::string dataset_code;
    /**
     * @brief The table the row is staged in.
     */
    std::string table_name;
    /**
     * @brief The row's identity.
     */
    std::string row_id;
    /**
     * @brief The columns to change and their new values, as a JSON object.
     *
     * An image column travels as the image's code, because that is how the contents
     * read answers it and how a screen draws it.
     */
    std::string changes;
    /**
     * @brief The change reason the store's vocabulary holds for this correction.
     */
    std::string change_reason_code;
    /**
     * @brief The commentary the correction carries, which its reason may require.
     */
    std::string change_commentary;

    friend bool operator==(const dataset_row_update_request&,
                           const dataset_row_update_request&) = default;
};

/**
 * @brief Reports one staged row, or why it could not be read or written.
 */
struct dataset_row_response {
    /**
     * @brief Whether the row was read or written.
     */
    bool success = false;
    /**
     * @brief Why it could not be, when it could not.
     */
    std::string error_message;
    /**
     * @brief The table's own columns, as JSON: each one's name, type and kind.
     */
    std::string columns;
    /**
     * @brief The row as JSON: its values, its identity, its version, and the
     * provenance its last correction stamped.
     */
    std::string row;

    friend bool operator==(const dataset_row_response&, const dataset_row_response&) = default;
};

/**
 * @brief The members of dataset_row_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_row_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"dataset_code", &dataset_row_request::dataset_code},
        ::ores::utility::codec::field{"table_name", &dataset_row_request::table_name},
        ::ores::utility::codec::field{"row_id", &dataset_row_request::row_id},
    };
}

/**
 * @brief The members of dataset_row_update_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_row_update_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"dataset_code", &dataset_row_update_request::dataset_code},
        ::ores::utility::codec::field{"table_name", &dataset_row_update_request::table_name},
        ::ores::utility::codec::field{"row_id", &dataset_row_update_request::row_id},
        ::ores::utility::codec::field{"changes", &dataset_row_update_request::changes},
        ::ores::utility::codec::field{"change_reason_code",
                                      &dataset_row_update_request::change_reason_code},
        ::ores::utility::codec::field{"change_commentary",
                                      &dataset_row_update_request::change_commentary},
    };
}

/**
 * @brief The members of dataset_row_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_row_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &dataset_row_response::success},
        ::ores::utility::codec::field{"error_message", &dataset_row_response::error_message},
        ::ores::utility::codec::field{"columns", &dataset_row_response::columns},
        ::ores::utility::codec::field{"row", &dataset_row_response::row},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_row_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_row_request& v);
    static ores::dq::messaging::dataset_row_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_row_request& v);
    static ores::dq::messaging::dataset_row_request read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_row_update_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_row_update_request& v);
    static ores::dq::messaging::dataset_row_update_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_row_update_request& v);
    static ores::dq::messaging::dataset_row_update_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_row_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_row_response& v);
    static ores::dq::messaging::dataset_row_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_row_response& v);
    static ores::dq::messaging::dataset_row_response read_msgpack(std::span<const std::byte> data);
};
}


#endif
