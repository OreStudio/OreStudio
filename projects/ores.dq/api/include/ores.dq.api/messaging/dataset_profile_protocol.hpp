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
#ifndef ORES_DQ_API_MESSAGING_DATASET_PROFILE_PROTOCOL_HPP
#define ORES_DQ_API_MESSAGING_DATASET_PROFILE_PROTOCOL_HPP

#include "ores.dq.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <cstddef>
#include <cstdint>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::dq::messaging {

/**
 * @brief Asks for one dataset's row and the methodology it was produced under.
 */
struct dataset_profile_request {
    using response_type = struct dataset_profile_response;
    static constexpr std::string_view nats_subject = "dq.v1.ops.dataset_profile";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The dataset whose profile to read.
     */
    std::string dataset_code;

    friend bool operator==(const dataset_profile_request&,
                           const dataset_profile_request&) = default;
};

/**
 * @brief What the dataset is: its own row, less the parts another group answers.
 */
struct dataset_record {
    /**
     * @brief The dataset's code, as the request named it.
     */
    std::string code;
    /**
     * @brief The dataset's display name.
     */
    std::string name;
    /**
     * @brief What the dataset holds.
     */
    std::string description;
    /**
     * @brief Why the business holds this dataset.
     */
    std::string business_context;
    /**
     * @brief The domain the dataset's subject area sits in.
     */
    std::string domain_name;
    /**
     * @brief The subject area the dataset belongs to.
     */
    std::string subject_area_name;
    /**
     * @brief The catalog the dataset belongs to, or empty when it belongs to none.
     */
    std::string catalog_name;

    friend bool operator==(const dataset_record&, const dataset_record&) = default;
};

/**
 * @brief How the dataset is classified, as the three codes its row states.
 *
 * The codes and not their labels: the label catalogue owns the words and the
 * colours, and it is read once for every badge a deployment paints, so a copy of
 * it here would be a vocabulary with two sources.
 */
struct dataset_classification {
    /**
     * @brief The origin dimension's code: where the rows come from.
     */
    std::string origin_code;
    /**
     * @brief The nature dimension's code: how the values are arrived at.
     */
    std::string nature_code;
    /**
     * @brief The treatment dimension's code: what was done to them.
     */
    std::string treatment_code;

    friend bool operator==(const dataset_classification&, const dataset_classification&) = default;
};

/**
 * @brief Where the row came from, and what the deployment may do with it.
 */
struct dataset_provenance {
    /**
     * @brief The system the rows were read from.
     */
    std::string source_system;
    /**
     * @brief What the deployment may do with the rows, or empty when that is unstated.
     */
    std::string license;
    /**
     * @brief The coding scheme the dataset's codes come from, or empty when they come from none.
     */
    std::string coding_scheme;
    /**
     * @brief The code of the dataset this one is derived from, or empty when it is derived from
     * none.
     */
    std::string upstream_dataset_code;
    /**
     * @brief How many derivations away from a source the dataset sits.
     */
    int lineage_depth = 0;
    /**
     * @brief The date the rows state, not the date they reached the store.
     */
    std::string as_of_date;
    /**
     * @brief When the rows reached the store.
     */
    std::string ingestion_timestamp;

    friend bool operator==(const dataset_provenance&, const dataset_provenance&) = default;
};

/**
 * @brief Who recorded the row, when, and why, as every record page ends.
 */
struct dataset_audit {
    /**
     * @brief The version of the dataset's row.
     */
    int version = 0;
    /**
     * @brief Who last changed the row.
     */
    std::string modified_by;
    /**
     * @brief When the row was recorded: the start of the version it carries.
     */
    std::string recorded_at;
    /**
     * @brief The reason the row was last changed.
     */
    std::string change_reason_code;
    /**
     * @brief What the person changing it said about the change.
     */
    std::string change_commentary;

    friend bool operator==(const dataset_audit&, const dataset_audit&) = default;
};

/**
 * @brief The methodology a dataset's values are derived under.
 *
 * A methodology is a record and not a note: its logic is written down somewhere
 * and its implementation is described in steps, so a reader can tell how a value
 * was produced and not only that something produced it.
 */
struct dataset_methodology {
    /**
     * @brief The methodology's id, or empty when the dataset names none.
     */
    std::string id;
    /**
     * @brief The methodology's name.
     */
    std::string name;
    /**
     * @brief The version of the methodology a value was produced under.
     */
    int version = 0;
    /**
     * @brief What the methodology does, in prose.
     */
    std::string description;
    /**
     * @brief Where the logic is written down, when it is written down somewhere.
     */
    std::string logic_reference;
    /**
     * @brief How the values are arrived at, as the steps the methodology states.
     *
     * The steps are one text and not a list, because a step is a heading followed by
     * the prose under it. A screen that numbered them would have to decide where one
     * ends, so it reads the text as written.
     */
    std::string implementation_details;

    friend bool operator==(const dataset_methodology&, const dataset_methodology&) = default;
};

/**
 * @brief Reports the dataset's own row and the methodology it names.
 */
struct dataset_profile_response {
    /**
     * @brief Whether the profile was read.
     */
    bool success = false;
    /**
     * @brief Why it could not be read, when it could not.
     */
    std::string error_message;
    /**
     * @brief What the dataset is.
     */
    dataset_record record;
    /**
     * @brief How it is classified.
     */
    dataset_classification classification;
    /**
     * @brief Where it came from.
     */
    dataset_provenance provenance;
    /**
     * @brief Who recorded it, when, and why.
     */
    dataset_audit audit;
    /**
     * @brief The methodology the dataset names, or the empty one when it names none.
     */
    dataset_methodology methodology;

    friend bool operator==(const dataset_profile_response&,
                           const dataset_profile_response&) = default;
};

/**
 * @brief The members of dataset_profile_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_profile_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"dataset_code", &dataset_profile_request::dataset_code},
    };
}

/**
 * @brief The members of dataset_record, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_record>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"code", &dataset_record::code},
        ::ores::utility::codec::field{"name", &dataset_record::name},
        ::ores::utility::codec::field{"description", &dataset_record::description},
        ::ores::utility::codec::field{"business_context", &dataset_record::business_context},
        ::ores::utility::codec::field{"domain_name", &dataset_record::domain_name},
        ::ores::utility::codec::field{"subject_area_name", &dataset_record::subject_area_name},
        ::ores::utility::codec::field{"catalog_name", &dataset_record::catalog_name},
    };
}

/**
 * @brief The members of dataset_classification, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_classification>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"origin_code", &dataset_classification::origin_code},
        ::ores::utility::codec::field{"nature_code", &dataset_classification::nature_code},
        ::ores::utility::codec::field{"treatment_code", &dataset_classification::treatment_code},
    };
}

/**
 * @brief The members of dataset_provenance, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_provenance>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"source_system", &dataset_provenance::source_system},
        ::ores::utility::codec::field{"license", &dataset_provenance::license},
        ::ores::utility::codec::field{"coding_scheme", &dataset_provenance::coding_scheme},
        ::ores::utility::codec::field{"upstream_dataset_code",
                                      &dataset_provenance::upstream_dataset_code},
        ::ores::utility::codec::field{"lineage_depth", &dataset_provenance::lineage_depth},
        ::ores::utility::codec::field{"as_of_date", &dataset_provenance::as_of_date},
        ::ores::utility::codec::field{"ingestion_timestamp",
                                      &dataset_provenance::ingestion_timestamp},
    };
}

/**
 * @brief The members of dataset_audit, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_audit>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"version", &dataset_audit::version},
        ::ores::utility::codec::field{"modified_by", &dataset_audit::modified_by},
        ::ores::utility::codec::field{"recorded_at", &dataset_audit::recorded_at},
        ::ores::utility::codec::field{"change_reason_code", &dataset_audit::change_reason_code},
        ::ores::utility::codec::field{"change_commentary", &dataset_audit::change_commentary},
    };
}

/**
 * @brief The members of dataset_methodology, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_methodology>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &dataset_methodology::id},
        ::ores::utility::codec::field{"name", &dataset_methodology::name},
        ::ores::utility::codec::field{"version", &dataset_methodology::version},
        ::ores::utility::codec::field{"description", &dataset_methodology::description},
        ::ores::utility::codec::field{"logic_reference", &dataset_methodology::logic_reference},
        ::ores::utility::codec::field{"implementation_details",
                                      &dataset_methodology::implementation_details},
    };
}

/**
 * @brief The members of dataset_profile_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<dataset_profile_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"success", &dataset_profile_response::success},
        ::ores::utility::codec::field{"error_message", &dataset_profile_response::error_message},
        ::ores::utility::codec::field{"record", &dataset_profile_response::record},
        ::ores::utility::codec::field{"classification", &dataset_profile_response::classification},
        ::ores::utility::codec::field{"provenance", &dataset_profile_response::provenance},
        ::ores::utility::codec::field{"audit", &dataset_profile_response::audit},
        ::ores::utility::codec::field{"methodology", &dataset_profile_response::methodology},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_profile_request> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_profile_request& v);
    static ores::dq::messaging::dataset_profile_request read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_profile_request& v);
    static ores::dq::messaging::dataset_profile_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_record> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_record& v);
    static ores::dq::messaging::dataset_record read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_record& v);
    static ores::dq::messaging::dataset_record read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_classification> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_classification& v);
    static ores::dq::messaging::dataset_classification read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_classification& v);
    static ores::dq::messaging::dataset_classification
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_provenance> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_provenance& v);
    static ores::dq::messaging::dataset_provenance read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_provenance& v);
    static ores::dq::messaging::dataset_provenance read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_audit> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_audit& v);
    static ores::dq::messaging::dataset_audit read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_audit& v);
    static ores::dq::messaging::dataset_audit read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_methodology> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_methodology& v);
    static ores::dq::messaging::dataset_methodology read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_methodology& v);
    static ores::dq::messaging::dataset_methodology read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_DQ_API_EXPORT wire_traits<ores::dq::messaging::dataset_profile_response> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::dq::messaging::dataset_profile_response& v);
    static ores::dq::messaging::dataset_profile_response read_json(std::string_view text);
    static std::string write_msgpack(const ores::dq::messaging::dataset_profile_response& v);
    static ores::dq::messaging::dataset_profile_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
