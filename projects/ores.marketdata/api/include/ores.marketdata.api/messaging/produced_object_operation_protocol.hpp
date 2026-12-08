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
#ifndef ORES_MARKETDATA_API_MESSAGING_PRODUCED_OBJECT_OPERATION_PROTOCOL_HPP
#define ORES_MARKETDATA_API_MESSAGING_PRODUCED_OBJECT_OPERATION_PROTOCOL_HPP

#include "ores.marketdata.api/export.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <chrono>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <vector>

namespace ores::marketdata::messaging {

/**
 * @brief The data a message of a build is about: a curve, a spot or a funding curve.
 */
struct produced_message_about {
    /**
     * @brief `curve`, `fx_spot` or `funding_curve`, or nothing when the message names no data.
     */
    std::string kind;
    /**
     * @brief The subject of the curve, the pair of the spot, or the currency with no funding curve.
     */
    std::string key;
    /**
     * @brief What a person calls the data, or nothing when the store no longer names it.
     */
    std::string name;
    /**
     * @brief The party the data is of.
     */
    std::string party_id;

    friend bool operator==(const produced_message_about&, const produced_message_about&) = default;
};

/**
 * @brief One message of the last attempt to build an object.
 */
struct produced_build_message {
    /**
     * @brief `error` for a build that was refused, `warning` for one that waits on an input.
     */
    std::string severity;
    /**
     * @brief The instant of the attempt.
     */
    std::chrono::system_clock::time_point at;
    /**
     * @brief The step of the lifecycle that said it: `raise` or `apply`.
     */
    std::string step;
    /**
     * @brief The stable name of the message: `refused` or `deferred`.
     */
    std::string code;
    /**
     * @brief The text a person reads.
     */
    std::string text;
    /**
     * @brief The data the message is about, which a screen links.
     */
    produced_message_about about;

    friend bool operator==(const produced_build_message&, const produced_build_message&) = default;
};

/**
 * @brief One thing a build measures of itself: a value against a limit, with a grade.
 */
struct produced_measure {
    /**
     * @brief The stable name of the measure, such as fit_error_worst.
     */
    std::string code;
    double value = 0.0;
    double limit = 0.0;
    /**
     * @brief Which side of its limit the value must stay on: `at_most` or `at_least`.
     */
    std::string sense;
    /**
     * @brief What the value counts or is measured in, such as volatility or pillars.
     */
    std::string unit;
    /**
     * @brief `green`, `amber` or `red`.
     */
    std::string grade;
    /**
     * @brief The points of the object the measure names. Empty for a green measure.
     */
    std::vector<std::string> where;
    /**
     * @brief The messages the measure is graded from. Only the measure of the last build
     * states any: the messages of the last attempt to build the object, when it came after
     * the set in use and moved no set.
     */
    std::vector<produced_build_message> messages;

    friend bool operator==(const produced_measure&, const produced_measure&) = default;
};

/**
 * @brief The series a set was written to. Both fields are empty for a kind that writes none.
 */
struct produced_series {
    std::string id;
    /**
     * @brief The address of the series.
     */
    std::string uri;
    /**
     * @brief The provider of the series, which tells apart the series of one address. Empty
     * where the read does not state it.
     */
    std::string provider;

    friend bool operator==(const produced_series&, const produced_series&) = default;
};

/**
 * @brief The name of another produced object, with what a screen needs to open it.
 */
struct produced_object_ref {
    std::string kind;
    std::string subject_id;
    std::string party_id;
    /**
     * @brief The name a person knows the object by. The subject where the object has no set
     * in use.
     */
    std::string name;
    /**
     * @brief Whether the object has a set in use. An input with none makes its readers red.
     */
    bool in_use = false;
    /**
     * @brief The series of the object, stated for a spot, whose page is the page of its series.
     */
    produced_series series;

    friend bool operator==(const produced_object_ref&, const produced_object_ref&) = default;
};

/**
 * @brief A fault an object takes from an object it reads, with where the fault arose.
 */
struct produced_inherited_issue {
    /**
     * @brief The object in which the fault arose, which is the one to repair.
     */
    produced_object_ref source;
    /**
     * @brief The measure of the source that is not green, or `not_built`.
     */
    std::string measure;
    std::string grade;
    /**
     * @brief The shortest path from the object to the source: it starts at the input the
     * object reads and ends at the source.
     */
    std::vector<produced_object_ref> chain;

    friend bool operator==(const produced_inherited_issue&,
                           const produced_inherited_issue&) = default;
};

/**
 * @brief One produced object in use, with the health of its build.
 */
struct produced_object {
    /**
     * @brief `curve`, `fx_forward`, `fx_vol_surface`, `ir_vol_surface` or `fx_spot`.
     */
    std::string kind;
    /**
     * @brief `fx` or `rates`.
     */
    std::string asset_class;
    /**
     * @brief The name a person knows the object by: the curve's or the blueprint's name, or the
     * pair of a forward ladder.
     */
    std::string name;
    /**
     * @brief What the object is a set of: a bootstrap configuration, a blueprint or a pair.
     */
    std::string subject_id;
    /**
     * @brief The publish record that put the set in use.
     */
    std::string publish_id;
    std::string party_id;
    /**
     * @brief The party's short code, for a row a person reads.
     */
    std::string party;
    /**
     * @brief The series the set was written to, so a screen links the stored data.
     */
    produced_series series;
    /**
     * @brief The instant the build read its inputs at.
     */
    std::chrono::system_clock::time_point as_of;
    /**
     * @brief The instant the set was put in use.
     */
    std::chrono::system_clock::time_point built_at;
    /**
     * @brief How far a person can trust the object: `green`, `amber` or `red`, the worse of
     * its own grade and of every issue it inherits. `none` when the build states no measure
     * and the object inherits nothing.
     */
    std::string health;
    /**
     * @brief The grade of the object's own build, from its measures. `none` when the build
     * states no measure.
     */
    std::string own_health;
    std::vector<produced_measure> measures;
    /**
     * @brief The produced objects the object reads.
     */
    std::vector<produced_object_ref> inputs;
    /**
     * @brief The faults the object takes from what it reads, at any depth.
     */
    std::vector<produced_inherited_issue> inherited;

    friend bool operator==(const produced_object&, const produced_object&) = default;
};

/**
 * @brief How many objects of one asset class and kind have one health.
 */
struct produced_health_count {
    std::string asset_class;
    std::string kind;
    std::string health;
    std::uint32_t count = 0;

    friend bool operator==(const produced_health_count&, const produced_health_count&) = default;
};

/**
 * @brief How many objects of one asset class state a measure, and how many are not green
 * on it.
 */
struct produced_measure_count {
    std::string code;
    std::string asset_class;
    std::uint32_t stated = 0;
    std::uint32_t not_green = 0;

    friend bool operator==(const produced_measure_count&, const produced_measure_count&) = default;
};

/**
 * @brief One input a party has no data for, and the objects that were never built for the
 * lack of it. Each such object is a failure and is among the produced objects too: the
 * party holds its blueprint. The lack names the one input behind them.
 */
struct produced_lack {
    /**
     * @brief What is missing: `fx_spot` for a spot that was never observed, `funding_curve` for a
     * currency with no funding curve.
     */
    std::string kind;
    /**
     * @brief The pair of the spot, or the currency of the funding curve.
     */
    std::string key;
    /**
     * @brief The kind of the objects the lack stops, such as fx_forward.
     */
    std::string object_kind;
    /**
     * @brief The asset class of those objects.
     */
    std::string asset_class;
    /**
     * @brief The party that lacks the input.
     */
    std::string party_id;
    /**
     * @brief The short code of the party.
     */
    std::string party;
    /**
     * @brief The names of the objects that were never built for the lack of the input, by name.
     */
    std::vector<std::string> objects;

    friend bool operator==(const produced_lack&, const produced_lack&) = default;
};

/**
 * @brief The produced objects in use that the filters select, the least healthy first.
 *
 * The total is the size of the whole filtered set and not of the page, so a
 * screen can page without a second read.
 */
struct list_produced_objects_request {
    using response_type = struct list_produced_objects_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.list_produced_objects";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The party whose objects are wanted. Empty asks across the parties the caller can
     * see.
     */
    std::string party_id = "";
    /**
     * @brief `fx` or `rates`. Empty asks for both.
     */
    std::string asset_class = "";
    /**
     * @brief One kind of object. Empty asks for every kind.
     */
    std::string kind = "";
    /**
     * @brief One health. Empty asks for every health.
     */
    std::string health = "";
    /**
     * @brief Text the name must hold, matched without case. Empty matches every object.
     */
    std::string search = "";
    std::uint32_t offset = 0;
    std::uint32_t limit = 50;

    friend bool operator==(const list_produced_objects_request&,
                           const list_produced_objects_request&) = default;
};

/**
 * @brief A page of produced objects, red first, then amber, then by name.
 */
struct list_produced_objects_response {
    std::vector<produced_object> objects;
    std::uint32_t total = 0;
    /**
     * @brief The objects by asset class, kind and health. The counts are of the set every
     * filter but the health selects, so a screen states each health beside the one it shows.
     */
    std::vector<produced_health_count> health_counts;
    /**
     * @brief Each measure by asset class, over the same set as the health counts: the objects
     * that state it and the ones not green on it.
     */
    std::vector<produced_measure_count> measure_counts;
    /**
     * @brief The inputs the parties have no data for, over the set the asset class, the kind and
     * the search select. The health and the page do not narrow them.
     */
    std::vector<produced_lack> lacks;
    bool success = false;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_produced_objects_response&,
                           const list_produced_objects_response&) = default;
};

/**
 * @brief One series the points of a derived series were made from.
 *
 * It is one step of the trace of a quote: a person who reads a derived quote
 * follows this to the page of the source, and from a derived source to its own
 * sources.
 */
struct series_source {
    std::string series_id;
    /**
     * @brief The address of the source series, which opens its page. Empty when the
     * caller cannot read the series.
     */
    std::string oresmd_uri;
    std::string provider_code;
    /**
     * @brief The method that makes the source: `OBSERVED` for a series that
     * arrives, and the name of the derivation for one that is made.
     */
    std::string derivation_kind;
    /**
     * @brief The count of the points of the derived series that read the source.
     */
    std::uint32_t points = 0;

    friend bool operator==(const series_source&, const series_source&) = default;
};

/**
 * @brief The series that the last set of points of one derived series was made
 * from, as its stored lineage names them.
 */
struct list_series_sources_request {
    using response_type = struct list_series_sources_response;
    static constexpr std::string_view nats_subject = "marketdata.v1.ops.list_series_sources";
    /**
     * @brief Whether the caller must have established a session first.
     *
     * An operation that produces the session cannot present one, so a client
     * reads this rather than assuming every call carries a token.
     */
    static constexpr bool requires_session = true;
    /**
     * @brief The address of the derived series. Each party holds its own series of
     * one address, and the read answers for the parties the caller can see.
     */
    std::string oresmd_uri;

    friend bool operator==(const list_series_sources_request&,
                           const list_series_sources_request&) = default;
};

/**
 * @brief The sources of a series. A series that arrives has none: it is where
 * the trace ends in the store.
 */
struct list_series_sources_response {
    std::vector<series_source> sources;
    /**
     * @brief The instant of the set of points the sources are read for: the last
     * one the lineage holds. None when the series has no lineage.
     */
    std::optional<std::chrono::system_clock::time_point> as_of;
    bool success = false;
    /**
     * @brief The reason a read was refused. Empty on success.
     */
    std::string message;

    friend bool operator==(const list_series_sources_response&,
                           const list_series_sources_response&) = default;
};

/**
 * @brief The members of produced_message_about, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_message_about>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &produced_message_about::kind},
        ::ores::utility::codec::field{"key", &produced_message_about::key},
        ::ores::utility::codec::field{"name", &produced_message_about::name},
        ::ores::utility::codec::field{"party_id", &produced_message_about::party_id},
    };
}

/**
 * @brief The members of produced_build_message, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_build_message>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"severity", &produced_build_message::severity},
        ::ores::utility::codec::field{"at", &produced_build_message::at},
        ::ores::utility::codec::field{"step", &produced_build_message::step},
        ::ores::utility::codec::field{"code", &produced_build_message::code},
        ::ores::utility::codec::field{"text", &produced_build_message::text},
        ::ores::utility::codec::field{"about", &produced_build_message::about},
    };
}

/**
 * @brief The members of produced_measure, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_measure>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"code", &produced_measure::code},
        ::ores::utility::codec::field{"value", &produced_measure::value},
        ::ores::utility::codec::field{"limit", &produced_measure::limit},
        ::ores::utility::codec::field{"sense", &produced_measure::sense},
        ::ores::utility::codec::field{"unit", &produced_measure::unit},
        ::ores::utility::codec::field{"grade", &produced_measure::grade},
        ::ores::utility::codec::field{"where", &produced_measure::where},
        ::ores::utility::codec::field{"messages", &produced_measure::messages},
    };
}

/**
 * @brief The members of produced_series, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_series>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"id", &produced_series::id},
        ::ores::utility::codec::field{"uri", &produced_series::uri},
        ::ores::utility::codec::field{"provider", &produced_series::provider},
    };
}

/**
 * @brief The members of produced_object_ref, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_object_ref>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &produced_object_ref::kind},
        ::ores::utility::codec::field{"subject_id", &produced_object_ref::subject_id},
        ::ores::utility::codec::field{"party_id", &produced_object_ref::party_id},
        ::ores::utility::codec::field{"name", &produced_object_ref::name},
        ::ores::utility::codec::field{"in_use", &produced_object_ref::in_use},
        ::ores::utility::codec::field{"series", &produced_object_ref::series},
    };
}

/**
 * @brief The members of produced_inherited_issue, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_inherited_issue>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"source", &produced_inherited_issue::source},
        ::ores::utility::codec::field{"measure", &produced_inherited_issue::measure},
        ::ores::utility::codec::field{"grade", &produced_inherited_issue::grade},
        ::ores::utility::codec::field{"chain", &produced_inherited_issue::chain},
    };
}

/**
 * @brief The members of produced_object, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_object>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &produced_object::kind},
        ::ores::utility::codec::field{"asset_class", &produced_object::asset_class},
        ::ores::utility::codec::field{"name", &produced_object::name},
        ::ores::utility::codec::field{"subject_id", &produced_object::subject_id},
        ::ores::utility::codec::field{"publish_id", &produced_object::publish_id},
        ::ores::utility::codec::field{"party_id", &produced_object::party_id},
        ::ores::utility::codec::field{"party", &produced_object::party},
        ::ores::utility::codec::field{"series", &produced_object::series},
        ::ores::utility::codec::field{"as_of", &produced_object::as_of},
        ::ores::utility::codec::field{"built_at", &produced_object::built_at},
        ::ores::utility::codec::field{"health", &produced_object::health},
        ::ores::utility::codec::field{"own_health", &produced_object::own_health},
        ::ores::utility::codec::field{"measures", &produced_object::measures},
        ::ores::utility::codec::field{"inputs", &produced_object::inputs},
        ::ores::utility::codec::field{"inherited", &produced_object::inherited},
    };
}

/**
 * @brief The members of produced_health_count, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_health_count>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"asset_class", &produced_health_count::asset_class},
        ::ores::utility::codec::field{"kind", &produced_health_count::kind},
        ::ores::utility::codec::field{"health", &produced_health_count::health},
        ::ores::utility::codec::field{"count", &produced_health_count::count},
    };
}

/**
 * @brief The members of produced_measure_count, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_measure_count>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"code", &produced_measure_count::code},
        ::ores::utility::codec::field{"asset_class", &produced_measure_count::asset_class},
        ::ores::utility::codec::field{"stated", &produced_measure_count::stated},
        ::ores::utility::codec::field{"not_green", &produced_measure_count::not_green},
    };
}

/**
 * @brief The members of produced_lack, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<produced_lack>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"kind", &produced_lack::kind},
        ::ores::utility::codec::field{"key", &produced_lack::key},
        ::ores::utility::codec::field{"object_kind", &produced_lack::object_kind},
        ::ores::utility::codec::field{"asset_class", &produced_lack::asset_class},
        ::ores::utility::codec::field{"party_id", &produced_lack::party_id},
        ::ores::utility::codec::field{"party", &produced_lack::party},
        ::ores::utility::codec::field{"objects", &produced_lack::objects},
    };
}

/**
 * @brief The members of list_produced_objects_request, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_produced_objects_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"party_id", &list_produced_objects_request::party_id},
        ::ores::utility::codec::field{"asset_class", &list_produced_objects_request::asset_class},
        ::ores::utility::codec::field{"kind", &list_produced_objects_request::kind},
        ::ores::utility::codec::field{"health", &list_produced_objects_request::health},
        ::ores::utility::codec::field{"search", &list_produced_objects_request::search},
        ::ores::utility::codec::field{"offset", &list_produced_objects_request::offset},
        ::ores::utility::codec::field{"limit", &list_produced_objects_request::limit},
    };
}

/**
 * @brief The members of list_produced_objects_response, named as the wire names them and in the
 * order the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_produced_objects_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"objects", &list_produced_objects_response::objects},
        ::ores::utility::codec::field{"total", &list_produced_objects_response::total},
        ::ores::utility::codec::field{"health_counts",
                                      &list_produced_objects_response::health_counts},
        ::ores::utility::codec::field{"measure_counts",
                                      &list_produced_objects_response::measure_counts},
        ::ores::utility::codec::field{"lacks", &list_produced_objects_response::lacks},
        ::ores::utility::codec::field{"success", &list_produced_objects_response::success},
        ::ores::utility::codec::field{"message", &list_produced_objects_response::message},
    };
}

/**
 * @brief The members of series_source, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<series_source>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"series_id", &series_source::series_id},
        ::ores::utility::codec::field{"oresmd_uri", &series_source::oresmd_uri},
        ::ores::utility::codec::field{"provider_code", &series_source::provider_code},
        ::ores::utility::codec::field{"derivation_kind", &series_source::derivation_kind},
        ::ores::utility::codec::field{"points", &series_source::points},
    };
}

/**
 * @brief The members of list_series_sources_request, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_series_sources_request>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"oresmd_uri", &list_series_sources_request::oresmd_uri},
    };
}

/**
 * @brief The members of list_series_sources_response, named as the wire names them and in the order
 * the type declares them.
 *
 * This is the one statement of the message's shape. The carriers find it by
 * argument-dependent lookup, so no caller passes a list, and a message that
 * holds another message or a domain type encodes it as its own object.
 */
[[nodiscard]] constexpr auto wire_fields(std::type_identity<list_series_sources_response>) {
    return ::ores::utility::codec::field_list{
        ::ores::utility::codec::field{"sources", &list_series_sources_response::sources},
        ::ores::utility::codec::field{"as_of", &list_series_sources_response::as_of},
        ::ores::utility::codec::field{"success", &list_series_sources_response::success},
        ::ores::utility::codec::field{"message", &list_series_sources_response::message},
    };
}

}
namespace ores::utility::codec {

template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_message_about> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_message_about& v);
    static ores::marketdata::messaging::produced_message_about read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_message_about& v);
    static ores::marketdata::messaging::produced_message_about
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_build_message> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_build_message& v);
    static ores::marketdata::messaging::produced_build_message read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_build_message& v);
    static ores::marketdata::messaging::produced_build_message
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_measure> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_measure& v);
    static ores::marketdata::messaging::produced_measure read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_measure& v);
    static ores::marketdata::messaging::produced_measure
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_series> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_series& v);
    static ores::marketdata::messaging::produced_series read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_series& v);
    static ores::marketdata::messaging::produced_series
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_object_ref> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_object_ref& v);
    static ores::marketdata::messaging::produced_object_ref read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_object_ref& v);
    static ores::marketdata::messaging::produced_object_ref
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::produced_inherited_issue> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_inherited_issue& v);
    static ores::marketdata::messaging::produced_inherited_issue read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::produced_inherited_issue& v);
    static ores::marketdata::messaging::produced_inherited_issue
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_object> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_object& v);
    static ores::marketdata::messaging::produced_object read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_object& v);
    static ores::marketdata::messaging::produced_object
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_health_count> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_health_count& v);
    static ores::marketdata::messaging::produced_health_count read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_health_count& v);
    static ores::marketdata::messaging::produced_health_count
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_measure_count> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_measure_count& v);
    static ores::marketdata::messaging::produced_measure_count read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_measure_count& v);
    static ores::marketdata::messaging::produced_measure_count
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::produced_lack> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::produced_lack& v);
    static ores::marketdata::messaging::produced_lack read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::produced_lack& v);
    static ores::marketdata::messaging::produced_lack read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_produced_objects_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_produced_objects_request& v);
    static ores::marketdata::messaging::list_produced_objects_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_produced_objects_request& v);
    static ores::marketdata::messaging::list_produced_objects_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_produced_objects_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_produced_objects_response& v);
    static ores::marketdata::messaging::list_produced_objects_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_produced_objects_response& v);
    static ores::marketdata::messaging::list_produced_objects_response
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT wire_traits<ores::marketdata::messaging::series_source> {
    static constexpr bool is_generated = true;

    static std::string write_json(const ores::marketdata::messaging::series_source& v);
    static ores::marketdata::messaging::series_source read_json(std::string_view text);
    static std::string write_msgpack(const ores::marketdata::messaging::series_source& v);
    static ores::marketdata::messaging::series_source read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_series_sources_request> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_series_sources_request& v);
    static ores::marketdata::messaging::list_series_sources_request
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_series_sources_request& v);
    static ores::marketdata::messaging::list_series_sources_request
    read_msgpack(std::span<const std::byte> data);
};
template <>
struct ORES_MARKETDATA_API_EXPORT
    wire_traits<ores::marketdata::messaging::list_series_sources_response> {
    static constexpr bool is_generated = true;

    static std::string
    write_json(const ores::marketdata::messaging::list_series_sources_response& v);
    static ores::marketdata::messaging::list_series_sources_response
    read_json(std::string_view text);
    static std::string
    write_msgpack(const ores::marketdata::messaging::list_series_sources_response& v);
    static ores::marketdata::messaging::list_series_sources_response
    read_msgpack(std::span<const std::byte> data);
};
}


#endif
