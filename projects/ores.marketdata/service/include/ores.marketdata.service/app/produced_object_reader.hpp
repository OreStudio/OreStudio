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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 */
#ifndef ORES_MARKETDATA_SERVICE_APP_PRODUCED_OBJECT_READER_HPP
#define ORES_MARKETDATA_SERVICE_APP_PRODUCED_OBJECT_READER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/produced_object_operation_protocol.hpp"
#include "ores.marketdata.service/app/build_health.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/export.hpp"
#include <chrono>
#include <span>
#include <string>
#include <vector>

namespace ores::marketdata::service::app {

/**
 * @brief What the store states of one set in use, before it is graded.
 *
 * The four kinds answer through one shape, so the grading and the paging are
 * written once. The fit facts are the calibration's own JSON for a surface and
 * the stored pillars for a curve, and are empty for a kind whose build states
 * no measure.
 */
struct produced_object_facts final {
    /// A produced object of the same party that the object reads.
    struct input final {
        derived_kind kind{derived_kind::curve};
        std::string subject_id;
    };

    derived_kind kind{derived_kind::curve};
    std::string name;
    std::string subject_id;
    std::string publish_id;
    std::string party_id;
    messaging::produced_series series;
    std::chrono::system_clock::time_point as_of;
    std::chrono::system_clock::time_point built_at;
    bool converged = false;
    double max_error{};
    std::string fits;
    std::string violations;
    std::string missing;
    std::vector<input> inputs;
    /// The series of each spot the set read. Only a forward ladder states any.
    std::vector<std::string> spot_series;
    /// The messages of the last attempt to build the object, when that attempt
    /// came after the set in use and moved no set.
    std::vector<messaging::produced_build_message> messages;
};

/**
 * @brief What the store states of one spot a forward ladder in use read.
 *
 * A spot is observed and not built, so it has no publish. It is one series of
 * one party: the series the ladder read the pair from.
 */
struct produced_spot_facts final {
    std::string pair_code;
    std::string party_id;
    messaging::produced_series series;
    /// The newest observations of the series, the newest first.
    std::vector<spot_tick> ticks;
};

/// The word a spot is named by on the wire. A spot is no kind of the
/// lifecycle, because no publish puts it in use.
inline constexpr std::string_view spot_kind_code = "fx_spot";

/// The most observations of a spot one read grades.
inline constexpr std::size_t spot_window = 60;

/**
 * @brief One spot as the wire states it, with the health of its observations.
 *
 * The subject is the series, and the name is the pair. The object states no
 * publish. It is at the instant of its latest observation.
 *
 * @param now The instant the age of the latest observation is measured at.
 */
ORES_MARKETDATA_SERVICE_EXPORT messaging::produced_object
produced_spot_of(const produced_spot_facts& facts, std::chrono::system_clock::time_point now);

/// The measure an object states when its last build moved no set.
inline constexpr std::string_view last_build_measure = "last_build";

/**
 * @brief The word a kind is named by on the wire.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::string_view produced_kind_code(derived_kind kind);

/**
 * @brief The asset class a kind belongs to: fx or rates.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::string_view produced_asset_class(derived_kind kind);

/**
 * @brief One set in use as the wire states it, with the health of its build.
 *
 * A surface is graded from its calibration, and a curve from the pillars its
 * publish stored. A forward ladder states no measure, and so does a curve
 * whose publish stored no pillar: both answer the health none. Facts that
 * cannot be read make the object red: a build whose record is not legible is
 * not one to trust.
 */
/// A message of an attempt as the store holds it: with the market instant the
/// attempt built at.
struct recorded_build_message final {
    messaging::produced_build_message message;
    std::chrono::system_clock::time_point as_of;
};

/**
 * @brief The last attempt to build one subject of a party that moved no set.
 */
struct last_attempt final {
    derived_kind kind{derived_kind::curve};
    std::string party_id;
    std::string subject_id;
    /// What the subject is called, or its subject where the store names none.
    std::string name;
    std::vector<recorded_build_message> messages;
};

/**
 * @brief The facts of an object that has no set in use, from its last attempt.
 *
 * Every build of the object was refused or deferred, so it has no publish and
 * no instant of a build. It is at the market instant its last attempt asked
 * for, and it states every message of that attempt.
 */
ORES_MARKETDATA_SERVICE_EXPORT produced_object_facts never_built_of(const last_attempt& attempt);

/**
 * @brief Whether an attempt moved no set only because an input is missing.
 *
 * Every message of the attempt names a spot that was never observed or a
 * currency with no funding curve. The object is still a failure: the party
 * holds its blueprint, so the party wants the object and has no data for it.
 * Such an attempt is told apart so a reader sees the one missing input behind
 * many objects. A party that does not want an object holds no blueprint of it.
 *
 * The rule reads the kind of the reference alone. It holds because a step
 * states one of these two kinds only for an input that is missing. A step
 * that finds such an input stale or wrong must not state them.
 */
ORES_MARKETDATA_SERVICE_EXPORT bool lacks_setup(const last_attempt& attempt);

/**
 * @brief The inputs the parties are not set up with, each with the objects it
 * stops, over the set the asset class, the kind and the search of the request
 * select.
 *
 * The attempts are those lacks_setup holds for. One lack is one input of one
 * party for one kind of object, and it names every object that was never built
 * for the lack of it. The search reads the name of an object and the key of
 * the input, one message at a time, so an attempt that lacks two inputs can
 * be listed under the one the search finds.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<messaging::produced_lack>
lacks_of(std::span<const last_attempt> not_set_up,
         const messaging::list_produced_objects_request& request);

/**
 * @brief The messages of an object's last attempt that are still about it.
 *
 * An attempt before the set in use was followed by a build that published, so
 * its messages are not about the set a reader sees. An attempt at an older
 * market instant than the set in use asked for a set the object has passed.
 * Only an attempt after the set in use, at its market instant or a later one,
 * is kept.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<messaging::produced_build_message>
messages_after(std::span<const recorded_build_message> attempt_messages,
               std::chrono::system_clock::time_point built_at,
               std::chrono::system_clock::time_point as_of);

ORES_MARKETDATA_SERVICE_EXPORT messaging::produced_object
produced_object_of(const produced_object_facts& facts);

/**
 * @brief Every set in use as the wire states it, with what it inherits.
 *
 * Each object is graded on its own measures, and then takes the faults of the
 * produced objects it reads, at any depth, each with the object in which the
 * fault arose. An input names the subject of the same party, and not the
 * publish the object was built from, so an object reads the set of its input
 * that is in use now. An input with no set in use is a red source.
 *
 * An input of a kind the caller may not read is left out: the caller is told
 * nothing of it, and it is not read as an input that was not built.
 *
 * Where two sets in use state one subject and party, both are answered. Each
 * keeps the grade of its own measures. The first states the inputs of both,
 * and is the one an object that reads the subject inherits from.
 *
 * The spots are answered with the sets, and a forward ladder inherits from
 * each spot given that it read. A spot the ladder read that is not given is
 * left out, as an input the caller may not read is.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::vector<messaging::produced_object>
produced_objects_of(std::span<const produced_object_facts> facts,
                    std::span<const derived_kind> readable_kinds,
                    std::span<const messaging::produced_object> spots = {});

/**
 * @brief The page a request asks for, of objects already read and graded.
 *
 * The answer also counts the objects by asset class, kind and health, and each
 * measure by asset class. The counts are of the set every filter but the
 * health selects.
 *
 * The objects are filtered by asset class, kind, health and name, ordered red
 * first, then amber, then none, then green, and by name, party and publish
 * within a health, so two reads page alike. The total is the size of the
 * filtered set. A page holds at most 500 objects.
 */
ORES_MARKETDATA_SERVICE_EXPORT messaging::list_produced_objects_response
page_of_produced_objects(std::vector<messaging::produced_object> objects,
                         const messaging::list_produced_objects_request& request);

/**
 * @brief The produced objects in use that a request selects, and the objects
 * that were never built.
 *
 * An object with messages of a build and no set in use is answered too, with
 * no publish, so a reader sees what the party asked for and did not get.
 *
 * Only the kinds the caller may read are read. Every such kind is read whatever
 * the request filters, because an object of one kind inherits from an object
 * of another. The health is derived here and is not stored, so the filters and
 * the order are applied after the read, on every set in use of the tenant. A
 * kind with more sets in use than one read grades is refused by a throw, and
 * never answered in part.
 *
 * The spots are those the forward ladders in use read, so they are read only
 * for a caller that may read the ladders and the series. Each is graded on its
 * newest observations, whoever the party is: the ladder of the party read the
 * series, so the party is entitled to it.
 *
 * @param spots_readable Whether the caller may read market series.
 */
ORES_MARKETDATA_SERVICE_EXPORT messaging::list_produced_objects_response
list_produced_objects(const ores::database::context& ctx,
                      const messaging::list_produced_objects_request& request,
                      std::span<const derived_kind> readable_kinds,
                      bool spots_readable = false);

}

#endif
