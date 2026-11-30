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
#include "ores.marketdata.service/app/publication_refusals.hpp"
#include "ores.platform/time/datetime.hpp"

namespace ores::marketdata::service::app {

using ores::platform::time::datetime;

std::string publication_refusals::candidate_named(std::string_view what,
                                                  const std::string& subject_name,
                                                  std::chrono::system_clock::time_point as_of) {
    return std::string(what) + " of " + subject_name + " as of " + datetime::to_iso8601_utc(as_of);
}

std::string publication_refusals::candidate_named(std::string_view what,
                                                  const publication_subject& subject) {
    return candidate_named(what, subject.subject_name, subject.as_of);
}

std::string publication_refusals::another_party(const std::string& candidate) {
    return "The " + candidate +
           " belongs to another party, and only a person acting for that party publishes it.";
}

std::string publication_refusals::no_candidate(const std::string& candidate) {
    return "There is no candidate to decide: the " + candidate +
           " does not exist. Compute it first.";
}

std::string publication_refusals::blocking_check(const std::string& candidate,
                                                 const std::string& why) {
    return "The " + candidate + " failed a blocking check, so no rule may publish it: " + why;
}

std::string publication_refusals::second_open_request(const std::string& candidate,
                                                      const std::string& request_id,
                                                      const std::string& state_code) {
    return "Request " + request_id + " already asks to publish the " + candidate + ", and it is " +
           state_code + ".";
}

}
