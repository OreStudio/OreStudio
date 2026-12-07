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
#ifndef ORES_MARKETDATA_SERVICE_APP_BUILD_MESSAGE_RECORDER_HPP
#define ORES_MARKETDATA_SERVICE_APP_BUILD_MESSAGE_RECORDER_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/domain/build_message.hpp"
#include "ores.marketdata.service/app/derived_market_object_kind.hpp"
#include "ores.marketdata.service/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

inline constexpr std::string_view build_severity_error = "error";
inline constexpr std::string_view build_severity_warning = "warning";

inline constexpr std::string_view build_step_raise = "raise";
inline constexpr std::string_view build_step_apply = "apply";

inline constexpr std::string_view build_code_refused = "refused";
inline constexpr std::string_view build_code_deferred = "deferred";

/**
 * @brief An attempt to build a produced object that moved no set, and why.
 *
 * An attempt that publishes writes its set, and the set is its record. An
 * attempt that is refused or deferred writes nothing, so this is the only thing
 * that states it.
 */
struct build_attempt final {
    derived_kind kind{derived_kind::curve};
    boost::uuids::uuid party_id{};
    /// The subject as the caller named it, which the read of produced objects
    /// answers as the subject of the object.
    std::string subject_key;
    std::chrono::system_clock::time_point as_of{};
    std::string_view severity{build_severity_error};
    std::string_view step{build_step_apply};
    std::string_view code{build_code_refused};
    std::string text;
};

/**
 * @brief The row an attempt is recorded as, or nothing when it names no party
 * or no subject.
 *
 * A refusal can come before the subject is resolved, and a session can act for
 * no party. Neither names an object a reader could find the message under.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::optional<domain::build_message>
build_message_of(const build_attempt& attempt,
                 std::chrono::system_clock::time_point at,
                 const std::string& account);

/**
 * @brief Records an attempt that moved no set.
 *
 * It writes in the context it is given, so a caller inside a transaction keeps
 * the message with the act it belongs to. A message the store refuses is logged
 * and is never the caller's failure: telling why a build did not run must not
 * stop the next one.
 */
ORES_MARKETDATA_SERVICE_EXPORT void record_build_attempt(const ores::database::context& ctx,
                                                         const build_attempt& attempt);

}

#endif
