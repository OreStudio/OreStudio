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
#include <exception>
#include <optional>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>

namespace ores::marketdata::service::app {

/**
 * @brief What an attempt that moved no set came to.
 *
 * The code names the step of the lifecycle and what the step did, so one word
 * states the step, the outcome and the severity: a refusal is an error and a
 * deferral is a warning.
 */
enum class build_outcome { raise_refused, apply_refused, apply_deferred };

/// The code an outcome is stored as, such as apply_refused.
ORES_MARKETDATA_SERVICE_EXPORT std::string_view to_code(build_outcome outcome);

/**
 * @brief The data a message is about, as a kind and a key.
 *
 * The kind is `curve`, with the id of the configuration of the curve as the
 * key, `fx_spot`, with the pair as the key, or `funding_curve`, with the
 * currency that has no funding curve as the key. A reference with no kind
 * names nothing.
 */
struct data_ref final {
    std::string kind;
    std::string key;

    friend bool operator==(const data_ref&, const data_ref&) = default;
};

/// The reference as the store keeps it, such as `fx_spot:EUR/USD`, or nothing.
ORES_MARKETDATA_SERVICE_EXPORT std::string to_stored(const data_ref& about);

/// The reference a stored text states, or one that names nothing.
ORES_MARKETDATA_SERVICE_EXPORT data_ref data_ref_of(std::string_view stored);

/**
 * @brief A refusal of a build that can name the data it is about.
 *
 * The step that finds an input missing knows which input it is. It states it
 * here, so the lifecycle records the reference with the text.
 */
struct build_refusal final : std::runtime_error {
    explicit build_refusal(const std::string& what, data_ref about_ = {})
        : std::runtime_error(what)
        , about(std::move(about_)) {}

    data_ref about;
};

/// The data a fault is about, when the fault is a refusal that names it.
ORES_MARKETDATA_SERVICE_EXPORT data_ref about_of(const std::exception& fault);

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
    build_outcome outcome{build_outcome::apply_refused};
    std::string text;
    data_ref about{};
};

/**
 * @brief The row an attempt is recorded as, or nothing when it names no party
 * or no subject.
 *
 * A refusal can come before the subject is resolved, and a session can act for
 * no party. Neither names an object a reader could find the message under.
 */
ORES_MARKETDATA_SERVICE_EXPORT std::optional<domain::build_message>
build_message_of(const build_attempt& attempt, const std::string& account);

/**
 * @brief Writes one message, and says whether the store took it.
 *
 * Inside a transaction the write runs under a savepoint, so a row the store
 * refuses leaves the transaction usable. It never throws.
 */
ORES_MARKETDATA_SERVICE_EXPORT bool record_build_message(const ores::database::context& ctx,
                                                         const domain::build_message& row);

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
