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
#include "ores.marketdata.service/app/build_message_recorder.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/build_message_repository.hpp"
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <exception>

namespace ores::marketdata::service::app {

namespace {

auto& recorder_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.service.app.build_message_recorder");
    return instance;
}

}

std::string_view to_code(build_outcome outcome) {
    switch (outcome) {
        case build_outcome::raise_refused:
            return "raise_refused";
        case build_outcome::apply_refused:
            return "apply_refused";
        case build_outcome::apply_deferred:
            return "apply_deferred";
    }
    return "apply_refused";
}

std::optional<domain::build_message> build_message_of(const build_attempt& attempt,
                                                      const std::string& account) {
    if (attempt.party_id.is_nil() || attempt.subject_key.empty())
        return std::nullopt;

    domain::build_message out;
    out.id = boost::uuids::random_generator{}();
    out.party_id = attempt.party_id;
    out.kind_code = std::string(produced_kind_code(attempt.kind));
    out.subject_key = attempt.subject_key;
    out.as_of = attempt.as_of;
    out.code = std::string(to_code(attempt.outcome));
    out.message = attempt.text;
    out.modified_by = account;
    out.change_reason_code = "system.build_message";
    out.change_commentary = "A build that moved no set.";
    return out;
}

void record_build_attempt(const ores::database::context& ctx, const build_attempt& attempt) {
    try {
        auto row = build_message_of(attempt, ores::service::messaging::delegated_actor(ctx));
        if (!row)
            return;
        row->performed_by = ctx.service_account();
        ores::marketdata::repository::build_message_repository{}.write(ctx, *row);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(recorder_lg(), warn)
            << "The message of a build of " << attempt.subject_key << " was not recorded: "
            << e.what();
    }
}

}
