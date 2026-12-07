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
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/build_message_repository.hpp"
#include "ores.marketdata.service/app/produced_object_reader.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <exception>

namespace ores::marketdata::service::app {

namespace {

auto& recorder_lg() {
    static auto instance =
        ores::logging::make_logger("ores.marketdata.service.app.build_message_recorder");
    return instance;
}

constexpr std::size_t uuid_text_size = 36;

/**
 * @brief The subject in the form the read of produced objects answers it.
 *
 * A caller names a curve or a surface by an id, in any case, and the read
 * answers the id as the store prints it. A pair is its own form.
 */
std::string subject_of(const std::string& named) {
    if (named.size() != uuid_text_size)
        return named;
    try {
        return boost::uuids::to_string(boost::uuids::string_generator{}(named));
    } catch (const std::exception&) {
        return named;
    }
}

void run(const ores::database::context& ctx, const std::string& sql) {
    ores::database::query_builder::execute_raw_command(
        ctx, sql, recorder_lg(), "Guarding the message of a build");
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

std::string to_stored(const data_ref& about) {
    if (about.kind.empty() || about.key.empty())
        return {};
    return about.kind + ":" + about.key;
}

data_ref data_ref_of(std::string_view stored) {
    const auto cut = stored.find(':');
    if (cut == std::string_view::npos || cut == 0 || cut + 1 == stored.size())
        return {};
    return {.kind = std::string(stored.substr(0, cut)), .key = std::string(stored.substr(cut + 1))};
}

data_ref about_of(const std::exception& fault) {
    const auto* refusal = dynamic_cast<const build_refusal*>(&fault);
    return refusal ? refusal->about : data_ref{};
}

std::optional<domain::build_message> build_message_of(const build_attempt& attempt,
                                                      const std::string& account) {
    if (attempt.party_id.is_nil() || attempt.subject_key.empty()) {
        ORES_LOG_SEV(recorder_lg(), debug)
            << "A build that names no party or no subject is not recorded: " << attempt.text;
        return std::nullopt;
    }

    domain::build_message out;
    out.id = boost::uuids::random_generator{}();
    out.party_id = attempt.party_id;
    out.kind_code = std::string(produced_kind_code(attempt.kind));
    out.subject_key = subject_of(attempt.subject_key);
    out.as_of = attempt.as_of;
    out.code = std::string(to_code(attempt.outcome));
    out.message = attempt.text;
    out.about = to_stored(attempt.about);
    out.modified_by = account;
    out.change_reason_code = "system.build_message";
    out.change_commentary = "A build that moved no set.";
    return out;
}

bool record_build_message(const ores::database::context& ctx, const domain::build_message& row) {
    // A statement the store refuses aborts the transaction it ran in. A
    // savepoint keeps the refusal to this write, so the act of the caller
    // still commits.
    const auto guarded = ctx.active_transaction() != nullptr;
    try {
        if (guarded)
            run(ctx, "savepoint build_message");
        ores::marketdata::repository::build_message_repository{}.write(ctx, row);
        if (guarded)
            run(ctx, "release savepoint build_message");
        return true;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(recorder_lg(), warn)
            << "The message of a build of " << row.subject_key << " was not recorded: " << e.what();
    }
    try {
        if (guarded)
            run(ctx, "rollback to savepoint build_message");
    } catch (const std::exception& e) {
        ORES_LOG_SEV(recorder_lg(), warn)
            << "The transaction of a build message was not restored: " << e.what();
    }
    return false;
}

void record_build_attempt(const ores::database::context& ctx, const build_attempt& attempt) {
    auto row = build_message_of(attempt, ores::service::messaging::delegated_actor(ctx));
    if (!row)
        return;
    row->performed_by = ctx.service_account();
    record_build_message(ctx, *row);
}

}
