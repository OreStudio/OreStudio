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
#include "ores.marketdata.service/app/set_withdrawal.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.core/repository/fx_forward_publish_repository.hpp"
#include "ores.marketdata.core/repository/fx_vol_surface_publish_repository.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include <chrono>
#include <stdexcept>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace {

[[nodiscard]] auto& set_withdrawal_lg() {
    static auto instance = make_logger("ores.marketdata.service.set_withdrawal");
    return instance;
}

[[nodiscard]] std::string instant_of(const std::chrono::system_clock::time_point& at) {
    return ores::platform::time::datetime::to_iso8601_utc(at);
}

}

set_withdrawal_result withdraw_set(const ores::database::context& ctx,
                                   set_kind kind,
                                   const std::string& publish_id,
                                   const std::string& reason_code,
                                   const std::string& comment,
                                   const std::string& approval_request_id) {
    set_withdrawal_result result;
    result.publish_id = publish_id;

    if (publish_id.empty()) {
        result.message = "Name the published set to end, so the act ends one set and not any.";
        return result;
    }
    if (reason_code.empty()) {
        result.message = "Say why the set leaves use, so the record keeps a reason against the act.";
        return result;
    }

    const auto actor = ores::service::messaging::delegated_actor(ctx);
    const auto reason = std::string(withdrawal_reason_of(kind));
    const auto comment_of = [&] {
        std::string text = comment.empty() ? "Withdrawn by " + actor : comment;
        if (!approval_request_id.empty())
            text += " (request " + approval_request_id + ")";
        return text;
    };

    const auto now = std::chrono::floor<std::chrono::seconds>(std::chrono::system_clock::now());

    if (kind == set_kind::surface) {
        ores::marketdata::repository::fx_vol_surface_publish_repository repo;
        const auto stored = repo.read_latest(ctx, publish_id);
        if (stored.empty()) {
            result.message = "No published surface has the id " + publish_id + ".";
            return result;
        }
        auto record = stored.front();
        if (!record.published_at) {
            result.message = "That surface has not been published, and a candidate is not in use.";
            return result;
        }
        if (record.change_reason_code == reason) {
            result.message = "That surface was withdrawn at " + record.change_commentary + ".";
            return result;
        }
        if (record.superseded_at) {
            result.message =
                "That surface was superseded at " + instant_of(*record.superseded_at) +
                " by a later publish, so it is not the set in use.";
            return result;
        }
        record.modified_by = actor;
        record.performed_by = ctx.service_account();
        record.change_reason_code = reason;
        record.change_commentary = comment_of();
        repo.write(ctx,
                   record,
                   {ores::utility::domain::precondition_kind::must_match_version,
                    static_cast<std::uint32_t>(record.version)});
    } else {
        ores::marketdata::repository::fx_forward_publish_repository repo;
        const auto stored = repo.read_latest(ctx, publish_id);
        if (stored.empty()) {
            result.message = "No published forward set has the id " + publish_id + ".";
            return result;
        }
        auto record = stored.front();
        if (!record.published_at) {
            result.message =
                "That forward set has not been published, and a candidate is not in use.";
            return result;
        }
        if (record.change_reason_code == reason) {
            result.message = "That forward set was withdrawn at " + record.change_commentary + ".";
            return result;
        }
        if (record.superseded_at) {
            result.message =
                "That forward set was superseded at " + instant_of(*record.superseded_at) +
                " by a later publish, so it is not the set in use.";
            return result;
        }
        record.modified_by = actor;
        record.performed_by = ctx.service_account();
        record.change_reason_code = reason;
        record.change_commentary = comment_of();
        repo.write(ctx,
                   record,
                   {ores::utility::domain::precondition_kind::must_match_version,
                    static_cast<std::uint32_t>(record.version)});
    }

    ORES_LOG_SEV(set_withdrawal_lg(), info)
        << "Withdrew published " << (kind == set_kind::surface ? "surface " : "forward set ")
        << publish_id << " as " << reason_code << " by " << actor;

    result.success = true;
    result.withdrawn_at = instant_of(now);
    result.withdrawn_by = actor;
    return result;
}

}
