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
#include "ores.marketdata.service/app/curve_notices.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.service/messaging/handler_helpers.hpp"
#include "ores.utility/domain/protocol.hpp"
#include <chrono>
#include <stdexcept>
#include <string>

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

/**
 * @brief Why the set cannot leave use, or nothing when it can.
 *
 * The two kinds carry the same three members and answer the same three
 * questions, so the rule is written once and each kind's record answers it.
 */
template <typename Record>
[[nodiscard]] std::string refusal_to_withdraw(const Record& record,
                                              const std::string& reason,
                                              std::string_view what) {
    if (!record.published_at) {
        return "That " + std::string(what) +
               " has not been published, and a candidate is not in use.";
    }
    if (record.change_reason_code == reason) {
        return "That " + std::string(what) + " was withdrawn at " + instant_of(record.recorded_at) +
               " by " + record.modified_by + ".";
    }
    if (record.superseded_at) {
        return "That " + std::string(what) + " was superseded at " +
               instant_of(*record.superseded_at) + " by a later publish, so it is not the set in use.";
    }
    return {};
}

/**
 * @brief The commentary the withdrawal's version carries.
 *
 * The reason code says the set left use and never why the person took it out, so
 * the reason they chose opens the commentary, and the request that permitted the
 * act closes it. A reader of the record therefore reads all four facts of the
 * withdrawal in the row: the account in the actor, the instant in the version,
 * the fact in the reason code and the rest here.
 */
[[nodiscard]] std::string commentary_of(const std::string& reason,
                                        const std::string& comment,
                                        const std::string& approval_request_id) {
    std::string text = "Withdrawn as " + reason;
    if (!comment.empty())
        text += ": " + comment;
    if (!approval_request_id.empty())
        text += " (request " + approval_request_id + ")";
    return text;
}

template <typename Record>
void stamp_withdrawal(Record& record,
                      const std::string& actor,
                      const std::string& service_account,
                      const std::string& reason,
                      const std::string& commentary) {
    record.modified_by = actor;
    record.performed_by = service_account;
    record.change_reason_code = reason;
    record.change_commentary = commentary;
}

}

std::optional<set_kind> set_kind_of(std::string_view name) {
    if (name == "forward")
        return set_kind::forward;
    if (name == "surface")
        return set_kind::surface;
    return std::nullopt;
}

std::string_view publish_kind_of(set_kind kind) {
    return kind == set_kind::forward ? fx_forward_publish_kind_code : fx_vol_surface_publish_kind_code;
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
    const auto commentary = commentary_of(reason_code, comment, approval_request_id);
    const auto now = std::chrono::floor<std::chrono::seconds>(std::chrono::system_clock::now());

    if (kind == set_kind::surface) {
        ores::marketdata::repository::fx_vol_surface_publish_repository repo;
        const auto stored = repo.read_latest(ctx, publish_id);
        if (stored.empty()) {
            result.message = "No published surface has the id " + publish_id + ".";
            return result;
        }
        auto record = stored.front();
        const auto refusal = refusal_to_withdraw(record, reason, "surface");
        if (!refusal.empty()) {
            result.message = refusal;
            return result;
        }
        stamp_withdrawal(record, actor, ctx.service_account(), reason, commentary);
        repo.write(ctx,
                   record,
                   {ores::utility::domain::precondition_kind::must_match_version,
                    static_cast<std::uint32_t>(record.version)});
        announce_surface_withdrawal(ctx, record, now, reason_code);
    } else {
        ores::marketdata::repository::fx_forward_publish_repository repo;
        const auto stored = repo.read_latest(ctx, publish_id);
        if (stored.empty()) {
            result.message = "No published forward set has the id " + publish_id + ".";
            return result;
        }
        auto record = stored.front();
        const auto refusal = refusal_to_withdraw(record, reason, "forward set");
        if (!refusal.empty()) {
            result.message = refusal;
            return result;
        }
        stamp_withdrawal(record, actor, ctx.service_account(), reason, commentary);
        repo.write(ctx,
                   record,
                   {ores::utility::domain::precondition_kind::must_match_version,
                    static_cast<std::uint32_t>(record.version)});
        announce_forward_withdrawal(ctx, record, now, reason_code);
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
