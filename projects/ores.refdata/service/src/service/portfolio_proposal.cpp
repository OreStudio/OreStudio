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
#include "ores.refdata.service/service/portfolio_proposal.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.inbox.core/service/approval_announcer.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.refdata.api/messaging/portfolio_protocol.hpp"
#include "ores.refdata.core/repository/portfolio_change_repository.hpp"
#include "ores.refdata.core/service/portfolio_service.hpp"
#include "ores.refdata.service/service/proposal_support.hpp"
#include "ores.utility/domain/protocol.hpp"
#include "ores.utility/uuid/uuid_v7_generator.hpp"
#include "shared_helpers.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <cstdint>
#include <exception>
#include <stdexcept>

namespace ores::refdata::service {

using namespace ores::logging;
namespace db = ores::database::repository;
using ores::utility::domain::outcome;
using support::in_transaction;
using support::policy_parts;
using support::refusal_of;
using ores::utility::domain::precondition;
using ores::utility::domain::precondition_kind;

namespace {

constexpr auto portfolio_kind_code = "refdata.portfolio_change";
constexpr auto portfolio_entity_type = "portfolio";
constexpr auto portfolio_savepoint = "portfolio_line";

auto& portfolio_proposal_log() {
    static auto instance = ores::logging::make_logger("ores.refdata.service.portfolio_proposal");
    return instance;
}

ores::refdata::messaging::portfolio_write portfolio_to_write(const domain::portfolio_change& l) {
    return {.id = l.entity_id,
            .party_id = l.party_id,
            .name = l.name,
            .description = l.description,
            .parent_portfolio_id = l.parent_portfolio_id,
            .owner_unit_id = l.owner_unit_id,
            .purpose_type = l.purpose_type,
            .aggregation_ccy = l.aggregation_ccy,
            .is_virtual = l.is_virtual,
            .sandbox_id = l.sandbox_id,
            .status = l.status};
}

/**
 * @brief The claim a line makes about the live row, as the real write reads it.
 *
 * A base version of zero claims the row is new. Any other claims the version
 * the maker read.
 */
precondition portfolio_claim_of(const domain::portfolio_change& l) {
    if (l.base_version == 0)
        return precondition{precondition_kind::must_not_exist, std::nullopt};
    return precondition{precondition_kind::must_match_version,
                        static_cast<std::uint32_t>(l.base_version)};
}

/**
 * @brief Why the database says a row may not be removed, or empty when it may.
 */
std::string portfolio_delete_refusal(const ores::database::context& ctx,
                                     const boost::uuids::uuid& id) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx,
        "select ores_refdata_portfolio_delete_refusal_fn($1::uuid)",
        {boost::uuids::to_string(id)},
        portfolio_proposal_log(),
        "Asking whether a portfolio may be removed");
    if (rows.empty() || rows.front().empty() || !rows.front().front())
        return {};
    return *rows.front().front();
}

/**
 * @brief Runs the real write for one line and returns its refusal, if any.
 */
std::string portfolio_run_write(const ores::database::context& ctx,
                                portfolio_service& svc,
                                const std::optional<domain::portfolio>& live,
                                const domain::portfolio_change& line,
                                const ores::utility::domain::change_intent& intent) {
    if (line.operation == "put") {
        ores::refdata::messaging::put_portfolio_request req;
        req.change.write = portfolio_to_write(line);
        req.change.precondition = portfolio_claim_of(line);
        req.intent = intent;
        return refusal_of(svc.put_portfolio(req).result);
    }
    if (line.operation == "delete") {
        if (!live)
            return "No portfolio with this id to remove.";
        if (auto why = portfolio_delete_refusal(ctx, line.entity_id); !why.empty())
            return why;
        ores::refdata::messaging::delete_portfolio_request req;
        req.removal.key.name = live->name;
        if (line.base_version != 0) {
            req.removal.precondition = precondition{precondition_kind::must_match_version,
                                                    static_cast<std::uint32_t>(line.base_version)};
        }
        req.intent = intent;
        return refusal_of(svc.delete_portfolio(req).result);
    }
    return "The operation must be put or delete: " + line.operation;
}

}

bool portfolio_preview::refused() const {
    return std::ranges::any_of(lines, [](const auto& l) { return !l.refusal.empty(); });
}

portfolio_proposal_service::portfolio_proposal_service(const ores::database::context& ctx)
    : ctx_(ctx) {}

portfolio_preview
portfolio_proposal_service::preview(const std::vector<domain::portfolio_change>& lines) {
    // The transaction is never committed. Its destructor rolls back every
    // write the lines made, so the live table is left as it was and the
    // notifications the writes queued are never sent.
    db::unit_of_work uow(ctx_);
    const auto& ctx = uow.ctx();
    portfolio_service svc(ctx);
    // The writes below are rolled back, so the approval gate lets them through.
    svc.rehearse();

    portfolio_preview result;
    int line_no = 0;
    for (const auto& line : lines) {
        ++line_no;
        line_outcome out{.line_no = line_no,
                         .operation = line.operation,
                         .entity_id = line.entity_id,
                         .columns = {},
                         .refusal = {}};

        const auto live = svc.get_portfolio(line.entity_id);
        // A delete changes no column: the policy reads the operation alone.
        if (line.operation != "delete")
            out.columns = svc.changed_columns(portfolio_to_write(line));

        in_transaction(ctx, std::string("savepoint ") + portfolio_savepoint);
        try {
            out.refusal = portfolio_run_write(
                ctx, svc, live, line, {line.change_reason_code, line.change_commentary});
        } catch (const std::exception& e) {
            // A refusal is the database's answer. A lost connection is not an
            // answer, and reporting it as one would hide it behind a refused line.
            if (is_infrastructure_failure(e.what()))
                throw;
            out.refusal = e.what();
        }
        // A failed statement aborts the transaction until the savepoint is
        // rolled back, so a refusal rolls back and the next line starts clean.
        // If the savepoint statement itself fails the transaction is
        // unusable: the exception leaves the preview and the unit of work
        // rolls back.
        in_transaction(
            ctx,
            std::string(out.refusal.empty() ? "release savepoint " : "rollback to savepoint ") +
                portfolio_savepoint);

        out.part_codes = policy_parts(ctx, portfolio_entity_type, line.operation, out.columns);
        for (const auto& code : out.part_codes) {
            if (std::ranges::find(result.part_codes, code) == result.part_codes.end())
                result.part_codes.push_back(code);
        }
        result.lines.push_back(std::move(out));
    }
    std::ranges::sort(result.part_codes);
    return result;
}

namespace {

/**
 * @brief The stored lines of a request, in line order.
 */
std::vector<domain::portfolio_change> portfolio_lines_of(const ores::database::context& ctx,
                                                         const std::string& request_id) {
    // One more than the most a request may hold, so a request over the limit
    // is seen as over it and never read as a shorter one.
    auto rows = repository::portfolio_change_repository{}.read_latest_by_request_id(
        ctx, request_id, 0, static_cast<std::uint32_t>(portfolio_proposal_service::max_lines + 1));
    std::ranges::sort(rows, {}, &domain::portfolio_change::line_no);
    return rows;
}

}

namespace {

/**
 * @brief A column of the portfolio beside the same column of a line, as text.
 *
 * The names are the columns the policy names, so a screen and the policy read
 * one vocabulary.
 */
template <typename PortfolioMember, typename LineMember>
field_delta portfolio_delta_of(const char* name,
                               const std::optional<domain::portfolio>& live,
                               PortfolioMember portfolio_member,
                               const domain::portfolio_change& line,
                               LineMember line_member) {
    field_delta d;
    d.name = name;
    d.after = text_of(line.*line_member);
    if (live)
        d.before = text_of((*live).*portfolio_member);
    d.changed = !live || d.before != d.after;
    return d;
}

}

std::vector<line_delta> portfolio_proposal_service::deltas(const std::string& request_id) {
    const auto rows = portfolio_lines_of(ctx_, request_id);
    portfolio_service svc(ctx_);

    std::vector<line_delta> out;
    out.reserve(rows.size());
    for (const auto& line : rows) {
        line_delta d{.line_no = line.line_no,
                     .operation = line.operation,
                     .entity_id = line.entity_id,
                     .base_version = line.base_version,
                     .applied = line.applied,
                     .fields = {}};
        if (line.operation == "put") {
            // The portfolio as the maker read it, so a line that has applied still
            // shows what it changed. A new portfolio has nothing before it.
            std::optional<domain::portfolio> live;
            if (line.base_version > 0) {
                live = svc.get_portfolio_at_version(line.entity_id,
                                                    static_cast<std::uint32_t>(line.base_version));
            }
            using B = domain::portfolio;
            using L = domain::portfolio_change;
            d.fields = {
                portfolio_delta_of("party_id", live, &B::party_id, line, &L::party_id),
                portfolio_delta_of("name", live, &B::name, line, &L::name),
                portfolio_delta_of("description", live, &B::description, line, &L::description),
                portfolio_delta_of("parent_portfolio_id",
                                   live,
                                   &B::parent_portfolio_id,
                                   line,
                                   &L::parent_portfolio_id),
                portfolio_delta_of(
                    "owner_unit_id", live, &B::owner_unit_id, line, &L::owner_unit_id),
                portfolio_delta_of("purpose_type", live, &B::purpose_type, line, &L::purpose_type),
                portfolio_delta_of(
                    "aggregation_ccy", live, &B::aggregation_ccy, line, &L::aggregation_ccy),
                portfolio_delta_of("is_virtual", live, &B::is_virtual, line, &L::is_virtual),
                portfolio_delta_of("status", live, &B::status, line, &L::status),
                portfolio_delta_of("sandbox_id", live, &B::sandbox_id, line, &L::sandbox_id),
            };
        }
        out.push_back(std::move(d));
    }
    return out;
}

portfolio_preview portfolio_proposal_service::recheck(const std::string& request_id) {
    const auto rows = portfolio_lines_of(ctx_, request_id);
    if (rows.size() > max_lines)
        throw std::runtime_error("The request holds more lines than a request may hold.");
    return preview(rows);
}

portfolio_apply portfolio_proposal_service::apply(const std::string& request_id) {
    ores::inbox::service::approval_lifecycle lifecycle(ctx_);
    const auto request = lifecycle.request(request_id);
    if (!request)
        return {.refusal = "No such request."};
    if (request->state_code != "approved") {
        return {.refusal = "The request is " + request->state_code + " and cannot be applied."};
    }

    portfolio_apply out;
    try {
        db::unit_of_work uow(ctx_);
        const auto& ctx = uow.ctx();

        // Two applies of one request must not both write. The request row is
        // locked for the transaction, and its state is read again under the
        // lock, because the read above was made before it.
        in_transaction(ctx, support::lock_request_sql(request_id));
        const auto locked = ores::inbox::service::approval_lifecycle(ctx).request(request_id);
        if (!locked || locked->state_code != "approved") {
            return {.refusal = "The request is " +
                               (locked ? locked->state_code : std::string("gone")) +
                               " and cannot be applied."};
        }

        const auto stored = portfolio_lines_of(ctx, request_id);
        if (stored.size() > max_lines) {
            out.refusal = "The request holds more lines than a request may hold.";
            out.failed_line = 1;
            throw std::length_error(out.refusal);
        }

        portfolio_service svc(ctx);
        // The gate lets a write through only when this approved request holds
        // the line the write carries out.
        svc.carry_out_request(request_id);
        repository::portfolio_change_repository lines;

        for (auto row : stored) {
            // A line applies once, so a rerun after a partial failure that
            // rolled back finds the same lines, and one that completed finds
            // none.
            if (row.applied)
                continue;

            const auto live = svc.get_portfolio(row.entity_id);
            std::string refusal;
            try {
                const ores::utility::domain::change_intent intent{
                    row.change_reason_code,
                    "Approval request " + request_id +
                        (row.change_commentary.empty() ? "" : ": " + row.change_commentary)};
                refusal = portfolio_run_write(ctx, svc, live, row, intent);
            } catch (const std::logic_error& e) {
                // The service refused the line's content before it reached the
                // store, and a retry would meet the same answer.
                refusal = e.what();
            } catch (const std::exception& e) {
                if (is_infrastructure_failure(e.what()))
                    throw;
                refusal = e.what();
            }
            if (!refusal.empty()) {
                out.failed_line = row.line_no;
                out.refusal = refusal;
                break;
            }

            row.applied = true;
            // An apply runs for the tenant with nobody signed in, so the service
            // account stands where the stamp of a signed-in write names the person.
            row.modified_by = ctx.actor().empty() ? ctx.service_account() : ctx.actor();
            row.performed_by = ctx.service_account();
            row.change_reason_code = "system.update";
            lines.write(ctx, row);
            ++out.lines_applied;
        }

        if (out.failed_line == 0) {
            uow.commit();
            out.applied = true;
            return out;
        }
    } catch (const std::length_error& e) {
        // The request is over the limit: a retry reads the same lines.
        out.lines_applied = 0;
        out.refusal = e.what();
    } catch (const std::exception& e) {
        ORES_LOG_SEV(portfolio_proposal_log(), ores::logging::error)
            << "Applying request " << request_id << " failed: " << e.what();
        return {.transient = true, .refusal = e.what()};
    }

    // The transaction is rolled back, so nothing was written. The request ends
    // here: a refusal does not change on a retry.
    out.lines_applied = 0;
    try {
        const auto moved = lifecycle.fail_apply(
            request_id, "Line " + std::to_string(out.failed_line) + ": " + out.refusal);
        if (moved.outcome != "ok") {
            ORES_LOG_SEV(portfolio_proposal_log(), ores::logging::warn)
                << "Request " << request_id << " was refused but is " << moved.state_code
                << ", not apply_failed: " << moved.message;
        }
    } catch (const std::exception& e) {
        // Nothing was written and the request is still approved, so the apply
        // may run again and meet the same refusal.
        ORES_LOG_SEV(portfolio_proposal_log(), ores::logging::error)
            << "Request " << request_id << " could not be moved to apply_failed: " << e.what();
        return {.transient = true, .refusal = e.what()};
    }
    return out;
}

portfolio_proposal
portfolio_proposal_service::raise(const std::vector<domain::portfolio_change>& lines,
                                  const std::string& reason) {
    portfolio_proposal out;
    if (lines.empty()) {
        out.message = "Propose at least one change.";
        return out;
    }
    if (lines.size() > max_lines) {
        out.message = "A request holds at most " + std::to_string(max_lines) + " changes.";
        return out;
    }
    if (reason.empty()) {
        out.message = "Say why you ask.";
        return out;
    }

    // The preview and the raise are separate transactions, so a portfolio can
    // change between them. The stored base version is then stale, and the
    // apply re-checks it against the live row before it writes.
    out.preview = preview(lines);
    if (out.preview.refused()) {
        out.message = "A change was refused. Nothing was raised.";
        return out;
    }
    if (out.preview.part_codes.empty()) {
        out.message = "These changes need no request. Write them directly.";
        return out;
    }

    // What the raise needs is read before the unit of work opens, because a
    // context bound to a transaction cannot read for another tenant or party.
    const auto kind = ores::inbox::service::approval_lifecycle(ctx_).kind(portfolio_kind_code);
    if (!kind)
        throw std::runtime_error(std::string("No such kind of request: ") + portfolio_kind_code);
    const auto policy = ores::inbox::service::approval_lifecycle(ctx_).policy_for(
        *kind, !out.preview.part_codes.empty());
    std::optional<ores::inbox::domain::approval_request> raised;
    {
        db::unit_of_work uow(ctx_);
        const auto& ctx = uow.ctx();
        ores::inbox::service::approval_lifecycle lifecycle(ctx);
        const auto me = lifecycle.actor_account_id();
        if (!me)
            throw std::runtime_error("The signed-in account was not found.");

        raised = lifecycle.raise_under(policy, *kind, reason, *me, out.preview.part_codes);

        std::vector<domain::portfolio_change> rows = lines;
        int line_no = 0;
        for (auto& row : rows) {
            ++line_no;
            row.tenant_id = ctx.tenant_id();
            row.id = ores::utility::uuid::uuid_v7_generator{}();
            row.request_id = raised->id;
            row.line_no = line_no;
            row.modified_by = ctx.actor();
            row.performed_by = ctx.service_account();
            // The maker's reason and commentary are the intent the apply
            // replays, so they are kept. A line with none takes the default.
            if (row.change_reason_code.empty())
                row.change_reason_code = "system.new_record";
        }
        repository::portfolio_change_repository{}.write(ctx, rows);
        uow.commit();
    }

    // The request stands whether or not anybody is told, so the telling
    // happens after the commit and a failure there is only logged.
    ores::inbox::service::approval_lifecycle lifecycle(ctx_);
    ores::inbox::service::approval_announcer(ctx_).tell_open_parts(lifecycle, *kind, *raised);

    out.request = lifecycle.request(boost::uuids::to_string(raised->id));
    out.message = "Raised.";
    return out;
}

}
