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
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.iam.core/repository/account_repository.hpp"
#include "ores.inbox.core/repository/approval_kind_part_repository.hpp"
#include "ores.inbox.core/repository/approval_kind_repository.hpp"
#include "ores.inbox.core/repository/approval_part_repository.hpp"
#include "ores.inbox.core/repository/approval_request_part_repository.hpp"
#include "ores.inbox.core/repository/approval_request_repository.hpp"
#include "ores.inbox.core/service/notification_center.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.security/authorization/grants.hpp"
#include "ores.utility/uuid/uuid_v7_generator.hpp"
#include "ores.variability.api/domain/system_setting.hpp"
#include "ores.variability.core/repository/system_setting_repository.hpp"
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <functional>
#include <stdexcept>
#include <tuple>

namespace ores::inbox::service {

using namespace ores::logging;

namespace {

constexpr int max_page = 500;

/**
 * @brief How many answered requests the tail carries at most.
 *
 * The window says how far back the tail reaches; this says how wide it is. A
 * busy tenant answers more in a day than anybody reads, and nobody acts on an
 * answered request, so the tail is a glance and not a list.
 */
constexpr int answered_tail_limit = 20;

/**
 * @brief The states a request is still waiting on somebody in.
 */
constexpr std::string_view open_state_codes = "waiting,held";

/**
 * @brief Every part that every request names, joined to the catalogue that
 * gives it its answer order.
 *
 * A caller appends its own condition, or wraps the statement in an EXISTS to
 * ask about one request. The part rows and the catalogue are both bitemporal,
 * so only the current row of each counts.
 */
constexpr std::string_view request_parts_query =
    "select rp.request_id, rp.part_code, p.answer_order, p.display_order "
    "from ores_inbox_approval_request_parts_tbl rp "
    "join ores_inbox_approval_parts_tbl p "
    "  on p.tenant_id = ores_utility_system_tenant_id_fn() "
    " and p.code = rp.part_code "
    " and p.valid_to = ores_utility_infinity_timestamp_fn() "
    "where rp.valid_to = ores_utility_infinity_timestamp_fn()";

/*
 * The parts a request still waits on whose turn has come: a part is open when
 * it has not approved and every part of an earlier answer order has. That is
 * the rule ores_inbox_decide_approval_request_fn refuses an early answer with,
 * so the two change together.
 */
const std::string open_parts_query = std::string("with waiting as (") +
                                     std::string(request_parts_query) +
                                     " and not exists ("
                                     "   select 1 from ores_inbox_approval_decisions_tbl d"
                                     "   where d.request_id = rp.request_id"
                                     "     and d.part_code = rp.part_code"
                                     "     and d.decision_code = 'approve'"
                                     "     and d.valid_to = ores_utility_infinity_timestamp_fn()))"
                                     " select part_code, request_id, display_order from waiting "
                                     "where answer_order = ("
                                     "  select min(earlier.answer_order) from waiting earlier"
                                     "  where earlier.request_id = waiting.request_id)";

/**
 * @brief The open requests a caller may decide and did not raise.
 *
 * A request that names no parts is the caller's when its kind is in the scope.
 * A request that names parts is decided by part rather than by count, so its
 * kind's permission reaches none of its deciders: it is the caller's only
 * while a part they may answer is open, which is what makes it appear when its
 * turn arrives and not before.
 */
const std::string decidable_requests_query =
    std::string("select r.id, r.requested_at"
                " from ores_inbox_approval_requests_tbl r"
                " where r.valid_to = ores_utility_infinity_timestamp_fn()"
                " and r.state_code = any(string_to_array($1::text, ','))"
                // An agent's write is its person's to decide, and theirs
                // alone; any other request is never its asker's, a request a
                // replayed agent write raises included.
                " and (case when r.kind_code = 'iam.write_by_agent' then r.requested_by = $2::uuid"
                "      else r.requested_by <> $2::uuid end)"
                " and ((r.kind_code = any(string_to_array($3::text, ','))"
                "       and not exists (select 1 from (") +
    std::string(request_parts_query) +
    ") named where named.request_id = r.id))"
    "      or exists (select 1 from (" +
    open_parts_query +
    ") open_part"
    "                 where open_part.request_id = r.id"
    "                   and open_part.part_code = any(string_to_array($4::text, ','))))";

/**
 * @brief The codes as one comma-joined list.
 *
 * A list rather than a PostgreSQL array literal, because every code the model
 * declares is a name and none of them can hold the separator.
 */
std::string joined(const std::vector<std::string>& codes) {
    std::string out;
    for (const auto& code : codes) {
        if (!out.empty())
            out += ',';
        out += code;
    }
    return out;
}

/**
 * @brief Whether a page of requests is ordered before another.
 *
 * The order the queue pages in, so a page read as a set of rows is put back
 * into the order the page was cut in.
 */
bool before(const domain::approval_request& l, const domain::approval_request& r) {
    if (l.requested_at != r.requested_at)
        return l.requested_at < r.requested_at;
    return l.id < r.id;
}

int clamp_limit(int limit) {
    return std::clamp(limit, 1, max_page);
}

}

approval_lifecycle::approval_lifecycle(const ores::database::context& ctx)
    : ctx_(ctx) {}

std::optional<boost::uuids::uuid> approval_lifecycle::actor_account_id() {
    ores::iam::repository::account_repository accounts;
    const auto found = accounts.read_latest_by_username(ctx_, ctx_.actor());
    if (!found.empty())
        return found.front().id;

    // A provisioner acts as its service and not as a person, and a service
    // account belongs to the system tenant, so the name the session carries is
    // no account of the tenant the work lands in. The request then names the
    // service, read where it lives. Only a service account answers here: a
    // person's name is always an account of their own tenant, so a name that
    // resolves to a person's account elsewhere is not a maker of this tenant's
    // request.
    const auto name = !ctx_.actor().empty() ? ctx_.actor() : ctx_.service_account();
    if (name.empty())
        return std::nullopt;
    const auto system_ctx = ctx_.with_tenant(utility::uuid::tenant_id::system(), name);
    const auto service = accounts.read_latest_by_username(system_ctx, name);
    if (service.empty() || service.front().account_type != "service")
        return std::nullopt;
    return service.front().id;
}

bool approval_lifecycle::holds(const std::string& permission_code) const {
    if (permission_code.empty())
        return true;
    const auto& granted = ctx_.roles();
    if (!granted)
        return true;
    return ores::security::authorization::grants(*granted, permission_code);
}

bool approval_lifecycle::may_raise(const domain::approval_kind& kind) const {
    if (!kind.raise_permission_code)
        return true;
    return holds(*kind.raise_permission_code);
}

decidable_scope approval_lifecycle::decidable_by_role() {
    decidable_scope scope;
    for (const auto& k : kinds())
        if (may_decide(k))
            scope.kind_codes.push_back(k.code);
    for (const auto& p : parts())
        if (holds(p.decide_permission_code))
            scope.part_codes.push_back(p.code);
    return scope;
}

bool approval_lifecycle::enforces_approvals() const {
    return approvals_mode().enforced;
}

approvals_mode_state approval_lifecycle::approvals_mode() const {
    // The installation states it once, and a tenant may state it for itself. A
    // mode that cannot be read is the enforcing answer, because a deployment that
    // cannot say whether it enforces approvals keeps the pair it has.
    using setting = ores::variability::domain::system_setting;
    auto read_mode = [](const ores::database::context& ctx) -> std::optional<setting> {
        try {
            ores::variability::repository::system_setting_repository repo;
            auto found = repo.read_latest_by_name(ctx, std::string(approvals_mode_setting_name));
            if (found.empty())
                return std::nullopt;
            return std::move(found.front());
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "The approvals mode could not be read: " << e.what();
            return std::nullopt;
        }
    };

    auto row = read_mode(ctx_.with_tenant(ctx_.tenant_id(), ctx_.actor()));
    const bool stated_by_tenant = row && !row->value.empty() && !ctx_.tenant_id().is_system();
    if (!row || row->value.empty()) {
        // No person is signed in to the installation from here, so the read
        // names the service, which is who asks.
        row =
            read_mode(ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.service_account()));
    }

    approvals_mode_state state;
    if (!row || row->value.empty() || row->value == enforced_mode) {
        state.enforced = true;
    } else if (row->value == auto_approved_mode) {
        state.enforced = false;
    } else {
        ORES_LOG_SEV(lg(), warn) << "The approvals mode is '" << row->value
                                 << "', which this build does not know; enforcing approvals.";
        state.enforced = true;
    }
    if (row) {
        state.stated_by_tenant = stated_by_tenant;
        state.set_by = row->modified_by;
        state.reason = row->change_commentary;
        state.set_at = row->recorded_at;
        state.version = row->version;
    }
    return state;
}

void approval_lifecycle::set_approvals_mode(bool auto_approved, const std::string& reason) {
    const auto tenant = ctx_.with_tenant(ctx_.tenant_id(), ctx_.actor());
    ores::variability::repository::system_setting_repository repo;
    auto found = repo.read_latest_by_name(tenant, std::string(approvals_mode_setting_name));
    if (found.empty())
        throw std::runtime_error("This tenant holds no approvals mode to change.");
    auto row = std::move(found.front());
    row.value = std::string(auto_approved ? auto_approved_mode : enforced_mode);
    row.modified_by = ctx_.actor();
    row.change_reason_code = "system.update";
    row.change_commentary = reason;
    repo.write(tenant, row);
}

std::optional<auto_approval_rule>
approval_lifecycle::auto_approval_of(const domain::approval_kind& kind, bool names_parts) const {
    // The mode speaks for every kind. A request it closes names no part, so no
    // part is left open.
    if (const auto mode = approvals_mode(); !mode.enforced)
        return mode.stated_by_tenant ? auto_approval_rule::tenant : auto_approval_rule::deployment;

    // The parts are people answering, and a kind's own rule does not speak for
    // them.
    if (names_parts)
        return std::nullopt;

    if (kind.auto_approval_code == "every_request")
        return auto_approval_rule::every_request;

    if (kind.auto_approval_code == "system_tenant" && ctx_.tenant_id().is_system())
        return auto_approval_rule::system_tenant;

    return std::nullopt;
}

std::optional<boost::uuids::uuid> approval_lifecycle::system_actor_account_id() {
    // The services are the system tenant's accounts, so the system that closes a
    // request nobody decides is read where it lives and not where the request
    // does. A context that names no service account names no system either.
    const auto name = ctx_.service_account();
    if (name.empty())
        return std::nullopt;
    const auto system_ctx = ctx_.with_tenant(utility::uuid::tenant_id::system(), name);
    ores::iam::repository::account_repository accounts;
    const auto found = accounts.read_latest_by_username(system_ctx, name);
    if (found.empty())
        return std::nullopt;
    return found.front().id;
}

// The kinds are the system tenant's, and every tenant reads them, so they are
// read on this context, inside a unit of work or outside one, and only the
// system tenant's rows are kept.
std::optional<domain::approval_kind> approval_lifecycle::kind(const std::string& code) {
    repository::approval_kind_repository repo;
    for (auto& k : repo.read_latest(ctx_, code)) {
        if (k.tenant_id.is_system())
            return std::move(k);
    }
    return std::nullopt;
}

std::vector<domain::approval_kind> approval_lifecycle::kinds() {
    repository::approval_kind_repository repo;
    auto found = repo.read_latest(ctx_);
    std::erase_if(found, [](const auto& k) { return !k.tenant_id.is_system(); });
    return found;
}

std::optional<domain::approval_request> approval_lifecycle::request(const std::string& id) {
    repository::approval_request_repository repo;
    const auto found = repo.read_latest(ctx_, id);
    if (found.empty())
        return std::nullopt;
    return found.front();
}

raise_policy approval_lifecycle::policy_for(const domain::approval_kind& kind, bool names_parts) {
    // A raise a policy covers is closed by the system in the same act, so the
    // account that closes it is resolved before the request is written: a
    // request left waiting on nobody is one no person can answer.
    raise_policy policy;
    policy.mode = approvals_mode();
    policy.rule = auto_approval_of(kind, names_parts);
    if (policy.rule) {
        policy.system_actor = system_actor_account_id();
        if (!policy.system_actor)
            throw std::runtime_error("A " + kind.code +
                                     " request is closed by policy, and no system account is named "
                                     "to close it with.");
    }
    return policy;
}

namespace {

std::vector<std::string> distinct_part_codes(const std::vector<std::string>& part_codes) {
    std::vector<std::string> codes;
    for (const auto& code : part_codes) {
        if (code.empty())
            throw std::invalid_argument("A part code cannot be empty.");
        if (std::ranges::find(codes, code) == codes.end())
            codes.push_back(code);
    }
    return codes;
}

}

domain::approval_request approval_lifecycle::raise(const domain::approval_kind& kind,
                                                   const std::string& reason,
                                                   const boost::uuids::uuid& requested_by,
                                                   const std::vector<std::string>& part_codes) {
    const auto codes = distinct_part_codes(part_codes);
    return raise_under(policy_for(kind, !codes.empty()), kind, reason, requested_by, codes);
}

domain::approval_request
approval_lifecycle::raise_under(const raise_policy& policy,
                                const domain::approval_kind& kind,
                                const std::string& reason,
                                const boost::uuids::uuid& requested_by,
                                const std::vector<std::string>& part_codes) {
    const auto& rule = policy.rule;
    const auto named = distinct_part_codes(part_codes);
    const auto closed_by_mode =
        rule && (*rule == auto_approval_rule::tenant || *rule == auto_approval_rule::deployment);
    if (rule && !closed_by_mode && !named.empty())
        throw std::logic_error("A request that names parts is decided by its parts, so no rule "
                               "of its kind closes it; read the policy with the parts named.");
    // A request the mode closes waits on nobody, so it names no part: a part
    // row is a person who must answer.
    const auto codes = closed_by_mode ? std::vector<std::string>{} : named;
    if (!rule && kind.approvals_required <= 0)
        throw std::logic_error("The " + kind.code +
                               " kind asks for no approvals and names no policy, so a request of "
                               "it could only ever wait. State which raises close without a "
                               "person, or ask for one.");
    const auto& system_actor = policy.system_actor;

    const auto now = std::chrono::system_clock::now();

    domain::approval_request r;
    r.tenant_id = ctx_.tenant_id();
    r.id = utility::uuid::uuid_v7_generator{}();
    r.kind_code = kind.code;
    r.state_code = "waiting";
    r.requested_by = requested_by;
    r.requested_at = now;
    r.reason = reason;
    r.auto_approval_code = rule ? std::string(code_of(*rule)) : std::string{};
    if (kind.expires_after_days)
        r.expires_at = now + std::chrono::days(*kind.expires_after_days);
    r.modified_by = ctx_.actor();
    r.change_reason_code = "system.new_record";

    ORES_LOG_SEV(lg(), info) << "Raising a " << kind.code << " request for "
                             << boost::uuids::to_string(requested_by);
    repository::approval_request_repository repo;
    repo.write(ctx_, r, ores::utility::domain::precondition{});

    if (!codes.empty()) {
        std::vector<domain::approval_request_part> links;
        for (const auto& code : codes) {
            domain::approval_request_part link;
            link.tenant_id = ctx_.tenant_id().to_string();
            link.request_id = r.id;
            link.part_code = code;
            link.modified_by = ctx_.actor();
            link.change_reason_code = "system.new_record";
            links.push_back(std::move(link));
        }
        repository::approval_request_part_repository parts_repo(ctx_);
        try {
            parts_repo.write(links);
        } catch (...) {
            // A request with no part rows is decided by count, so one whose
            // links failed to write must not stay open.
            ORES_LOG_SEV(lg(), error) << "The parts of request " << boost::uuids::to_string(r.id)
                                      << " were not written; withdrawing it.";
            try {
                const auto current = request(boost::uuids::to_string(r.id));
                decide(boost::uuids::to_string(r.id),
                       current ? current->version : 1,
                       "withdraw",
                       requested_by,
                       "The parts of the request could not be written.");
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), error)
                    << "The half-raised request was not withdrawn: " << e.what();
            }
            throw;
        }
    }

    const auto written = request(boost::uuids::to_string(r.id));
    if (!written)
        throw std::runtime_error("The raised request could not be read back.");

    if (!rule)
        return *written;

    try {
        return close_without_approval(*written, kind, *system_actor, *rule, policy.mode);
    } catch (...) {
        // A request a policy closes waits on nobody, so one whose close failed
        // must not stay open: it is withdrawn in the asker's own name, which is
        // the one decision the asker is allowed to take.
        ORES_LOG_SEV(lg(), error) << "Request " << boost::uuids::to_string(r.id)
                                  << " could not be closed by policy; withdrawing it.";
        try {
            const auto current = request(boost::uuids::to_string(r.id));
            decide(boost::uuids::to_string(r.id),
                   current ? current->version : 1,
                   "withdraw",
                   requested_by,
                   "A policy closes this request and it could not be closed.");
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), error) << "The half-raised request was not withdrawn: " << e.what();
        }
        throw;
    }
}

std::string_view code_of(auto_approval_rule rule) {
    switch (rule) {
        case auto_approval_rule::deployment:
            return "deployment";
        case auto_approval_rule::tenant:
            return "tenant";
        case auto_approval_rule::system_tenant:
            return "system_tenant";
        case auto_approval_rule::every_request:
            return "every_request";
    }
    return "deployment";
}

namespace {

/// What a person reads about a close nobody signed, in the decision's comment.
std::string policy_words(auto_approval_rule rule,
                         const std::string& kind_code,
                         const approvals_mode_state& mode) {
    switch (rule) {
        case auto_approval_rule::tenant:
            return "Approved by policy: this tenant does not enforce approvals, as " + mode.set_by +
                   " set in version " + std::to_string(mode.version) +
                   " of the approvals mode, so nothing waits on a person.";
        case auto_approval_rule::deployment:
            return "Approved by policy: this deployment does not enforce approvals, so nothing "
                   "waits on a person.";
        case auto_approval_rule::system_tenant:
            return "Approved by policy: a " + kind_code +
                   " request raised in the system tenant is the installation acting on its own "
                   "behalf, so no person stands before it.";
        case auto_approval_rule::every_request:
            return "Approved by policy: the " + kind_code +
                   " kind states that every raise of it is approved without a person.";
    }
    return "Approved by policy.";
}

}

domain::approval_request
approval_lifecycle::close_without_approval(const domain::approval_request& request,
                                           const domain::approval_kind& kind,
                                           const boost::uuids::uuid& system_actor,
                                           auto_approval_rule rule,
                                           const approvals_mode_state& mode) {
    ORES_LOG_SEV(lg(), info) << "Closing " << kind.code << " request "
                             << boost::uuids::to_string(request.id)
                             << " approved by policy: " << code_of(rule);
    const auto r = decide(boost::uuids::to_string(request.id),
                          request.version,
                          "approve",
                          system_actor,
                          policy_words(rule, kind.code, mode));
    if (r.outcome != "ok")
        throw std::runtime_error("A " + kind.code +
                                 " request a policy closes was not closed: " + r.message);
    const auto closed = this->request(boost::uuids::to_string(request.id));
    if (!closed)
        throw std::runtime_error("The closed request could not be read back.");
    return *closed;
}

std::vector<part_progress> approval_lifecycle::progress_of(const std::string& request_id) {
    const auto all = parts_of(request_id);
    const auto open = open_parts_of(request_id);

    // A refusal ends the request, so a part has at most one answer that counts.
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select part_code, decision_code, decided_by::text, decided_at, comment "
        "from ores_inbox_approval_decisions_tbl "
        "where request_id = $1::uuid "
        "  and part_code is not null "
        "  and decision_code in ('approve', 'refuse') "
        "  and valid_to = ores_utility_infinity_timestamp_fn() "
        "order by decided_at",
        {request_id},
        lg(),
        "Reading the answers given for the parts of a request");

    const auto text = [](const std::vector<std::optional<std::string>>& row, std::size_t i) {
        return i < row.size() && row[i] ? *row[i] : std::string{};
    };

    std::vector<part_progress> progress;
    progress.reserve(all.size());
    for (const auto& p : all) {
        part_progress entry{
            .code = p.code, .name = p.name, .answer_order = p.answer_order, .state = "later"};
        if (std::ranges::any_of(open, [&](const auto& o) { return o.code == p.code; }))
            entry.state = "waiting";
        // A part with an approval is never open, so an answer below replaces
        // waiting and never contradicts it.
        for (const auto& row : rows) {
            if (text(row, 0) != p.code)
                continue;
            entry.state = text(row, 1) == "approve" ? "approved" : "refused";
            entry.decided_by = text(row, 2);
            entry.decided_at = ores::platform::time::datetime::from_db_string(text(row, 3));
            entry.comment = text(row, 4);
        }
        progress.push_back(std::move(entry));
    }
    return progress;
}

std::optional<domain::approval_part> approval_lifecycle::part(const std::string& code) {
    // Parts are system tenant lookups, so they are read under the system tenant.
    repository::approval_part_repository repo;
    const auto system_ctx = ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.actor());
    const auto found = repo.read_latest(system_ctx, code);
    if (found.empty())
        return std::nullopt;
    return found.front();
}

std::vector<domain::approval_part> approval_lifecycle::parts() {
    repository::approval_part_repository repo;
    return repo.read_latest(ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.actor()));
}

std::vector<std::string> approval_lifecycle::part_codes_of_kind(const std::string& kind_code) {
    // The kind and the parts it names are system tenant lookups, and the rows
    // carry the system tenant, so they are read under that tenant. The parts
    // are read with them because their answer order is what orders the codes.
    const auto system_ctx = ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.actor());
    repository::approval_kind_part_repository repo(system_ctx);
    const auto named = repo.read_latest_by_kind(kind_code);

    std::vector<domain::approval_part> parts;
    for (const auto& row : named) {
        if (auto found = part(row.part_code))
            parts.push_back(std::move(*found));
    }
    std::ranges::sort(parts, [](const auto& a, const auto& b) {
        return std::tie(a.answer_order, a.display_order, a.code) <
               std::tie(b.answer_order, b.display_order, b.code);
    });

    std::vector<std::string> codes;
    codes.reserve(parts.size());
    for (const auto& p : parts)
        codes.push_back(p.code);
    return codes;
}

std::vector<domain::approval_part> approval_lifecycle::parts_of(const std::string& request_id) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select rp.part_code "
        "from ores_inbox_approval_request_parts_tbl rp "
        "join ores_inbox_approval_parts_tbl p "
        "  on p.tenant_id = ores_utility_system_tenant_id_fn() "
        " and p.code = rp.part_code "
        " and p.valid_to = ores_utility_infinity_timestamp_fn() "
        "where rp.request_id = $1::uuid "
        "  and rp.valid_to = ores_utility_infinity_timestamp_fn() "
        "order by p.answer_order, p.display_order, p.code",
        {request_id},
        lg(),
        "Reading the parts a request needs");

    std::vector<domain::approval_part> parts;
    for (const auto& row : rows) {
        if (row.empty() || !row.front())
            continue;
        if (auto found = part(*row.front()))
            parts.push_back(std::move(*found));
    }
    return parts;
}

std::vector<domain::approval_part>
approval_lifecycle::open_parts_of(const std::string& request_id) {
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        open_parts_query + " and request_id = $1::uuid"
                           " order by display_order, part_code",
        {request_id},
        lg(),
        "Reading the parts a request waits on");

    std::vector<domain::approval_part> parts;
    for (const auto& row : rows) {
        if (row.empty() || !row.front())
            continue;
        if (auto found = part(*row.front()))
            parts.push_back(std::move(*found));
    }
    return parts;
}

decision_result approval_lifecycle::decide(const std::string& request_id,
                                           int version,
                                           const std::string& decision_code,
                                           const boost::uuids::uuid& decided_by,
                                           const std::string& comment,
                                           const std::string& part_code,
                                           const std::string& hold_reason_code) {
    ORES_LOG_SEV(lg(), info) << "Deciding request " << request_id << ": " << decision_code;
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select outcome, message, state_code, version::text "
        "from ores_inbox_decide_approval_request_fn($1::uuid, $2::integer, $3, $4::uuid, $5, $6, "
        "nullif($7, ''), nullif($8, ''))",
        {request_id,
         std::to_string(version),
         decision_code,
         boost::uuids::to_string(decided_by),
         comment,
         ctx_.actor(),
         part_code,
         hold_reason_code},
        lg(),
        "Deciding an approval request");

    if (rows.empty() || rows.front().size() != 4)
        throw std::runtime_error("The decision returned no result.");

    const auto& row = rows.front();
    return decision_result{.outcome = row[0].value_or(""),
                           .message = row[1].value_or(""),
                           .state_code = row[2].value_or(""),
                           .version = row[3] ? std::stoi(*row[3]) : 0};
}

decision_result approval_lifecycle::fail_apply(const std::string& request_id,
                                               const std::string& reason) {
    ORES_LOG_SEV(lg(), info) << "Request " << request_id << " could not be applied: " << reason;
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select outcome, message, state_code, version::text "
        "from ores_inbox_fail_apply_fn($1::uuid, $2, $3)",
        {request_id, reason, ctx_.actor().empty() ? ctx_.service_account() : ctx_.actor()},
        lg(),
        "Moving an approved request to apply_failed");

    if (rows.empty() || rows.front().size() != 4)
        throw std::runtime_error("The apply failure returned no result.");

    const auto& row = rows.front();
    return decision_result{.outcome = row[0].value_or(""),
                           .message = row[1].value_or(""),
                           .state_code = row[2].value_or(""),
                           .version = row[3] ? std::stoi(*row[3]) : 0};
}

request_page approval_lifecycle::queue(const decidable_scope& scope,
                                       const boost::uuids::uuid& excluding,
                                       int offset,
                                       int limit) {
    request_page page;
    if (scope.kind_codes.empty() && scope.part_codes.empty())
        return page;

    const std::vector<std::optional<std::string>> scope_params{std::string(open_state_codes),
                                                               boost::uuids::to_string(excluding),
                                                               joined(scope.kind_codes),
                                                               joined(scope.part_codes)};

    const auto counted = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select count(*)::text from (" + decidable_requests_query + ") decidable",
        scope_params,
        lg(),
        "Counting the approval requests a person may decide");
    if (counted.empty() || counted.front().empty() || !counted.front().front())
        throw std::runtime_error("The approval queue returned no count.");
    page.total = std::stoi(*counted.front().front());
    if (page.total == 0)
        return page;

    // The count and the page are the same statement over one set, so the total
    // is the number of rows the pages walk.
    auto params = scope_params;
    params.push_back(std::to_string(std::max(offset, 0)));
    params.push_back(std::to_string(clamp_limit(limit)));
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        decidable_requests_query + " order by r.requested_at, r.id"
                                   " offset $5::int limit $6::int",
        params,
        lg(),
        "Reading a page of the approval requests a person may decide");

    std::vector<std::string> ids;
    ids.reserve(rows.size());
    for (const auto& row : rows) {
        if (!row.empty() && row.front())
            ids.push_back(*row.front());
    }
    if (ids.empty())
        return page;

    repository::approval_request_repository repo;
    page.requests = repo.read_latest(ctx_, ids);
    std::ranges::sort(page.requests, before);
    return page;
}

std::vector<domain::approval_request>
approval_lifecycle::recently_answered(const decidable_scope& scope,
                                      const boost::uuids::uuid& excluding,
                                      std::chrono::seconds window) {
    if (scope.kind_codes.empty() && scope.part_codes.empty())
        return {};
    if (window <= std::chrono::seconds::zero())
        return {};

    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select r.id::text"
        " from ores_inbox_approval_requests_tbl r"
        " where r.valid_to = ores_utility_infinity_timestamp_fn()"
        " and (r.kind_code = any(string_to_array($1::text, ','))"
        "      or exists ("
        "        select 1 from ores_inbox_approval_decisions_tbl d"
        "        where d.request_id = r.id"
        "          and d.decided_by = $3::uuid"
        "          and d.decision_code in ('approve', 'refuse')"
        "          and d.valid_to = ores_utility_infinity_timestamp_fn()))"
        " and r.state_code <> all(string_to_array($2::text, ','))"
        " and (case when r.kind_code = 'iam.write_by_agent' then r.requested_by = $3::uuid"
        "      else r.requested_by <> $3::uuid end)"
        " and r.valid_from >= clock_timestamp() - make_interval(secs => $4::double precision)"
        " order by r.valid_from desc"
        " limit $5::int",
        {joined(scope.kind_codes),
         std::string(open_state_codes),
         boost::uuids::to_string(excluding),
         std::to_string(window.count()),
         std::to_string(answered_tail_limit)},
        lg(),
        "Reading the approval requests answered recently");

    std::vector<std::string> ids;
    ids.reserve(rows.size());
    for (const auto& row : rows) {
        if (!row.empty() && row.front())
            ids.push_back(*row.front());
    }
    if (ids.empty())
        return {};

    repository::approval_request_repository repo;
    auto answered = repo.read_latest(ctx_, ids);
    // The store orders a read by key, so the answer's own order is put back.
    std::ranges::sort(answered, std::greater{}, &domain::approval_request::recorded_at);
    return answered;
}

request_page
approval_lifecycle::raised_by(const boost::uuids::uuid& account_id, int offset, int limit) {
    messaging::approval_requests_filter mine;
    mine.requested_by = account_id;

    repository::approval_request_repository repo;
    request_page page;
    page.total = static_cast<int>(repo.get_total_request_count(ctx_, mine));
    page.requests =
        repo.read_latest(ctx_,
                         static_cast<std::uint32_t>(std::max(offset, 0)),
                         static_cast<std::uint32_t>(clamp_limit(limit)),
                         ores::utility::domain::order{.field = "requested_at", .descending = true},
                         mine);
    return page;
}

std::vector<expired_request> approval_lifecycle::expire_overdue() {
    // The sweep runs from the scheduler, so no person is asking and there is no
    // actor to name. The store still requires one, because the row it writes
    // records who closed the request, and the honest answer is the service that
    // ran the sweep.
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select request_id::text, tenant_id::text, kind_code, requested_by::text"
        " from ores_inbox_expire_approval_requests_fn($1)",
        {ctx_.service_account()},
        lg(),
        "Closing the approval requests nobody answered");

    std::vector<expired_request> expired;
    expired.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() != 4)
            continue;
        expired_request e{.request_id = row[0].value_or(""),
                          .tenant_id = row[1].value_or(""),
                          .kind_code = row[2].value_or(""),
                          .requested_by = row[3].value_or("")};
        ORES_LOG_SEV(lg(), info) << "Request " << e.request_id << " (" << e.kind_code
                                 << ") expired undecided.";
        tell_expired(e);
        expired.push_back(std::move(e));
    }
    return expired;
}

std::vector<stalled_apply>
approval_lifecycle::stalled_applies(std::chrono::system_clock::time_point as_of) {
    // Seconds as a double hold a moment to well under a millisecond, which is
    // far finer than a window counted in hours.
    const auto epoch_seconds = std::chrono::duration<double>(as_of.time_since_epoch()).count();
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select request_id::text, tenant_id::text, kind_code, requested_by::text,"
        " apply_workflow_type, approved_at::text, over_window::text"
        " from ores_inbox_stalled_applies_fn(to_timestamp($1::double precision))",
        {std::to_string(epoch_seconds)},
        lg(),
        "Reading the approved requests whose apply has not finished");

    std::vector<stalled_apply> stalled;
    stalled.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() != 7) {
            ORES_LOG_SEV(lg(), warn) << "A stalled apply came back with " << row.size()
                                     << " columns instead of 7, so it was skipped.";
            continue;
        }
        stalled.push_back(stalled_apply{
            .request_id = row[0].value_or(""),
            .tenant_id = row[1].value_or(""),
            .kind_code = row[2].value_or(""),
            .requested_by = row[3].value_or(""),
            .apply_workflow_type = row[4].value_or(""),
            .approved_at = row[5] ? ores::platform::time::datetime::to_iso8601_utc(
                                        ores::platform::time::datetime::from_db_string(*row[5])) :
                                    std::string(),
            .over_window = row[6].value_or("") == "true"});
    }
    return stalled;
}

std::vector<expiring_request> approval_lifecycle::remind_expiring(std::chrono::seconds window) {
    if (window <= std::chrono::seconds::zero())
        return {};

    // The sweep runs from the scheduler, so no person is asking. The read
    // crosses every tenant and touches no row, so it needs no actor; the notice
    // it raises needs one, and the service that ran the sweep is the honest
    // answer.
    const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
        ctx_,
        "select request_id::text, tenant_id::text, kind_code, requested_by::text,"
        " expires_at::text from ores_inbox_remind_expiring_approval_requests_fn($1::double "
        "precision)",
        {std::to_string(window.count())},
        lg(),
        "Reading the approval requests close to their deadline");

    std::vector<expiring_request> expiring;
    expiring.reserve(rows.size());
    for (const auto& row : rows) {
        if (row.size() != 5)
            continue;
        expiring_request e{
            .request_id = row[0].value_or(""),
            .tenant_id = row[1].value_or(""),
            .kind_code = row[2].value_or(""),
            .requested_by = row[3].value_or(""),
            .expires_at = row[4] ? ores::platform::time::datetime::to_iso8601_utc(
                                       ores::platform::time::datetime::from_db_string(*row[4])) :
                                   std::string()};
        ORES_LOG_SEV(lg(), info) << "Request " << e.request_id << " (" << e.kind_code
                                 << ") is close to its deadline at " << e.expires_at << ".";
        tell_expiring(e);
        expiring.push_back(std::move(e));
    }
    return expiring;
}

void approval_lifecycle::tell_expiring(const expiring_request& expiring) {
    try {
        const auto tenant = utility::uuid::tenant_id::from_string(expiring.tenant_id);
        if (!tenant)
            throw std::runtime_error("bad tenant " + expiring.tenant_id);
        const auto k = kind(expiring.kind_code);
        if (!k)
            throw std::runtime_error("no such kind " + expiring.kind_code);

        // The sweep runs as a service account that lives in the system tenant,
        // while the people to warn live in the request's tenant. The deciders
        // are resolved where they are and the notice is raised there, so
        // warning one tenant's deciders does not need the service to hold their
        // permission.
        const auto system_ctx =
            ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.service_account());
        const auto raiser = notification_center(system_ctx).actor_account_id();
        if (!raiser)
            throw std::runtime_error("the service account was not found");

        notification_center center(ctx_.with_tenant(*tenant, ctx_.service_account()));
        auto deciders = center.holders_of(k->decide_permission_code);
        // A person never decides their own request, and the warning is that
        // somebody should, so the one person it must not reach is the asker.
        std::erase(deciders, expiring.requested_by);
        if (deciders.empty())
            return;

        // The message names the kind as a person reads it, which is a name and
        // not the code the row carries.
        messaging::raise_notification_request n{
            .kind_code = "inbox.approval_expiring",
            .link_route = "requests",
            .link_id = expiring.request_id,
            .arguments = {{.name = "kind", .value = k->name},
                          {.name = "deadline", .value = expiring.expires_at}},
            .account_ids = {},
            .audience_permission_code = k->decide_permission_code};
        center.raise(n, deciders, *raiser);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Request " << expiring.request_id
                                 << " is close to its deadline, but its deciders were not told: "
                                 << e.what();
    }
}

void approval_lifecycle::tell_expired(const expired_request& expired) {
    try {
        const auto tenant = utility::uuid::tenant_id::from_string(expired.tenant_id);
        if (!tenant)
            throw std::runtime_error("bad tenant " + expired.tenant_id);
        // The service account that runs the sweep lives in the system tenant,
        // while the person to tell lives in theirs. The raiser is resolved
        // where it lives, and the notice is raised where the person is, so a
        // sweep of one tenant's request does not need the service to have an
        // account in that tenant.
        const auto system_ctx =
            ctx_.with_tenant(utility::uuid::tenant_id::system(), ctx_.service_account());
        const auto raiser = notification_center(system_ctx).actor_account_id();
        if (!raiser)
            throw std::runtime_error("the service account was not found");

        // The message names the kind as a person reads it, which is a name and
        // not the code the row carries.
        const auto k = kind(expired.kind_code);
        messaging::raise_notification_request n{
            .kind_code = "inbox.approval_expired",
            .link_route = "requests",
            .link_id = expired.request_id,
            .arguments = {{.name = "kind", .value = k ? k->name : expired.kind_code}},
            .account_ids = {expired.requested_by},
            .audience_permission_code = ""};
        notification_center(ctx_.with_tenant(*tenant, ctx_.service_account()))
            .raise(n, n.account_ids, *raiser);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), warn) << "Request " << expired.request_id
                                 << " expired, but the person who asked was not told: " << e.what();
    }
}

}
