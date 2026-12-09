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
#ifndef ORES_INBOX_CORE_SERVICE_APPROVAL_LIFECYCLE_HPP
#define ORES_INBOX_CORE_SERVICE_APPROVAL_LIFECYCLE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.inbox.api/domain/approval_kind.hpp"
#include "ores.inbox.api/domain/approval_part.hpp"
#include "ores.inbox.api/domain/approval_request.hpp"
#include "ores.inbox.core/export.hpp"
#include "ores.logging/logger.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <optional>
#include <string>
#include <vector>

namespace ores::inbox::service {

/**
 * @brief What a decision on a request came to.
 *
 * The outcome is one of the protocol's outcome names: ok, missing, conflict
 * or invalid. The state and version are the request's afterwards, so a screen
 * shows where the request now stands even when the decision was refused.
 */
struct decision_result {
    std::string outcome;
    std::string message;
    std::string state_code;
    int version = 0;
};

/**
 * @brief One page of requests and the size of the whole list.
 */
struct request_page {
    std::vector<domain::approval_request> requests;
    int total = 0;
};

/**
 * @brief What a caller may decide: whole kinds, and the parts whose answers
 * are theirs.
 *
 * A request that names parts is decided by part rather than by count, so the
 * permission its kind names reaches none of its deciders. The caller resolves
 * each catalogue entry's permission against the permissions it holds and states
 * the codes here, so this class never evaluates a permission.
 */
struct decidable_scope {
    std::vector<std::string> kind_codes;
    std::vector<std::string> part_codes;
};

/**
 * @brief A request the sweep closed because nobody answered it.
 */
struct expired_request {
    std::string request_id;
    std::string tenant_id;
    std::string kind_code;
    std::string requested_by;
};

/**
 * @brief An approved request whose apply has not finished.
 *
 * The kind names the workflow that applies it. over_window says the kind's
 * window for retrying has ended, so the request is not retried again.
 */
struct stalled_apply {
    std::string request_id;
    std::string tenant_id;
    std::string kind_code;
    std::string requested_by;
    std::string apply_workflow_type;
    std::string approved_at;
    bool over_window = false;
};

/**
 * @brief Where one part of a request stands.
 *
 * The state is approved or refused when the part has answered, waiting when its
 * turn has come, and later when an earlier part must answer first.
 */
struct part_progress {
    std::string code;
    std::string name;
    int answer_order = 0;
    std::string state;
    std::string decided_by;
    std::optional<std::chrono::system_clock::time_point> decided_at;
    std::string comment;
};

/**
 * @brief A request whose deadline is close, and the people who may answer it.
 */
struct expiring_request {
    std::string request_id;
    std::string tenant_id;
    std::string kind_code;
    std::string requested_by;
    std::string expires_at;
};

/**
 * @brief The setting that states whether this installation enforces approvals.
 *
 * The value is @c enforced or @c auto_approved. A deployment that answers
 * @c auto_approved approves every request as it is raised, so a test bed or a
 * demonstration never waits on a click it will always be given.
 */
inline constexpr std::string_view approvals_mode_setting_name = "system.approvals.mode";

/// The value of @ref approvals_mode_setting_name that closes every raise.
inline constexpr std::string_view auto_approved_mode = "auto_approved";

/// The value that keeps the maker and checker pair.
inline constexpr std::string_view enforced_mode = "enforced";

/// Whether a tenant enforces approvals, and who stated it.
struct approvals_mode_state final {
    bool enforced = true;
    /// False when the installation states the mode for this tenant.
    bool stated_by_tenant = false;
    std::string set_by;
    std::string reason;
    std::chrono::system_clock::time_point set_at{};
    int version = 0;
};

/**
 * @brief Which rule closed a request without a person.
 *
 * The rule is written on the request and named in its decision, so a reader
 * always knows why nobody signed: the deployment does not enforce approvals, the
 * kind accepts a raise in the system tenant, or the kind accepts every raise.
 */
enum class auto_approval_rule {
    deployment,
    tenant,
    system_tenant,
    every_request,
};

/// The code @ref auto_approval_rule is written as, on the request and its decision.
[[nodiscard]] ORES_INBOX_CORE_EXPORT std::string_view code_of(auto_approval_rule rule);

/**
 * @brief What a raise reads before its transaction opens.
 *
 * The rule that closes the raise, the account that closes it and the mode its
 * decision names are configuration, read for the whole tenant and from the
 * system tenant. A transaction's tenant and parties are fixed when it opens, and
 * a second connection taken while it holds one can wait on a bounded pool for
 * ever, so a raise inside a unit of work is handed these instead of reading them.
 */
struct raise_policy final {
    std::optional<auto_approval_rule> rule;
    std::optional<boost::uuids::uuid> system_actor;
    approvals_mode_state mode;
};

/**
 * @brief The approval request lifecycle: raising, deciding and the two reads
 * a person works from.
 *
 * Deciding runs in the database as one statement, so a decision and the
 * state it moves the request to are written together. Permission checks are
 * the caller's: this class trusts that the decider may decide.
 */
class ORES_INBOX_CORE_EXPORT approval_lifecycle {
private:
    [[nodiscard]] static auto& lg() {
        static auto instance = ores::logging::make_logger("ores.inbox.service.approval_lifecycle");
        return instance;
    }

public:
    explicit approval_lifecycle(const ores::database::context& ctx);

    /**
     * @brief The account the context's actor signs in as, if any.
     */
    std::optional<boost::uuids::uuid> actor_account_id();

    /**
     * @brief Whether this installation enforces approvals.
     *
     * Read from @ref approvals_mode_setting_name, in the caller's tenant first
     * and then in the installation's, so a tenant may state it for itself. A
     * setting that cannot be read, or that names a value this build does not
     * know, is the enforcing answer: a deployment that cannot say whether it
     * enforces approvals keeps the pair.
     */
    [[nodiscard]] bool enforces_approvals() const;

    /**
     * @brief The approvals mode of the caller's tenant, and who stated it.
     *
     * Read as the tenant and not as the caller's party, because the setting
     * lives under the tenant's system party and a person working in another
     * party is still bound by it.
     */
    [[nodiscard]] approvals_mode_state approvals_mode() const;

    /// Writes a new version of the tenant's approvals mode, with the reason.
    void set_approvals_mode(bool auto_approved, const std::string& reason);

    /**
     * @brief Which rule closes this raise without a person, or nothing when one decides it.
     *
     * The approvals mode comes first and speaks for every kind, with parts or
     * without. Where approvals are enforced, a request that names parts is
     * decided by its parts whatever its kind's rule says: the parts are people
     * answering.
     */
    [[nodiscard]] std::optional<auto_approval_rule>
    auto_approval_of(const domain::approval_kind& kind, bool names_parts) const;

    /**
     * @brief A kind of request, read from the system tenant's catalogue.
     */
    std::optional<domain::approval_kind> kind(const std::string& code);

    /**
     * @brief Every kind of request.
     */
    std::vector<domain::approval_kind> kinds();

    /**
     * @brief The current version of a request, if it exists.
     */
    std::optional<domain::approval_request> request(const std::string& id);

    /**
     * @brief Whether the context's actor may raise a request of this kind.
     *
     * A kind names the maker's permission beside the checker's. A kind that
     * names none keeps the rule it had: the raise is the owning component's to
     * gate, so anybody the component let through may raise.
     *
     * A context that carries no permission list is the service's own, and its
     * permission checks pass: no production service runs that way, and a test
     * that builds a context without one is saying it is trusted.
     */
    [[nodiscard]] bool may_raise(const domain::approval_kind& kind) const;

    /**
     * @brief Whether the context's actor may decide a request of this kind.
     *
     * The queue is filtered by the same answer, so a person who may not decide
     * a kind neither sees it nor is offered it.
     */
    [[nodiscard]] bool may_decide(const domain::approval_kind& kind) const {
        return holds(kind.decide_permission_code);
    }

    /**
     * @brief The kinds and parts the context's actor may decide.
     *
     * What a queue read is filtered by: a request whose kind, or whose open
     * part, is in this scope is one the actor may answer.
     */
    [[nodiscard]] decidable_scope decidable_by_role();

    /**
     * @brief The system account a kind with no approvals closes a request as.
     *
     * The rule that a decider is not the asker refuses a decision by the asker,
     * so a request that needs nobody is closed by the system rather than by the
     * person who raised it. The account is the service's own, resolved where it
     * lives: the system tenant, because the services are the system tenant's
     * people. A person's decision and the system's close then never read the
     * same way.
     *
     * Absent when the context names no service account, or when that account
     * holds no row: a close that cannot name the system names nobody, and the
     * caller must say so rather than write the asker down as the decider.
     */
    std::optional<boost::uuids::uuid> system_actor_account_id();

    /**
     * @brief Raises a request of a kind for an account.
     *
     * The request expires when the kind says, or never, and it starts waiting
     * on a decider.
     *
     * A raise a policy covers (see @ref auto_approval_of) needs nobody: the
     * request is written and then closed approved in the same act, with the
     * system actor as its decider, the rule on the request, and a comment that
     * states the policy in words. A reader of the record therefore sees one
     * approved request that says why nobody signed, and never a silent write.
     * The owning component applies it afterwards, as it applies any approved
     * request.
     *
     * A request that names parts is decided by part rather than by count, so
     * the parts still answer it and no rule of its kind closes it. The
     * approvals mode is not a rule of a kind: where approvals are not enforced
     * it closes a request that names parts as it closes any other, and that
     * request is written with no part.
     *
     * @throws std::logic_error when a kind asks for no approvals and no policy
     * covers the raise, because such a request could only ever wait.
     * @throws std::runtime_error when a policy closes the raise and the system
     * actor cannot be named.
     */
    domain::approval_request raise(const domain::approval_kind& kind,
                                   const std::string& reason,
                                   const boost::uuids::uuid& requested_by,
                                   const std::vector<std::string>& part_codes = {});

    /**
     * @brief Reads what a raise of a kind needs, before any transaction opens.
     *
     * Call it on a context bound to no transaction, then raise inside the unit
     * of work with the policy it returns.
     */
    raise_policy policy_for(const domain::approval_kind& kind, bool names_parts);

    /**
     * @brief Raises as @ref raise does, with the policy read before the
     * transaction opened, so the raise only writes.
     */
    domain::approval_request raise_under(const raise_policy& policy,
                                         const domain::approval_kind& kind,
                                         const std::string& reason,
                                         const boost::uuids::uuid& requested_by,
                                         const std::vector<std::string>& part_codes = {});

    /**
     * @brief The parts a request needs, with the order each answers in.
     *
     * Empty for a request of a kind that names one decider permission and a
     * count. Lowest answer order first, then by display order.
     */
    std::vector<domain::approval_part> parts_of(const std::string& request_id);

    /**
     * @brief The parts a request still waits on whose turn has come.
     *
     * A part is open when it has not approved and every part of an earlier
     * answer order has.
     */
    std::vector<domain::approval_part> open_parts_of(const std::string& request_id);

    /**
     * @brief Where each part of a request stands, in the order the parts answer.
     *
     * A part that has answered names who answered and when. Empty for a request
     * that names no parts.
     */
    std::vector<part_progress> progress_of(const std::string& request_id);

    /**
     * @brief The parts a kind of request names, in the order they answer.
     *
     * Empty for a kind that names none, which is decided by the decider
     * permission and the approval count its own row carries. A kind that names
     * parts names one for each part of the thing it governs, and a request
     * takes the parts of the parts of the thing it touches.
     */
    std::vector<std::string> part_codes_of_kind(const std::string& kind_code);

    /**
     * @brief A part, read from the system tenant's catalogue.
     */
    std::optional<domain::approval_part> part(const std::string& code);

    /**
     * @brief Every part, read from the system tenant's catalogue.
     *
     * The caller resolves each part's decider permission into a
     * @c decidable_scope, so this is the catalogue a person's queue is read
     * against.
     */
    std::vector<domain::approval_part> parts();

    /**
     * @brief Writes a decision and moves the request to the state the
     * decisions reach, in one statement.
     *
     * A hold names one of the hold reason lookup's codes, so a parked request
     * says what it waits for in words a report groups by. The lookup refuses a
     * code it does not hold, and says which ones it does.
     */
    decision_result decide(const std::string& request_id,
                           int version,
                           const std::string& decision_code,
                           const boost::uuids::uuid& decided_by,
                           const std::string& comment,
                           const std::string& part_code = "",
                           const std::string& hold_reason_code = "");

    /**
     * @brief Moves an approved request to apply_failed, with the reason in the
     * row's commentary.
     *
     * The owning component calls this when applying the request's changes is
     * refused for a reason that cannot change. It is not a decision. Only an
     * approved request moves, and a request already in apply_failed answers ok
     * so a repeated call changes nothing.
     */
    decision_result fail_apply(const std::string& request_id, const std::string& reason);

    /**
     * @brief The open requests the caller may decide and did not raise, oldest
     * first.
     *
     * A request is the caller's when it names no parts and its kind is in the
     * scope, or when a part it names is open and in the scope. A part is open
     * when it has not approved and every part of an earlier answer order has,
     * so a part decider sees a request when its turn comes and not before.
     */
    request_page
    queue(const decidable_scope& scope, const boost::uuids::uuid& excluding, int offset, int limit);

    /**
     * @brief The requests the caller may decide, not raised by them, that were
     * answered within a window, newest answer first.
     *
     * A request leaves the open queue the moment it is answered, so the person
     * who answered it has nothing to look at when a notice links back to what
     * happened. This is the tail that keeps it in view. The window holds the
     * requests of the caller's kinds, and every request the caller answered
     * themselves, whatever part they answered for.
     *
     * The answer is the moment the request's current version was written,
     * which for an answered request is the moment of the answer. A window of
     * zero answers nothing.
     */
    std::vector<domain::approval_request> recently_answered(const decidable_scope& scope,
                                                            const boost::uuids::uuid& excluding,
                                                            std::chrono::seconds window);

    /**
     * @brief The requests an account raised, newest first.
     */
    request_page raised_by(const boost::uuids::uuid& account_id, int offset, int limit);

    /**
     * @brief Closes every open request past its kind's deadline, across every
     * tenant, and tells each person who asked.
     *
     * A request nobody looks at is the case a queue rots on, so this runs on
     * its own rather than waiting for a decider to reach for one. It is
     * idempotent: a request it already closed is no longer open, so a repeated
     * run changes nothing.
     */
    std::vector<expired_request> expire_overdue();

    /**
     * @brief Warns the deciders of every open request whose deadline falls
     * inside a window, across every tenant.
     *
     * The other half of the deadline: the sweep that closes what nobody
     * answered keeps the queue moving, and this gives the person who may answer
     * the chance the deadline was there to give. A request is warned about
     * once, and the notice already raised is what says so.
     */
    std::vector<expiring_request> remind_expiring(std::chrono::seconds window);

    /**
     * @brief The approved requests whose apply has not finished, across every
     * tenant, oldest first.
     *
     * The read is the scheduled retry's, so it acts as the service and touches
     * no row. A request is over its window when the window ended before
     * @p as_of.
     */
    std::vector<stalled_apply> stalled_applies(std::chrono::system_clock::time_point as_of);

private:
    /**
     * @brief Tells the person who asked that their request ran out of time.
     *
     * Telling is never the closing: a request closed and untold is better than
     * one told and not closed, so a failure here is logged and swallowed.
     */
    void tell_expired(const expired_request& expired);

    /**
     * @brief Tells the people who may answer that a request is close to its
     * deadline.
     *
     * Warning is never the sweep: a request warned about and not warned about
     * again is better than one the sweep failed on. A request with nobody left
     * to warn is not a failure either, and a failure here is logged and
     * swallowed.
     */
    void tell_expiring(const expiring_request& expiring);

    /**
     * @brief Whether the context's actor holds a permission code.
     *
     * An empty code names no permission, and a context that carries no
     * permission list is the service's own, so both pass.
     */
    [[nodiscard]] bool holds(const std::string& permission_code) const;

    /**
     * @brief Closes a request a policy covers, in one act.
     *
     * The decision, the state it moves the request to and the request's own
     * write are one transaction: a request left waiting on a policy that closes
     * it is a request no person can answer. The decision's comment states the
     * rule in the words a person reads.
     */
    domain::approval_request close_without_approval(const domain::approval_request& request,
                                                    const domain::approval_kind& kind,
                                                    const boost::uuids::uuid& system_actor,
                                                    auto_approval_rule rule,
                                                    const approvals_mode_state& mode);

    ores::database::context ctx_;
};

}

#endif
