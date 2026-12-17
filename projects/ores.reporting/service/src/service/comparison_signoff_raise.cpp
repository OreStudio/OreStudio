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
#include "ores.reporting.service/service/comparison_signoff_raise.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.inbox.core/service/approval_announcer.hpp"
#include "ores.inbox.core/service/approval_lifecycle.hpp"
#include "ores.logging/logger.hpp"
#include "ores.reporting.api/workflow/composite_report_workflow.hpp"
#include "ores.reporting.core/repository/comparison_signoff_repository.hpp"
#include "ores.reporting.core/repository/report_instance_repository.hpp"
#include "ores.reporting.core/service/report_definition_service.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <format>
#include <stdexcept>
#include <string>

namespace ores::reporting::service {

namespace {

inline auto& comparison_signoff_raise_lg() {
    static auto instance =
        ores::logging::make_logger("ores.reporting.service.comparison_signoff_raise");
    return instance;
}

constexpr std::uint32_t open_signoffs_page = 100;

constexpr std::string_view engine_comparison_signoff_kind = "reporting.engine_comparison_signoff";

::ores::reporting::messaging::raise_comparison_signoff_response
signoff_refused(ores::utility::domain::outcome why, std::string code, std::string message) {
    ::ores::reporting::messaging::raise_comparison_signoff_response response;
    response.result.outcome = why;
    response.result.code = std::move(code);
    response.result.message = std::move(message);
    return response;
}

}

comparison_signoff_raise_service::comparison_signoff_raise_service(
    const ores::database::context& ctx, boost::uuids::uuid completed)
    : ctx_(ctx)
    , completed_(completed) {}

::ores::reporting::messaging::raise_comparison_signoff_response
comparison_signoff_raise_service::raise(
    const ::ores::reporting::messaging::raise_comparison_signoff_request& request,
    const run_comparison_service::expected_changes_reader& expected_of) const {
    using ores::utility::domain::outcome;

    if (request.reason.empty())
        return signoff_refused(outcome::invalid,
                               "missing_field",
                               "Say why the comparison is ready: the decider reads the reason.");

    // The first version of a run records who started it; every later version is
    // the service moving the run through its states.
    auto versions =
        repository::report_instance_repository{}.read_all(ctx_, request.composite_instance_id);
    if (versions.empty())
        return signoff_refused(
            outcome::missing,
            "not_found",
            std::format("The run {} does not exist.", request.composite_instance_id));
    const auto by_version = [](const auto& a, const auto& b) {
        return a.version < b.version;
    };
    const auto& first = *std::ranges::min_element(versions, by_version);
    const auto& latest = *std::ranges::max_element(versions, by_version);

    const auto definition = report_definition_service(ctx_).get_definition(latest.definition_id);
    if (!definition || definition->report_type != workflow::group_type_diff)
        return signoff_refused(
            outcome::invalid,
            "not_a_diff",
            std::format("The run {} is not a diff composite.", request.composite_instance_id));
    if (latest.fsm_state_id != completed_)
        return signoff_refused(outcome::invalid,
                               "not_completed",
                               std::format("The run {} has not completed, so its comparison "
                                           "is not final.",
                                           request.composite_instance_id));
    // A composite the service started, by a schedule or a trigger, has no
    // person behind it, so anybody who may raise may ask for its sign-off; the
    // inbox still keeps the person who asks from deciding.
    const auto& actor = ctx_.actor();
    if (first.modified_by != ctx_.service_account() && first.modified_by != actor)
        return signoff_refused(outcome::denied,
                               "not_the_starter",
                               std::format("Only {}, who started the run {}, may ask for its "
                                           "comparison to be signed off.",
                                           first.modified_by,
                                           request.composite_instance_id));

    // One request at a time: a second raise while one waits would give the
    // deciders the same comparison twice.
    ::ores::reporting::messaging::comparison_signoffs_filter raised_for;
    raised_for.composite_instance_id = latest.id;
    ores::inbox::service::approval_lifecycle states(ctx_);
    for (const auto& earlier : repository::comparison_signoff_repository{}.read_latest(
             ctx_, 0, open_signoffs_page, {}, raised_for)) {
        const auto request = states.request(boost::uuids::to_string(earlier.request_id));
        if (request && (request->state_code == "waiting" || request->state_code == "held"))
            return signoff_refused(outcome::conflict,
                                   "signoff_open",
                                   std::format("The request {} already asks for this comparison "
                                               "to be signed off, and it is {}.",
                                               boost::uuids::to_string(earlier.request_id),
                                               request->state_code));
    }

    ::ores::reporting::messaging::compare_runs_request compare;
    compare.composite_instance_id = request.composite_instance_id;
    compare.level = "trade";
    compare.tolerance = request.tolerance;
    compare.only_moved = true;
    compare.check_inputs = true;
    compare.classify = true;
    const auto compared = run_comparison_service(ctx_).compare(compare, completed_, expected_of);
    if (compared.result.outcome != outcome::ok) {
        ::ores::reporting::messaging::raise_comparison_signoff_response response;
        response.result = compared.result;
        return response;
    }
    const auto counts = run_comparison_service::counts_of(compared.classified);

    // What a raise needs is read before the unit of work opens, because a
    // context bound to a transaction cannot read for another tenant.
    ores::inbox::service::approval_lifecycle reader(ctx_);
    const auto approval_kind = reader.kind(std::string(engine_comparison_signoff_kind));
    if (!approval_kind)
        throw std::runtime_error(
            std::format("No such kind of request: {}", engine_comparison_signoff_kind));
    const auto policy = reader.policy_for(*approval_kind, false);

    ::ores::reporting::messaging::raise_comparison_signoff_response response;
    {
        // The request and its subject land together: a request that names no
        // comparison would ask a person to sign off nothing they can read.
        ores::database::repository::unit_of_work uow(ctx_);
        const auto& ctx = uow.ctx();
        ores::inbox::service::approval_lifecycle lifecycle(ctx);
        const auto me = lifecycle.actor_account_id();
        if (!me)
            throw std::runtime_error("The signed-in account was not found.");
        const auto raised = lifecycle.raise_under(policy, *approval_kind, request.reason, *me);

        domain::comparison_signoff signoff;
        signoff.id = boost::uuids::random_generator{}();
        signoff.tenant_id = ctx.tenant_id();
        signoff.request_id = raised.id;
        signoff.composite_instance_id = latest.id;
        signoff.expected_count = counts.expected;
        signoff.unexpected_count = counts.unexpected;
        signoff.missing_count = counts.missing;
        signoff.modified_by = actor.empty() ? ctx.service_account() : actor;
        signoff.performed_by = ctx.service_account();
        signoff.change_reason_code = "system.new_record";
        signoff.change_commentary =
            std::format("Sign-off of the comparison of {}", request.composite_instance_id);
        repository::comparison_signoff_repository{}.write(ctx, signoff);
        uow.commit();
        response.request_id = boost::uuids::to_string(raised.id);
    }

    // The request stands whether or not anybody is told, so the telling happens
    // after the commit and a failure there is only logged.
    try {
        ores::inbox::service::approval_lifecycle lifecycle(ctx_);
        const auto raised = lifecycle.request(response.request_id);
        if (raised)
            ores::inbox::service::approval_announcer(ctx_).tell_open_parts(
                lifecycle, *approval_kind, *raised);
    } catch (const std::exception& e) {
        ORES_LOG_SEV(comparison_signoff_raise_lg(), ores::logging::warn)
            << "The request " << response.request_id
            << " stands, and telling its deciders failed: " << e.what();
    }

    response.expected_count = counts.expected;
    response.unexpected_count = counts.unexpected;
    response.missing_count = counts.missing;
    response.result.outcome = outcome::ok;
    return response;
}

}
