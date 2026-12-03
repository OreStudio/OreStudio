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
#include "ores.marketdata.core/service/manual_fixing_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/repository/unit_of_work.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.api/datum/value.hpp"
#include "ores.marketdata.api/domain/market_fixing.hpp"
#include "ores.marketdata.api/domain/observation_lineage.hpp"
#include "ores.marketdata.core/repository/fixing_read_repository.hpp"
#include "ores.marketdata.core/repository/market_fixing_repository.hpp"
#include "ores.marketdata.core/repository/observation_lineage_repository.hpp"
#include "ores.utility/codec/text_form.hpp"
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <expected>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::marketdata::service {

using namespace ores::logging;

namespace {

[[nodiscard]] auto& manual_fixing_lg() {
    static auto instance = make_logger("ores.marketdata.core.manual_fixing_service");
    return instance;
}

/// The series and the item a request names.
struct stated_item {
    boost::uuids::uuid series_id;
    boost::uuids::uuid party_id;
    std::string item;
};

std::string stated_day_text(std::chrono::year_month_day date) {
    return ores::utility::codec::text_form<std::chrono::year_month_day>::to_text(date);
}

/// The instant the annex keys a stated day by: midnight UTC of that day.
std::chrono::system_clock::time_point annex_instant(std::chrono::year_month_day date) {
    return std::chrono::system_clock::time_point{std::chrono::sys_days{date}};
}

/// The one series of the caller's party that @p item names, or why it names none.
std::expected<stated_item, std::string> locate_item(const ores::database::context& ctx,
                                                    const std::string& item,
                                                    const std::string& provider_code) {
    using namespace ores::marketdata::datum;

    const auto index = oresmd_uri_codec::read_index(item);
    if (!index)
        return std::unexpected("'" + item + "' is not a fixing item: " + index.error());
    const auto canonical = oresmd_uri_codec::write_index(*index);
    if (!canonical)
        return std::unexpected("The item is no URI the codec writes: " + canonical.error());

    const auto found = repository::fixing_read_repository{}.series_of(ctx, item, provider_code);
    if (found.empty())
        return std::unexpected(
            "No series of the party carries the item; a party states a day of an item it holds.");
    if (found.size() > 1)
        return std::unexpected("The item is carried by more than one series; state the provider.");
    return stated_item{found.front().id, found.front().party_id, *canonical};
}

/// The current annex row of @p at the day, which records who stated it and why.
std::optional<domain::observation_lineage> annex_of_day(const ores::database::context& ctx,
                                                        const stated_item& at,
                                                        std::chrono::year_month_day date) {
    const auto annex = repository::observation_lineage_repository{}.read_latest_by_observation(
        ctx, at.series_id, annex_instant(date), at.item);
    if (!annex || annex->point_source_kind != "manual")
        return std::nullopt;
    return annex;
}

}

messaging::state_fixing_response
manual_fixing_service::state(const ores::database::context& ctx,
                             const messaging::state_fixing_request& request) {
    messaging::state_fixing_response response;
    const auto refuse = [&response](std::string message) {
        response.success = false;
        response.message = std::move(message);
        return response;
    };

    if (!request.fixing_date.ok())
        return refuse("'" + stated_day_text(request.fixing_date) + "' is not a day.");
    if (!datum::decimal::parse(request.value))
        return refuse("'" + request.value + "' is not a number.");
    if (request.change_reason_code.empty())
        return refuse("A stated fixing needs a change reason code.");
    if (request.change_commentary.empty())
        return refuse("A stated fixing needs a commentary that says why.");
    const auto party_id = ctx.party_id();
    if (!party_id)
        return refuse("A session with no party cannot state a fixing.");

    const auto at = locate_item(ctx, request.item, request.provider_code);
    if (!at)
        return refuse(at.error());
    if (at->party_id != *party_id)
        return refuse("The item belongs to another party.");

    // One day holds one fixing, so a day the series already holds is refused: the
    // source's own value, or an earlier statement the party must clear first.
    const auto held = repository::fixing_read_repository{}.between(
        ctx, at->series_id, request.fixing_date, request.fixing_date, 1);
    if (!held.empty()) {
        if (held.front().source == stated_source)
            return refuse("The party already stated " + stated_day_text(request.fixing_date) +
                          "; clear the day to state another value.");
        return refuse("The series already holds " + stated_day_text(request.fixing_date) +
                      ", which its source stated.");
    }

    // The actor names who stated the day. A request context carries one; a
    // system-initiated write falls back to the service account, as the manual
    // quote point does.
    const auto actor = ctx.actor().empty() ? ctx.service_account() : ctx.actor();

    // One transaction writes the fixing and its annex: the day reads as stated only
    // when both are present, so a failure in either leaves neither behind.
    ores::database::repository::unit_of_work uow(ctx);
    const auto& txn_ctx = uow.ctx();

    domain::market_fixing fixing;
    fixing.id = boost::uuids::random_generator()();
    fixing.tenant_id = ctx.tenant_id();
    fixing.party_id = *party_id;
    fixing.series_id = at->series_id;
    fixing.fixing_date = request.fixing_date;
    fixing.value = request.value;
    fixing.source = std::string(stated_source);
    repository::market_fixing_repository{}.insert(txn_ctx, fixing);

    domain::observation_lineage annex;
    annex.id = boost::uuids::random_generator()();
    annex.tenant_id = ctx.tenant_id();
    annex.party_id = *party_id;
    annex.series_id = at->series_id;
    annex.observation_datetime = annex_instant(request.fixing_date);
    annex.oresmd_uri = at->item;
    annex.point_source_kind = "manual";
    annex.derivation_config_id = std::nullopt;
    annex.source_as_of = std::nullopt;
    annex.source_series_ids = "[]";
    annex.modified_by = actor;
    annex.performed_by = ctx.service_account();
    annex.change_reason_code = request.change_reason_code;
    annex.change_commentary = request.change_commentary;
    repository::observation_lineage_repository{}.write(txn_ctx, annex);

    uow.commit();
    ORES_LOG_SEV(manual_fixing_lg(), info)
        << "Stated the fixing of " << at->item << " on " << stated_day_text(request.fixing_date);
    response.success = true;
    return response;
}

messaging::clear_stated_fixing_response
manual_fixing_service::clear(const ores::database::context& ctx,
                             const messaging::clear_stated_fixing_request& request) {
    messaging::clear_stated_fixing_response response;
    const auto refuse = [&response](std::string message) {
        response.success = false;
        response.message = std::move(message);
        return response;
    };

    if (!request.fixing_date.ok())
        return refuse("'" + stated_day_text(request.fixing_date) + "' is not a day.");
    const auto party_id = ctx.party_id();
    if (!party_id)
        return refuse("A session with no party stated no fixing.");

    const auto at = locate_item(ctx, request.item, request.provider_code);
    if (!at)
        return refuse(at.error());
    if (at->party_id != *party_id)
        return refuse("The item belongs to another party.");

    // The read that finds the day and the close that releases it share one
    // transaction, so a day that moved on between them is not released twice.
    ores::database::repository::unit_of_work uow(ctx);
    const auto& txn_ctx = uow.ctx();

    const auto statement = annex_of_day(txn_ctx, *at, request.fixing_date);
    if (!statement)
        return refuse("The party did not state " + stated_day_text(request.fixing_date) + ".");

    // Closing, not deleting: the annex keeps the row in its history, so a reader
    // still sees who stated the day and why.
    repository::observation_lineage_repository{}.remove(txn_ctx,
                                                        boost::uuids::to_string(statement->id));

    // The fixing row goes with its annex. The delete rule keeps it in the fixing
    // history, as it does the annex.
    std::vector<std::string> stated_ids;
    for (const auto& row :
         repository::market_fixing_repository{}.read_latest_for_series(txn_ctx, at->series_id))
        if (row.fixing_date == request.fixing_date && row.source == stated_source)
            stated_ids.push_back(boost::uuids::to_string(row.id));
    if (!stated_ids.empty())
        repository::market_fixing_repository{}.remove(txn_ctx, stated_ids);

    uow.commit();
    ORES_LOG_SEV(manual_fixing_lg(), info) << "Released the stated fixing of " << at->item << " on "
                                           << stated_day_text(request.fixing_date);
    response.success = true;
    return response;
}

}
