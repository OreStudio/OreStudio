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
#ifndef ORES_MARKETDATA_SERVICE_APP_SET_WITHDRAWAL_HPP
#define ORES_MARKETDATA_SERVICE_APP_SET_WITHDRAWAL_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.marketdata.api/messaging/fx_vol_surface_operation_protocol.hpp"
#include "ores.marketdata.service/app/publication_kind_codes.hpp"
#include <optional>
#include <string>
#include <string_view>

namespace ores::marketdata::service::app {

/**
 * @brief The kinds of published set that leave use through this apply.
 *
 * A curve states its withdrawal in four columns of its own. A forward set and a
 * surface do not, and the rows already carry the same four facts: the account is
 * =modified_by=, the instant is the version's own, the reason is
 * =change_reason_code= and the request is named in =change_commentary=. The act
 * therefore follows the pattern these tables already use to mark a supersession,
 * and needs no new column.
 */
enum class set_kind { forward, surface };

/**
 * @brief The kind a caller named, or nothing when it named no kind this apply serves.
 *
 * The kind travels the wire as its own word, because the screens that withdraw a
 * set state which set they show and a caller that named another kind must be
 * refused rather than served a set it did not ask for.
 */
[[nodiscard]] std::optional<set_kind> set_kind_of(std::string_view name);

/**
 * @brief The approval kind a withdrawal of this kind is raised under.
 *
 * A withdrawal is an act of its own and not the reverse of a publish, so it asks
 * a request of its own kind: the kind names the maker who may ask, the decider
 * who may answer and the window the apply holds. The forward set and the surface
 * keep the permission their publish names, because the person who may publish a
 * set is the person who may take one out of use.
 */
[[nodiscard]] std::string_view withdrawal_kind_of(set_kind kind);

/// The reason a withdrawal writes, which is also how a reader knows the set ended.
[[nodiscard]] constexpr std::string_view withdrawal_reason_of(set_kind kind) {
    return kind == set_kind::forward ? "system.forward_withdrawn" : "system.surface_withdrawn";
}

/**
 * @brief What a withdrawal came to, in the words a screen shows.
 */
struct set_withdrawal_result {
    bool success = false;
    std::string message;
    std::string publish_id;
    std::string withdrawn_at;
    std::string withdrawn_by;
};

/**
 * @brief Takes a published forward set or surface out of use.
 *
 * The act writes a new version of the publish record whose reason states the
 * withdrawal and whose commentary names the request, so the sheet a desk priced
 * from stays readable and the record says beside it that the set left use, when,
 * by whom and why.
 *
 * Refused, with the words a person reads: an empty set or reason, a set that does
 * not exist, one that was never published, one that already left use, a request
 * that is not a withdrawal request of this kind, one nobody has approved yet, and
 * one that already ended a set.
 */
set_withdrawal_result withdraw_set(const ores::database::context& ctx,
                                   set_kind kind,
                                   const std::string& publish_id,
                                   const std::string& reason_code,
                                   const std::string& comment,
                                   const std::string& approval_request_id);

}

#endif
