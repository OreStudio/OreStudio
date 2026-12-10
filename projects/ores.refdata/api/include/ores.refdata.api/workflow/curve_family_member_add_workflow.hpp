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
#ifndef ORES_REFDATA_API_WORKFLOW_CURVE_FAMILY_MEMBER_ADD_WORKFLOW_HPP
#define ORES_REFDATA_API_WORKFLOW_CURVE_FAMILY_MEMBER_ADD_WORKFLOW_HPP

#include "ores.refdata.api/export.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/shaped_wire_traits.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <string>
#include <string_view>
#include <tuple>

namespace ores::workflow::service {
class workflow_registry;
}

namespace ores::refdata::workflow {

inline constexpr std::string_view curve_family_member_add_workflow_type =
    "curve_family_member_add_workflow";
inline constexpr std::string_view create_curve_member_series_subject =
    "marketdata.v1.steps.create_curve_member_series";
inline constexpr std::string_view write_curve_family_member_subject =
    "refdata.v1.steps.write_curve_family_member";

/**
 * @brief A new projection member of a curve family, as the start states it.
 *
 * The member is a copy of an existing projection blueprint of the currency,
 * re-pointed at the family's anchor. The starter fixes the identifiers of the
 * new blueprint and of its output series before the run, so a step that runs
 * twice writes the same rows and not a second member.
 */
struct curve_family_member_add_request {
    std::string tenant_id;
    std::string party_id;
    std::string currency_code;
    std::string anchor_config_id;
    std::string source_config_id;
    std::string config_id;
    std::string output_series_id;
    std::string name;
    std::string modified_by;
    std::string change_reason_code;
    std::string change_commentary;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<curve_family_member_add_request>) {
    using R = curve_family_member_add_request;
    return ::ores::utility::codec::field_list{
        utility::codec::field{"tenant_id", &R::tenant_id},
        utility::codec::field{"party_id", &R::party_id},
        utility::codec::field{"currency_code", &R::currency_code},
        utility::codec::field{"anchor_config_id", &R::anchor_config_id},
        utility::codec::field{"source_config_id", &R::source_config_id},
        utility::codec::field{"config_id", &R::config_id},
        utility::codec::field{"output_series_id", &R::output_series_id},
        utility::codec::field{"name", &R::name},
        utility::codec::field{"modified_by", &R::modified_by},
        utility::codec::field{"change_reason_code", &R::change_reason_code},
        utility::codec::field{"change_commentary", &R::change_commentary}};
}
static_assert(::ores::utility::codec::names_every_member<curve_family_member_add_request>(),
              "curve_family_member_add_request has a member its wire shape does not name");

/**
 * @brief Registers the curve_family_member_add_workflow definition.
 *
 * Two steps, each idempotent and each owned by the service that owns its rows:
 *  - series: marketdata writes the member's output series, which a blueprint
 *    must name before its first build;
 *  - member: refdata writes the blueprint and its pillars, copied from the
 *    source projection and discounting off the family's anchor.
 *
 * The series comes first because the blueprint names it. The policy is stop: a
 * series with no blueprint is unused and harmless, and the recovery wanted is a
 * retry of the step that failed.
 */
ORES_REFDATA_API_EXPORT void
register_curve_family_member_add_workflow(ores::workflow::service::workflow_registry& registry);

}

template <>
struct ores::utility::codec::wire_traits<ores::refdata::workflow::curve_family_member_add_request>
    : ores::utility::codec::shaped_wire_traits<
          ores::refdata::workflow::curve_family_member_add_request> {};

#endif
