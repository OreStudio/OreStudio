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
/**
 * AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
 * Template: cpp_domain_type_mapper.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.refdata.core/repository/derivation_method_note_mapper.hpp"
#include "ores.database/repository/mapper_helpers.hpp"
#include "ores.refdata.api/domain/derivation_method_note.hpp"
#include "ores.refdata.api/domain/derivation_method_note_json_io.hpp" // IWYU pragma: keep.
#include "ores.refdata.core/repository/derivation_method_note_entity.hpp"
#include <string>
#include <vector>

namespace ores::refdata::repository {

using namespace ores::logging;
using namespace ores::database::repository;

domain::derivation_method_note
derivation_method_note_mapper::map(const derivation_method_note_entity& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping db entity: " << v;

    domain::derivation_method_note r;
    r.version = v.version;
    r.tenant_id = v.tenant_id;
    r.derivation_kind = v.derivation_kind;
    r.method_version = v.method_version;
    r.name = v.name;
    r.assumptions = v.assumptions;
    r.fits = v.fits;
    r.does_not_fit = v.does_not_fit;
    r.initialisation = v.initialisation;
    r.knowledge_page = v.knowledge_page;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;
    r.recorded_at = v.valid_from;

    ORES_LOG_SEV(lg(), trace) << "Mapped db entity. Result: " << r;
    return r;
}

derivation_method_note_entity
derivation_method_note_mapper::map(const domain::derivation_method_note& v) {
    ORES_LOG_SEV(lg(), trace) << "Mapping domain entity: " << v;

    derivation_method_note_entity r;
    r.derivation_kind = v.derivation_kind;
    r.method_version = v.method_version;
    r.tenant_id = v.tenant_id;
    r.version = v.version;
    r.name = v.name;
    r.assumptions = v.assumptions;
    r.fits = v.fits;
    r.does_not_fit = v.does_not_fit;
    r.initialisation = v.initialisation;
    r.knowledge_page = v.knowledge_page;
    r.modified_by = v.modified_by;
    r.performed_by = v.performed_by;
    r.change_reason_code = v.change_reason_code;
    r.change_commentary = v.change_commentary;

    ORES_LOG_SEV(lg(), trace) << "Mapped domain entity. Result: " << r;
    return r;
}

std::vector<domain::derivation_method_note>
derivation_method_note_mapper::map(const std::vector<derivation_method_note_entity>& v) {
    return map_vector<derivation_method_note_entity, domain::derivation_method_note>(
        v, [](const auto& ve) { return map(ve); }, lg(), "db entities");
}

std::vector<derivation_method_note_entity>
derivation_method_note_mapper::map(const std::vector<domain::derivation_method_note>& v) {
    return map_vector<domain::derivation_method_note, derivation_method_note_entity>(
        v, [](const auto& ve) { return map(ve); }, lg(), "domain entities");
}

}
