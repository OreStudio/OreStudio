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
 * Template: cpp_domain_type_table_io.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_COMPUTE_API_DOMAIN_APP_VERSION_EXPECTED_CHANGE_TABLE_IO_HPP
#define ORES_COMPUTE_API_DOMAIN_APP_VERSION_EXPECTED_CHANGE_TABLE_IO_HPP

#include "ores.compute.api/domain/app_version_expected_change.hpp"
#include "ores.compute.api/export.hpp"
#include <iosfwd>
#include <vector>

namespace ores::compute::domain {

/**
 * @brief Dumps the app_version_expected_change objects to a stream in table format.
 */
ORES_COMPUTE_API_EXPORT std::ostream& operator<<(std::ostream& s,
                                                 const std::vector<app_version_expected_change>& v);

}

#endif
