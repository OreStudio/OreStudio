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
 * FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along with
 * this program; if not, write to the Free Software Foundation, Inc., 51 Franklin
 * Street, Fifth Floor, Boston, MA 02110-1301, USA.
 *
 */
#include "ores.iam.client/client/tenant_session.hpp"
#include "ores.utility/version/version.hpp"
#include <chrono>
#include <cstdlib>
#include <iostream>
#include <string_view>

/*
 * Uses one library with no ORE Studio dependencies and one with many, so the
 * check covers the generated version header, the transitive links and the
 * runtime search path from one installed library to the next.
 */
int main() {
    using namespace std::chrono_literals;

    const std::string_view triplet(ores::utility::version::platform_triplet());
    std::cout << "ORE Studio " << ORES_VERSION << " for " << triplet << "\n";
    if (triplet.empty())
        return EXIT_FAILURE;

    ores::iam::client::tenant_session session("acme", 60s);
    const auto now = std::chrono::system_clock::now();
    if (!session.needs_entry(now))
        return EXIT_FAILURE;

    session.entered("token", 3600, now);
    if (session.needs_entry(now) || !session.needs_entry(now + 3600s))
        return EXIT_FAILURE;

    std::cout << "tenant_session behaves as documented\n";
    return EXIT_SUCCESS;
}
