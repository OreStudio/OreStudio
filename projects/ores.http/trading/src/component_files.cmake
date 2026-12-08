# -*- mode: cmake; cmake-tab-width: 4; indent-tabs-mode: nil -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
# Template: cmake_component_files_src.mustache
# To modify, update the template and regenerate.
set(files
    "routes/trading/book_routes.cpp"
    "routes/trading/booking_routes.cpp"
    "routes/trading/product_routes.cpp"
    "routes/trading/schedule_generation_routes.cpp"
    "routes/trading/structure_routes.cpp"
    "routes/trading/trade_read_routes.cpp"
    "routes/trading/trading_routes.cpp"
    "routes/trading/trading_view_routes.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/ores.http.trading.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/book_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/booking_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/product_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/schedule_generation_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/structure_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/trade_read_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/trading_routes.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.http/routes/trading/trading_view_routes.hpp"
)
