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
    "app/application.cpp"
    "app/host.cpp"
    "app/official_adapter.cpp"
    "config/options.cpp"
    "config/parser.cpp"
    "domain/banxico.cpp"
    "domain/bcb.cpp"
    "domain/bcch.cpp"
    "domain/boc.cpp"
    "domain/boe.cpp"
    "domain/boj.cpp"
    "domain/cnb.cpp"
    "domain/ecb.cpp"
    "domain/frankfurter.cpp"
    "domain/fred.cpp"
    "domain/mas.cpp"
    "domain/norges_bank.cpp"
    "domain/nyfed.cpp"
    "domain/published_text.cpp"
    "domain/rba.cpp"
    "domain/riksbank.cpp"
    "domain/secret.cpp"
    "domain/source_feed.cpp"
    "domain/stoppable_transport.cpp"
    "domain/treasury.cpp"
    "main.cpp"
)

# The headers are listed for the install and IDE targets.
set(HEADERS
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/app/application.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/app/host.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/app/official_adapter.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/config/options.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/config/parser.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/config/parser_exception.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/banxico.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/bcb.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/bcch.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/boc.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/boe.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/boj.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/cnb.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/ecb.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/fetcher.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/frankfurter.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/fred.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/mas.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/norges_bank.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/nyfed.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/published_text.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/rba.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/riksbank.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/secret.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/source_feed.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/stoppable_transport.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/domain/treasury.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/export.hpp"
    "${CMAKE_CURRENT_SOURCE_DIR}/../include/ores.marketdata.official/ores.marketdata.official.hpp"
)
