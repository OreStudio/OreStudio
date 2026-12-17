/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#include "ores.http.server/config/options.hpp"
#include <ostream>

namespace ores::http::server::config {

std::ostream& operator<<(std::ostream& s, const options& v) {
    s << "options {" << " logging: " << (v.logging.has_value() ? "configured" : "none")
      << " server: " << v.server << " nats.url: " << v.nats.url
      << " http_base_url: " << (v.http_base_url.empty() ? "(derived)" : v.http_base_url)
      << " storage_dir: " << v.storage_dir << " web_dir: " << v.web_dir
      << " site_config: " << v.site_config << " site_env: " << v.site_env
      << " assistant: " << v.assistant_host << ":" << v.assistant_port << " }";
    return s;
}

}
