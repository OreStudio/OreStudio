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
 * Template: cpp_domain_type_mapper.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_IAM_CORE_REPOSITORY_ACCOUNT_SIGNUP_REQUEST_MAPPER_HPP
#define ORES_IAM_CORE_REPOSITORY_ACCOUNT_SIGNUP_REQUEST_MAPPER_HPP

#include "ores.iam.api/domain/account_signup_request.hpp"
#include "ores.iam.core/export.hpp"
#include "ores.iam.core/repository/account_signup_request_entity.hpp"
#include "ores.logging/logger.hpp"

namespace ores::iam::repository {

/**
 * @brief Maps account_signup_request domain entities to data storage layer and vice-versa.
 */
class ORES_IAM_CORE_EXPORT account_signup_request_mapper {
private:
    inline static std::string_view logger_name =
        "ores.iam.repository.account_signup_request_mapper";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    static domain::account_signup_request map(const account_signup_request_entity& v);
    static account_signup_request_entity map(const domain::account_signup_request& v);

    static std::vector<domain::account_signup_request>
    map(const std::vector<account_signup_request_entity>& v);
    static std::vector<account_signup_request_entity>
    map(const std::vector<domain::account_signup_request>& v);
};

}

#endif
