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
 * Template: cpp_service.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_MARKETDATA_CORE_SERVICE_BUILD_MESSAGE_SERVICE_HPP
#define ORES_MARKETDATA_CORE_SERVICE_BUILD_MESSAGE_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/build_message.hpp"
#include "ores.marketdata.api/messaging/build_message_protocol.hpp"
#include "ores.marketdata.core/export.hpp"
#include "ores.marketdata.core/repository/build_message_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief Service for managing build messages.
 *
 * Provides a higher-level interface for build message operations,
 * wrapping the underlying repository.
 */
class ORES_MARKETDATA_CORE_EXPORT build_message_service {
private:
    inline static std::string_view logger_name = "ores.marketdata.service.build_message_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a build_message_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit build_message_service(const context& ctx);

    /**
     * @brief The protocol operations, one method per subject.
     *
     * A method takes the canonical request and answers its response, so the
     * handler that serves the subject decodes, calls and replies without
     * deciding anything. The result a caller reads -- missing, conflicting,
     * denied -- is filled here, where the storage call that decided it is
     * made, rather than being inferred from an exception.
     */
    /**@{*/
    ::ores::marketdata::messaging::list_build_messages_response
    list_build_messages(const ::ores::marketdata::messaging::list_build_messages_request& request);
    ::ores::marketdata::messaging::get_build_message_response
    get_build_message(const ::ores::marketdata::messaging::get_build_message_request& request);
    ::ores::marketdata::messaging::get_many_build_messages_response get_many_build_messages(
        const ::ores::marketdata::messaging::get_many_build_messages_request& request);
    ::ores::marketdata::messaging::list_build_message_versions_response list_build_message_versions(
        const ::ores::marketdata::messaging::list_build_message_versions_request& request);
    ::ores::marketdata::messaging::get_build_message_version_response get_build_message_version(
        const ::ores::marketdata::messaging::get_build_message_version_request& request);
    /**@}*/

    /**
     * @brief Lists build messages with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of build messages for the requested page.
     */
    std::vector<domain::build_message> list_messages(std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active build messages.
     *
     * @return Total number of active build messages.
     */
    std::uint32_t count_messages();


    /**
     * @brief Retrieves a single build message as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The build message at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::build_message> get_message_at_version(const boost::uuids::uuid& id,
                                                                std::uint32_t version);

    /**
     * @brief Retrieves a single build message by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The build message if found, std::nullopt otherwise.
     */
    std::optional<domain::build_message> get_message(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of build messages by primary key.
     */
    std::vector<domain::build_message> get_messages(const std::vector<std::string>& ids);

    /**
     * @brief Saves a build message (creates or updates).
     *
     * @param message The build message to save.
     * @throws std::exception on failure.
     */
    void save_message(const domain::build_message& message);

    /**
     * @brief Saves a batch of build messages.
     *
     * @param messages The build messages to save.
     * @throws std::exception on failure.
     */
    void save_messages(const std::vector<domain::build_message>& messages);

    /**
     * @brief Deletes a build message by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_message(const boost::uuids::uuid& id);

    /**
     * @brief Deletes build messages by their primary keys.
     */
    void delete_messages(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a build message.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::build_message> get_message_history(const std::string& id);

private:
    context ctx_;
    repository::build_message_repository repo_;
};

}

#endif
