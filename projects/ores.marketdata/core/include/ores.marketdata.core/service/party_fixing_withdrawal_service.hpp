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
#ifndef ORES_MARKETDATA_CORE_SERVICE_PARTY_FIXING_WITHDRAWAL_SERVICE_HPP
#define ORES_MARKETDATA_CORE_SERVICE_PARTY_FIXING_WITHDRAWAL_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/domain/party_fixing_withdrawal.hpp"
#include "ores.marketdata.api/messaging/party_fixing_withdrawal_protocol.hpp"
#include "ores.marketdata.core/export.hpp"
#include "ores.marketdata.core/repository/party_fixing_withdrawal_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::marketdata::service {

/**
 * @brief Service for managing party fixing withdrawals.
 *
 * Provides a higher-level interface for party fixing withdrawal operations,
 * wrapping the underlying repository.
 */
class ORES_MARKETDATA_CORE_EXPORT party_fixing_withdrawal_service {
private:
    inline static std::string_view logger_name =
        "ores.marketdata.service.party_fixing_withdrawal_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a party_fixing_withdrawal_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit party_fixing_withdrawal_service(const context& ctx);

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
    ::ores::marketdata::messaging::list_party_fixing_withdrawals_response
    list_party_fixing_withdrawals(
        const ::ores::marketdata::messaging::list_party_fixing_withdrawals_request& request);
    ::ores::marketdata::messaging::get_party_fixing_withdrawal_response get_party_fixing_withdrawal(
        const ::ores::marketdata::messaging::get_party_fixing_withdrawal_request& request);
    ::ores::marketdata::messaging::get_many_party_fixing_withdrawals_response
    get_many_party_fixing_withdrawals(
        const ::ores::marketdata::messaging::get_many_party_fixing_withdrawals_request& request);
    ::ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_response
    list_by_request_id_party_fixing_withdrawals(
        const ::ores::marketdata::messaging::list_by_request_id_party_fixing_withdrawals_request&
            request);
    ::ores::marketdata::messaging::list_party_fixing_withdrawal_versions_response
    list_party_fixing_withdrawal_versions(
        const ::ores::marketdata::messaging::list_party_fixing_withdrawal_versions_request&
            request);
    ::ores::marketdata::messaging::get_party_fixing_withdrawal_version_response
    get_party_fixing_withdrawal_version(
        const ::ores::marketdata::messaging::get_party_fixing_withdrawal_version_request& request);
    /**@}*/

    /**
     * @brief Lists party fixing withdrawals with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of party fixing withdrawals for the requested page.
     */
    std::vector<domain::party_fixing_withdrawal> list_party_fixing_withdrawals(std::uint32_t offset,
                                                                               std::uint32_t limit);

    /**
     * @brief Gets the total count of active party fixing withdrawals.
     *
     * @return Total number of active party fixing withdrawals.
     */
    std::uint32_t count_party_fixing_withdrawals();


    /**
     * @brief Lists party fixing withdrawals filtered by request_id, with pagination.
     *
     * @param request_id The request_id to filter by.
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of matching party fixing withdrawals for the requested page.
     */
    std::vector<domain::party_fixing_withdrawal> list_party_fixing_withdrawals_by_request_id(
        const std::string& request_id, std::uint32_t offset, std::uint32_t limit);

    /**
     * @brief Gets the total count of active party fixing withdrawals filtered by request_id.
     *
     * @param request_id The request_id to filter by.
     * @return Total number of matching party fixing withdrawals.
     */
    std::uint32_t count_party_fixing_withdrawals_by_request_id(const std::string& request_id);


    /**
     * @brief Retrieves a single party fixing withdrawal as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The party fixing withdrawal at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::party_fixing_withdrawal>
    get_party_fixing_withdrawal_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single party fixing withdrawal by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The party fixing withdrawal if found, std::nullopt otherwise.
     */
    std::optional<domain::party_fixing_withdrawal>
    get_party_fixing_withdrawal(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of party fixing withdrawals by primary key.
     */
    std::vector<domain::party_fixing_withdrawal>
    get_party_fixing_withdrawals(const std::vector<std::string>& ids);

    /**
     * @brief Saves a party fixing withdrawal (creates or updates).
     *
     * @param party_fixing_withdrawal The party fixing withdrawal to save.
     * @throws std::exception on failure.
     */
    void
    save_party_fixing_withdrawal(const domain::party_fixing_withdrawal& party_fixing_withdrawal);

    /**
     * @brief Saves a batch of party fixing withdrawals.
     *
     * @param party_fixing_withdrawals The party fixing withdrawals to save.
     * @throws std::exception on failure.
     */
    void save_party_fixing_withdrawals(
        const std::vector<domain::party_fixing_withdrawal>& party_fixing_withdrawals);

    /**
     * @brief Deletes a party fixing withdrawal by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_party_fixing_withdrawal(const boost::uuids::uuid& id);

    /**
     * @brief Deletes party fixing withdrawals by their primary keys.
     */
    void delete_party_fixing_withdrawals(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a party fixing withdrawal.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::party_fixing_withdrawal>
    get_party_fixing_withdrawal_history(const std::string& id);

private:
    context ctx_;
    repository::party_fixing_withdrawal_repository repo_;
};

}

#endif
