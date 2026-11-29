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
#ifndef ORES_REFDATA_CORE_SERVICE_IR_VOL_SURFACE_BLUEPRINT_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_IR_VOL_SURFACE_BLUEPRINT_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/ir_vol_surface_blueprint.hpp"
#include "ores.refdata.api/messaging/ir_vol_surface_blueprint_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/ir_vol_surface_blueprint_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing interest rate volatility surface blueprints.
 *
 * Provides a higher-level interface for interest rate volatility surface blueprint operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT ir_vol_surface_blueprint_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.ir_vol_surface_blueprint_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a ir_vol_surface_blueprint_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit ir_vol_surface_blueprint_service(const context& ctx);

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
    ::ores::refdata::messaging::list_ir_vol_surface_blueprints_response
    list_ir_vol_surface_blueprints(
        const ::ores::refdata::messaging::list_ir_vol_surface_blueprints_request& request);
    ::ores::refdata::messaging::get_ir_vol_surface_blueprint_response get_ir_vol_surface_blueprint(
        const ::ores::refdata::messaging::get_ir_vol_surface_blueprint_request& request);
    ::ores::refdata::messaging::get_many_ir_vol_surface_blueprints_response
    get_many_ir_vol_surface_blueprints(
        const ::ores::refdata::messaging::get_many_ir_vol_surface_blueprints_request& request);
    ::ores::refdata::messaging::put_ir_vol_surface_blueprint_response put_ir_vol_surface_blueprint(
        const ::ores::refdata::messaging::put_ir_vol_surface_blueprint_request& request);
    ::ores::refdata::messaging::put_many_ir_vol_surface_blueprints_response
    put_many_ir_vol_surface_blueprints(
        const ::ores::refdata::messaging::put_many_ir_vol_surface_blueprints_request& request);
    ::ores::refdata::messaging::delete_ir_vol_surface_blueprint_response
    delete_ir_vol_surface_blueprint(
        const ::ores::refdata::messaging::delete_ir_vol_surface_blueprint_request& request);
    ::ores::refdata::messaging::delete_many_ir_vol_surface_blueprints_response
    delete_many_ir_vol_surface_blueprints(
        const ::ores::refdata::messaging::delete_many_ir_vol_surface_blueprints_request& request);
    ::ores::refdata::messaging::list_ir_vol_surface_blueprint_versions_response
    list_ir_vol_surface_blueprint_versions(
        const ::ores::refdata::messaging::list_ir_vol_surface_blueprint_versions_request& request);
    ::ores::refdata::messaging::get_ir_vol_surface_blueprint_version_response
    get_ir_vol_surface_blueprint_version(
        const ::ores::refdata::messaging::get_ir_vol_surface_blueprint_version_request& request);
    /**@}*/

    /**
     * @brief Lists interest rate volatility surface blueprints with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of interest rate volatility surface blueprints for the requested page.
     */
    std::vector<domain::ir_vol_surface_blueprint> list_blueprints(std::uint32_t offset,
                                                                  std::uint32_t limit);

    /**
     * @brief Gets the total count of active interest rate volatility surface blueprints.
     *
     * @return Total number of active interest rate volatility surface blueprints.
     */
    std::uint32_t count_blueprints();


    /**
     * @brief Retrieves a single interest rate volatility surface blueprint as it stood at a
     * specific version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The interest rate volatility surface blueprint at that version if found, std::nullopt
     * otherwise.
     */
    std::optional<domain::ir_vol_surface_blueprint>
    get_blueprint_at_version(const boost::uuids::uuid& id, std::uint32_t version);

    /**
     * @brief Retrieves a single interest rate volatility surface blueprint by its primary key.
     *
     * The storage key is a uuid, so the signature says which key is meant and
     * the human-readable key cannot be passed here by mistake.
     *
     * @return The interest rate volatility surface blueprint if found, std::nullopt otherwise.
     */
    std::optional<domain::ir_vol_surface_blueprint> get_blueprint(const boost::uuids::uuid& id);

    /**
     * @brief Retrieves a batch of interest rate volatility surface blueprints by primary key.
     */
    std::vector<domain::ir_vol_surface_blueprint>
    get_blueprints(const std::vector<std::string>& ids);

    /**
     * @brief Saves a interest rate volatility surface blueprint (creates or updates).
     *
     * @param blueprint The interest rate volatility surface blueprint to save.
     * @throws std::exception on failure.
     */
    void save_blueprint(const domain::ir_vol_surface_blueprint& blueprint);

    /**
     * @brief Saves a batch of interest rate volatility surface blueprints.
     *
     * @param blueprints The interest rate volatility surface blueprints to save.
     * @throws std::exception on failure.
     */
    void save_blueprints(const std::vector<domain::ir_vol_surface_blueprint>& blueprints);

    /**
     * @brief Deletes a interest rate volatility surface blueprint by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_blueprint(const boost::uuids::uuid& id);

    /**
     * @brief Deletes interest rate volatility surface blueprints by their primary keys.
     */
    void delete_blueprints(const std::vector<std::string>& ids);

    /**
     * @brief Retrieves all historical versions of a interest rate volatility surface blueprint.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::ir_vol_surface_blueprint> get_blueprint_history(const std::string& id);

private:
    context ctx_;
    repository::ir_vol_surface_blueprint_repository repo_;

    /**
     * @brief Checks one change against the row it names, and stamps it.
     *
     * A single write and a batch state the same claim, so the check, the
     * server-derived provenance and the version the store must match are one
     * decision made in one place. A batch that made the decision per element
     * would eventually make it differently from the single write.
     *
     * The caller reads the current row, so a batch reads every row it names
     * in one query rather than one query per change.
     *
     * @param change The change as the caller stated it.
     * @param intent The reason and commentary the caller gave.
     * @param current The row the change names as it is now, or empty.
     * @param out The stamped domain object, written only when the result is ok.
     * @return ok, or why the change was refused.
     */
    ores::utility::domain::result
    prepare_change(const ::ores::refdata::messaging::ir_vol_surface_blueprint_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::ir_vol_surface_blueprint>& current,
                   domain::ir_vol_surface_blueprint& out);
};

}

#endif
