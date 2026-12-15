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
#ifndef ORES_REFDATA_CORE_SERVICE_DERIVATION_METHOD_NOTE_SERVICE_HPP
#define ORES_REFDATA_CORE_SERVICE_DERIVATION_METHOD_NOTE_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.refdata.api/domain/derivation_method_note.hpp"
#include "ores.refdata.api/messaging/derivation_method_note_protocol.hpp"
#include "ores.refdata.core/export.hpp"
#include "ores.refdata.core/repository/derivation_method_note_repository.hpp"
#include <chrono>
#include <cstdint>
#include <optional>
#include <string>
#include <vector>

namespace ores::refdata::service {

/**
 * @brief Service for managing derivation method notes.
 *
 * Provides a higher-level interface for derivation method note operations,
 * wrapping the underlying repository.
 */
class ORES_REFDATA_CORE_EXPORT derivation_method_note_service {
private:
    inline static std::string_view logger_name =
        "ores.refdata.service.derivation_method_note_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a derivation_method_note_service with a database context.
     *
     * @param ctx The database context for operations.
     */
    explicit derivation_method_note_service(const context& ctx);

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
    ::ores::refdata::messaging::list_derivation_method_notes_response list_derivation_method_notes(
        const ::ores::refdata::messaging::list_derivation_method_notes_request& request);
    ::ores::refdata::messaging::get_derivation_method_note_response get_derivation_method_note(
        const ::ores::refdata::messaging::get_derivation_method_note_request& request);
    ::ores::refdata::messaging::get_many_derivation_method_notes_response
    get_many_derivation_method_notes(
        const ::ores::refdata::messaging::get_many_derivation_method_notes_request& request);
    ::ores::refdata::messaging::put_derivation_method_note_response put_derivation_method_note(
        const ::ores::refdata::messaging::put_derivation_method_note_request& request);
    ::ores::refdata::messaging::put_many_derivation_method_notes_response
    put_many_derivation_method_notes(
        const ::ores::refdata::messaging::put_many_derivation_method_notes_request& request);
    ::ores::refdata::messaging::delete_derivation_method_note_response
    delete_derivation_method_note(
        const ::ores::refdata::messaging::delete_derivation_method_note_request& request);
    ::ores::refdata::messaging::delete_many_derivation_method_notes_response
    delete_many_derivation_method_notes(
        const ::ores::refdata::messaging::delete_many_derivation_method_notes_request& request);
    ::ores::refdata::messaging::list_derivation_method_note_versions_response
    list_derivation_method_note_versions(
        const ::ores::refdata::messaging::list_derivation_method_note_versions_request& request);
    ::ores::refdata::messaging::get_derivation_method_note_version_response
    get_derivation_method_note_version(
        const ::ores::refdata::messaging::get_derivation_method_note_version_request& request);
    /**@}*/

    /**
     * @brief Lists derivation method notes with pagination support.
     *
     * @param offset Number of records to skip.
     * @param limit Maximum number of records to return.
     * @return Vector of derivation method notes for the requested page.
     */
    std::vector<domain::derivation_method_note> list_notes(std::uint32_t offset,
                                                           std::uint32_t limit);

    /**
     * @brief Gets the total count of active derivation method notes.
     *
     * @return Total number of active derivation method notes.
     */
    std::uint32_t count_notes();


    /**
     * @brief Retrieves a single derivation method note as it stood at a specific
     * version. See the "Temporal composite entity versioning" architecture doc.
     *
     * @param version The version to fetch.
     * @return The derivation method note at that version if found, std::nullopt otherwise.
     */
    std::optional<domain::derivation_method_note>
    get_note_at_version(const std::string& derivation_kind,
                        const std::string& method_version,
                        std::uint32_t version);

    /**
     * @brief Retrieves a single derivation method note by its primary key.
     *
     * @return The derivation method note if found, std::nullopt otherwise.
     */
    std::optional<domain::derivation_method_note> get_note(const std::string& derivation_kind,
                                                           const std::string& method_version);

    /**
     * @brief Retrieves a batch of derivation method notes by primary key.
     */
    std::vector<domain::derivation_method_note>
    get_notes(const std::vector<std::string>& derivation_kinds,
              const std::vector<std::string>& method_versions);

    /**
     * @brief Saves a derivation method note (creates or updates).
     *
     * @param note The derivation method note to save.
     * @throws std::exception on failure.
     */
    void save_note(const domain::derivation_method_note& note);

    /**
     * @brief Saves a batch of derivation method notes.
     *
     * @param notes The derivation method notes to save.
     * @throws std::exception on failure.
     */
    void save_notes(const std::vector<domain::derivation_method_note>& notes);

    /**
     * @brief Deletes a derivation method note by its primary key.
     *
     * @throws std::exception on failure.
     */
    void delete_note(const std::string& derivation_kind, const std::string& method_version);

    /**
     * @brief Deletes derivation method notes by their primary keys.
     */
    void delete_notes(const std::vector<std::string>& derivation_kinds,
                      const std::vector<std::string>& method_versions);

    /**
     * @brief Retrieves all historical versions of a derivation method note.
     *
     * Addressed by the entity's key, which is its storage key.
     */
    std::vector<domain::derivation_method_note> get_note_history(const std::string& derivation_kind,
                                                                 const std::string& method_version);

private:
    context ctx_;
    repository::derivation_method_note_repository repo_;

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
    prepare_change(const ::ores::refdata::messaging::derivation_method_note_change& change,
                   const ores::utility::domain::change_intent& intent,
                   const std::vector<domain::derivation_method_note>& current,
                   domain::derivation_method_note& out);
};

}

#endif
