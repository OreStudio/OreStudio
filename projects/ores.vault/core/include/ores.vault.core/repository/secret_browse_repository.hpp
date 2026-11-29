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
#ifndef ORES_VAULT_CORE_REPOSITORY_SECRET_BROWSE_REPOSITORY_HPP
#define ORES_VAULT_CORE_REPOSITORY_SECRET_BROWSE_REPOSITORY_HPP

#include "ores.database/domain/context_fwd.hpp"
#include "ores.logging/logger.hpp"
#include "ores.vault.core/export.hpp"
#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

namespace ores::vault::repository {

/**
 * @brief One folder of the vault's namespace, and how much sits below it.
 */
struct folder_summary final {
    /// The folder's path from the root, ending in a slash.
    std::string path;

    /// How many secrets it holds beneath it, at any depth.
    std::int32_t secrets = 0;
};

/**
 * @brief One secret as a browse states it: the row's metadata, and no value.
 */
struct browsed_secret final {
    std::string id;
    std::string name;
    std::string owner;
    std::string description;
    std::int32_t key_version = 0;
    std::string modified_by;

    /// The instant the version was written, as the store's ISO 8601 text.
    std::string written_at;

    /// The labels as the row stores them: one JSON object.
    std::string labels;
};

/**
 * @brief Reads the vault's namespace one level at a time.
 *
 * A secret's name is a path, and a folder is a name the secrets under it share:
 * the store keeps no row for a folder, so a folder is what a prefix read makes
 * of the names it finds. That read is an aggregate and a prefix match, which
 * the generated read states neither of, so it is written here by hand.
 *
 * The name is a path and never a value, so nothing this class reads is sealed
 * with anything: it answers metadata only.
 */
class ORES_VAULT_CORE_EXPORT secret_browse_repository {
private:
    inline static std::string_view logger_name = "ores.vault.repository.secret_browse_repository";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief The folders directly below a path, in name order.
     *
     * @param ctx The context, which scopes the read to one tenant.
     * @param path The level to read, ending in a slash, or nothing for the root.
     */
    std::vector<folder_summary> read_child_folders(const context& ctx, const std::string& path);

    /**
     * @brief The secrets that sit directly at a path, in name order.
     *
     * A secret at the path is one whose name has no separator after the path, so
     * the folders below it are not read at all.
     */
    std::vector<browsed_secret> read_secrets_at(const context& ctx,
                                                const std::string& path,
                                                std::int32_t offset,
                                                std::int32_t limit);

    /**
     * @brief How many secrets sit directly at a path, for a screen's paging.
     */
    std::int32_t count_secrets_at(const context& ctx, const std::string& path);
};

}

#endif
