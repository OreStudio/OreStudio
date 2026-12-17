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
#ifndef ORES_ORE_CORE_XML_RUN_PACKAGE_HPP
#define ORES_ORE_CORE_XML_RUN_PACKAGE_HPP

#include "ores.ore.core/export.hpp"
#include "ores.reporting.api/domain/file_type.hpp"
#include <map>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

/**
 * @file run_package.hpp
 * @brief Where the files of an ORE input directory sit in the directory the
 * engine reads.
 *
 * The engine is started on the run document and reads every file the document
 * names from the run's @c inputPath, which defaults to @c Input. This is the
 * layout of that directory, and it is a fact about an ORE package: it reads the
 * document and the names, and holds no database.
 */
namespace ores::ore::xml {

/**
 * @brief The files of an ORE input directory, by the name the run document
 * gives each. The run document itself is @c ore.xml.
 */
using input_files = std::map<std::string, std::string>;

/**
 * @brief The name of the run document in an ORE input directory.
 */
inline constexpr std::string_view run_document_file = "ore.xml";

/**
 * @brief Where each exported file sits in the engine's working directory.
 *
 * The run document goes under @c Input, because the engine is started on it,
 * and every other file goes under the @c inputPath the document names.
 *
 * Throws when the run document's input path, or a file name, would write
 * outside the package, because both are a tenant's to edit.
 */
ORES_ORE_CORE_EXPORT input_files archive_layout(const input_files& files);

/**
 * @brief Where the engine reads the run's own data from.
 *
 * The run document names a market data file, a fixings file and a portfolio,
 * and the engine reads each from the run's @c inputPath. An import does not
 * store them, because they are a run's data and not a definition's
 * configuration, so whoever builds the engine's working directory places them
 * here. A slot the run document leaves unset is empty.
 */
struct run_data_files {
    /** The path the engine reads the market data from. */
    std::string market_data;
    /** The path the engine reads the fixings from. */
    std::string fixings;
    /** The path the engine reads the portfolio from. */
    std::string portfolio;
};

/**
 * @brief The paths the run document names for the run's own data.
 *
 * Throws when a name would write outside the package, because the run document
 * is a tenant's to edit.
 */
ORES_ORE_CORE_EXPORT run_data_files declared_data_files(const input_files& files);

/**
 * @brief What a run does with a file one of its parameters names.
 */
enum class file_role {
    /// The run reads it, and whoever builds the package supplies it.
    input,
    /// The run reads it, and another analytic of the same run writes it.
    intermediate,
    /// The run writes it.
    output
};

/**
 * @brief The role of every parameter that names a file, keyed by the analytic
 * type that states it, empty for the Setup block, and the parameter's name.
 *
 * A parameter absent from the map names no file: a flag, a date, a quantile or
 * a version, whatever its text looks like.
 */
using file_roles = std::map<std::pair<std::string, std::string>, file_role>;

/**
 * @brief The roles the reporting file types state.
 *
 * A file type the run writes is an output. One the run reads is an
 * intermediate when its kind says another analytic writes it, and an input
 * otherwise.
 */
ORES_ORE_CORE_EXPORT file_roles
file_roles_of(const std::vector<ores::reporting::domain::file_type>& types);

/**
 * @brief The files the run document names that the input set does not hold.
 *
 * The engine stops at the first input it cannot open, before it reads a trade, so
 * an input set that lacks one of the document's files cannot run. A parameter
 * names a file when @p roles lists it. An input is owed by the set; an
 * intermediate is owed only when no analytic of the document writes it; an
 * output is never owed.
 *
 * @return The names, without repeats, in the order the document states them. Empty
 * when every file it owes is in the set, or when it owes none.
 * @throws std::invalid_argument if the set holds no run document, or it is not XML.
 * @throws std::runtime_error if it is XML the model cannot read.
 */
ORES_ORE_CORE_EXPORT std::vector<std::string> missing_named_files(const input_files& files,
                                                                  const file_roles& roles);

/**
 * @brief An input set, and the analytics its own documents could not show.
 */
struct pruned_analytics {
    /// The input set, with the run document rewritten when anything was dropped.
    input_files files;
    /// The analytics dropped, by the type the document gave them, in document order.
    std::vector<std::string> dropped;
};

/**
 * @brief The input set without the analytics whose files it does not carry.
 *
 * An analytic may name a file of its own, such as the sensitivity analysis's
 * scenario market, and a report binds the configurations it has. An analytic whose
 * input no configuration supplies, or whose intermediate no analytic left in the
 * document writes, is one the run cannot execute: the engine stops at the first
 * input it cannot open, so keeping it turns a run that could price into a run that
 * states an exit code. A parameter left empty names no file.
 *
 * The analytic is dropped from the document rather than disabled in place, because
 * a block that stays states a file the package still does not hold. A document with
 * no analytics left is not pruned further: a run that prices nothing is a decision
 * its owner made, and the packaging step refuses a document it cannot load.
 *
 * @return The input set, with the run document rewritten when anything was dropped,
 * and the types dropped.
 * @throws std::invalid_argument if the set holds no run document, or it is not XML.
 * @throws std::runtime_error if it is XML the model cannot read.
 */
ORES_ORE_CORE_EXPORT pruned_analytics without_unloadable_analytics(const input_files& files,
                                                                   const file_roles& roles);

}

#endif
