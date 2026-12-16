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
#include "ores.ore.core/planner/ore_import_planner.hpp"
#include "ores.dq.api/domain/change_reason_constants.hpp"
#include "ores.ore.core/hierarchy/ore_hierarchy_builder.hpp"
#include "ores.ore.core/xml/importer.hpp"
#include "ores.platform/time/datetime.hpp"
#include "ores.refdata.api/domain/book_status_constants.hpp"
#include "ores.refdata.api/domain/regulatory_book_type_constants.hpp"
#include "ores.trading.api/domain/trade_instrument.hpp"
#include <boost/uuid/name_generator_sha1.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <cstddef>
#include <filesystem>
#include <stdexcept>
#include <unordered_set>

namespace ores::ore::planner {

using namespace ores::logging;
namespace reason = ores::dq::domain::change_reason_constants;
namespace book_status_constants = ores::refdata::domain::book_status_constants;
namespace regulatory_book_type_constants = ores::refdata::domain::regulatory_book_type_constants;

namespace {

/**
 * The id an imported thing takes, derived rather than drawn.
 *
 * A second run of the same import must name the same portfolios, books and
 * trades, or the run books every trade again, into a new tree of books, under a
 * new id. So every id the plan mints is a name-based UUID over what names the
 * thing within the import: the party, the sandbox when there is one, and the
 * thing itself.
 *
 * The sandbox is part of the name because an import into a sandbox and one into
 * the real books are two different imports of the same document.
 */
boost::uuids::uuid imported_id(const boost::uuids::uuid& party_id,
                               const std::optional<boost::uuids::uuid>& sandbox_id,
                               const std::string& name) {
    static const auto name_space =
        boost::uuids::string_generator()("6f1c1f34-0d5e-4f7a-9a3c-2b8e4d1a7c90");
    const auto full =
        boost::uuids::to_string(party_id) + "/" +
        (sandbox_id ? boost::uuids::to_string(*sandbox_id) : std::string("official")) + "/" + name;
    const boost::uuids::name_generator_sha1 generate(name_space);
    return generate(full.c_str(), full.size());
}

/**
 * The name of a node, as the directory tree spells it.
 *
 * A node is named by its own name and its parents', so two books of the same
 * name under different portfolios are two nodes.
 */
std::string node_name(const std::vector<hierarchy::import_node>& nodes, std::size_t index) {
    std::string name;
    for (auto at = std::optional<std::size_t>{index}; at; at = nodes[*at].parent_index) {
        name = nodes[*at].name + "/" + name;
    }
    return name;
}

/**
 * The name an imported trade is known by: its file, and its own id there.
 *
 * An ORE document need not state an id, so a trade without one takes the
 * position it holds in its file.
 */
std::string
traded_name(const std::string& source_file, std::size_t index, const std::string& ore_id) {
    return source_file + "/" + (ore_id.empty() ? "#" + std::to_string(index) : ore_id);
}

/**
 * The name a trade's file is known by.
 *
 * The import unpacks into a directory of its own, so the path it is read from
 * differs between runs of the same document set. The path relative to the
 * import's root does not, and that is what the trade's id is derived from.
 */
std::string imported_file_name(const std::filesystem::path& root,
                               const std::filesystem::path& file) {
    return std::filesystem::relative(file, root).generic_string();
}

/**
 * Gives an imported trade its id and places it: the party, the book, and the
 * import's defaults. The instrument takes the trade's id as well.
 */
void place_trade(xml::trade_import_item& item,
                 const boost::uuids::uuid& trade_id,
                 const boost::uuids::uuid& party_id,
                 const boost::uuids::uuid& book_id,
                 const trade_defaults& defs) {
    item.anchor.id = trade_id;
    item.anchor.party_id = party_id;
    item.booking.trade_id = trade_id;
    item.booking.book_id = book_id;
    if (!std::holds_alternative<std::monostate>(item.instrument))
        trading::domain::stamp_ids(item.instrument, trade_id);
    if (!defs.trade_date.empty())
        item.booking.trade_date =
            ores::platform::time::datetime::from_iso8601_date(defs.trade_date);
    if (!defs.activity_type_code.empty())
        item.activity_type_code = defs.activity_type_code;
    if (defs.default_counterparty_id)
        item.anchor.counterparty_id = defs.default_counterparty_id;
}

}

ore_import_planner::ore_import_planner(scanner::scan_result scan_result,
                                       std::set<std::string> existing_iso_codes,
                                       import_choices choices,
                                       domain::calendar_names calendars)
    : scan_result_(std::move(scan_result))
    , existing_iso_codes_(std::move(existing_iso_codes))
    , choices_(std::move(choices))
    , calendars_(std::move(calendars)) {}

ore_import_plan ore_import_planner::plan() {
    ore_import_plan result;

    // =========================================================================
    // Step 1: Currencies
    // =========================================================================
    // Track ISO codes already added to the plan so that duplicate entries
    // across multiple currency files are only imported once.
    std::set<std::string> planned_iso;
    for (const auto& path : scan_result_.currency_files) {
        auto currencies = xml::importer::import_currency_config(path);
        for (auto& c : currencies) {
            if (choices_.currency_mode == currency_import_mode::missing_only &&
                existing_iso_codes_.count(c.iso_code) > 0) {
                ORES_LOG_SEV(lg(), debug) << "Skipping existing currency: " << c.iso_code;
                continue;
            }
            if (!planned_iso.insert(c.iso_code).second) {
                ORES_LOG_SEV(lg(), debug) << "Skipping duplicate currency: " << c.iso_code;
                continue;
            }
            c.change_reason_code = std::string(reason::codes::new_record);
            c.change_commentary = "Imported from ORE directory";
            result.currencies.push_back(std::move(c));
        }
    }

    ORES_LOG_SEV(lg(), info) << "Planned " << result.currencies.size() << " currencies";

    // =========================================================================
    // Step 2: Portfolio / Book hierarchy (or existing-book fast path)
    // =========================================================================
    hierarchy::ore_hierarchy_builder builder(
        scan_result_.portfolio_files,
        scan_result_.root,
        std::unordered_set<std::string>(choices_.hierarchy_strip.begin(),
                                        choices_.hierarchy_strip.end()));

    const auto nodes = builder.build();

    // When the user selected an existing book as the import target, stamp all
    // trades into that book directly — no new portfolios or books are created.
    if (choices_.existing_target_book_id && choices_.existing_parent_portfolio_id) {
        const auto target_book_id = *choices_.existing_target_book_id;
        const auto& defs = choices_.defaults;

        for (const auto& node : nodes) {
            if (node.type != hierarchy::import_node::node_type::book)
                continue;
            for (const auto& source_file : node.source_files) {
                auto items = xml::importer::import_portfolio_with_context(source_file, calendars_);
                const auto named = imported_file_name(scan_result_.root, source_file);
                std::size_t index = 0;
                for (auto& item : items) {
                    const auto trade_id = imported_id(choices_.party_id,
                                                      choices_.sandbox_id,
                                                      traded_name(named, index++, item.ore_id));
                    place_trade(item, trade_id, choices_.party_id, target_book_id, defs);
                    result.trades.push_back(std::move(item));
                }
            }
        }

        ORES_LOG_SEV(lg(), info) << "Import plan (existing book): " << result.currencies.size()
                                 << " currencies, " << result.trades.size()
                                 << " trades into existing book";
        return result;
    }

    // Node index → assigned UUID (covers both portfolios and books). A node is
    // named by its place in the tree, so a second run of the import mints the
    // same ids and finds its own tree rather than building another.
    std::vector<boost::uuids::uuid> node_uuids(nodes.size());
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        node_uuids[i] = imported_id(choices_.party_id, choices_.sandbox_id, node_name(nodes, i));
    }

    // Determine the parent portfolio UUID for all imported top-level nodes.
    // Priority: existing_parent_portfolio_id > create_parent_portfolio.
    std::optional<boost::uuids::uuid> parent_portfolio_id;
    if (choices_.existing_parent_portfolio_id) {
        // Use a pre-existing portfolio — no new portfolio is created.
        parent_portfolio_id = choices_.existing_parent_portfolio_id;
    } else if (choices_.create_parent_portfolio && !choices_.parent_portfolio_name.empty()) {
        const auto parent_uuid =
            imported_id(choices_.party_id, choices_.sandbox_id, choices_.parent_portfolio_name);
        parent_portfolio_id = parent_uuid;

        refdata::domain::portfolio parent_p;
        parent_p.id = parent_uuid;
        parent_p.party_id = choices_.party_id;
        parent_p.name = choices_.parent_portfolio_name;
        parent_p.aggregation_ccy = choices_.aggregation_ccy;
        parent_p.purpose_type = choices_.purpose_type;
        parent_p.status = "Active";
        parent_p.is_virtual = false;
        parent_p.sandbox_id = choices_.sandbox_id;
        parent_p.change_reason_code = std::string(reason::codes::new_record);
        parent_p.change_commentary = "Imported from ORE directory";
        result.portfolios.push_back(std::move(parent_p));
    }

    // Create portfolio domain objects (in node order — parents before children)
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        const auto& node = nodes[i];
        if (node.type != hierarchy::import_node::node_type::portfolio) {
            continue;
        }

        refdata::domain::portfolio p;
        p.id = node_uuids[i];
        p.party_id = choices_.party_id;
        p.name = node.name;
        p.aggregation_ccy = choices_.aggregation_ccy;
        p.purpose_type = choices_.purpose_type;
        p.status = "Active";
        p.is_virtual = false;
        p.sandbox_id = choices_.sandbox_id;
        p.change_reason_code = std::string(reason::codes::new_record);
        p.change_commentary = "Imported from ORE directory";

        if (node.parent_index) {
            p.parent_portfolio_id = node_uuids[*node.parent_index];
        } else if (parent_portfolio_id) {
            p.parent_portfolio_id = parent_portfolio_id;
        }

        result.portfolios.push_back(std::move(p));
    }

    // Create book domain objects and stamp trades
    for (std::size_t i = 0; i < nodes.size(); ++i) {
        const auto& node = nodes[i];
        if (node.type != hierarchy::import_node::node_type::book) {
            continue;
        }

        // Determine parent portfolio UUID for this book.
        // A book cannot stand without a portfolio above it: the database
        // rejects a nil parent_portfolio_id, and a trade carries the same
        // value as its portfolio_id.
        boost::uuids::uuid book_parent_id;
        if (node.parent_index) {
            book_parent_id = node_uuids[*node.parent_index];
        } else if (parent_portfolio_id) {
            book_parent_id = *parent_portfolio_id;
        } else {
            throw std::runtime_error("Book '" + node.name +
                                     "' has no portfolio above it. Upload a tree with a portfolio "
                                     "directory, or set create_parent_portfolio with a "
                                     "parent_portfolio_name.");
        }

        refdata::domain::book b;
        b.id = node_uuids[i];
        b.party_id = choices_.party_id;
        b.name = node.name;
        b.parent_portfolio_id = book_parent_id;
        b.functional_currency = choices_.functional_currency;
        b.book_status = std::string(book_status_constants::codes::active);
        b.regulatory_book_type = std::string(regulatory_book_type_constants::codes::trading);
        if (choices_.sandbox_id) {
            // A virtual book: it sits in the sandbox, is never mapped to the
            // ledger and holds no position of the firm.
            b.sandbox_id = choices_.sandbox_id;
            b.book_purpose_type = "Test";
            b.ledger_feed_type = "None";
        }
        b.change_reason_code = std::string(reason::codes::new_record);
        b.change_commentary = "Imported from ORE directory";

        // Import and stamp trades for this book.
        // Only include the book in the plan if it has at least one trade.
        const std::size_t trades_before = result.trades.size();
        const auto& defs = choices_.defaults;
        for (const auto& source_file : node.source_files) {
            auto items = xml::importer::import_portfolio_with_context(source_file, calendars_);
            const auto named = imported_file_name(scan_result_.root, source_file);

            std::size_t index = 0;
            for (auto& item : items) {
                const auto trade_id = imported_id(choices_.party_id,
                                                  choices_.sandbox_id,
                                                  traded_name(named, index++, item.ore_id));
                place_trade(item, trade_id, choices_.party_id, b.id, defs);
                result.trades.push_back(std::move(item));
            }
        }

        if (result.trades.size() == trades_before) {
            // No trades found — skip this book to avoid empty book nodes.
            ORES_LOG_SEV(lg(), debug) << "Skipping empty book: " << node.name;
            continue;
        }
        result.books.push_back(b);
    }

    ORES_LOG_SEV(lg(), info) << "Import plan: " << result.currencies.size() << " currencies, "
                             << result.portfolios.size() << " portfolios, " << result.books.size()
                             << " books, " << result.trades.size() << " trades";
    return result;
}

}
