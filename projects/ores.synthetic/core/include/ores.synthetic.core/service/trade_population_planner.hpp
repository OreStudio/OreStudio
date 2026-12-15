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
#ifndef ORES_SYNTHETIC_CORE_SERVICE_TRADE_POPULATION_PLANNER_HPP
#define ORES_SYNTHETIC_CORE_SERVICE_TRADE_POPULATION_PLANNER_HPP

#include "ores.synthetic.api/domain/trade_population_plan.hpp"
#include "ores.synthetic.core/export.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstdint>
#include <span>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace ores::synthetic::service {

/**
 * @brief Thrown when a scope cannot state a population: a band whose ends do
 * not order, a party with no book or no counterparty, a family the generator
 * does not cover.
 *
 * A population that invents a reference is worse than one that fails, so every
 * unresolvable input is this exception rather than a default. The message
 * names the input, because the caller's next move is to fix the config row.
 */
class ORES_SYNTHETIC_CORE_EXPORT trade_population_error : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

/**
 * @brief The least a config of @p asset_class_code can state without losing a
 * code, or zero when no planner serves the class.
 */
ORES_SYNTHETIC_CORE_EXPORT std::size_t routed_code_count(std::string_view asset_class_code);

/**
 * @brief The candidates of @p scope the party expects the address of.
 *
 * A pair is kept when the party expects its FX fixing, an equity or a commodity when it
 * expects the address a trade on it names, a credit entity when it expects the entity's credit
 * curve in the scope's currency, and an inflation index when it expects the index. The floating
 * swaps are kept to the expected indices when a trade draws them.
 */
[[nodiscard]] ORES_SYNTHETIC_CORE_EXPORT domain::trade_generation_scope
expected_candidates(domain::trade_generation_scope scope);

/**
 * @brief States the population on the market data the party expects, within the
 * approval of the book each trade lands in, and what each trade type did.
 *
 * The candidates are the expected ones, for a book that carries risk; a book that carries none,
 * such as a test book, is never valued and draws from every candidate. Each trade type the config
 * books is tried alone; a type whose planner refuses it plans no trade and keeps the refusal as
 * its reason, and the slots cycle over the types that remain, so a book keeps its size. A config
 * none of whose types has a candidate plans no trade.
 *
 * A book states the products it permits, so the population is planned once per book: the config's
 * types are narrowed to those the book's matrix holds, and the book's trades are drawn from the
 * remainder. A book that permits none of the config's types books nothing, because a population
 * that widened the matrix to fill a book would be choosing outside it. The plan is then checked
 * against the approvals, and a trade of a product its book does not permit is refused rather than
 * left for the booking to refuse.
 *
 * @param approvals one entry per book of the scope, as the approval chain resolves it; a book the
 *        list does not name is refused, because an unread approval is not an open one
 */
[[nodiscard]] ORES_SYNTHETIC_CORE_EXPORT domain::trade_population_plan
plan_on_expected_market_data(const domain::trade_generation_scope& scope,
                             std::span<const domain::book_approval> approvals);

/**
 * @brief Fails when a planned trade names a product the book it lands in does not permit.
 *
 * =plan_on_expected_market_data= runs this before it answers, and it is stated
 * apart from the planner because the two readings of the matrix must agree: the
 * one the write path enforces and the one the planner chose within. A caller that
 * holds a plan of its own — a resumed run, a cached plan, a test — checks it the
 * same way rather than discovering the drift at a booking.
 *
 * @throws trade_population_error naming the book, the product, and the products
 *         that book permits
 */
ORES_SYNTHETIC_CORE_EXPORT void
refuse_products_the_books_do_not_permit(const domain::trade_population_plan& plan,
                                        std::span<const domain::book_approval> approvals);

/**
 * @brief Names the trade type code the bond family states for a plain bond.
 */
inline constexpr std::string_view bond_trade_type_code = "Bond";

/**
 * @brief Builds the population one asset class states.
 *
 * A planner is pure and deterministic: the answer is a function of the scope
 * alone, so the same scope states the same trades on every run, and a test can
 * compare two plans byte for byte without a database. Every identifier, date
 * and amount is derived and none is drawn from the clock.
 *
 * One planner serves one asset class, and the class it serves is the key the
 * registry answers it by.
 */
class ORES_SYNTHETIC_CORE_EXPORT trade_planner {
public:
    virtual ~trade_planner() = default;

    /**
     * @brief States the population the scope describes.
     *
     * @throws trade_population_error when the scope cannot state a
     * population.
     */
    [[nodiscard]] virtual domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const = 0;

    /// The asset class this planner answers for.
    [[nodiscard]] virtual std::string_view asset_class_code() const = 0;

    /**
     * @brief How many trade types this planner cycles.
     *
     * A planner draws its codes by the slot's position, so a population shorter
     * than this states a prefix of the codes and never reaches the rest. It is
     * therefore the least a config of the class can state without losing a code,
     * and a caller that sizes a population states it as its floor.
     */
    [[nodiscard]] std::size_t code_count() const {
        return codes().size();
    }

    /// The trade types this planner cycles, in its own order.
    [[nodiscard]] virtual std::vector<std::string> codes() const = 0;
};

/**
 * @brief The planner for a bond population.
 *
 * The first implementation of the interface, and the one the sprint 28
 * population was written as a free function. It states a plain bond for every
 * slot.
 */
class ORES_SYNTHETIC_CORE_EXPORT bond_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for a commodity population.
 *
 * The catalogue routes twenty-five commodity codes to one table, and the
 * ORE importer reads eight shapes out of it. The planner draws a shape per
 * slot and states the fields that shape needs, so every routed code books
 * and the eight the importer maps are the ones an export can carry back.
 *
 * It refuses when the tenant's catalogue names no commodity, because a
 * population that invented one would name something the engine cannot
 * resolve.
 */
class ORES_SYNTHETIC_CORE_EXPORT commodity_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for an interest rate population.
 *
 * The routing table sends ten trade types to @c rate_instrument, and every one
 * of them reduces to a fixed leg against a floating leg: the type decides the
 * exercise features the specialised tables hold, and the legs are what all ten
 * share. The planner states those legs, drawing the index from the tenant's
 * benchmark catalogue and the conventions from the reference data's own codes.
 *
 * It refuses when the tenant holds no benchmark rate, because a floating leg
 * that named an index the store cannot resolve would book and then fail to
 * price.
 */
class ORES_SYNTHETIC_CORE_EXPORT rate_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for a scripted population.
 *
 * The four scripted codes route to the scripted table, and a scripted trade's
 * economics are a script's name, the underlyings it observes and the
 * parameters it is given. The planner draws a code per slot, states the script
 * the ORE projection writes that code's element from, and names underlyings the
 * tenant's own catalogue holds.
 *
 * One code is out of scope and named so rather than booked: the projection has
 * no writer for the autocallable's data element, so a trade of it would book
 * and then fail to export. The gap is recorded where the code is listed.
 *
 * The class answers to =scripted=, the refdata taxonomy's name for a payoff
 * stated as a script rather than as a named product, and the planner refuses
 * when the tenant's equity catalogue names nothing to observe.
 */
class ORES_SYNTHETIC_CORE_EXPORT scripted_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for an inflation population.
 *
 * The catalogue routes one code, @c InflationSwap, to the rates family's table,
 * and that code names a published index rather than a benchmark: the fixed
 * side is a rate and the other side accrues the index. The planner draws an
 * index from the curves the tenant holds, so the name a trade states is the
 * name a curve resolves, and states the swap's fixed side and its CPI side.
 *
 * It refuses when the tenant holds no inflation curve, because a trade that
 * named an index nothing resolves would book and then fail to price.
 */
class ORES_SYNTHETIC_CORE_EXPORT inflation_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for a foreign exchange population.
 *
 * The routing table sends sixteen trade types to seven tables, and those tables
 * state three idioms: a bought currency against a sold one, a digital payoff
 * struck against a foreign and a domestic currency, and an index written on a
 * reference notional. The planner draws a pair from the tenant's catalogue,
 * preferring the pairs that name the book's own currency because a desk books
 * what it quotes, and states the fields the type it draws needs.
 *
 * It refuses when the tenant holds no currency pair, because a population that
 * invented one would name a pair the store cannot resolve.
 */
class ORES_SYNTHETIC_CORE_EXPORT fx_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner for an equity population.
 *
 * The routing table sends eighteen trade types to nine tables, and the family
 * shares one vocabulary: an underlying the tenant's equity catalogue holds,
 * a currency, a notional and a set of dates. The planner draws an underlying
 * per slot and states the fields the routed product names, so every code books
 * and the export can carry it back.
 *
 * A worst-of basket is the one product that states rows: its constituents
 * carry the kind and the price each opened at, and its periods carry the
 * levels the determination dates observe.
 *
 * It refuses when the tenant's catalogue names no equity underlying, because a
 * population that invented one would name something the engine cannot resolve
 * and the store would refuse when the row was written.
 */
class ORES_SYNTHETIC_CORE_EXPORT equity_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief Plans the credit family's trades.
 */
class ORES_SYNTHETIC_CORE_EXPORT credit_trade_planner final : public trade_planner {
public:
    [[nodiscard]] domain::trade_population_plan
    plan(const domain::trade_generation_scope& scope) const override;

    [[nodiscard]] std::string_view asset_class_code() const override;

    [[nodiscard]] std::vector<std::string> codes() const override;
};

/**
 * @brief The planner registered for an asset class.
 *
 * A class with no planner is refused by name rather than falling back to one,
 * because a population of the wrong family is worse than none: the reports
 * would compute over trades the config never asked for.
 *
 * @throws trade_population_error when no planner serves the class.
 */
ORES_SYNTHETIC_CORE_EXPORT const trade_planner& planner_for(const std::string& asset_class_code);

/**
 * @brief Groups a plan's trades into the structures the scope asks for.
 *
 * The grouping is a property of the population rather than of the asset class,
 * so it happens once, after a planner has stated its slots, and every family
 * gets it. A book's trades are taken in the order they were planned and paired:
 * two legs make a package, and a package needs no template because its legs
 * confirm on their own.
 *
 * The structure's id is derived from its first leg, so a second run of the same
 * config names the same structure and the run stays repeatable.
 *
 * @param plan the slots the planner stated, and the structures added to it
 * @param structures_per_book how many structures each book groups, zero for none
 */
ORES_SYNTHETIC_CORE_EXPORT void group_into_structures(domain::trade_population_plan& plan,
                                                      std::uint32_t structures_per_book);

/// The asset classes that have a planner, in the order the registry holds them.
ORES_SYNTHETIC_CORE_EXPORT std::vector<std::string_view> planned_asset_classes();

/**
 * @brief The checks every family makes before it states a slot.
 *
 * A book, a counterparty and a trader every trade needs, and the notional and
 * tenor bands must order, so these are checked once for every planner rather
 * than repeated in each one.
 *
 * @throws trade_population_error naming the input that does not hold.
 */
ORES_SYNTHETIC_CORE_EXPORT void validate_scope(const domain::trade_generation_scope& scope);

/**
 * @brief The number of slots a scope states.
 *
 * The config states a count per book, so a scope over four books states four
 * times that count. It is a function of the scope alone.
 */
ORES_SYNTHETIC_CORE_EXPORT std::uint32_t slot_count(const domain::trade_generation_scope& scope);

/**
 * @brief States the envelope every family shares for one slot.
 *
 * The book, the counterparty, the trader, the identifiers, the trade date and
 * the netting set are the same for all of them, so a planner states what its
 * family adds and nothing else. A planner that computed these itself would be
 * a copy, and the copies drift.
 */
ORES_SYNTHETIC_CORE_EXPORT domain::trade_population_slot
common_slot(const domain::trade_generation_scope& scope, std::uint32_t slot);

/**
 * @brief Derives the id a trade slot carries.
 *
 * A name-based UUID over the scope's own identifiers and the slot, so a slot
 * is a name and not a draw. Re-running the same scope names the same slots and
 * an existing trade is found rather than a second one inserted.
 */
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid
trade_id_for(const domain::trade_generation_scope& scope, std::uint32_t slot);

/**
 * @brief Derives the id a bond issue carries from its security identifier.
 *
 * The issue is shared by every trade of the same security, so it is named by
 * the security and by nothing else: two trades of one ISIN name one issue.
 */
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid issue_id_for_security(const std::string& security_id);

/**
 * @brief The Internal identifier value a slot carries.
 *
 * Deterministic and human-readable, so a reviewer reading a trade's identifier
 * can name the slot it came from without a second lookup.
 */
ORES_SYNTHETIC_CORE_EXPORT std::string
internal_identifier_for(const domain::trade_generation_scope& scope, std::uint32_t slot);

/**
 * @brief The security identifier (ISIN-shaped) of the security one issuer holds
 * for a currency, an original term and a product.
 *
 * The population draws its trades from a pool of securities, one per issuer,
 * currency, whole year of the tenor band and product. The issuer is part of the
 * name because a bond is its issuer's: each legal entity of a tenant holds its
 * own issuer catalogue, so one currency, anchor, term and product under two
 * issuers is two securities. The product is there for the same reason: a
 * callable bond states the dates its issuer may call it and a plain bond of the
 * same term states none. A security is a fact about its issuer and its terms and
 * never about a book or a trade, so any book that keeps its currency may hold it
 * and every trade of it states the same maturity.
 */
ORES_SYNTHETIC_CORE_EXPORT std::string security_id_for(const domain::trade_generation_scope& scope,
                                                       std::uint32_t tenor_years,
                                                       std::string_view product,
                                                       const boost::uuids::uuid& issuer_id);

/**
 * @brief The counterparty that issued the security with the given original
 * term, drawn from the tenant's counterparties in id order. The draw ignores
 * the config, so every config of a tenant names the same issuer for a security.
 */
ORES_SYNTHETIC_CORE_EXPORT domain::issuer_reference
issuer_for(const domain::trade_generation_scope& scope, std::uint32_t tenor_years);

/**
 * @brief The id a config carries, named by the party it books for and by its
 * own name.
 *
 * A scope is a named recipe rather than a draw, so a provisioner that states
 * the same recipe twice reaches the same config, and the trade identifiers
 * that name the config are stable from one environment to the next.
 */
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid config_id_for(const boost::uuids::uuid& party_id,
                                                            const std::string& name);

/// The id one book of a config's scope carries.
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid book_scope_id_for(const boost::uuids::uuid& config_id,
                                                                const boost::uuids::uuid& book_id);

/// The id one counterparty of a config's scope carries.
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid
counterparty_scope_id_for(const boost::uuids::uuid& config_id,
                          const boost::uuids::uuid& counterparty_id);

/**
 * @brief @p date, or the first TARGET business day after it.
 *
 * TARGET closes on weekends, New Year's Day, Good Friday, Easter Monday,
 * Labour Day and the two Christmas days.
 */
ORES_SYNTHETIC_CORE_EXPORT std::chrono::year_month_day
target_business_day(const std::chrono::year_month_day& date);

/// The id one trade type of a config carries.
ORES_SYNTHETIC_CORE_EXPORT boost::uuids::uuid
trade_type_scope_id_for(const boost::uuids::uuid& config_id, const std::string& trade_type_code);

}

#endif
