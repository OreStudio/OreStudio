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
#ifndef ORES_SYNTHETIC_API_DOMAIN_TRADE_POPULATION_PLAN_HPP
#define ORES_SYNTHETIC_API_DOMAIN_TRADE_POPULATION_PLAN_HPP

#include "ores.marketdata.api/conventions/convention_lookup.hpp"
#include "ores.synthetic.api/export.hpp"
#include "ores.trading.api/domain/bond_issue.hpp"
#include "ores.trading.api/domain/bond_issue_call_date.hpp"
#include "ores.trading.api/domain/bond_issue_conversion_target.hpp"
#include "ores.trading.api/domain/bond_issue_leg.hpp"
#include "ores.trading.api/domain/bond_issue_leg_amount.hpp"
#include "ores.trading.api/domain/bond_issue_leg_rate.hpp"
#include "ores.trading.api/domain/bond_issue_leg_schedule.hpp"
#include "ores.trading.api/domain/instrument_batch.hpp"
#include "ores.trading.api/domain/script_input.hpp"
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <cstdint>
#include <optional>
#include <set>
#include <string>
#include <utility>
#include <vector>

namespace ores::synthetic::domain {

/**
 * @brief The bands and the scope a trade generation config states, as the
 * planner reads them.
 *
 * A plain value and not the config entity, because the planner decides what a
 * population looks like from these inputs alone: the entity's audit tail and
 * its surrogate keys say nothing about the trades.
 *
 * =party_id= is the booking party, and it is the party the writer must act
 * as. The trading write path sets the instrument's party from the session's
 * =app.current_party_id=, so a caller cannot state it on a row; the planner
 * carries it only so the caller can check it is acting as the right entity.
 */
/**
 * @brief One commodity as the tenant's catalogue states it.
 *
 * The code is what a trade names and the unit is how the commodity is
 * quoted, so a population that draws this states both without asking the
 * catalogue again per trade.
 */
struct commodity_reference final {
    std::string code;
    std::string unit;
    std::string quotation_currency;
};

/**
 * @brief One currency pair the tenant's reference data holds.
 *
 * A pair is the tenant's own, in the way a commodity is, and it states the two
 * currencies in the order the catalogue states them: the base is bought and the
 * quote sold when the rate is quoted the way the market quotes it.
 */
struct currency_pair_reference final {
    std::string base;
    std::string quote;
    /**
     * @brief The source that fixes the pair at its default cut, such as WMR1000NYC.
     *
     * An FX trade on the pair observes the fixing of this source, so a trade
     * names the fixing the pair's own cut is set by.
     */
    std::string fixing_source;
};

/**
 * @brief One person who may enter a trade for a party: their account, and the name the rows state.
 *
 * The account is what a booking's session is minted for, so the rows the booking writes and the
 * authorisation request it raises all name that person.
 */
/**
 * @brief One equity underlying as the tenant's catalogue states it.
 *
 * The code is what a trade names, and the kind is the vocabulary that holds it,
 * because a basket constituent states both and the store refuses a code its
 * kind's catalogue does not hold. The currency is what the underlying is
 * quoted in, and it is empty when the source never said.
 */
struct equity_underlying_reference final {
    std::string code;
    std::string kind;
    std::string currency;
};

/**
 * @brief A counterparty that may issue a security: its id, which names the
 * security, and the legal name a person reads as the issuer.
 */
struct issuer_reference final {
    boost::uuids::uuid id;
    std::string name;
};

struct trade_population_trader final {
    boost::uuids::uuid account_id;
    std::string username;
};

/**
 * @brief The share of rate trades a population draws on an Ibor index where its
 * config states none: enough that a person sees an Ibor trade booked, fixed
 * and priced, in a book that is otherwise overnight.
 */
inline constexpr double default_ibor_share = 0.1;

// compass:except(wide_types/over_ceiling) expires=2027-06-14 approver=marco reason=the scope names every filter and parameter a generation run takes, and the Ibor share added to it
struct trade_generation_scope final {
    boost::uuids::uuid config_id;
    boost::uuids::uuid party_id;
    std::string asset_class_code;
    std::string min_tenor_code;
    std::string max_tenor_code;
    double min_notional = 0.0;
    double max_notional = 0.0;
    std::chrono::year_month_day as_of_date;
    std::uint64_t seed = 0;
    /**
     * @brief How many trades each book of the scope receives.
     *
     * The size belongs to the configuration and not to the generator: a tenant
     * that wants a thinner or a fuller book changes a row. It is a count per
     * book, so a scope over four books states four times this many trades.
     */
    std::uint32_t trades_per_book = 8;
    /**
     * @brief How many structures each book's trades are grouped into.
     *
     * Zero states that the scope groups nothing. The generator decides which
     * trades go together and in what role, because grouping is a property of
     * the population it made rather than of the configuration.
     */
    std::uint32_t structures_per_book = 0;
    /**
     * @brief The share of rate trades drawn on an Ibor index rather than an overnight one.
     *
     * A currency whose market serves no overnight swap draws Ibor whatever the
     * share, so a share of nought still leaves Ibor trades in such a currency.
     */
    double ibor_share = default_ibor_share;
    /**
     * @brief The commodities the tenant's catalogue holds.
     *
     * A commodity is a fact about the tenant's reference data and not about
     * this configuration, in the way an issuer is: two configs of one tenant
     * draw from the same catalogue. The unit travels with the code because it
     * is the catalogue's fact too, and a population whose catalogue is empty
     * cannot state a commodity at all.
     */
    std::vector<commodity_reference> commodities;
    /**
     * @brief The floating indices the tenant holds, from which a floating
     * leg's index is drawn.
     *
     * An index is the tenant's reference data and not this configuration's, in
     * the way the commodity catalogue is. It is the floating index catalogue
     * and not the benchmark rate set: a leg states the FpML name of an index,
     * such as =GBP-SONIA=, and the store refuses anything outside that
     * vocabulary. A population whose set is empty cannot state a floating leg
     * at all, so the planner refuses rather than naming an index the store does
     * not hold.
     */
    std::vector<std::string> floating_index_codes;
    /**
     * @brief The currency pairs the tenant's reference data holds.
     *
     * A pair is the tenant's own and not this configuration's, in the way the
     * commodity catalogue is. A population whose set is empty cannot state an
     * FX trade at all, so the planner refuses rather than inventing a pair the
     * store does not hold.
     */
    std::vector<currency_pair_reference> currency_pairs;
    /**
     * @brief The pairs the party's market builds an FX volatility surface for, as base and
     * quote.
     *
     * An FX option prices off the party's surface for its pair, so an option, and the
     * second pair of an option on two pairs, draws only from these. The set is read from the
     * party's FX volatility configurations, which ORE reads too. A party that holds none
     * constrains nothing, as a party with no yield curve keeps every pair, and pricing is
     * then the engine's to refuse.
     */
    std::set<std::pair<std::string, std::string>> fx_volatility_pairs;
    /**
     * @brief The ORE names of the indices the party's market builds a cap and floor
     * volatility surface for, such as GBP-SONIA.
     *
     * An option on a rate fixing prices off its index's surface, so it draws only an
     * index named here. The set is read from the party's cap and floor volatility
     * configurations, which ORE reads too. A party that holds none constrains nothing.
     */
    std::set<std::string> cap_floor_volatility_indices;
    /**
     * @brief The equity underlyings the tenant's catalogue holds.
     *
     * A population draws from this list rather than inventing a name, so every
     * constituent it writes resolves against the catalogue that holds it.
     */
    std::vector<equity_underlying_reference> equity_underlyings;
    /**
     * @brief The inputs the script library holds for its scripts.
     *
     * A generic scripted trade names a library script, and its builder checks
     * the trade states each input the script reads, as the library holds it.
     */
    std::vector<ores::trading::domain::script_input> script_inputs;
    /**
     * @brief The inflation indices the tenant holds a curve for.
     *
     * An inflation swap names the index it observes, and the tenant resolves
     * that name through its curve configuration: the curve whose id is the
     * index. So the list is the tenant's own reference data rather than this
     * configuration's, and a population whose list is empty cannot state an
     * inflation trade at all. The planner refuses rather than naming an index
     * no curve resolves.
     */
    std::vector<std::string> inflation_index_codes;
    /// The LEIs the credit family draws its reference entities from.
    std::vector<std::string> credit_reference_entities;
    /**
     * @brief The market data the party is configured to receive, as oresmd
     * series addresses, before any of it arrives.
     *
     * A floating leg is drawn only on an index whose fixings are in this set,
     * because a trade on an index the party receives no fixings for cannot be
     * valued. The conventions name indices of every currency ORE's examples
     * know, many with no curve, so the set is what keeps a draw to the market
     * the party has.
     */
    std::set<std::string> expected_market_data;
    /**
     * @brief The tenant's conventions, which a trade builder reads the terms
     * it does not draw from.
     */
    ores::marketdata::conventions::convention_set conventions;
    std::vector<boost::uuids::uuid> book_ids;
    std::vector<boost::uuids::uuid> counterparty_ids;
    /**
     * @brief The trade types the config books, from its trade type rows.
     *
     * Empty when the config states none, in which case the planner books every
     * type of the asset class. A party prices only some products of a class, so
     * its config narrows the class to those.
     */
    std::vector<std::string> trade_type_codes;
    /**
     * @brief Every counterparty the tenant holds, from which the issuer of a
     * security is drawn. A security belongs to the tenant and not to a config,
     * so its issuer cannot depend on the counterparties one config scopes.
     */
    std::vector<issuer_reference> issuers;
    /**
     * @brief The netting set each counterparty of the scope is cleared under,
     * keyed by counterparty. Absent for a counterparty with no set, which is
     * ordinary: a booking without a set is one the database accepts.
     */
    std::vector<std::pair<boost::uuids::uuid, boost::uuids::uuid>> netting_sets;
    /**
     * @brief The staff who may trade for the booking party.
     *
     * Each carries the account as well as the name, because the population is
     * entered as that person: the trade states them as its author and the
     * authorisation request the booking raises is theirs. A party with none is
     * refused rather than defaulted to the caller.
     */
    std::vector<trade_population_trader> traders;
    /**
     * @brief The currency the population's books are kept in. A bond's own
     * issue carries no currency: the coupon terms are the leg's, so the unit
     * of the notional travels on the leg and comes from the book.
     */
    std::string currency_code = "USD";
    /**
     * @brief The curve the population's bonds are discounted on, as the oresmd
     * URI of the market series that curve is. Empty when the config states
     * none, and a bond then names no curve.
     */
    std::string reference_curve_id;
};

/**
 * @brief The facts the bond planner draws, before it states its security and instrument.
 *
 * A bond is a security, so its terms are the security's and not the trade's:
 * several trades of one security state the same issue and the same maturity.
 * Keeping them here rather than on the slot is what lets a slot describe a
 * family that has no security at all.
 */

/**
 * @brief The terms of one slot, in the shape its asset class states them.
 *
 * The slot carries the keys every family shares and this carries the rest, so
 * a reader of a bond slot sees bond facts and a reader of another family never
 * has to ask what a security is.
 */

/**
 * @brief One trade the population states, with every reference already
 * resolved.
 *
 * The ids are derived from the scope rather than drawn, so the same (seed,
 * as-of) pair states the same trade id on every run and a re-provision
 * upserts rather than duplicating. That is what =slot= makes concrete: it is
 * the trade's position in the population, and it is the only input to the
 * derivation that is not the scope itself.
 */
struct trade_population_slot final {
    std::uint32_t slot = 0;
    /**
     * @brief How many times the class's trade types have cycled before this slot.
     *
     * The slot's position picks its type, so anything else picked from the
     * position alone repeats with the type: with two books and an even number
     * of types, a type would only ever reach one book and only ever be long.
     * The book is shifted by the turn and every either-or is picked from it.
     */
    std::uint32_t turn = 0;
    boost::uuids::uuid trade_id;
    boost::uuids::uuid book_id;
    boost::uuids::uuid counterparty_id;
    std::optional<boost::uuids::uuid> netting_set_id;
    /// The person the trade is entered as, who then asks for its authorisation.
    trade_population_trader trader;
    std::string trade_type_code;
    std::string internal_identifier;
    std::chrono::year_month_day trade_date;
    double notional = 0.0;
    std::string currency;
    bool intra_group = false;
    /**
     * @brief The domain rows this slot states, when its family has been flipped.
     *
     * A family that has flipped fills this and leaves =terms= empty; the writer
     * persists what it is given instead of translating a bag. The two coexist
     * until the last family moves.
     */
    ores::trading::domain::instrument_batch instruments;
    /**
     * @brief The security a bond trade is written against, and its rows.
     *
     * A bond states a security before it states a trade, and the composite write
     * takes the issue with its legs, amounts, rates and schedule. They live on
     * the plan rather than in the instrument batch, which is generated from the
     * trade type catalogue and holds one array per trade type's instrument.
     */
    std::optional<ores::trading::domain::bond_issue> bond_issue;
    std::vector<ores::trading::domain::bond_issue_leg> bond_issue_legs;
    std::vector<ores::trading::domain::bond_issue_leg_amount> bond_issue_leg_amounts;
    std::vector<ores::trading::domain::bond_issue_leg_rate> bond_issue_leg_rates;
    std::vector<ores::trading::domain::bond_issue_leg_schedule> bond_issue_leg_schedules;
    /**
     * @brief The dates a callable security's issuer may call it.
     *
     * The calls belong to the security and not to the trade, so they travel with
     * the issue the run writes before it books the trade.
     */
    std::vector<ores::trading::domain::bond_issue_call_date> bond_issue_call_dates;
    /**
     * @brief What a convertible security may convert into.
     *
     * The targets belong to the security for the same reason the calls do.
     */
    std::vector<ores::trading::domain::bond_issue_conversion_target> bond_issue_conversion_targets;
    /// The structure this trade is a leg of, when the population groups one.
    std::optional<boost::uuids::uuid> structure_id;
    /// The role it takes in that structure, and its place among the legs.
    std::string structure_role;
    std::uint32_t structure_sequence = 0;
};

/**
 * @brief A deal a customer sees, holding trades the same run generated.
 *
 * The population groups its own trades, so a fresh environment has structures
 * whose legs are real trades rather than rows invented for a screen. Only the
 * kind is stated: a package is a structure whose legs confirm on their own, and
 * it needs no template, which is what makes grouping possible before a tenant
 * has chosen a template of its own.
 */
struct trade_population_structure final {
    boost::uuids::uuid structure_id;
    /// The party on the other side, which the structure states once for all
    /// its legs.
    boost::uuids::uuid counterparty_id;
    std::string kind;
    std::string template_code;
};

/**
 * @brief The population a scope states, one entry per trade.
 */
/**
 * @brief What a population did with one trade type it books.
 *
 * A type with no candidate the party expects plans no trade, and its reason
 * says why, so a report names the gap rather than a count that is short.
 */
struct trade_type_outcome final {
    std::string trade_type_code;
    std::uint32_t planned = 0;
    /// Why the type plans no trade; empty when it plans some.
    std::string reason;
};

/**
 * @brief What one book of a population states and what a run did with it.
 *
 * The types are the planner's answer for the book: a type whose @c planned count
 * is not zero is one the book booked, and a type of zero keeps the reason it was
 * not. A book that books nothing keeps its entry, so a report names it instead of
 * leaving it out.
 *
 * The counts are the run's: the planner leaves them at zero and a run states them
 * as it writes, because only the writer knows a trade it found already on the
 * books. @c planned is the sum of the types' own counts, so a reader can always
 * check one against the other.
 */
struct book_population_outcome final {
    boost::uuids::uuid book_id;
    std::uint32_t planned = 0;
    std::uint32_t written = 0;
    std::uint32_t already_present = 0;
    /// One entry for each type the config states, in the class's own order.
    std::vector<trade_type_outcome> type_outcomes;
};

struct trade_population_plan final {
    boost::uuids::uuid config_id;
    boost::uuids::uuid party_id;
    std::chrono::year_month_day as_of_date;
    std::vector<trade_population_slot> slots;
    std::vector<trade_population_structure> structures;
    /// One entry for each trade type the config books, in the class's own order.
    std::vector<trade_type_outcome> type_outcomes;
    /// One entry for each book of the scope, in the order the scope names them.
    std::vector<book_population_outcome> book_outcomes;
};

/**
 * @brief Which candidates a book draws, from how the book is valued.
 *
 * A Grid book is valued by the engine, so it draws only the candidates whose
 * market data the party expects. A Manual book is real but valued from an
 * external mark, so it draws the types the expected market data cannot value,
 * and only those: a type the engine values belongs in the Grid book. A book
 * that is not valued, a Test book or one routed None, needs no market data and
 * draws from every candidate.
 */
enum class book_draw { valued, unvaluable_remainder, every_candidate };

/**
 * @brief The product types one book of a scope permits, as the approval chain
 * resolves them.
 *
 * The set is absent when the book, its desk and its party all restrict nothing,
 * because every type is then permitted; it is empty when a level restricts and
 * names nothing, which permits none. A planner reads the two apart: an absent
 * set constrains nothing and an empty one is a book that may carry nothing.
 */
struct book_approval final {
    boost::uuids::uuid book_id;
    std::optional<std::vector<std::string>> allowed_product_types;
    book_draw draw = book_draw::valued;
};

}

#endif
