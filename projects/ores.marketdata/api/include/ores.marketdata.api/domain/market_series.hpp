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
 * Template: cpp_domain_type_class.hpp.mustache
 * To modify, update the template and regenerate.
 */
#ifndef ORES_MARKETDATA_API_DOMAIN_MARKET_SERIES_HPP
#define ORES_MARKETDATA_API_DOMAIN_MARKET_SERIES_HPP

#include "ores.utility/uuid/tenant_id.hpp"
#include <boost/uuid/nil_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <chrono>
#include <string>
#include <string_view>

namespace ores::marketdata::domain {

/**
 * @brief Catalog entry identifying what is being observed, by its oresmd URI and subclass.
 *
 * A catalog entry for a market data series — it records what is being observed:
 * a yield curve, vol surface, spot rate, fixing index, or similar. Standard
 * temporal reference data; changes infrequently so a regular table with GIST
 * exclusion is appropriate.
 *
 * The series is identified by oresmd_uri, the series URI of the datum its ORE
 * key names, or the fixing URI of its index name. The URI holds every field of the
 * series' identity, so the table keeps no decomposed copy of the key;
 * series_subclass carries the coarse taxonomy for filtering, and the asset
 * classes the series belongs to live in
 * market_series_asset_classes -- a set rather than a column, because a
 * pairwise correlation relates two classes at once.
 *
 * derivation_kind/derivation_config_id/derivation_config_version mark
 * whether this series is directly observed (the sentinel OBSERVED) or
 * derived by a named mechanism (e.g. IR_CURVE_BOOTSTRAP,
 * CRM_DERIVATION) -- so any published series answers "was this observed
 * or computed, and by what" without guessing from the source tag on its
 * observations. Per-observation lineage (which source series/as-of a
 * specific derived point came from) is a separate concern, tracked by
 * observation_lineage, not this catalog-level marker.
 *
 * provider_code names the provider whose ids the series carries. A series is one
 * item of one provider held by one party, so two providers that quote the same item
 * keep two series, and a party that switches the source of a provider keeps one
 * series and one history. The observations beneath it record the source that
 * produced each one, for information; the source is never part of the key.
 */
struct market_series final {
    /**
     * @brief Version number for optimistic locking and change tracking.
     */
    int version = 0;

    /**
     * @brief Tenant identifier for multi-tenancy isolation.
     */
    utility::uuid::tenant_id tenant_id = utility::uuid::tenant_id::system();

    /**
     * @brief Surrogate UUID uniquely identifying this market series.
     */
    boost::uuids::uuid id;

    /**
     * @brief Party that owns this market series.
     *
     * Set server-side from the authenticated session. Enforced by RLS.
     */
    boost::uuids::uuid party_id;

    /**
     * @brief The oresmd identifier this series is, written as a URI: the canonical form of the
key's series part -- the key without the point the observation at hand carries -- or the index name
the row arrived under, and the identity the series is read by. The point belongs to the observation
rows beneath this one, so a series with two points carries one identity rather than the identity of
whichever point arrived first.
     *
     * The natural key with party_id and provider_code, and unique per party and provider: one party
holds one series per identity and provider. It is the only name the row carries: the registry's
series_type, metric and qualifier columns have gone, and a reader that wants the key's parts reads
the identity through oresmd_uri_codec rather than off a series.

Every writer supplies one. A caller that leaves it empty stores nothing, because the column is not
null and the generated service copies the write's fields straight through -- so an update carries
the identity it read rather than clearing it.

The test-data generator writes an IBOR fixing, so the codec reads it and the identity shape of an
IBOR fixing holds it to its required fields. The index name carries a random part and the row's
counter. The counter keeps two rows of one party apart, because a fixture often gives several
generated rows the same party. The random part keeps a run apart from earlier runs, because the tick
store keys its streams by the URI and keeps them between runs.
     */
    std::string oresmd_uri;

    /**
     * @brief References provider.code: the provider whose ids the series carries. The natural key
     * with party_id and oresmd_uri: one party holds one series of each provider for each item.
     */
    std::string provider_code;

    /**
     * @brief Subclass within the asset class, as a code from refdata.series_subclass_code
     * (referenced series_subclass_code.code). Validated by
     * ores_refdata_validate_series_subclass_code_fn, the same cross-table reference mechanism the
     * asset-class junction uses, and carried as the code itself: the taxonomy is runtime-managed.
     *
     * The test-data generator writes index_fixing, the subclass of the fixing its URI names, so the
     * identity kind rule accepts the pair.
     */
    std::string series_subclass;

    /**
     * @brief The measure the series' values are in, as a code from refdata.probability_measure_code
     * (referenced probability_measure_code.code). Validated by
     * ores_refdata_validate_probability_measure_code_fn, the same cross-table reference mechanism
     * series_subclass uses.
     *
     * A measure is a property of the series, not of each observation, so the column is required: a
     * series that cannot say which measure it is in cannot be created, and its observations inherit
     * the statement. One series therefore cannot mix a physical observation with a risk-neutral
     * price, which is what makes the two distinguishable in a query rather than only in prose. See
     * [[id:A3F7C2E1-84B9-4D56-9E2A-1F6D05B38C47][Probability measures: P (real-world) and Q
     * (risk-neutral)]].
     *
     * The test-data generator writes physical, the measure of the observed index fixing its URI
     * names.
     */
    std::string probability_measure;

    /**
     * @brief References derivation_kind.code -- whether this series is directly observed (the
     * sentinel OBSERVED, the default) or derived by a named mechanism (IR_CURVE_BOOTSTRAP,
     * CRM_DERIVATION, ...). Paired with derivation_config_id/derivation_config_version: a row's own
     * derivation_kind is the discriminator that says whether those two fields are meaningful or
     * hold their nil/zero sentinel. A derived kind is accepted only when a derivation method note
     * explains it at the series' derivation_config_version, so every derived value has limits a
     * person can read; see
     * [[id:9C3E7A51-2B84-4D6F-8E19-5A0C7F3B2D64][ores.refdata.derivation_method_note]].
     */
    std::string derivation_kind = "OBSERVED";

    /**
     * @brief The recipe/config that produced this series, when derived --
     * ores_utility_nil_uuid_fn() (the sentinel, not null) when derivation_kind is 'OBSERVED'.
     * Deliberately not a hard FK: the table this id resolves against depends on derivation_kind
     * (the IR curve bootstrap config for IR_CURVE_BOOTSTRAP, the CRM topology config for
     * CRM_DERIVATION), so it is a soft, self-describing reference.
     */
    boost::uuids::uuid derivation_config_id = boost::uuids::nil_uuid();

    /**
     * @brief The derivation config's version this series was produced under -- 0 (the sentinel)
     * when derivation_kind is 'OBSERVED'.
     */
    int derivation_config_version = 0;

    /**
     * @brief Username of the person who last modified this market series.
     */
    std::string modified_by;

    /**
     * @brief Username of the account that performed this action.
     */
    std::string performed_by;

    /**
     * @brief Code identifying the reason for the change.
     *
     * References change_reasons table (soft FK).
     */
    std::string change_reason_code;

    /**
     * @brief Free-text commentary explaining the change.
     */
    std::string change_commentary;

    /**
     * @brief Timestamp when this version of the record was recorded.
     *
     * The transaction-time window's start, which the store sets from its own
     * clock. It travels with the audit members because it is only ever read
     * with them: the history builder takes a version type that carries an
     * actor *and* this timestamp, so an entity without the actor has no use
     * for the timestamp either.
     */
    std::chrono::system_clock::time_point recorded_at;

    /**
     * @brief Value equality.
     *
     * Every generated domain type is a value: two of them are equal when their
     * members are, whatever the entity means. A test that round-trips one
     * through the wire asserts exactly that, so equality is part of the shape
     * rather than something each entity decides -- an entity without it cannot
     * be round-trip tested at all, which is why the omission went unnoticed
     * until the diff payloads were the first generated types to have a test.
     */
    friend bool operator==(const market_series&, const market_series&) = default;
};

/**
 * @brief Dispatch-key identifier for market_series, e.g. for the
 * generic history-diff request and action registries. Single source
 * of truth: every call site spells entity_type_of(value) regardless
 * of which entity it holds.
 */
[[nodiscard]] constexpr std::string_view entity_type_of(const market_series&) {
    return "ores.marketdata.market_series";
}

}

#endif
