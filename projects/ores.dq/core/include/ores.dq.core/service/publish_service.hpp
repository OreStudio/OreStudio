/* -*- mode: c++; tab-width: 4; indent-tabs-mode: nil; c-basic-offset: 4 -*-
 *
 * Copyright (C) 2025 Marco Craveiro <marco.craveiro@gmail.com>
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
#ifndef ORES_DQ_CORE_SERVICE_PUBLISH_SERVICE_HPP
#define ORES_DQ_CORE_SERVICE_PUBLISH_SERVICE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.dq.api/domain/artefact_type.hpp"
#include "ores.dq.api/domain/dataset.hpp"
#include "ores.dq.api/domain/dataset_dependency.hpp"
#include "ores.dq.api/domain/publication_mode.hpp"
#include "ores.dq.api/messaging/bundle_publish_plan_protocol.hpp"
#include "ores.dq.api/messaging/bundle_roster_protocol.hpp"
#include "ores.dq.api/messaging/dataset_contents_protocol.hpp"
#include "ores.dq.api/messaging/dataset_preview_protocol.hpp"
#include "ores.dq.api/messaging/dataset_profile_protocol.hpp"
#include "ores.dq.api/messaging/dataset_publications_protocol.hpp"
#include "ores.dq.api/messaging/dataset_row_protocol.hpp"
#include "ores.dq.api/messaging/publication_runs_protocol.hpp"
#include "ores.dq.core/export.hpp"
#include "ores.dq.core/repository/artefact_type_repository.hpp"
#include "ores.dq.core/repository/dataset_dependency_repository.hpp"
#include "ores.dq.core/repository/dataset_repository.hpp"
#include "ores.logging/logger.hpp"
#include <boost/uuid/uuid.hpp>
#include <map>
#include <optional>
#include <string>
#include <vector>

namespace ores::dq::service {

struct bundle_publishable_dataset {
    std::string dataset_id;
    std::string dataset_code;
    std::string target_subject;
    // True only for a dataset that is a direct, opt-in ("optional") member
    // of the bundle being published -- always false for a dependency pulled
    // in by resolve_dependencies rather than listed in the bundle itself,
    // since a prerequisite is never something the caller opts in or out of.
    bool optional = false;
};

/**
 * @brief The order to publish datasets in: the requested codes and every dataset
 * they depend on, each after the datasets it depends on.
 *
 * Where no dependency decides between two datasets, the one requested first is
 * published first, so a bundle publishes in the order its members state. A
 * dependency, requested or not, takes the place of the first dataset that needs
 * it. Throws std::runtime_error when the dependencies form a cycle.
 */
ORES_DQ_CORE_EXPORT std::vector<std::string>
publication_order(const std::vector<std::string>& requested,
                  const std::vector<domain::dataset_dependency>& dependencies);

/**
 * @brief Service for publishing datasets to production tables.
 *
 * This service handles the publication workflow:
 * 1. Resolves dataset dependencies using a directed graph
 * 2. Determines publication order (dependencies first)
 * 3. Calls appropriate population functions for each dataset
 *
 * It records no publication history: a published row names the dataset that
 * wrote it, and that provenance is the record.
 *
 * The service can be used from both the binary protocol handler
 * and HTTP endpoints.
 */
class ORES_DQ_CORE_EXPORT publish_service {
private:
    inline static std::string_view logger_name = "ores.dq.service.publish_service";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * @brief Constructs a publish_service.
     *
     * @param ctx The database context for executing queries.
     */
    explicit publish_service(const context& ctx);

    /**
     * @brief Lists publishable datasets in a bundle for workflow dispatch.
     *
     * A thin adapter, not a second resolution path: resolves the bundle's direct member
     * dataset codes to IDs, then delegates to list_publishable_datasets() -- the same
     * dependency-graph-resolving core the ID-based publish path uses. This is what makes a
     * dependency declared in ores_dq_dataset_dependencies_tbl (see
     * dataset_dependency_repository) actually take effect for a bundle publish: previously this
     * method only read direct bundle members (ores_dq_dataset_bundle_members_tbl) and never
     * consulted the dependency graph at all, so bundles whose members depended on
     * un-declared-as-members datasets (e.g. a dataset depending on the real market data it
     * resolves against) silently omitted them unless a bundle's own membership
     * happened to be hand-ordered to include them too.
     *
     * The publish verbs are its only callers: nothing previews a bundle through it, so a member
     * that names no dataset is refused here rather than listed leniently. A preview that must
     * tolerate a missing member asks the store instead, through
     * ores_dq_bundle_datasets_list_fn and ores_dq_bundle_preview_fn, which report the gap as a
     * metric and do not raise.
     *
     * @param bundle_code The bundle to query (e.g., 'world', 'crypto').
     * @param resolve_dependencies If true (the default), transitive dependencies of bundle
     * members are included and ordered before their dependents. Kept as a caller-visible option,
     * matching list_publishable_datasets(), rather than silently hardcoded, for the (currently
     * unused) case of previewing bundle membership without its dependency closure.
     * @return Ordered list of publishable dataset entries.
     */
    std::vector<bundle_publishable_dataset>
    list_bundle_publishable_datasets(const std::string& bundle_code,
                                     bool resolve_dependencies = true);

    /**
     * @brief Reads the publication level a bundle states.
     *
     * The level decides the tenant the publication writes into and the callers
     * it admits. A platform or world bundle publishes into the system tenant;
     * a tenant bundle publishes into the tenant that asked.
     *
     * @param bundle_code The bundle to read (e.g., 'world').
     * @return The level the bundle states, or nothing when no such bundle exists.
     */
    std::optional<std::string> bundle_level(const std::string& bundle_code);

    /**
     * @brief Reads the roster: every bundle, the level it publishes at and the
     * number of datasets it carries.
     *
     * The staged count is not in this answer. It costs one count per member's
     * artefact table, so it is taken only for a bundle a caller names.
     *
     * @return The bundles, ordered by code.
     */
    std::vector<messaging::bundle_roster_bundle> list_bundle_roster();

    /**
     * @brief Reads one bundle's members, each with the number of rows its
     * artefact table has staged.
     *
     * A member whose artefact type names a family of tables states the sum of
     * what all of them hold, because a row is staged if it is in any of them.
     *
     * @param bundle_code The bundle to read (e.g., 'world').
     * @return The members, in the bundle's own order; empty for a bundle that
     *         carries none.
     */
    std::vector<messaging::bundle_roster_member>
    list_bundle_members(const std::string& bundle_code);

    /**
     * @brief Reads what publishing one dataset would do.
     *
     * The four facts that decide whether a dataset can publish -- a dataset row
     * naming the code, an artefact type the store holds, a target subject, rows
     * staged -- are the roster's facts for that dataset, read through the same
     * member read the roster and the plan use, so a preview cannot disagree with
     * the run it previews. The level is the carrying bundle's, because a dataset
     * has no level of its own: the bundle that carries it decides the tenant.
     *
     * A code that names no dataset row is refused by name rather than answered
     * with an empty preview, because an empty preview reads as a dataset with
     * nothing staged.
     *
     * @param dataset_code The dataset to preview.
     * @return The preview, or =success= false with the reason it cannot be read.
     */
    messaging::dataset_preview_response dataset_preview(const std::string& dataset_code);

    /**
     * @brief What the level of one dataset is, and whether its rows are shared.
     *
     * A dataset has no level of its own, and it may sit in more than one bundle
     * whose levels disagree: the seeded =refdata.conventions= is in a tenant
     * bundle and in a platform one. The most restrictive level is the answer,
     * because the permissive one would admit a tenant to publish platform data.
     *
     * A dataset no bundle carries is shared exactly when the system tenant holds
     * it, which is what keeps that dataset from being published into a tenant.
     */
    struct dataset_publish_level {
        /** Whether any dataset row names the code. */
        bool has_dataset = false;
        /** The most restrictive level a carrying bundle states, or empty. */
        std::string level;
        /** A bundle that states that level, or empty when none carries it. */
        std::string bundle_code;
        /** Whether the dataset row lives in the system tenant. */
        bool in_system_tenant = false;
        /** Whether only the system tenant may publish it. */
        bool shared = false;
        /** Whether the caller asking is the system tenant. */
        bool caller_is_system_tenant = false;
        /** Whether the caller may publish it, which is what a publish decides. */
        bool caller_may_publish = false;
    };

    /**
     * @brief Reads the level of one dataset, the bundle that states it, and
     * whether the caller may publish it.
     *
     * The last answer is the one the publish verb reaches, read here so that a
     * preview cannot promise a publish that the verb refuses, nor refuse one it
     * would run.
     *
     * @param dataset_code The dataset whose level to read.
     * @return The level, the bundle stating it and the admission; =has_dataset=
     *         false when nothing names the code.
     */
    dataset_publish_level dataset_level(const std::string& dataset_code);

    /**
     * @brief The dataset a code names, or nothing when no dataset holds it.
     *
     * A uuid names a dataset for a machine and a code names it for a person or a
     * service that holds no roster. The publish verb addresses datasets by id
     * because its first caller read the roster; a caller that installs one
     * dataset knows its code.
     *
     * @param dataset_code The code to resolve (e.g., 'iso.countries').
     * @return The dataset, or nothing when the store holds no dataset by that code.
     */
    std::optional<domain::dataset> dataset_by_code(const std::string& dataset_code);

    /**
     * @brief Every dataset code the store holds.
     *
     * A refusal that only says nothing matched leaves a caller who wrote a code by
     * hand guessing, so it reads the catalogue and names the nearest code.
     */
    std::vector<std::string> dataset_codes();

    /**
     * @brief The code a caller probably meant, when the one it wrote names no dataset.
     *
     * A code written by hand goes wrong in one of a few ways: a dropped plural, a
     * transposed pair of letters, a separator where the catalogue has a dot. The
     * catalogue already holds the answer, so a refusal names the entry closest to
     * what the caller wrote rather than only saying that nothing matched. The
     * distance is the number of single-character edits that separate the two
     * codes, compared without case; the nearest wins, and an equal distance is
     * settled by the order the codes sort in, so the same catalogue answers the
     * same code every time. A code that matches exactly is its own answer.
     *
     * @param requested The code the caller wrote.
     * @param catalogue Every code the store holds.
     * @return The nearest code, or nothing when the catalogue is empty.
     */
    static std::optional<std::string>
    suggest_dataset_code(const std::string& requested, const std::vector<std::string>& catalogue);

    /**
     * @brief Reads what publishing a bundle would dispatch: the run, in order.
     *
     * The bundle's own members answer the readiness facts, and the dependency
     * closure answers the order, because the two are different questions: a
     * bundle lists its members in a display order that breaks ties in the
     * closure and decides nothing else, and the closure adds datasets the bundle
     * does not list.
     *
     * A member that cannot run, or that nobody opted in to, is listed with
     * =in_run= false rather than dropped: a run smaller than the person expected
     * has to say which dataset was left out. A dataset that cannot run is not
     * raised on, unlike on the publish path, because the plan exists to be read
     * before the refusal.
     *
     * @param bundle_code The bundle whose run to plan.
     * @param opted_in_datasets The optional members the caller would opt in to.
     * @return The plan, or =success= false with the reason the bundle cannot run.
     */
    messaging::bundle_publish_plan_response
    bundle_publish_plan(const std::string& bundle_code,
                        const std::vector<std::string>& opted_in_datasets);

    /**
     * @brief Reads the runs that published one dataset, or the rows one run wrote.
     *
     * The log is append-only, so a page is the whole history of a dataset that
     * anyone reads. A run that failed is in it, with what it said. A run names
     * its instance on every row it writes, so the same read answers a receipt:
     * every dataset the run dispatched, and what each of them wrote.
     *
     * @param dataset_code The dataset whose runs to read, or empty.
     * @param instance_id The run whose rows to read, or empty.
     * @return The matching rows, newest first.
     */
    std::vector<messaging::dataset_publication>
    list_dataset_publications(const std::string& dataset_code, const std::string& instance_id = "");

    /**
     * @brief Reads the runs this tenant's log holds, newest first.
     *
     * A run is not a row: the log records one row per dataset per publish, and a
     * run is the rows that share an instance. This groups them, so a person can
     * ask what a publish did without first knowing which dataset to ask about.
     *
     * A row that names no instance is not a run and is left out. What it holds is
     * reachable from its dataset's own page.
     *
     * @param limit The most runs to answer.
     * @param offset How many runs to skip before the ones answered.
     * @param instance_id The one run to answer, or empty for a page of them.
     * @return The runs, and how many the log holds in total.
     */
    messaging::publication_runs_response
    list_publication_runs(int limit, int offset, const std::string& instance_id = "");

    /**
     * @brief Reads what a dataset has staged: the tables its artefact type
     * names, and one page of one table's rows.
     *
     * A dataset names one artefact type and the type names a table or a family
     * of them, so the tables are read first and always. The rows are read only
     * when a table is named, and they carry their own columns, because every
     * family carries different ones and no caller knows them in advance.
     *
     * The table is checked against the dataset's own family by the store: a
     * caller names a table it was shown, and any other name is refused.
     *
     * @param dataset_code The dataset whose contents to read.
     * @param table_name The table whose rows to read, or empty for the tables
     *                   alone.
     * @param limit The most rows to answer.
     * @param offset How many rows to skip before the ones answered.
     * @return The tables, and the rows as JSON when one was named. =success= is
     *         false with the reason when the dataset is unknown or the table is
     *         not one of its family.
     */
    messaging::dataset_contents_response read_dataset_contents(const std::string& dataset_code,
                                                               const std::string& table_name,
                                                               int limit,
                                                               int offset);

    /**
     * @brief Reads one staged row, by the identity a page read hands out.
     *
     * The row is answered whole: its values, its version and the provenance its
     * last correction stamped. A page read drops the last two because a page
     * answers values, and a record page exists to state them.
     *
     * @param dataset_code The dataset whose row to read.
     * @param table_name The table the row is staged in.
     * @param row_id The row's identity, as the contents read answered it.
     * @return The table's columns and the row as JSON. =success= is false with
     *         the reason when the dataset, the table or the row is not there.
     */
    messaging::dataset_row_response read_dataset_row(const std::string& dataset_code,
                                                     const std::string& table_name,
                                                     const std::string& row_id);

    /**
     * @brief Corrects one staged row, stamping who changed it, when and why.
     *
     * The store decides what a correction may not touch and what it must state;
     * this passes the body through and answers whatever the store wrote, so a
     * caller reads the row as it now stands and not as it was asked for.
     *
     * @param dataset_code The dataset whose row to correct.
     * @param table_name The table the row is staged in.
     * @param row_id The row's identity.
     * @param changes The columns to change, as a JSON object.
     * @param change_reason_code The store's reason for the change.
     * @param change_commentary The commentary the reason may require.
     * @return The corrected row as JSON. =success= is false with the store's
     *         refusal when it refuses the body.
     */
    messaging::dataset_row_response update_dataset_row(const std::string& dataset_code,
                                                       const std::string& table_name,
                                                       const std::string& row_id,
                                                       const std::string& changes,
                                                       const std::string& change_reason_code,
                                                       const std::string& change_commentary);

    /**
     * @brief Reads one dataset's own row and the methodology its values are
     * derived under.
     *
     * The roster answers what a publish does with a dataset and nothing about
     * the dataset itself, so a page that drew only the roster could not state
     * what the dataset is, where it came from, or how its values were produced.
     * Both records are in the store and the dataset names its methodology by id,
     * so they are read together: a page asks once for what it draws.
     *
     * A dataset the store does not hold, or holds where the caller cannot read
     * it, is reported as such rather than answered with a row of blanks.
     *
     * @param dataset_code The dataset whose profile to read.
     * @return The row, the code of the dataset it is derived from, and the
     *         methodology, whose id is empty when the dataset names none.
     */
    messaging::dataset_profile_response read_dataset_profile(const std::string& dataset_code);

    /**
     * @brief Reads the bundle that carries a dataset.
     *
     * A dataset's own page knows the dataset and not the bundle, so the roster
     * resolves it here. Membership rows of a shared bundle live in the system
     * tenant, so the read states no tenant predicate and the policy decides, as
     * the roster's own functions do.
     *
     * @param dataset_code The dataset to look up (e.g., 'iso.countries').
     * @return The bundle's code, or nothing when no bundle carries the dataset.
     */
    std::optional<std::string> bundle_of_dataset(const std::string& dataset_code);

    /**
     * @brief Resolves a list of dataset IDs into ordered, publishable entries.
     *
     * Combines dependency resolution with artefact-type lookup to produce
     * the same bundle_publishable_dataset shape used by the workflow engine.
     * Datasets without a configured target_subject are silently skipped.
     *
     * @param dataset_ids The IDs requested by the caller.
     * @param resolve_dependencies If true, transitive dependencies are included.
     * @return Ordered entries ready for workflow dispatch.
     */
    std::vector<bundle_publishable_dataset>
    list_publishable_datasets(const std::vector<boost::uuids::uuid>& dataset_ids,
                              bool resolve_dependencies);

    /**
     * @brief Refuses @p dataset_code where a licence it names has not been accepted.
     *
     * The store holds no acceptance of its own: the rule reads the record provisioning
     * leaves and raises with the licence, its terms page and the code to accept, so a
     * caller learns why rather than watching a run fail later. A dataset under no licence
     * passes, because there is nothing to accept.
     *
     * @return The refusal's reason, or nothing where every licence is accepted.
     */
    std::expected<void, std::string> refuse_unaccepted_licences(const std::string& dataset_code);

    /**
     * @brief Resolves the publication order for datasets.
     *
     * Reads the datasets and their dependencies and orders them with
     * publication_order, so dependencies come first and the rest keep the
     * order of @p dataset_ids.
     *
     * @param dataset_ids The IDs of the datasets to order.
     * @return Ordered list of datasets (dependencies first).
     */
    std::vector<domain::dataset>
    resolve_publication_order(const std::vector<boost::uuids::uuid>& dataset_ids);


private:
    /** One dataset a bundle lists, and whether a caller has to opt in to it. */
    struct bundle_member_ref {
        boost::uuids::uuid id;
        bool optional = false;
    };

    /**
     * @brief Reads the bundle's direct members as IDs, in its display order.
     *
     * A member whose code names no dataset row is left out here rather than
     * raised on: the publish refuses it, and a plan that raised could not say
     * which member stopped the run.
     *
     * @param bundle_code The bundle to read.
     * @return The resolvable members, in the bundle's own order.
     */
    std::vector<bundle_member_ref> bundle_member_refs(const std::string& bundle_code);

    /**
     * @brief Reads the members of a bundle whose code names no dataset row.
     *
     * @param bundle_code The bundle to read.
     * @return The codes, in the bundle's own order.
     */
    std::vector<std::string> unresolved_bundle_members(const std::string& bundle_code);

    /** What a dataset states about itself, and how many rows it has staged. */
    struct dataset_facts {
        std::string name;
        std::string artefact_type;
        bool has_dataset = false;
        bool has_artefact_type = false;
        std::int64_t staged_count = 0;
    };

    /**
     * @brief Reads one dataset's own facts, for a dataset no member row states.
     *
     * The closure pulls in datasets the bundle does not list, and the plan states
     * as much about them as it does about a member: what they are called, the
     * table they stage into and how many rows they hold.
     *
     * @param dataset_code The dataset to read.
     * @return Its facts; =has_dataset= false when no row names the code.
     */
    dataset_facts read_dataset_facts(const std::string& dataset_code);

    /**
     * @brief Builds a cache of artefact types for the given datasets.
     *
     * @param datasets The datasets to build cache for.
     * @return Map from artefact type code to artefact type.
     */
    std::map<std::string, domain::artefact_type>
    build_artefact_type_cache(const std::vector<domain::dataset>& datasets);

    context ctx_;
    repository::dataset_repository dataset_repo_;
    repository::dataset_dependency_repository dependency_repo_;
    repository::artefact_type_repository artefact_type_repo_;
};

}

#endif
