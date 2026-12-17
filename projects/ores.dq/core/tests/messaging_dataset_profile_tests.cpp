/** -*- mode: c++-ts-mode; tab-width: 4; indent-tabs-mode: nil -*-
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
 * @file
 * @brief The dataset profile verb, driven through the handler.
 *
 * The verb answers what a dataset is and what produced it: its own row, the
 * dataset it is derived from, and the methodology it names. Four facts pin it:
 * a seeded dataset's row is answered as the store holds it, the three
 * classification codes come with the row so the catalogue can paint them, the
 * methodology is read with the row and carries its steps, and a dataset the
 * store does not hold is refused rather than answered with blanks.
 */
#include "ores.dq.api/messaging/dataset_profile_protocol.hpp"
#include "ores.dq.core/messaging/dataset_profile_handler.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>
#include <utility>
#include <vector>

namespace {

const std::string profile_subject("ores.test.dq.dataset_profile.");
const std::string profile_method("dataset_profile");

/** Whether a value is the wire's timestamp: `YYYY-MM-DDTHH:MM:SS[.ffffff]Z`. */
bool is_wire_timestamp(const std::string& at) {
    if (at.size() < 20 || at.back() != 'Z')
        return false;
    if (at[4] != '-' || at[7] != '-' || at[10] != 'T' || at[13] != ':' || at[16] != ':')
        return false;
    return true;
}

/**
 * @brief The profile handler on a subject of its own, over the test tenant.
 */
struct dataset_profile_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    dataset_profile_fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(nats.queue_subscribe(
            profile_subject + profile_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::dataset_profile_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .dataset_profile(std::move(m));
            }));
    }

    ores::dq::messaging::dataset_profile_response profile(const std::string& dataset_code) {
        const auto token =
            keys.token_without_party(db.tenant_id().to_string(), {"dq::datasets:read"});
        ores::dq::messaging::dataset_profile_request req;
        req.dataset_code = dataset_code;
        const auto reply =
            ores::testing::request(nats, profile_subject + profile_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::dataset_profile_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }
};

}

TEST_CASE("the profile answers a seeded dataset's own row", "[messaging][profile]") {
    dataset_profile_fixture f;
    const auto resp = f.profile("refdata.conventions");

    REQUIRE(resp.success);
    CHECK(resp.error_message.empty());
    CHECK(resp.record.code == "refdata.conventions");
    CHECK_FALSE(resp.record.name.empty());

    // The prose the roster never carried: what the dataset is and why it is held.
    CHECK(resp.record.description.find("convention") != std::string::npos);
    CHECK_FALSE(resp.record.business_context.empty());

    // Where it sits, and the three codes the label catalogue paints.
    CHECK_FALSE(resp.record.domain_name.empty());
    CHECK_FALSE(resp.record.subject_area_name.empty());
    CHECK(resp.classification.origin_code == "Primary");
    CHECK(resp.classification.nature_code == "Actual");
    CHECK(resp.classification.treatment_code == "Raw");

    // Where it came from, and what the deployment may do with it.
    CHECK_FALSE(resp.provenance.source_system.empty());
    CHECK_FALSE(resp.provenance.coding_scheme.empty());

    // The two instants, in the shape the wire states and a screen reads.
    CHECK(is_wire_timestamp(resp.provenance.as_of_date));
    CHECK(is_wire_timestamp(resp.provenance.ingestion_timestamp));
    CHECK(resp.provenance.lineage_depth >= 0);
}

TEST_CASE("the profile states the audit trail of the row", "[messaging][profile]") {
    dataset_profile_fixture f;
    const auto resp = f.profile("refdata.conventions");

    REQUIRE(resp.success);
    CHECK(resp.audit.version >= 1);
    CHECK_FALSE(resp.audit.modified_by.empty());
    CHECK(is_wire_timestamp(resp.audit.recorded_at));
    CHECK_FALSE(resp.audit.change_reason_code.empty());
}

TEST_CASE("the profile reads the methodology the dataset names", "[messaging][profile]") {
    dataset_profile_fixture f;
    const auto resp = f.profile("refdata.conventions");

    REQUIRE(resp.success);
    const auto& methodology = resp.methodology;
    REQUIRE_FALSE(methodology.id.empty());
    CHECK(methodology.name == "Convention Curation Methodology");
    CHECK(methodology.version >= 1);
    CHECK_FALSE(methodology.description.empty());
    CHECK(methodology.logic_reference.find("OreStudio") != std::string::npos);

    // The steps are read as written: a heading and the prose under it, and not
    // a summary of them.
    CHECK_FALSE(methodology.implementation_details.empty());
    CHECK(methodology.implementation_details.find("Convention Curation Methodology") !=
          std::string::npos);
}

TEST_CASE("a dataset derived from nothing states no upstream", "[messaging][profile]") {
    dataset_profile_fixture f;
    const auto resp = f.profile("refdata.conventions");

    REQUIRE(resp.success);
    // No seeded dataset declares an upstream derivation, so a depth of zero is
    // answered as an empty code and not as a blank dataset: the page states the
    // dash, and never a link to a dataset that does not exist.
    CHECK(resp.provenance.lineage_depth == 0);
    CHECK(resp.provenance.upstream_dataset_code.empty());
}

TEST_CASE("a dataset the store does not hold is refused", "[messaging][profile]") {
    dataset_profile_fixture f;
    const auto resp = f.profile("no.such.dataset");

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message.find("no.such.dataset") != std::string::npos);
    CHECK(resp.record.description.empty());
    CHECK(resp.methodology.id.empty());
}

TEST_CASE("the profile asks for the read and not the write", "[messaging][profile]") {
    dataset_profile_fixture f;

    // A caller holding the write and not the read is refused, and the refusal is
    // an error reply rather than a profile that says it failed: the verb never
    // reaches the data.
    const auto token =
        f.keys.token_without_party(f.db.tenant_id().to_string(), {"dq::datasets:write"});
    ores::dq::messaging::dataset_profile_request req;
    req.dataset_code = "refdata.conventions";
    const auto reply = ores::testing::request(f.nats, profile_subject + profile_method, token, req);

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}
