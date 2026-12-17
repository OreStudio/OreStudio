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
 * The dataset row verbs, driven through the handler.
 *
 * A staged row is named by the row_id the page read hands out, and a correction
 * is a record change. The facts pinned here are the ones the bus decides: the
 * read answers the row whole, an unreadable row and a table outside the family
 * are refused by name, a body that states what the store owns is refused, a
 * tenant cannot correct a shared row, and each act needs its own permission.
 *
 * The successful write is asserted by pgTAP, in dq_dataset_row_test.sql: this
 * file's fixture has no staged row of its own to correct, and the write it would
 * have to make is the shared one the store refuses.
 */
#include "ores.database/query_builder/execute.hpp"
#include "ores.dq.api/messaging/dataset_row_protocol.hpp"
#include "ores.dq.core/messaging/dataset_row_handler.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/headers.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.testing/handler_test_support.hpp"
#include "ores.testing/nats_options_helper.hpp"
#include "ores.testing/scoped_database_helper.hpp"
#include <catch2/catch_test_macros.hpp>
#include <optional>
#include <string>
#include <vector>

namespace {

const std::string row_subject("ores.test.dq.dataset_row.");
const std::string read_method("dataset_row");
const std::string write_method("dataset_row_update");

/** The countries a dataset stages, and the table they are staged in. */
const std::string countries_dataset("iso.countries");
const std::string countries_table("ores_dq_countries_artefact_tbl");

ores::logging::logger_t& lg() {
    static auto instance = ores::logging::make_logger("ores.dq.tests.dataset_row");
    return instance;
}

/**
 * @brief The row verbs on subjects of their own, over the test tenant.
 *
 * The test tenant is not the system one, which is what makes the shared row
 * unreachable for a correction here: the seeded country rows belong to the
 * system tenant, so this fixture reads them and may not write them.
 */
struct dataset_row_fixture {
    ores::testing::scoped_database_helper db;
    ores::nats::service::client nats;
    ores::testing::handler_test_keys keys;
    std::vector<ores::nats::service::subscription> subs;

    dataset_row_fixture()
        : nats(ores::testing::make_nats_options()) {
        nats.connect();
        REQUIRE(nats.is_connected());
        subs.push_back(nats.queue_subscribe(
            row_subject + read_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::dataset_row_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .dataset_row(std::move(m));
            }));
        subs.push_back(nats.queue_subscribe(
            row_subject + write_method, "ores.test", [this](ores::nats::message m) {
                ores::dq::messaging::dataset_row_handler(
                    nats, db.context(), std::optional(keys.verifier()))
                    .dataset_row_update(std::move(m));
            }));
    }

    /** The identity and the code of one seeded country row, from the store. */
    std::pair<std::string, std::string> one_shared_row() {
        const auto rows = ores::database::query_builder::execute_raw_multi_column_query(
            db.context(),
            "SELECT row_id::text, alpha2_code FROM ores_dq_countries_artefact_tbl"
            " WHERE tenant_id = ores_utility_system_tenant_id_fn()"
            " ORDER BY row_id LIMIT 1",
            lg(),
            "reading a staged country row");
        REQUIRE_FALSE(rows.empty());
        REQUIRE(rows.front().size() == 2);
        REQUIRE(rows.front()[0].has_value());
        REQUIRE(rows.front()[1].has_value());
        return {*rows.front()[0], *rows.front()[1]};
    }

    /** Reads one row as a caller who may read. */
    ores::dq::messaging::dataset_row_response read(const std::string& dataset_code,
                                                   const std::string& table_name,
                                                   const std::string& row_id,
                                                   std::vector<std::string> permissions = {
                                                       "dq::datasets:read"}) {
        const auto token = keys.token_without_party(db.tenant_id().to_string(), permissions);
        ores::dq::messaging::dataset_row_request req;
        req.dataset_code = dataset_code;
        req.table_name = table_name;
        req.row_id = row_id;
        const auto reply = ores::testing::request(nats, row_subject + read_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::dataset_row_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }

    /** Corrects one row as a caller who may write. */
    ores::dq::messaging::dataset_row_response correct(const std::string& dataset_code,
                                                      const std::string& table_name,
                                                      const std::string& row_id,
                                                      const std::string& changes,
                                                      std::vector<std::string> permissions = {
                                                          "dq::datasets:write"}) {
        const auto token = keys.token_without_party(db.tenant_id().to_string(), permissions);
        ores::dq::messaging::dataset_row_update_request req;
        req.dataset_code = dataset_code;
        req.table_name = table_name;
        req.row_id = row_id;
        req.changes = changes;
        req.change_reason_code = "common.rectification";
        req.change_commentary = "a test correction";
        const auto reply = ores::testing::request(nats, row_subject + write_method, token, req);
        const auto decoded =
            ores::testing::decode_reply<ores::dq::messaging::dataset_row_response>(reply);
        REQUIRE(decoded);
        return *decoded;
    }
};

} // namespace

TEST_CASE("the row verb answers the row a page handed out", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    const auto resp = f.read(countries_dataset, countries_table, row_id);

    REQUIRE(resp.success);
    // The code the row carries, the identity a caller gave back, and the two
    // facts a page drops and a record page exists to state.
    CHECK(resp.row.find("\"" + alpha2 + "\"") != std::string::npos);
    CHECK(resp.row.find(row_id) != std::string::npos);
    CHECK(resp.row.find("\"version\"") != std::string::npos);
    CHECK(resp.row.find("\"change_reason_code\": null") != std::string::npos);
    CHECK(resp.columns.find("\"name\": \"alpha2_code\"") != std::string::npos);
}

TEST_CASE("the row verb refuses a table the dataset does not stage", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    const auto resp = f.read(countries_dataset, "ores_dq_currencies_artefact_tbl", row_id);

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message.find("ores_dq_currencies_artefact_tbl") != std::string::npos);
}

TEST_CASE("the row verb refuses an identity no row answers", "[messaging][row]") {
    dataset_row_fixture f;

    // An identity in the store's own shape, so the refusal is the row's absence
    // and not a malformed uuid.
    const auto resp =
        f.read(countries_dataset, countries_table, "00000000-0000-0000-0000-000000000000");

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message.find("no row called") != std::string::npos);
}

TEST_CASE("the row verb asks for the read and not the write", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    // A caller holding the write and not the read is refused, and the refusal is
    // an error reply rather than a response that says it failed.
    const auto token =
        f.keys.token_without_party(f.db.tenant_id().to_string(), {"dq::datasets:write"});
    ores::dq::messaging::dataset_row_request req;
    req.dataset_code = countries_dataset;
    req.table_name = countries_table;
    req.row_id = row_id;
    const auto reply = ores::testing::request(f.nats, row_subject + read_method, token, req);

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}

TEST_CASE("a correction may not state the dataset", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    // The body is judged before the row is read, so the refusal names the column
    // the store owns and not the tenant that owns the row.
    const auto resp = f.correct(countries_dataset,
                                countries_table,
                                row_id,
                                R"({"dataset_id": "00000000-0000-0000-0000-000000000000"})");

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message.find("dataset_id") != std::string::npos);
    CHECK(resp.error_message.find("another tenant") == std::string::npos);
}

TEST_CASE("a tenant session may not correct a shared row", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    // The row is one the session can read and not one it owns: correcting it
    // would change what every other tenant publishes.
    const auto resp = f.correct(countries_dataset, countries_table, row_id, R"({"name": "X"})");

    CHECK_FALSE(resp.success);
    CHECK(resp.error_message.find("another tenant") != std::string::npos);
}

TEST_CASE("the correction asks for the write and not the read", "[messaging][row]") {
    dataset_row_fixture f;
    const auto [row_id, alpha2] = f.one_shared_row();

    const auto token =
        f.keys.token_without_party(f.db.tenant_id().to_string(), {"dq::datasets:read"});
    ores::dq::messaging::dataset_row_update_request req;
    req.dataset_code = countries_dataset;
    req.table_name = countries_table;
    req.row_id = row_id;
    req.changes = R"({"name": "X"})";
    req.change_reason_code = "common.rectification";
    req.change_commentary = "a test correction";
    const auto reply = ores::testing::request(f.nats, row_subject + write_method, token, req);

    REQUIRE(reply.headers.contains(std::string(ores::nats::headers::x_error)));
    CHECK(reply.headers.at(std::string(ores::nats::headers::x_error)) == "forbidden");
}
