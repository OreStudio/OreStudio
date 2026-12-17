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
#include "ores.http/routes/iam/browser_session.hpp"
#include "ores.assets.api/messaging/image_operations_protocol.hpp"
#include "ores.http.api/net/record_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.iam.api/messaging/account_operations_protocol.hpp"
#include "ores.logging/logger.hpp"
#include "ores.utility/codec/json_codec.hpp"
#include "ores.utility/convert/base64_converter.hpp"
#include <algorithm>
#include <cctype>
#include <chrono>
#include <cstdint>
#include <exception>

namespace ores::http::routes::iam {

namespace json = ores::utility::codec::json;

namespace {

browser_party party_of(const ores::iam::messaging::party_summary& p) {
    return {p.id, p.name, p.party_category, p.business_center_code};
}

std::vector<browser_party> parties_of(const ores::iam::messaging::login_response& login) {
    std::vector<browser_party> out;
    for (const auto& p : login.available_parties)
        out.push_back(party_of(p));
    return out;
}

browser_database database_of(const ores::iam::messaging::login_response& login) {
    return {login.database.fingerprint,
            login.database.environment,
            login.database.commit,
            login.database.created};
}

}

std::string mode_of(const std::string& tenant_id) {
    return tenant_id == ores::http::net::record_routes::system_tenant_id ? "system-administration" :
                                                                           "application";
}

browser_session session_of(const ores::iam::messaging::login_response& login) {
    browser_session s;
    s.username = login.username;
    s.email = login.email;
    s.accountId = login.account_id;
    s.tenantId = login.tenant_id;
    s.tenantName = login.tenant_name;
    s.mode = mode_of(login.tenant_id);
    s.tenantBootstrapping = login.tenant_bootstrapping;
    s.version = login.version;
    s.database = database_of(login);
    s.availableParties = parties_of(login);
    s.accessLifetimeSeconds = login.access_lifetime_s;
    s.passwordResetRequired = login.password_reset_required;
    s.awaitingAuthorisation = login.awaiting_authorisation;
    if (!login.selected_party_id.empty()) {
        const auto found = std::ranges::find(login.available_parties,
                                             login.selected_party_id,
                                             &ores::iam::messaging::party_summary::id);
        if (found != login.available_parties.end())
            s.party = party_of(*found);
    }
    return s;
}

std::string party_choice_json(const ores::iam::messaging::login_response& login) {
    return "{\"outcome\":\"party-required\",\"username\":" + json::write(login.username) +
           ",\"email\":" + json::write(login.email) +
           ",\"accountId\":" + json::write(login.account_id) +
           ",\"tenantName\":" + json::write(login.tenant_name) +
           ",\"tenantBootstrapping\":" + json::write(login.tenant_bootstrapping) +
           ",\"version\":" + json::write(login.version) +
           ",\"database\":" + json::write(database_of(login)) +
           ",\"availableParties\":" + json::write(parties_of(login)) + ",\"defaultPartyId\":" +
           (login.default_party_id.empty() ? std::string("null") :
                                             json::write(login.default_party_id)) +
           ",\"passwordResetRequired\":" + json::write(login.password_reset_required) +
           ",\"accessLifetimeSeconds\":" + std::to_string(login.access_lifetime_s) + "}";
}

namespace {

namespace rr = ores::http::net::record_routes;

auto& lg() {
    static auto instance = ores::logging::make_logger("ores.http.routes.iam.browser_session");
    return instance;
}

}

std::string provider_picture_address(const std::string& stated) {
    if (!stated.starts_with("https://"))
        return {};
    const auto mark = stated.rfind("=s");
    if (mark == std::string::npos || !stated.ends_with("-c"))
        return stated;
    const auto side = stated.substr(mark + 2, stated.size() - mark - 4);
    if (side.empty() || !std::ranges::all_of(side, [](unsigned char c) { return std::isdigit(c); }))
        return stated;
    return stated.substr(0, mark) + "=s256-c";
}

void attach_provider_picture(const ores::http::domain::http_request& req,
                             ores::nats::service::nats_client& session,
                             ores::http::client::net::transport& transport,
                             const std::string& token,
                             const std::string& stated) {
    const auto address = provider_picture_address(stated);
    if (address.empty())
        return;
    try {
        auto as_person = req;
        as_person.headers["authorization"] = "Bearer " + token;
        const auto own = ores::http::forwarding::forward(
            as_person, session, ores::iam::messaging::get_my_account_request{});
        if (own.result.outcome != ores::utility::domain::outcome::ok || !own.account)
            return;
        if (own.account->image_id && !own.account->image_id->is_nil())
            return;

        /*
         * The bounds are the upload rule's own size and a wait a sign-in can
         * afford: a picture that is larger or slower is one the account goes
         * without. The address is one the person's profile at the provider
         * states, so it is read only from a host on the public internet.
         */
        const ores::http::client::net::request_limits limits{.timeout = std::chrono::seconds(5),
                                                             .max_body_bytes = 2 * 1024 * 1024,
                                                             .public_hosts_only = true};
        const auto read = transport.get(address, limits);
        if (!read || read->status != 200) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "The provider's picture could not be read: "
                << (read ? "status " + std::to_string(read->status) : read.error().message);
            return;
        }
        const auto media_type = read->content_type.substr(0, read->content_type.find(';'));
        const std::vector<std::uint8_t> bytes(read->body.begin(), read->body.end());
        const auto stored = ores::http::forwarding::forward(
            as_person,
            session,
            ores::assets::messaging::upload_image_request{
                media_type, ores::utility::convert::base64_converter::convert(bytes)});
        if (stored.result.outcome != ores::utility::domain::outcome::ok ||
            stored.image_id.empty()) {
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "The provider's picture was not stored: " << stored.result.message;
            return;
        }

        // The write states the owned fields whole, so the two it does not
        // change are stated as they stand.
        ores::iam::messaging::update_self_account_request write;
        write.full_name = own.account->full_name;
        write.job_title = own.account->job_title;
        write.image_id = stored.image_id;
        write.change_commentary = "The picture the provider stated at sign-in";
        const auto written = ores::http::forwarding::forward(as_person, session, write);
        if (written.result.outcome != ores::utility::domain::outcome::ok)
            ORES_LOG_SEV(lg(), ores::logging::warn)
                << "The provider's picture was not set on the account: " << written.result.message;
    } catch (const rr::refusal& refusal) {
        ORES_LOG_SEV(lg(), ores::logging::warn)
            << "The provider's picture was refused: " << refusal.message;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), ores::logging::warn)
            << "The provider's picture could not be attached: " << e.what();
    }
}

}
