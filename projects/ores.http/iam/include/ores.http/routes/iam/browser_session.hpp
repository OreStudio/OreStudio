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
#ifndef ORES_HTTP_ROUTES_IAM_BROWSER_SESSION_HPP
#define ORES_HTTP_ROUTES_IAM_BROWSER_SESSION_HPP

#include "ores.http.api/domain/http_request.hpp"
#include "ores.http.client/net/transport.hpp"
#include "ores.iam.api/messaging/login_protocol.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include <optional>
#include <string>
#include <tuple>
#include <type_traits>
#include <vector>

/**
 * @brief The session a browser holds, as the BFF's session stated it.
 *
 * The gateway's session store keeps the token and its claims; these are what
 * the login answered beside them, which the browser reads back as its session.
 * The store keeps them as JSON in the record's view, so the store itself names
 * nothing of IAM.
 */
namespace ores::http::routes::iam {

/**
 * @brief A party the session may work in.
 */
struct browser_party final {
    std::string id;
    std::string name;
    std::string partyCategory;
    std::string businessCenterCode;

    friend bool operator==(const browser_party&, const browser_party&) = default;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<browser_party>) {
    using ores::utility::codec::field;
    return ::ores::utility::codec::field_list{
        field{"id", &browser_party::id},
        field{"name", &browser_party::name},
        field{"partyCategory", &browser_party::partyCategory},
        field{"businessCenterCode", &browser_party::businessCenterCode}};
}

/**
 * @brief The database the login answer carried, beside the build it states.
 */
struct browser_database final {
    std::string fingerprint;
    std::string environment;
    std::string commit;
    std::string created;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<browser_database>) {
    using ores::utility::codec::field;
    return ::ores::utility::codec::field_list{field{"fingerprint", &browser_database::fingerprint},
                                              field{"environment", &browser_database::environment},
                                              field{"commit", &browser_database::commit},
                                              field{"created", &browser_database::created}};
}

/**
 * @brief The browser's session. The party is empty while the login waits for
 * one to be chosen, and the session's own read refuses it until then. It is
 * empty too when the account holds nothing yet, and there the read answers: an
 * account that waits for a decision is signed in, and the screen that says so
 * is reached through this view.
 */
struct browser_session final {
    std::string username;
    std::string email;
    std::string accountId;
    std::string tenantId;
    std::string tenantName;
    std::string mode;
    bool tenantBootstrapping = false;
    std::string version;
    browser_database database;
    std::optional<browser_party> party;
    std::vector<browser_party> availableParties;
    int accessLifetimeSeconds = 0;
    bool passwordResetRequired = false;
    /**
     * @brief Whether the account waits for a decision, and holds nothing.
     *
     * The person is signed in and unauthorised. The client reads this rather
     * than inferring a wait from an empty party, because an empty party is
     * also a login that has still to choose one, and the two owe the person
     * different screens.
     */
    bool awaitingAuthorisation = false;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<browser_session>) {
    using ores::utility::codec::field;
    using s = browser_session;
    return ::ores::utility::codec::field_list{
        field{"username", &s::username},
        field{"email", &s::email},
        field{"accountId", &s::accountId},
        field{"tenantId", &s::tenantId},
        field{"tenantName", &s::tenantName},
        field{"mode", &s::mode},
        field{"tenantBootstrapping", &s::tenantBootstrapping},
        field{"version", &s::version},
        field{"database", &s::database},
        field{"party", &s::party},
        field{"availableParties", &s::availableParties},
        field{"accessLifetimeSeconds", &s::accessLifetimeSeconds},
        field{"passwordResetRequired", &s::passwordResetRequired},
        field{"awaitingAuthorisation", &s::awaitingAuthorisation}};
}

/**
 * @brief The context a session runs in, decided when the login is accepted:
 * the system tenant acts on the deployment, every other tenant is an application.
 */
[[nodiscard]] std::string mode_of(const std::string& tenant_id);

/**
 * @brief The browser's session a login answered, with the party it selected,
 * or none when the login waits for one to be chosen or holds nothing.
 */
[[nodiscard]] browser_session session_of(const ores::iam::messaging::login_response& login);

/**
 * @brief What a login that waits for a party answers: the parties offered and
 * the one quick sign-in would use.
 */
[[nodiscard]] std::string party_choice_json(const ores::iam::messaging::login_response& login);

/**
 * @brief The address a provider's picture is read from, or empty when the
 * stated address is not one to read.
 *
 * Only an https address is read. Google states a thumbnail 96 pixels a side,
 * sized by a suffix on the address, and an uploaded image must be at least 128:
 * an address that ends in that suffix is asked for at 256, and any other
 * address is read as stated.
 */
[[nodiscard]] std::string provider_picture_address(const std::string& stated);

/**
 * @brief Gives the account the picture the provider stated, when it has none.
 *
 * The picture is read from the provider and stored as the person: the upload
 * and the write are the ones a person makes from their own profile, so the
 * rules an uploaded image must satisfy are the same and no privilege is added
 * for it. An account that already carries a picture keeps it, because a
 * picture the person chose is theirs. Nothing here refuses the sign-in: a
 * picture that cannot be read or stored is logged and left out.
 *
 * @param token The session the sign-in opened, which the writes are made as.
 * @param stated The address in the token's =picture= claim, or empty.
 */
void attach_provider_picture(const ores::http::domain::http_request& req,
                             ores::nats::service::nats_client& session,
                             ores::http::client::net::transport& transport,
                             const std::string& token,
                             const std::string& stated);

}

#endif
