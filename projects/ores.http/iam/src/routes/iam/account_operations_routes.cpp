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
 * Template: cpp_http_route_operation_implementation.cpp.mustache
 * To modify, update the template and regenerate.
 */
#include "ores.http/routes/iam/account_operations_routes.hpp"
#include "ores.http.nats/forwarding.hpp"
#include "ores.iam.api/messaging/account_operations_protocol.hpp"
#include "ores.utility/codec/wire_traits_fwd.hpp"
#include <exception>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

namespace ores::http::routes::iam {

using namespace logging;
using ores::http::domain::http_request;
using ores::http::domain::http_response;
using ores::http::domain::http_status;
using ores::nats::service::nats_client;
namespace messaging = ores::iam::messaging;

namespace {

/**
 * @brief The request a body states, or nothing when it states none.
 *
 * The request's own codec reads it, so this unit needs no shape of the types the
 * request holds.
 */
template <typename T>
std::optional<T> account_operations_read_body(std::string_view body) {
    try {
        return ores::utility::codec::wire_traits<T>::read_json(body);
    } catch (const std::exception&) {
        return std::nullopt;
    }
}

}

boost::asio::awaitable<http_response>
account_operations_routes::handle_save_account(const http_request& req, nats_client& session) {
    using request_type = messaging::save_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_update_account(const http_request& req, nats_client& session) {
    using request_type = messaging::update_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_delete_account(const http_request& req, nats_client& session) {
    using request_type = messaging::delete_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_lock_account(const http_request& req, nats_client& session) {
    using request_type = messaging::lock_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_unlock_account(const http_request& req, nats_client& session) {
    using request_type = messaging::unlock_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_reset_password(const http_request& req, nats_client& session) {
    using request_type = messaging::reset_password_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_update_my_email(const http_request& req, nats_client& session) {
    using request_type = messaging::update_my_email_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_change_password(const http_request& req, nats_client& session) {
    using request_type = messaging::change_password_request_typed;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_waiting_accounts(const http_request& req, nats_client& session) {
    using request_type = messaging::waiting_accounts_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_sign_up_account(const http_request& req, nats_client& session) {
    using request_type = messaging::sign_up_account_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_decide_sign_up(const http_request& req, nats_client& session) {
    using request_type = messaging::decide_sign_up_request;
    try {
        const auto parsed = account_operations_read_body<request_type>(req.body);
        if (!parsed) {
            co_return http_response::api_error(
                http_status::bad_request, "invalid-request", "Invalid request body");
        }
        co_return ores::http::forwarding::respond(req, session, *parsed);
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

boost::asio::awaitable<http_response>
account_operations_routes::handle_my_sign_up(const http_request& req, nats_client& session) {
    using request_type = messaging::my_sign_up_request;
    try {
        co_return ores::http::forwarding::respond(req, session, request_type{});
    } catch (const std::exception& e) {
        co_return http_response::api_error(http_status::bad_request, "invalid-request", e.what());
    }
}

void account_operations_routes::register_routes(
    std::shared_ptr<ores::http::net::router> router,
    std::shared_ptr<ores::http::openapi::endpoint_registry> registry,
    nats_client& session) {
    ORES_LOG_SEV(lg(), info) << "Registering account_operations routes";

    auto save_account_route = router->post("/api/v1/iam/accounts/put")
                                  .summary("Save account")
                                  .description("Forwards to the iam.v1.accounts.put operation.")
                                  .tags({"iam"})
                                  .operation_catalogue("iam", "account_operations", "save_account")
                                  .auth_required()
                                  .body<messaging::save_account_request>()
                                  .response<messaging::save_account_response>()
                                  .handler([&session](const http_request& req) {
                                      return handle_save_account(req, session);
                                  });
    const auto save_account_built = save_account_route.build();
    router->add_route(save_account_built);
    registry->register_route(save_account_built);

    auto update_account_route =
        router->post("/api/v1/iam/ops/update_account")
            .summary("Update account")
            .description("Forwards to the iam.v1.ops.update_account operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "update_account")
            .auth_required()
            .body<messaging::update_account_request>()
            .response<messaging::update_account_response>()
            .handler([&session](const http_request& req) {
                return handle_update_account(req, session);
            });
    const auto update_account_built = update_account_route.build();
    router->add_route(update_account_built);
    registry->register_route(update_account_built);

    auto delete_account_route =
        router->post("/api/v1/iam/accounts/delete")
            .summary("Delete account")
            .description("Forwards to the iam.v1.accounts.delete operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "delete_account")
            .auth_required()
            .body<messaging::delete_account_request>()
            .response<messaging::delete_account_response>()
            .handler([&session](const http_request& req) {
                return handle_delete_account(req, session);
            });
    const auto delete_account_built = delete_account_route.build();
    router->add_route(delete_account_built);
    registry->register_route(delete_account_built);

    auto lock_account_route = router->post("/api/v1/iam/ops/lock_account")
                                  .summary("Lock account")
                                  .description("Forwards to the iam.v1.ops.lock_account operation.")
                                  .tags({"iam"})
                                  .operation_catalogue("iam", "account_operations", "lock_account")
                                  .auth_required()
                                  .body<messaging::lock_account_request>()
                                  .response<messaging::lock_account_response>()
                                  .handler([&session](const http_request& req) {
                                      return handle_lock_account(req, session);
                                  });
    const auto lock_account_built = lock_account_route.build();
    router->add_route(lock_account_built);
    registry->register_route(lock_account_built);

    auto unlock_account_route =
        router->post("/api/v1/iam/ops/unlock_account")
            .summary("Unlock account")
            .description("Forwards to the iam.v1.ops.unlock_account operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "unlock_account")
            .auth_required()
            .body<messaging::unlock_account_request>()
            .response<messaging::unlock_account_response>()
            .handler([&session](const http_request& req) {
                return handle_unlock_account(req, session);
            });
    const auto unlock_account_built = unlock_account_route.build();
    router->add_route(unlock_account_built);
    registry->register_route(unlock_account_built);

    auto reset_password_route =
        router->post("/api/v1/iam/ops/reset_password")
            .summary("Reset password")
            .description("Forwards to the iam.v1.ops.reset_password operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "reset_password")
            .auth_required()
            .body<messaging::reset_password_request>()
            .response<messaging::reset_password_response>()
            .handler([&session](const http_request& req) {
                return handle_reset_password(req, session);
            });
    const auto reset_password_built = reset_password_route.build();
    router->add_route(reset_password_built);
    registry->register_route(reset_password_built);

    auto update_my_email_route =
        router->post("/api/v1/iam/ops/update_my_email")
            .summary("Update my email")
            .description("Forwards to the iam.v1.ops.update_my_email operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "update_my_email")
            .auth_required()
            .body<messaging::update_my_email_request>()
            .response<messaging::update_my_email_response>()
            .handler([&session](const http_request& req) {
                return handle_update_my_email(req, session);
            });
    const auto update_my_email_built = update_my_email_route.build();
    router->add_route(update_my_email_built);
    registry->register_route(update_my_email_built);

    auto change_password_route =
        router->post("/api/v1/iam/ops/change_password")
            .summary("Change password")
            .description("Forwards to the iam.v1.ops.change_password operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "change_password")
            .auth_required()
            .body<messaging::change_password_request_typed>()
            .response<messaging::change_password_response>()
            .handler([&session](const http_request& req) {
                return handle_change_password(req, session);
            });
    const auto change_password_built = change_password_route.build();
    router->add_route(change_password_built);
    registry->register_route(change_password_built);

    auto waiting_accounts_route =
        router->post("/api/v1/iam/ops/waiting_accounts")
            .summary("Waiting accounts")
            .description("Forwards to the iam.v1.ops.waiting_accounts operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "waiting_accounts")
            .auth_required()
            .body<messaging::waiting_accounts_request>()
            .response<messaging::waiting_accounts_response>()
            .handler([&session](const http_request& req) {
                return handle_waiting_accounts(req, session);
            });
    const auto waiting_accounts_built = waiting_accounts_route.build();
    router->add_route(waiting_accounts_built);
    registry->register_route(waiting_accounts_built);

    auto sign_up_account_route =
        router->post("/api/v1/iam/ops/sign_up_account")
            .summary("Sign up account")
            .description("Forwards to the iam.v1.ops.sign_up_account operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "sign_up_account")
            .auth_required()
            .body<messaging::sign_up_account_request>()
            .response<messaging::sign_up_account_response>()
            .handler([&session](const http_request& req) {
                return handle_sign_up_account(req, session);
            });
    const auto sign_up_account_built = sign_up_account_route.build();
    router->add_route(sign_up_account_built);
    registry->register_route(sign_up_account_built);

    auto decide_sign_up_route =
        router->post("/api/v1/iam/ops/decide_sign_up")
            .summary("Decide sign up")
            .description("Forwards to the iam.v1.ops.decide_sign_up operation.")
            .tags({"iam"})
            .operation_catalogue("iam", "account_operations", "decide_sign_up")
            .auth_required()
            .body<messaging::decide_sign_up_request>()
            .response<messaging::decide_sign_up_response>()
            .handler([&session](const http_request& req) {
                return handle_decide_sign_up(req, session);
            });
    const auto decide_sign_up_built = decide_sign_up_route.build();
    router->add_route(decide_sign_up_built);
    registry->register_route(decide_sign_up_built);

    auto my_sign_up_route = router->post("/api/v1/iam/ops/my_sign_up")
                                .summary("My sign up")
                                .description("Forwards to the iam.v1.ops.my_sign_up operation.")
                                .tags({"iam"})
                                .operation_catalogue("iam", "account_operations", "my_sign_up")
                                .auth_required()
                                .body<messaging::my_sign_up_request>()
                                .response<messaging::my_sign_up_response>()
                                .handler([&session](const http_request& req) {
                                    return handle_my_sign_up(req, session);
                                });
    const auto my_sign_up_built = my_sign_up_route.build();
    router->add_route(my_sign_up_built);
    registry->register_route(my_sign_up_built);

    ORES_LOG_SEV(lg(), info) << "account_operations routes registered: " << 12 << " endpoint(s)";
}

}
