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
#include "ores.shell/app/commands/compute_commands.hpp"
#include "ores.compute.api/domain/app.hpp"
#include "ores.compute.api/domain/app_version.hpp"
#include "ores.compute.api/messaging/app_default_protocol.hpp"
#include "ores.compute.api/messaging/app_protocol.hpp"
#include "ores.compute.api/messaging/app_version_platform_protocol.hpp"
#include "ores.compute.api/messaging/app_version_protocol.hpp"
#include "ores.compute.api/messaging/batch_protocol.hpp"
#include "ores.compute.api/messaging/host_protocol.hpp"
#include "ores.compute.api/messaging/platform_protocol.hpp"
#include "ores.compute.api/messaging/result_protocol.hpp"
#include "ores.compute.api/messaging/telemetry_protocol.hpp"
#include "ores.compute.api/messaging/workunit_protocol.hpp"
#include "ores.compute.api/net/compute_storage.hpp"
#include "ores.compute.client/client/package_publisher.hpp"
#include "ores.dq.api/domain/change_reason_constants.hpp"
#include "ores.shell/app/command_args.hpp"
#include "ores.shell/app/command_feedback.hpp"
#include "ores.shell/app/http_base_url.hpp"
#include "ores.shell/app/request_helpers.hpp"
#include "ores.shell/app/shell_root_menu.hpp"
#include "ores.storage.core/net/storage_transfer.hpp"
#include "shared_helpers.hpp"
#include <boost/uuid/uuid_generators.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <chrono>
#include <cli/cli.h>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <optional>
#include <ostream>
#include <thread>
#include <unordered_set>
#include <utility>

namespace ores::shell::app::commands {

using namespace logging;
using ores::nats::service::nats_client;

namespace {

std::optional<compute::domain::app>
find_app_by_name(std::ostream& out, nats_client& session, const std::string& name) {
    compute::messaging::list_apps_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return std::nullopt;
    for (const auto& app : resp->apps) {
        if (app.name == name)
            return app;
    }
    return std::nullopt;
}

std::optional<compute::domain::app_version> find_app_version(std::ostream& out,
                                                             nats_client& session,
                                                             const boost::uuids::uuid& app_id,
                                                             const std::string& engine_version,
                                                             const std::string& wrapper_version) {
    compute::messaging::list_app_versions_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return std::nullopt;
    for (const auto& v : resp->app_versions) {
        if (v.app_id == app_id && v.engine_version == engine_version &&
            v.wrapper_version == wrapper_version)
            return v;
    }
    return std::nullopt;
}

std::optional<boost::uuids::uuid>
resolve_platform_id(std::ostream& out, nats_client& session, const std::string& platform_code) {
    compute::messaging::list_platforms_request req;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp || resp->result.outcome != ores::utility::domain::outcome::ok)
        return std::nullopt;
    for (const auto& p : resp->platforms) {
        if (p.code == platform_code)
            return p.id;
    }
    return std::nullopt;
}

// Result outcome codes, per ores.compute.api domain docs: 1=Success,
// 3=ClientError, 4=NoReply.
constexpr int outcome_success = 1;

std::optional<compute::domain::batch> find_batch_by_external_ref(std::ostream& out,
                                                                 nats_client& session,
                                                                 const std::string& external_ref) {
    compute::messaging::list_batches_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return std::nullopt;
    for (const auto& b : resp->batches) {
        if (b.external_ref == external_ref)
            return b;
    }
    fail(out) << "Unknown batch external ref: " << external_ref << std::endl;
    return std::nullopt;
}

std::optional<std::vector<compute::domain::workunit>>
workunits_of_batch(std::ostream& out, nats_client& session, const boost::uuids::uuid& batch_id) {
    compute::messaging::list_workunits_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return std::nullopt;
    std::vector<compute::domain::workunit> result;
    for (const auto& w : resp->workunits) {
        if (w.batch_id == batch_id)
            result.push_back(w);
    }
    return result;
}

std::optional<std::vector<compute::domain::result>>
results_of_batch(std::ostream& out, nats_client& session, const boost::uuids::uuid& batch_id) {
    auto wus = workunits_of_batch(out, session, batch_id);
    if (!wus)
        return std::nullopt;
    std::unordered_set<boost::uuids::uuid> workunit_ids;
    for (const auto& w : *wus)
        workunit_ids.insert(w.id);
    compute::messaging::list_results_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return std::nullopt;
    std::vector<compute::domain::result> result;
    for (const auto& r : resp->results) {
        if (workunit_ids.contains(r.workunit_id))
            result.push_back(r);
    }
    return result;
}

// Stored storage URIs look like "<api-prefix>/<bucket>/<key>"; split
// them back into the bucket/key pair the transfer client takes. The
// prefix derives from storage_paths so this stays in sync with
// make_object_path.
std::optional<std::pair<std::string, std::string>> split_storage_uri(const std::string& uri) {
    const std::string prefix = std::string(ores::storage::net::storage_paths::prefix) + "/";
    if (uri.rfind(prefix, 0) != 0)
        return std::nullopt;
    const auto rest = uri.substr(prefix.size());
    const auto slash = rest.find('/');
    if (slash == std::string::npos || slash == 0)
        return std::nullopt;
    return std::make_pair(rest.substr(0, slash), rest.substr(slash + 1));
}

}

void compute_commands::register_commands(cli::Menu& root_menu, nats_client& session) {
    auto compute_menu = std::make_unique<cli::Menu>("compute");

    compute_menu->Insert("publish-package",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_publish_package(std::ref(out), std::ref(session), args);
                         },
                         "Publish a compute engine package (app/version/platform/binary)",
                         {"app_name engine_version platform_code [--file <path>] "
                          "[--wrapper-version <v>] [--min-ram-mb <n>] [--http-base-url <url>]"});

    compute_menu->Insert("set-default",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_set_default(std::ref(out), std::ref(session), args);
                         },
                         "Make an app version the tenant's default for its app",
                         {"app_name engine_version [--wrapper-version <v>]"});

    compute_menu->Insert("dispatch-batch",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_dispatch_batch(std::ref(out), std::ref(session), args);
                         },
                         "Dispatch a compute batch's jobs",
                         {"<external_ref> <job_count> <app_version_id> <input_tarball>"});

    compute_menu->Insert("grid-stats",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_grid_stats(std::ref(out), std::ref(session), args);
                         },
                         "Show compute grid telemetry",
                         {"[--watch <external_ref>] [--smoke] [--timeout <seconds>]"});

    compute_menu->Insert("download-input",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_download_input(std::ref(out), std::ref(session), args);
                         },
                         "Download a workunit's input bundle",
                         {"<workunit_id> <dest_dir>"});

    compute_menu->Insert("download-output",
                         [&session](std::ostream& out, std::vector<std::string> args) {
                             process_download_output(std::ref(out), std::ref(session), args);
                         },
                         "Download a result's output bundle",
                         {"<result_id> <dest_dir>"});

    ores::shell::app::insert_menu(root_menu, std::move(compute_menu));
}

void compute_commands::process_publish_package(std::ostream& out,
                                               nats_client& session,
                                               const std::vector<std::string>& args) {
    auto parsed =
        parse_args(args,
                   {{.name = "file", .requires_value = true, .default_value = ""},
                    {.name = "wrapper-version", .requires_value = true, .default_value = "1.0.0"},
                    {.name = "min-ram-mb", .requires_value = true, .default_value = "0"},
                    {.name = "release-note-file", .requires_value = true, .default_value = ""},
                    {.name = "http-base-url",
                     .requires_value = true,
                     .default_value = default_http_base_url()}});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (parsed->positionals.size() != 3) {
        fail(out) << "Usage: compute publish-package <app_name> <engine_version> "
                     "<platform_code> [--file <path>] [--wrapper-version <v>] "
                     "[--min-ram-mb <n>] [--release-note-file <path>] "
                     "[--http-base-url <url>]"
                  << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& app_name = parsed->positionals[0];
    const auto& engine_version = parsed->positionals[1];
    const auto& platform_code = parsed->positionals[2];
    const auto wrapper_version = parsed->flag("wrapper-version");
    const auto http_base_url = parsed->flag("http-base-url");

    std::uint32_t min_ram_mb = 0;
    if (const auto n = parse_uint32(parsed->flag("min-ram-mb")))
        min_ram_mb = *n;

    auto file = parsed->flag("file");
    if (file.empty())
        file = "publish/vendor-packages/" + app_name + "-" + engine_version + "-" + platform_code +
               ".tar.gz";

    if (!std::filesystem::exists(file)) {
        fail(out) << "Package file not found: " << file << std::endl;
        return;
    }

    // An empty value means the caller wrote no note, and a republish keeps the stored one.
    std::optional<std::string> release_note;
    if (const auto note_file = parsed->flag("release-note-file"); !note_file.empty()) {
        std::ifstream in(note_file);
        if (!std::filesystem::is_regular_file(note_file) || !in) {
            fail(out) << "Release note file not found: " << note_file << std::endl;
            return;
        }
        release_note = std::string(std::istreambuf_iterator<char>(in), {});
    }

    const auto platform_id = resolve_platform_id(out, session, platform_code);
    if (!platform_id) {
        fail(out) << "Unknown platform code: " << platform_code << std::endl;
        return;
    }

    ORES_LOG_SEV(lg(), info) << "Uploading " << file << " for " << app_name << " " << engine_version
                             << " (" << platform_code << ")";

    compute::client::package_publish_result upload;
    try {
        compute::client::package_publisher publisher(http_base_url, session.bearer_token());
        upload = publisher.publish(app_name, engine_version, platform_code, file);
    } catch (const std::exception& e) {
        fail(out) << "Upload failed: " << e.what() << std::endl;
        return;
    }

    out << "Uploaded: " << upload.package_uri << " (sha256=" << upload.sha256 << ")" << std::endl;

    const auto reason_code = std::string(default_reason_code);
    const std::string commentary = "Published via compute publish-package";

    auto existing_app = find_app_by_name(out, session, app_name);

    compute::domain::app app;
    app.id = existing_app ? existing_app->id : boost::uuids::random_generator()();
    app.name = app_name;
    app.description = existing_app ? existing_app->description : app_name;

    compute::messaging::put_app_request app_req;
    app_req.change.write.id = app.id;
    app_req.change.write.name = app.name;
    app_req.change.write.description = app.description;
    app_req.intent.reason_code = reason_code;
    app_req.intent.commentary = commentary;
    if (existing_app) {
        app_req.change.precondition.kind =
            ores::utility::domain::precondition_kind::must_match_version;
        app_req.change.precondition.version = static_cast<std::uint32_t>(existing_app->version);
    }

    auto app_resp = do_request(out, session, app_req, std::chrono::seconds(30), true);
    if (!app_resp || app_resp->result.outcome != ores::utility::domain::outcome::ok) {
        fail(out) << "Failed to save app: " << (app_resp ? app_resp->result.message : "no response")
                  << std::endl;
        return;
    }

    auto existing_version = find_app_version(out, session, app.id, engine_version, wrapper_version);

    compute::domain::app_version ver;
    ver.id = existing_version ? existing_version->id : boost::uuids::random_generator()();
    ver.app_id = app.id;
    ver.wrapper_version = wrapper_version;
    ver.engine_version = engine_version;
    ver.min_ram_mb = min_ram_mb;
    ver.release_note =
        release_note ? *release_note : (existing_version ? existing_version->release_note : "");

    compute::messaging::put_app_version_request ver_req;
    ver_req.change.write.id = ver.id;
    ver_req.change.write.app_id = ver.app_id;
    ver_req.change.write.wrapper_version = ver.wrapper_version;
    ver_req.change.write.engine_version = ver.engine_version;
    ver_req.change.write.min_ram_mb = ver.min_ram_mb;
    ver_req.change.write.release_note = ver.release_note;
    ver_req.intent.reason_code = reason_code;
    ver_req.intent.commentary = commentary;
    if (existing_version) {
        ver_req.change.precondition.kind =
            ores::utility::domain::precondition_kind::must_match_version;
        ver_req.change.precondition.version = static_cast<std::uint32_t>(existing_version->version);
    }

    auto ver_resp = do_request(out, session, ver_req, std::chrono::seconds(30), true);
    if (!ver_resp || ver_resp->result.outcome != ores::utility::domain::outcome::ok) {
        fail(out) << "Failed to save app version: "
                  << (ver_resp ? ver_resp->result.message : "no response") << std::endl;
        return;
    }

    // The junction writes one row at a time, so republishing a triplet
    // replaces that row alone. The retired replace-by-app-version operation
    // swapped the whole set for the version, which is why the earlier flow
    // read the other platforms and preserved them across the save.
    compute::messaging::put_app_version_platform_request plat_req;
    plat_req.change.write.app_version_id = ver.id;
    plat_req.change.write.platform_id = *platform_id;
    plat_req.change.write.package_uri = upload.package_uri;
    plat_req.change.write.sha256 = upload.sha256;
    plat_req.intent.reason_code = reason_code;
    plat_req.intent.commentary = commentary;
    plat_req.change.precondition.kind = ores::utility::domain::precondition_kind::any;

    auto plat_resp = do_request(out, session, plat_req, std::chrono::seconds(30), true);
    if (!plat_resp || plat_resp->result.outcome != ores::utility::domain::outcome::ok) {
        fail(out) << "Failed to save platforms for app version: "
                  << (plat_resp ? plat_resp->result.message : "no response") << std::endl;
        return;
    }

    out << "Published " << app_name << " " << engine_version << " (" << platform_code
        << ") successfully." << std::endl;
}

void compute_commands::process_set_default(std::ostream& out,
                                           nats_client& session,
                                           const std::vector<std::string>& args) {
    auto parsed = parse_args(
        args, {{.name = "wrapper-version", .requires_value = true, .default_value = "1.0.0"}});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (parsed->positionals.size() != 2) {
        fail(out) << "Usage: compute set-default <app_name> <engine_version> "
                     "[--wrapper-version <v>]"
                  << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& app_name = parsed->positionals[0];
    const auto& engine_version = parsed->positionals[1];
    const auto wrapper_version = parsed->flag("wrapper-version");

    const auto app = find_app_by_name(out, session, app_name);
    if (!app) {
        fail(out) << "Unknown app: " << app_name << std::endl;
        return;
    }
    const auto version = find_app_version(out, session, app->id, engine_version, wrapper_version);
    if (!version) {
        fail(out) << "App " << app_name << " has no version " << engine_version << " (wrapper "
                  << wrapper_version << ")." << std::endl;
        return;
    }

    compute::messaging::list_app_defaults_request list_req;
    list_req.filter = compute::messaging::app_defaults_filter{.app_id = app->id};
    auto list_resp = do_request(out, session, list_req, std::chrono::seconds(30), true);
    if (!list_resp)
        return;
    // The platform's default is visible to every tenant; only the tenant's own row is replaced.
    const auto own = std::ranges::find_if(list_resp->app_defaults, [&](const auto& d) {
        return !d.tenant_id.is_system() && d.tenant_id.to_string() == session.auth().tenant_id;
    });

    compute::messaging::put_app_default_request req;
    req.change.write.id =
        own != list_resp->app_defaults.end() ? own->id : boost::uuids::random_generator()();
    req.change.write.app_id = app->id;
    req.change.write.app_version_id = version->id;
    req.intent.reason_code = std::string(default_reason_code);
    req.intent.commentary = "Set via compute set-default";
    // The service's existence check also sees the platform's row, so a stated
    // claim is refused; the store checks the tenant's own row on an open claim.
    // Two first-time callers at once could each add a row; the capture "A tenant
    // cannot add its own row beside a shared one" holds the fix.
    req.change.precondition.kind = ores::utility::domain::precondition_kind::any;

    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp || resp->result.outcome != ores::utility::domain::outcome::ok) {
        fail(out) << "Failed to save the default: " << (resp ? resp->result.message : "no response")
                  << std::endl;
        return;
    }
    out << "The tenant's default for " << app_name << " is now " << engine_version << "."
        << std::endl;
}

void compute_commands::process_dispatch_batch(std::ostream& out,
                                              nats_client& session,
                                              const std::vector<std::string>& args) {
    auto parsed = parse_args(args, {});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (parsed->positionals.size() != 4) {
        fail(out) << "Usage: compute dispatch-batch <external_ref> <job_count> "
                     "<app_version_id> <input_tarball>"
                  << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& external_ref = parsed->positionals[0];
    const auto job_count = parse_uint32(parsed->positionals[1]);
    if (!job_count || *job_count == 0) {
        fail(out) << "Job count must be a positive integer." << std::endl;
        return;
    }
    const auto& app_version_id = parsed->positionals[2];
    const auto& tarball = parsed->positionals[3];

    const auto batch = find_batch_by_external_ref(out, session, external_ref);
    if (!batch)
        return;
    if (batch->status != "open") {
        fail(out) << "Batch " << external_ref << " is not open (status: " << batch->status
                  << "); only an open batch can be dispatched." << std::endl;
        return;
    }

    // Resolve the app version up front: saving a workunit for an unknown
    // app version still succeeds, but without published platform packages
    // the backend cannot dispatch it -- the assignment events are never
    // published and the jobs sit unsent forever.
    boost::uuids::uuid app_version_uuid;
    bool found_app_version = false;
    compute::messaging::list_app_versions_request av_req;
    av_req.limit = 1000;
    auto av_resp = do_request(out, session, av_req, std::chrono::seconds(30), true);
    if (!av_resp)
        return;
    for (const auto& v : av_resp->app_versions) {
        if (boost::uuids::to_string(v.id) == app_version_id) {
            app_version_uuid = v.id;
            found_app_version = true;
            break;
        }
    }
    if (!found_app_version) {
        fail(out) << "Unknown app version id: " << app_version_id << std::endl;
        return;
    }

    const auto batch_id_str = boost::uuids::to_string(batch->id);

    // The shared input bundle: uploaded once, referenced by every workunit
    // of the batch, so its key is batch-scoped rather than workunit-scoped.
    // The tarball is uploaded verbatim, matching the Qt UI convention of
    // uploading the file as-is.
    const auto key = ores::compute::net::compute_storage::batch_input_key(batch_id_str);
    const auto input_uri = ores::storage::net::storage_paths::make_object_path(
        ores::compute::net::compute_storage::bucket, key);

    if (!std::filesystem::is_regular_file(tarball)) {
        fail(out) << "Input tarball not found: " << tarball << std::endl;
        return;
    }

    ORES_LOG_SEV(lg(), info) << "Uploading input bundle " << key << " for batch " << external_ref;
    try {
        ores::storage::net::storage_transfer transfer(default_http_base_url(),
                                                      session.bearer_token());
        transfer.upload(std::string(ores::compute::net::compute_storage::bucket), key, tarball);
    } catch (const std::exception& e) {
        fail(out) << "Input bundle upload failed: " << e.what() << std::endl;
        return;
    }

    const auto reason_code = std::string(default_reason_code);
    const std::string commentary = "Dispatched via compute dispatch-batch";

    // One workunit per job; each save dispatches to the grid (the
    // backend creates the result rows and publishes the assignments).
    // The batch stays "open" until every workunit has been saved: if a
    // save fails partway, the batch can be dispatched again instead of
    // being stranded mid-flight with no way to finish it.
    for (std::uint32_t i = 0; i < *job_count; ++i) {
        const auto wu_id = boost::uuids::random_generator()();

        compute::messaging::put_workunit_request wu_req;
        wu_req.change.write.id = wu_id;
        wu_req.change.write.batch_id = batch->id;
        wu_req.change.write.app_version_id = app_version_uuid;
        wu_req.change.write.input_uri = input_uri;
        wu_req.change.write.priority = 1;
        wu_req.change.write.target_redundancy = 1;
        wu_req.change.write.canonical_result_id = boost::uuids::uuid{};
        wu_req.intent.reason_code = reason_code;
        wu_req.intent.commentary = commentary;

        auto wu_resp = do_request(out, session, wu_req, std::chrono::seconds(30), true);
        if (!wu_resp || wu_resp->result.outcome != ores::utility::domain::outcome::ok) {
            fail(out) << "Failed to dispatch job " << (i + 1) << "/" << *job_count << ": "
                      << (wu_resp ? wu_resp->result.message : "no response") << std::endl;
            return;
        }
        ORES_LOG_SEV(lg(), info) << "Dispatched job " << (i + 1) << "/" << *job_count
                                 << " (workunit " << boost::uuids::to_string(wu_id) << ")";
    }

    compute::messaging::put_batch_request batch_req;
    batch_req.change.write.id = batch->id;
    batch_req.change.write.external_ref = batch->external_ref;
    batch_req.change.write.status = "dispatched";
    batch_req.intent.reason_code = reason_code;
    batch_req.intent.commentary = commentary;
    batch_req.change.precondition.kind =
        ores::utility::domain::precondition_kind::must_match_version;
    batch_req.change.precondition.version = static_cast<std::uint32_t>(batch->version);

    auto batch_resp = do_request(out, session, batch_req, std::chrono::seconds(30), true);
    if (!batch_resp || batch_resp->result.outcome != ores::utility::domain::outcome::ok) {
        fail(out) << "Failed to mark batch dispatched: "
                  << (batch_resp ? batch_resp->result.message : "no response") << std::endl;
        return;
    }

    out << "Dispatched " << *job_count << " job(s) of batch " << external_ref << " to app version "
        << app_version_id << "." << std::endl;
}

void compute_commands::process_grid_stats(std::ostream& out,
                                          nats_client& session,
                                          const std::vector<std::string>& args) {
    auto parsed = parse_args(args,
                             {{.name = "watch", .requires_value = true, .default_value = ""},
                              {.name = "smoke", .requires_value = false, .default_value = "false"},
                              {.name = "timeout", .requires_value = true, .default_value = "300"}});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& batch_ref = parsed->flag("watch");
    const bool smoke = parsed->flag_set("smoke");
    if (smoke && batch_ref.empty()) {
        fail(out) << "--smoke requires --watch <external_ref>." << std::endl;
        return;
    }
    const auto timeout = parse_positive_seconds(parsed->flag("timeout"));
    if (!timeout) {
        fail(out) << "Timeout must be a positive number of seconds." << std::endl;
        return;
    }

    std::optional<compute::domain::batch> batch;
    if (!batch_ref.empty()) {
        batch = find_batch_by_external_ref(out, session, batch_ref);
        if (!batch)
            return;
    }

    // Watch mode: poll every 10 seconds until every workunit of the
    // batch has a canonical result -- the batch has drained -- then
    // render the final snapshot. The smoke-test script relies on this
    // loop because the .ores script language has no flow control.
    std::uint32_t workunit_count = 0;
    std::uint32_t terminal_count = 0;
    if (batch) {
        const auto deadline = std::chrono::steady_clock::now() + *timeout;
        while (true) {
            auto wus = workunits_of_batch(out, session, batch->id);
            if (!wus)
                return;
            workunit_count = static_cast<std::uint32_t>(wus->size());
            terminal_count = static_cast<std::uint32_t>(
                std::count_if(wus->begin(), wus->end(), [](const auto& w) {
                    return w.canonical_result_id != boost::uuids::uuid{};
                }));
            if (workunit_count > 0 && terminal_count == workunit_count) {
                ORES_LOG_SEV(lg(), info) << "Batch " << batch_ref << " drained (" << terminal_count
                                         << "/" << workunit_count << " workunits).";
                break;
            }
            if (workunit_count == 0) {
                fail(out) << "Batch " << batch_ref << " has no workunits; dispatch it first."
                          << std::endl;
                return;
            }
            if (std::chrono::steady_clock::now() >= deadline) {
                fail(out) << "Timed out after " << timeout->count() << "s waiting for batch "
                          << batch_ref << " to drain (" << terminal_count << "/" << workunit_count
                          << " workunits terminal)." << std::endl;
                return;
            }
            std::this_thread::sleep_for(std::chrono::seconds(10));
        }
    }

    compute::messaging::get_grid_stats_request req;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return;
    if (!resp->success) {
        const auto& msg = resp->message.empty() ? "Failed to fetch grid stats." : resp->message;
        ORES_LOG_SEV(lg(), warn) << msg;
        fail(out) << msg << std::endl;
        return;
    }

    out << "Grid: " << resp->total_hosts << " hosts (" << resp->online_hosts << " online, "
        << resp->idle_hosts << " idle)" << std::endl;
    out << "Results: " << resp->results_inactive << " inactive, " << resp->results_unsent
        << " unsent, " << resp->results_in_progress << " in progress, " << resp->results_done
        << " done" << std::endl;
    out << "Workunits: " << resp->total_workunits << " total; batches: " << resp->total_batches
        << " total, " << resp->active_batches << " active" << std::endl;
    out << "Outcomes: " << resp->outcomes_success << " success, " << resp->outcomes_client_error
        << " client errors, " << resp->outcomes_no_reply << " no replies" << std::endl;
    out << "Sampled at: " << resp->sampled_at << std::endl;

    // Provisional per-node rows until the drift task generates the
    // node-sample table_io; the reconciliation task swaps this loop
    // for the generated table.
    out << "Nodes:" << std::endl;
    out << "host_id tasks_completed tasks_failed tasks_since_last avg_task_duration_ms "
           "max_task_duration_ms input_bytes_fetched output_bytes_uploaded seconds_since_hb"
        << std::endl;
    for (const auto& n : resp->node_summaries) {
        out << n.host_id << ' ' << n.tasks_completed << ' ' << n.tasks_failed << ' '
            << n.tasks_since_last << ' ' << n.avg_task_duration_ms << ' ' << n.max_task_duration_ms
            << ' ' << n.input_bytes_fetched << ' ' << n.output_bytes_uploaded << ' '
            << n.seconds_since_hb << std::endl;
    }
    out << std::endl;

    if (batch && smoke) {
        // The drained batch is the smoke verdict: every result has
        // outcome Success, and every host online at the drain
        // transition has at least one result in the batch. The grid
        // summary just read is the drain-time one, because the watch
        // loop ends the moment the batch drains. A failed check marks
        // the command failed, so the script runner aborts the
        // smoke-test script.
        auto results = results_of_batch(out, session, batch->id);
        if (!results)
            return;

        std::uint32_t success_count = 0;
        for (const auto& r : *results) {
            if (r.outcome == outcome_success)
                ++success_count;
        }
        const bool all_success = !results->empty() && success_count == results->size();

        // Every host that produced a result ran a task, so it was online;
        // the exercised set is therefore contained in the online set the
        // summary counted. The check is a count: an online host with no
        // result makes the exercised count fall short.
        std::vector<boost::uuids::uuid> exercised_hosts;
        for (const auto& r : *results) {
            if (r.host_id == boost::uuids::uuid{})
                continue;
            if (std::find(exercised_hosts.begin(), exercised_hosts.end(), r.host_id) ==
                exercised_hosts.end())
                exercised_hosts.push_back(r.host_id);
        }
        const int unexercised =
            std::max(resp->online_hosts - static_cast<int>(exercised_hosts.size()), 0);

        out << "Smoke check for batch " << batch_ref << ":" << std::endl;
        out << "  results: " << success_count << "/" << results->size() << " success" << std::endl;
        out << "  nodes exercised: " << exercised_hosts.size() << "/" << resp->online_hosts
            << " online hosts" << std::endl;
        if (all_success && unexercised == 0) {
            out << "SMOKE PASS" << std::endl;
        } else {
            if (!all_success)
                out << "  FAIL: " << (results->size() - success_count) << " result(s) not success"
                    << std::endl;
            if (unexercised > 0)
                out << "  FAIL: " << unexercised << " online host(s) have no result in this batch"
                    << std::endl;
            out << "SMOKE FAIL" << std::endl;
            command_feedback::mark_failure();
        }
    }
}

void compute_commands::process_download_input(std::ostream& out,
                                              nats_client& session,
                                              const std::vector<std::string>& args) {
    auto parsed = parse_args(args, {});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (parsed->positionals.size() != 2) {
        fail(out) << "Usage: compute download-input <workunit_id> <dest_dir>" << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& workunit_id = parsed->positionals[0];
    const auto& dest_dir = parsed->positionals[1];

    compute::messaging::list_workunits_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return;

    const compute::domain::workunit* wu = nullptr;
    for (const auto& w : resp->workunits) {
        if (boost::uuids::to_string(w.id) == workunit_id) {
            wu = &w;
            break;
        }
    }
    if (!wu) {
        fail(out) << "Unknown workunit id: " << workunit_id << std::endl;
        return;
    }
    if (wu->input_uri.empty()) {
        fail(out) << "Workunit " << workunit_id << " has no input bundle." << std::endl;
        return;
    }
    const auto storage = split_storage_uri(wu->input_uri);
    if (!storage) {
        fail(out) << "Workunit " << workunit_id
                  << " has an unrecognised input uri: " << wu->input_uri << std::endl;
        return;
    }

    try {
        ores::storage::net::storage_transfer transfer(default_http_base_url(),
                                                      session.bearer_token());
        transfer.fetch_and_unpack(storage->first, storage->second, dest_dir);
    } catch (const std::exception& e) {
        fail(out) << "Download failed: " << e.what() << std::endl;
        return;
    }
    out << "Downloaded input bundle of workunit " << workunit_id << " to " << dest_dir << "."
        << std::endl;
}

void compute_commands::process_download_output(std::ostream& out,
                                               nats_client& session,
                                               const std::vector<std::string>& args) {
    auto parsed = parse_args(args, {});
    if (!parsed) {
        fail(out) << parsed.error() << std::endl;
        return;
    }
    if (parsed->positionals.size() != 2) {
        fail(out) << "Usage: compute download-output <result_id> <dest_dir>" << std::endl;
        return;
    }
    if (!session.is_logged_in()) {
        fail(out) << "Not logged in." << std::endl;
        return;
    }

    const auto& result_id = parsed->positionals[0];
    const auto& dest_dir = parsed->positionals[1];

    compute::messaging::list_results_request req;
    req.limit = 1000;
    auto resp = do_request(out, session, req, std::chrono::seconds(30), true);
    if (!resp)
        return;

    const compute::domain::result* target = nullptr;
    for (const auto& r : resp->results) {
        if (boost::uuids::to_string(r.id) == result_id) {
            target = &r;
            break;
        }
    }
    if (!target) {
        fail(out) << "Unknown result id: " << result_id << std::endl;
        return;
    }
    if (target->output_uri.empty()) {
        fail(out) << "Result " << result_id << " has no output bundle yet." << std::endl;
        return;
    }
    const auto storage = split_storage_uri(target->output_uri);
    if (!storage) {
        fail(out) << "Result " << result_id
                  << " has an unrecognised output uri: " << target->output_uri << std::endl;
        return;
    }

    try {
        ores::storage::net::storage_transfer transfer(default_http_base_url(),
                                                      session.bearer_token());
        transfer.fetch_and_unpack(storage->first, storage->second, dest_dir);
    } catch (const std::exception& e) {
        fail(out) << "Download failed: " << e.what() << std::endl;
        return;
    }
    out << "Downloaded output bundle of result " << result_id << " to " << dest_dir << "."
        << std::endl;
}

}
