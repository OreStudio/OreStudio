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
#include "ores.compute.wrapper/app/application.hpp"
#include "ores.compute.api/messaging/assignment_expiry.hpp"
#include "ores.compute.api/messaging/result_protocol.hpp"
#include "ores.compute.api/messaging/telemetry_protocol.hpp"
#include "ores.compute.api/messaging/work_protocol.hpp"
#include "ores.compute.core/service/gpu_work.hpp"
#include "ores.compute.wrapper/app/claim_loop.hpp"
#include "ores.compute.wrapper/app/job_scratch.hpp"
#include "ores.compute.wrapper/app/log_publisher.hpp"
#include "ores.compute.wrapper/app/opencl_devices.hpp"
#include "ores.compute.wrapper/app/package_cache.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.ore.core/log/engine_log.hpp"
#include "ores.ore.core/log/engine_run_verdict.hpp"
#include "ores.ore.core/results/output_manifest.hpp"
#include "ores.ore.core/xml/compute_device.hpp"
#include "ores.platform/net/network_info.hpp"
#include "ores.platform/system/system_info.hpp"
#include "ores.service/service/domain_service_runner.hpp"
#include "ores.service/service/heartbeat_publisher.hpp"
#include "ores.storage.api/net/object_keys.hpp"
#include "ores.storage.api/net/storage_paths.hpp"
#include "ores.storage.core/filesystem/archiver.hpp"
#include "ores.storage.core/net/http_client.hpp"
#include "ores.utility/codec/member_count.hpp"
#include "ores.utility/codec/struct_codec.hpp"
#include "ores.utility/codec/wire_fields.hpp"
#include "ores.utility/compression/gzip.hpp"
#include "ores.utility/crypto/sha256.hpp"
#include "ores.utility/version/version.hpp"
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/connect_pipe.hpp>
#include <boost/asio/detached.hpp>
#include <boost/asio/read.hpp>
#include <boost/asio/readable_pipe.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/asio/writable_pipe.hpp>
#include <boost/filesystem/path.hpp>
#include <boost/interprocess/sync/file_lock.hpp>
#include <boost/interprocess/sync/scoped_lock.hpp>
#include <boost/process/v2/environment.hpp>
#include <boost/process/v2/process.hpp>
#include <boost/process/v2/start_dir.hpp>
#include <boost/process/v2/stdio.hpp>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <csignal>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <mutex>
#include <sstream>
#include <thread>
#include <tuple>
#include <utility>

namespace ores::compute::wrapper::app {

using namespace ores::logging;

namespace {


constexpr std::string_view service_name = "ores.compute.wrapper";
constexpr std::string_view service_version = ORES_VERSION;

}

/*
 * The reporter and the heartbeat are named, and outside the anonymous
 * namespace, because run() is a coroutine whose frame holds one of each: a type
 * of the anonymous namespace there is what gcc refuses under
 * -Wsubobject-linkage once a unity build includes this file.
 */

/**
 * @brief Accumulates per-node execution metrics and publishes them to NATS
 *        at a fixed interval.
 *
 * Publishes node_sample_message to compute.v1.ops.node_sample every
 * telemetry_interval_seconds. Cumulative counters (tasks_completed,
 * tasks_failed) increase monotonically; interval counters (tasks_since_last,
 * durations, bytes) are reset after each publish.
 */
class node_stats_reporter {
public:
    node_stats_reporter(ores::nats::service::client& nats,
                        const std::string& host_id,
                        const std::string& tenant_id,
                        std::uint32_t interval_seconds)
        : nats_(nats)
        , host_id_(host_id)
        , machine_(ores::platform::net::get_hostname())
        , tenant_id_(tenant_id)
        , interval_(interval_seconds) {}

    void start() {
        stop_ = false;
        thread_ = std::thread([this]() { run(); });
    }

    void stop() {
        stop_ = true;
        if (thread_.joinable())
            thread_.join();
    }

    ~node_stats_reporter() {
        stop();
    }

    /**
     * @brief Record a successfully completed task.
     *
     * @param duration_ms  Wall-clock duration of engine execution (ms).
     * @param input_bytes  Bytes of input data fetched for this task.
     * @param output_bytes Bytes of output data uploaded for this task.
     */
    void record_task_completed(std::int64_t duration_ms,
                               std::int64_t input_bytes,
                               std::int64_t output_bytes) {
        ++tasks_completed_;
        std::lock_guard lock(interval_mutex_);
        ++tasks_since_last_;
        duration_sum_ += duration_ms;
        if (duration_ms > max_duration_)
            max_duration_ = duration_ms;
        input_bytes_ += input_bytes;
        output_bytes_ += output_bytes;
    }

    /**
     * @brief Record a failed task.
     */
    void record_task_failed() {
        ++tasks_failed_;
    }

    /**
     * @brief Notify that a heartbeat was successfully sent.
     *
     * Used to compute seconds_since_hb in the published sample.
     */
    void notify_heartbeat() {
        std::lock_guard lock(hb_mutex_);
        last_heartbeat_ = std::chrono::steady_clock::now();
        heartbeat_ever_sent_ = true;
    }

private:
    inline static std::string_view logger_name = "ores.compute.wrapper.app.node_stats_reporter";
    static auto& lg() {
        static auto instance = ores::logging::make_logger(logger_name);
        return instance;
    }

    void run() {
        using namespace std::chrono_literals;
        while (!stop_) {
            // Sleep in 1-second ticks for responsive shutdown.
            for (std::uint32_t i = 0; i < interval_ && !stop_; ++i) {
                std::this_thread::sleep_for(1s);
            }
            if (!stop_)
                publish_sample();
        }
    }

    void publish_sample() {
        // Snapshot and reset interval accumulators under the lock.
        int tasks_since_last = 0;
        std::int64_t duration_sum = 0;
        std::int64_t max_duration = 0;
        std::int64_t input_bytes = 0;
        std::int64_t output_bytes = 0;
        {
            std::lock_guard lock(interval_mutex_);
            tasks_since_last = tasks_since_last_;
            duration_sum = duration_sum_;
            max_duration = max_duration_;
            input_bytes = input_bytes_;
            output_bytes = output_bytes_;
            tasks_since_last_ = 0;
            duration_sum_ = 0;
            max_duration_ = 0;
            input_bytes_ = 0;
            output_bytes_ = 0;
        }

        int seconds_since_hb = 0;
        {
            std::lock_guard lock(hb_mutex_);
            if (heartbeat_ever_sent_) {
                const auto elapsed = std::chrono::steady_clock::now() - last_heartbeat_;
                seconds_since_hb = static_cast<int>(
                    std::chrono::duration_cast<std::chrono::seconds>(elapsed).count());
            }
        }

        const std::int64_t avg_ms = (tasks_since_last > 0) ? (duration_sum / tasks_since_last) : 0;

        compute::messaging::node_sample_message msg;
        msg.tenant_id = tenant_id_;
        msg.host_id = host_id_;
        msg.machine = machine_;
        msg.sampled_at = std::chrono::system_clock::now();
        msg.tasks_completed = tasks_completed_.load();
        msg.tasks_failed = tasks_failed_.load();
        msg.tasks_since_last = tasks_since_last;
        msg.avg_task_duration_ms = avg_ms;
        msg.max_task_duration_ms = max_duration;
        msg.input_bytes_fetched = input_bytes;
        msg.output_bytes_uploaded = output_bytes;
        msg.seconds_since_hb = seconds_since_hb;

        try {
            nats_.publish(compute::messaging::node_sample_message::nats_subject,
                          ores::nats::default_wire_codec().encode(msg));
            ORES_LOG_SEV(lg(), debug)
                << "Published node telemetry sample: tasks_since_last=" << tasks_since_last
                << " avg_ms=" << avg_ms << " input_bytes=" << input_bytes
                << " output_bytes=" << output_bytes;
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "Node telemetry publish failed: " << e.what();
        }
    }

    ores::nats::service::client& nats_;
    std::string host_id_;
    std::string machine_;
    std::string tenant_id_;
    std::uint32_t interval_;
    std::atomic<bool> stop_{false};
    std::thread thread_;

    // Cumulative counters (individually atomic — no lock needed).
    std::atomic<int> tasks_completed_{0};
    std::atomic<int> tasks_failed_{0};

    // Per-interval accumulators (protected by interval_mutex_).
    std::mutex interval_mutex_;
    int tasks_since_last_{0};
    std::int64_t duration_sum_{0};
    std::int64_t max_duration_{0};
    std::int64_t input_bytes_{0};
    std::int64_t output_bytes_{0};

    // Last heartbeat tracking (protected by hb_mutex_).
    std::mutex hb_mutex_;
    std::chrono::steady_clock::time_point last_heartbeat_{};
    bool heartbeat_ever_sent_{false};
};

/**
 * @brief Sends heartbeat messages on a background thread while a job is running.
 *
 * Publishes to compute.v1.ops.heartbeat every heartbeat_interval_seconds.
 * Optionally notifies a node_stats_reporter each time a heartbeat is sent,
 * so the reporter can track seconds_since_hb accurately.
 * Stops when stop_ is set to true.
 */
class heartbeat_sender {
public:
    heartbeat_sender(ores::nats::service::client& nats,
                     const std::string& host_id,
                     std::uint32_t interval_seconds,
                     opencl_device gpu,
                     node_stats_reporter* reporter = nullptr,
                     std::string result_id = {})
        : nats_(nats)
        , host_id_(host_id)
        , gpu_(std::move(gpu))
        , result_id_(std::move(result_id))
        , interval_(interval_seconds)
        , reporter_(reporter) {}

    void start() {
        stop_ = false;
        thread_ = std::thread([this]() { run(); });
    }

    void stop() {
        stop_ = true;
        if (thread_.joinable())
            thread_.join();
    }

    ~heartbeat_sender() {
        stop();
    }

private:
    void run() {
        using namespace std::chrono_literals;
        while (!stop_) {
            send_heartbeat();
            // Sleep in 1-second increments so stop_ is checked promptly.
            for (std::uint32_t i = 0; i < interval_ && !stop_; ++i) {
                std::this_thread::sleep_for(1s);
            }
        }
    }

    inline static std::string_view logger_name = "ores.compute.wrapper.app.heartbeat_sender";
    static auto& lg() {
        static auto instance = ores::logging::make_logger(logger_name);
        return instance;
    }

    void send_heartbeat() {
        try {
            // Read once: none of it changes while the node runs, and the service
            // writes it to the host row only when it differs from what is there.
            static const auto system = ores::platform::system::get_system_info();
            compute::messaging::heartbeat_message msg;
            msg.host_id = host_id_;
            msg.result_id = result_id_;
            msg.cpu_count = system.cpu_count;
            msg.ram_mb = system.ram_mb;
            msg.gpu_type = gpu_.name;
            msg.gpu_double = gpu_.gpu_double;
            nats_.publish(compute::messaging::heartbeat_message::nats_subject,
                          ores::nats::default_wire_codec().encode(msg));
            if (reporter_)
                reporter_->notify_heartbeat();
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "Heartbeat publish failed: " << e.what();
        }
    }

    ores::nats::service::client& nats_;
    std::string host_id_;
    opencl_device gpu_;
    /// The job this sender keeps leased, or empty for the sender that only says the node is alive.
    std::string result_id_;
    std::uint32_t interval_;
    node_stats_reporter* reporter_;
    std::atomic<bool> stop_{false};
    std::thread thread_;
};

namespace {

/**
 * @brief Submit a finished job back to the compute service.
 *
 * Sent over the trusted wrapper channel (compute.v1.ops.submit_result), which
 * the service handles without a user session — wrapper nodes hold no JWT.
 * The generated save_result flow is gated on the request session and would
 * reject this call. The service-side handler stamps the audit fields and
 * runs the validator/assimilator; the wrapper only reports what the node
 * itself knows.
 */
void submit_result(ores::nats::service::client& nats,
                   const std::string& result_id,
                   const std::string& tenant_id,
                   const std::string& host_id,
                   const std::string& output_uri,
                   int outcome,
                   const std::string& error_message,
                   std::int64_t duration_ms,
                   auto& lg) {

    const auto& codec = ores::nats::default_wire_codec();
    const compute::messaging::submit_result_request req{.tenant_id = tenant_id,
                                                        .result_id = result_id,
                                                        .host_id = host_id,
                                                        .output_uri = output_uri,
                                                        .outcome = outcome,
                                                        .error_message = error_message,
                                                        .duration_ms = duration_ms};
    const auto reply = nats.request_sync(compute::messaging::submit_result_request::nats_subject,
                                         codec.encode(req));

    const auto resp = codec.decode<compute::messaging::submit_result_response>(reply.data);
    if (!resp || !resp->success) {
        const std::string msg = resp ? resp->message : "failed to deserialize response";
        ORES_LOG_SEV(lg, error) << "results.submit failed: " << msg;
    } else {
        ORES_LOG_SEV(lg, info) << "Result submitted: " << result_id;
    }
}

namespace fs = std::filesystem;

/**
 * @brief Build a URL from a base URL and a path.
 *
 * If base_url is empty, path is returned unchanged (already a full URL).
 */
std::string make_url(const std::string& base_url, const std::string& path) {
    if (base_url.empty())
        return path;
    if (!path.empty() && path[0] == '/')
        return base_url + path;
    return base_url + "/" + path;
}

/**
 * @brief Engine package manifest — describes how to invoke the engine.
 */
struct manifest {
    std::string executable;
    std::vector<std::string> args;
};

[[nodiscard]] constexpr auto wire_fields(std::type_identity<manifest>) {
    return ::ores::utility::codec::field_list{
        ores::utility::codec::field{"executable", &manifest::executable},
        ores::utility::codec::field{"args", &manifest::args}};
}
static_assert(ores::utility::codec::names_every_member<manifest>());

/**
 * @brief Read and parse manifest.json from the unpacked package directory.
 */
manifest read_manifest(const fs::path& package_dir) {
    const auto manifest_path = package_dir / "manifest.json";
    std::ifstream f(manifest_path);
    if (!f)
        throw std::runtime_error("manifest.json not found in " + package_dir.string());
    // Extra parentheses avoid the vexing parse.
    const std::string json((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    try {
        return ores::utility::codec::object::read_json<manifest>(json);
    } catch (const std::exception& e) {
        throw std::runtime_error(std::string("Failed to parse manifest.json: ") + e.what());
    }
}

/**
 * @brief Format a command line as a shell-pasteable string for diagnostics.
 *
 * Each token is single-quoted so the output can be pasted verbatim into a
 * shell even if paths contain spaces.
 */
std::string format_cmdline(const std::string& exe, const std::vector<std::string>& args) {
    std::string s = "'" + exe + "'";
    for (const auto& a : args)
        s += " '" + a + "'";
    return s;
}

/**
 * @brief Read up to max_lines from a text file, returning them joined by '\n'.
 */
/// The last line the events state as an error, or empty when none does.
std::string last_error_of(const std::vector<ores::ore::log::engine_log_event>& events) {
    std::string stated;
    for (const auto& event : events)
        if (event.severity == "error")
            stated = event.message;
    return stated;
}

/// The last line of the events, whatever it states, or empty when there are none.
std::string last_line_of(const std::vector<ores::ore::log::engine_log_event>& events) {
    return events.empty() ? std::string{} : events.back().message;
}

std::string tail_file(const fs::path& path, int max_lines = 50) {
    std::ifstream f(path);
    if (!f)
        return {};
    std::vector<std::string> lines;
    std::string line;
    while (std::getline(f, line))
        lines.push_back(std::move(line));
    const int start =
        static_cast<int>(lines.size()) > max_lines ? static_cast<int>(lines.size()) - max_lines : 0;
    std::string out;
    for (int i = start; i < static_cast<int>(lines.size()); ++i)
        out += lines[i] + "\n";
    return out;
}

/**
 * @brief The whole of a file, or empty when it cannot be read.
 *
 * The engine's log is judged whole rather than by its tail: the error that
 * stopped the run is not always near the end.
 */
std::string read_file_text(const fs::path& path) {
    std::ifstream f(path);
    if (!f)
        return {};
    return std::string(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}

/**
 * @brief Projects every log the run left onto rows and uploads them.
 *
 * The engine writes what it did into its own log, and this is the one place that
 * knows how to read it: the format belongs to the engine, and the reporting
 * service loads what this writes without knowing any of it. Every line of every
 * log becomes a row, whatever its severity, so a reader can see the whole
 * account and which file each line came from.
 *
 * The engine states its messages twice: as rows of its structured log, which name
 * the record each one is about, and as text lines that embed the same message. A
 * node keeps both rather than choosing, because each says something the other
 * does not, and the stream the engine printed holds the reason a run gave when it
 * stopped before it could log at all.
 */
void upload_canonical_log(auto& lg,
                          const config::options& cfg,
                          const compute::messaging::work_assignment_event& evt,
                          const fs::path& job_dir,
                          bool engine_failed) {
    if (evt.logs_uri.empty())
        return;

    const auto output_dir = job_dir / "Output";
    const auto text_log = output_dir / "log.txt";
    const auto structured_log = output_dir / "log_structured.json";
    const auto engine_log = job_dir / "engine.log";
    const auto events = ores::ore::log::run_log_events(
        fs::is_regular_file(text_log) ? read_file_text(text_log) : std::string{},
        fs::is_regular_file(structured_log) ? read_file_text(structured_log) : std::string{},
        fs::is_regular_file(engine_log) ? read_file_text(engine_log) : std::string{},
        engine_failed);
    if (events.empty())
        return;

    const auto text = ores::ore::log::canonical_log_csv(events);
    const auto compressed = ores::utility::compression::gzip_compress(
        std::span(reinterpret_cast<const char*>(text.data()), text.size()));

    const auto log_file = job_dir / "logs.csv.gz";
    {
        std::ofstream out(log_file, std::ios::binary);
        out.write(compressed.data(), static_cast<std::streamsize>(compressed.size()));
    }
    ORES_LOG_SEV(lg, info) << "Uploading " << events.size() << " log rows for " << evt.result_id
                           << " (" << compressed.size() << " bytes)";
    ores::storage::net::http_client::put(
        make_url(cfg.http_base_url, evt.logs_uri), log_file, evt.storage_token);
}

/**
 * @brief Upload each file the engine wrote as its own object, then the manifest.
 *
 * A reader fetches the files it models by name rather than downloading and
 * unpacking the whole archive. The manifest goes last, so a manifest that exists
 * names files that exist. Each file is compressed on its own, so the node holds
 * one file and its compressed copy at a time, never the whole run.
 */
void upload_output_files(auto& lg,
                         const config::options& cfg,
                         const compute::messaging::work_assignment_event& evt,
                         const fs::path& output_dir) {
    if (evt.output_files_uri.empty())
        return;
    std::string bucket;
    std::string prefix;
    if (!ores::storage::net::storage_paths::split_object_path(evt.output_files_uri, bucket, prefix))
        throw std::runtime_error("The output files location '" + evt.output_files_uri +
                                 "' names no object.");

    std::vector<fs::path> paths;
    for (const auto& entry : fs::directory_iterator(output_dir)) {
        if (entry.is_regular_file())
            paths.push_back(entry.path());
        else
            ORES_LOG_SEV(lg, warn)
                << "Output entry '" << entry.path().filename().string() << "' of " << evt.result_id
                << " is not a file, so it is not uploaded; the archive holds it.";
    }
    std::ranges::sort(paths);

    const auto staging = output_dir.parent_path() / "output_files";
    fs::create_directories(staging);

    ores::ore::results::output_manifest manifest{.result_id = evt.result_id};
    for (const auto& path : paths) {
        const auto name = path.filename().string();
        const auto object_name = name + ".gz";
        if (!ores::storage::api::object_keys::is_valid_segment(object_name)) {
            ORES_LOG_SEV(lg, warn) << "Output file '" << name << "' of " << evt.result_id
                                   << " has a name no key can hold, so it is not uploaded.";
            continue;
        }

        const auto body = read_file_text(path);
        const auto compressed = ores::utility::compression::gzip_compress(
            std::span<const char>(body.data(), body.size()));
        const auto staged = staging / object_name;
        {
            std::ofstream out(staged, std::ios::binary | std::ios::trunc);
            out.write(compressed.data(), static_cast<std::streamsize>(compressed.size()));
        }

        const auto key = prefix + object_name;
        ores::storage::net::http_client::put(
            make_url(cfg.http_base_url,
                     ores::storage::net::storage_paths::make_object_path(bucket, key)),
            staged,
            evt.storage_token);
        fs::remove(staged);

        auto family = ores::ore::results::family_code_of(name);
        if (family.empty())
            ORES_LOG_SEV(lg, info) << "Output file '" << name << "' of " << evt.result_id
                                   << " belongs to no family; it is named in the manifest.";
        manifest.files.push_back(ores::ore::results::output_manifest_file{
            .name = name,
            .family = std::move(family),
            .bytes = static_cast<std::int64_t>(body.size()),
            .compressed_bytes = static_cast<std::int64_t>(compressed.size()),
            .sha256 = ores::utility::crypto::sha256::hex_digest(body),
            .key = key});
    }

    // Every object under the prefix is gzip, so a reader fetches each one,
    // the manifest included, with the same blob download.
    const auto manifest_text = ores::ore::results::to_json(manifest);
    const auto manifest_packed = ores::utility::compression::gzip_compress(
        std::span<const char>(manifest_text.data(), manifest_text.size()));
    const auto manifest_file = staging / "manifest.json.gz";
    {
        std::ofstream out(manifest_file, std::ios::binary | std::ios::trunc);
        out.write(manifest_packed.data(), static_cast<std::streamsize>(manifest_packed.size()));
    }
    ores::storage::net::http_client::put(
        make_url(cfg.http_base_url,
                 ores::storage::net::storage_paths::make_object_path(bucket,
                                                                     prefix + "manifest.json.gz")),
        manifest_file,
        evt.storage_token);
    fs::remove(manifest_file);
    ORES_LOG_SEV(lg, info) << "Uploaded " << manifest.files.size() << " output file(s) of "
                           << evt.result_id << " and their manifest";
}

/**
 * @brief Make sure the engine package is unpacked in the cache.
 *
 * The wrappers on one host share the cache directory. A lock file per package
 * lets one wrapper download while the others wait, so a host fetches each
 * package once and not once per wrapper. A failed transfer is tried again,
 * because a burst of downloads from many hosts can cut one short.
 *
 * The archive is the transport and the unpacked tree is the cache, so the
 * archive is removed once the tree is in place: keeping it would double what a
 * package costs a host for nothing.
 */
void ensure_package(const fs::path& pkg_cache_dir,
                    const compute::messaging::work_assignment_event& evt,
                    const std::string& http_base_url,
                    auto& lg) {
    if (fs::exists(pkg_cache_dir / "manifest.json"))
        return;

    fs::create_directories(pkg_cache_dir.parent_path());
    const auto cache_key = pkg_cache_dir.filename().string();
    const fs::path lock_path = pkg_cache_dir.parent_path() / (cache_key + ".lock");
    {
        std::ofstream create_lock(lock_path, std::ios::app);
    }
    boost::interprocess::file_lock file_lock(lock_path.string().c_str());
    boost::interprocess::scoped_lock<boost::interprocess::file_lock> guard(file_lock);

    // Another wrapper may have finished the download while this one waited.
    if (fs::exists(pkg_cache_dir / "manifest.json"))
        return;

    constexpr int max_attempts = 4;
    const fs::path pkg_archive = pkg_cache_dir.parent_path() / (cache_key + ".tar.gz");
    for (int attempt = 1;; ++attempt) {
        ORES_LOG_SEV(lg, debug) << "Downloading package: " << evt.app_version_id << " (attempt "
                                << attempt << " of " << max_attempts << ")";
        try {
            ores::storage::net::http_client::get(
                make_url(http_base_url, evt.package_uri), pkg_archive, evt.storage_token);
            break;
        } catch (const std::exception& e) {
            std::error_code ignored;
            fs::remove(pkg_archive, ignored);
            if (attempt == max_attempts)
                throw;
            ORES_LOG_SEV(lg, warn) << "Package download failed, retrying: " << e.what();
            std::this_thread::sleep_for(std::chrono::seconds(5 * attempt));
        }
    }

    const auto actual_sha256 = ores::utility::crypto::sha256::hex_digest_of_file(pkg_archive);
    if (actual_sha256 != evt.package_sha256) {
        std::error_code discarded;
        fs::remove(pkg_archive, discarded);
        throw std::runtime_error("Package SHA256 mismatch for " + evt.app_version_id +
                                 ": expected " + evt.package_sha256 + ", got " + actual_sha256 +
                                 " -- refusing to run a corrupted or tampered package");
    }

    // Unpack beside the final directory and rename it into place, so that
    // manifest.json exists only in a finished package. A wrapper that checks for
    // it without the lock, or after a crash during the unpack, never sees half a
    // package.
    // The tree is unpacked beside its final name and renamed into place, and the
    // archive goes once the tree is there: it is the transport, not the cache.
    unpack_package(pkg_cache_dir, pkg_archive);
    ORES_LOG_SEV(lg, info) << "Cached package " << cache_key << " at " << pkg_cache_dir.string()
                           << "; the archive is not kept.";
}

/**
 * @brief Writes this node's device into the documents that keep a place for it.
 */
void name_node_device(const fs::path& job_dir, const std::string& device) {
    for (const auto& entry : fs::recursive_directory_iterator(job_dir)) {
        if (!entry.is_regular_file() || entry.path().extension() != ".xml")
            continue;
        const auto document = read_file_text(entry.path());
        const auto named = ores::ore::xml::with_node_device(document, device);
        if (named != document)
            std::ofstream(entry.path(), std::ios::binary | std::ios::trunc) << named;
    }
}

/**
 * @brief Process one work assignment.
 *
 * 1. Download and cache the engine package (if not already cached).
 * 2. Download input and config files for this job.
 * 3. Spawn the engine subprocess with the manifest's arguments.
 * 4. Upload the output file on success.
 * 5. Submit the result via NATS.
 * 6. If a reporter is provided, record the task outcome and timing.
 */
void process_assignment(ores::nats::service::client& nats,
                        const compute::messaging::work_assignment_event& evt,
                        const config::options& cfg,
                        const opencl_device& gpu,
                        node_stats_reporter* reporter,
                        auto& lg) {

    ORES_LOG_SEV(lg, debug) << "Processing assignment: result=" << evt.result_id
                            << " workunit=" << evt.workunit_id
                            << " app_version=" << evt.app_version_id;

    // An assignment can wait in the queue for any time, and its storage token lives
    // for a fixed time from when it was minted. Starting a job whose token has run
    // out only costs a download that the storage service refuses, so report it once
    // and take the next assignment.
    if (compute::messaging::assignment_expired(evt.storage_token,
                                               std::chrono::system_clock::now())) {
        ORES_LOG_SEV(lg, warn) << "Assignment expired before this node took it, not starting: "
                               << "result=" << evt.result_id;
        if (reporter)
            reporter->record_task_failed();
        submit_result(nats,
                      evt.result_id,
                      evt.tenant_id,
                      cfg.host_id,
                      evt.output_uri,
                      3,
                      "The assignment waited in the queue longer than its storage token lives, "
                      "so the node did not start it.",
                      -1,
                      lg);
        return;
    }

    heartbeat_sender hb(
        nats, cfg.host_id, cfg.heartbeat_interval_seconds, gpu, reporter, evt.result_id);
    hb.start();

    // Outcome codes match the domain: 1=Success, 3=ClientError.
    // Start with ClientError; success path will set it to 1.
    int outcome = 3;
    std::string output_uri = evt.output_uri;
    std::string error_message;
    std::int64_t input_bytes = 0;
    std::int64_t output_bytes = 0;
    // -1 until the engine has run, so a job that fails before it reports no duration.
    std::int64_t duration_ms = -1;

    try {
        const fs::path package_root = cfg.package_dir.empty() ?
                                          fs::path(cfg.work_dir) / "packages" :
                                          fs::path(cfg.package_dir);
        const fs::path pkg_cache_dir = package_cache_dir(package_root, evt);
        ensure_package(pkg_cache_dir, evt, cfg.http_base_url, lg);

        const auto mf = read_manifest(pkg_cache_dir);

        // 2. Per-job scratch directory — input archive is extracted here.
        //    ORE runs with job_dir as its working directory so that relative
        //    paths in ore.xml (inputs, outputs, log.txt) resolve correctly.
        const fs::path job_dir = fs::path(cfg.work_dir) / "jobs" / evt.result_id;
        fs::create_directories(job_dir);

        // Download input archive and unpack into job_dir.
        const fs::path input_archive = job_dir / "input.tar.gz";
        ORES_LOG_SEV(lg, debug) << "Downloading input";
        ores::storage::net::http_client::get(
            make_url(cfg.http_base_url, evt.input_uri), input_archive, evt.storage_token);
        input_bytes = static_cast<std::int64_t>(fs::file_size(input_archive));
        ORES_LOG_SEV(lg, debug) << "Extracting input (" << input_bytes << " bytes)"
                                << " to: " << job_dir.string();
        ores::storage::filesystem::archiver::extract(input_archive, job_dir);
        if (!gpu.name.empty())
            name_node_device(job_dir, gpu.name);

        // 3. Spawn engine using Boost.Process to avoid shell injection.
        //    Args in the manifest are passed verbatim; no placeholder substitution
        //    is needed for engines (like ORE) whose config is fully self-contained
        //    inside the input archive.
        const fs::path exe_rel = pkg_cache_dir / mf.executable;
        if (!fs::exists(exe_rel))
            throw std::runtime_error("Engine executable not found: " + exe_rel.string());
        const fs::path exe = fs::canonical(exe_rel);
        const auto& args = mf.args;

        // Log exact command line so it can be reproduced manually.
        const fs::path engine_log_path = job_dir / "engine.log";
        ORES_LOG_SEV(lg, debug) << "Engine command: " << format_cmdline(exe.string(), args);
        ORES_LOG_SEV(lg, debug) << "Engine log:     " << engine_log_path.string();
        ORES_LOG_SEV(lg, debug) << "Input dir:      " << job_dir.string();
        ORES_LOG_SEV(lg, debug) << "ORE log:        " << (job_dir / "Output" / "log.txt").string();

        namespace bp2 = boost::process::v2;
        boost::asio::io_context proc_ioc;

        // Redirect engine stdout+stderr to engine.log via pipes (cross-platform).
        boost::asio::readable_pipe out_r(proc_ioc), err_r(proc_ioc);
        boost::asio::writable_pipe out_w(proc_ioc), err_w(proc_ioc);
        boost::asio::connect_pipe(out_r, out_w);
        boost::asio::connect_pipe(err_r, err_w);

        // ORE stamps its log lines in the local time of the machine, and the log
        // parser reads them as UTC, so the engine runs with TZ=UTC on every node.
        // Keep native environment strings: on Windows this preserves UTF-16
        // values and avoids Boost's UTF-8 conversion rejecting empty values.
        std::vector<bp2::environment::key_value_pair> engine_env;
        const bp2::environment::key tz_key("TZ");
        for (const auto& entry : bp2::environment::current()) {
            if (entry.key() != tz_key)
                engine_env.emplace_back(entry);
        }
        engine_env.emplace_back("TZ=UTC");

        const auto engine_start = std::chrono::steady_clock::now();
        bp2::process engine_proc(boost::asio::any_io_executor(proc_ioc.get_executor()),
                                 boost::filesystem::path(exe.string()),
                                 args,
                                 bp2::process_start_dir(job_dir.string()),
                                 bp2::process_environment(engine_env),
                                 bp2::process_stdio{.in = nullptr, .out = out_w, .err = err_w});

        // Close write ends so readers see EOF when the process exits.
        out_w.close();
        err_w.close();

        // Drain stdout and stderr concurrently to avoid pipe-buffer deadlock.
        std::string out_buf, err_buf;
        boost::system::error_code out_ec, err_ec;
        std::thread t_out(
            [&] { boost::asio::read(out_r, boost::asio::dynamic_buffer(out_buf), out_ec); });
        std::thread t_err(
            [&] { boost::asio::read(err_r, boost::asio::dynamic_buffer(err_buf), err_ec); });
        t_out.join();
        t_err.join();

        engine_proc.wait();
        const auto engine_end = std::chrono::steady_clock::now();
        duration_ms =
            std::chrono::duration_cast<std::chrono::milliseconds>(engine_end - engine_start)
                .count();

        {
            std::ofstream engine_log(engine_log_path, std::ios::out | std::ios::trunc);
            if (engine_log) {
                if (!out_buf.empty())
                    engine_log << out_buf;
                if (!err_buf.empty())
                    engine_log << err_buf;
            } else {
                ORES_LOG_SEV(lg, warn) << "Cannot open engine log: " << engine_log_path.string();
            }
        }

        const int exit_code = engine_proc.exit_code();
        // Where the engine writes what it produced, whatever it made of the run.
        const fs::path output_dir = job_dir / "Output";

        if (exit_code != 0) {
            const fs::path ore_log_path = job_dir / "Output" / "log.txt";
            const auto ore_log = fs::exists(ore_log_path) ? tail_file(ore_log_path) : std::string{};
            const auto engine_output = tail_file(engine_log_path);
            /*
             * The message names the reason, not the log. Every line the engine
             * wrote is parsed into the rows the run already carries, so pasting
             * the log here would state the same thing twice and bury the reason
             * among notices.
             *
             * The reason is the last line the engine stated as an error in its
             * own log. A run that stopped before it could log has none there —
             * it printed its reason and stopped — so the last line it printed on
             * its stream is the reason in that case.
             */
            auto reason = last_error_of(ores::ore::log::parse_engine_log_text(ore_log, "log.txt"));
            if (reason.empty())
                reason = last_line_of(
                    ores::ore::log::parse_engine_log_text(engine_output, "engine.log"));
            error_message = "Engine exited with code " + std::to_string(exit_code) +
                            (reason.empty() ? std::string{} : ": " + reason);
            ORES_LOG_SEV(lg, error) << "Engine exited with code " << exit_code;
            if (!ore_log.empty())
                ORES_LOG_SEV(lg, error) << "Engine log:\n" << ore_log;
            if (!engine_output.empty())
                ORES_LOG_SEV(lg, error) << "Engine output:\n" << engine_output;
            // ClientError.
            outcome = 3;
        } else {
            // The exit code is not a verdict. ORE logs its own errors and
            // returns 0, so a run that priced nothing answers exactly as a run
            // that priced everything. What the engine left behind is the
            // verdict, so the run is judged on its output and its own log, and
            // a run that wrote no analytics is a failed result like any other.
            std::vector<std::string> output_file_names;
            if (fs::is_directory(output_dir)) {
                for (const auto& entry : fs::directory_iterator(output_dir))
                    if (entry.is_regular_file())
                        output_file_names.push_back(entry.path().filename().string());
            }

            const auto verdict = ores::ore::log::judge_engine_run(
                output_file_names, read_file_text(output_dir / "log.txt"));

            if (!verdict.succeeded) {
                error_message = verdict.failure;
                ORES_LOG_SEV(lg, error)
                    << "Engine run failed for " << evt.result_id << ": " << verdict.failure;
                // The engine's own log is the account of what went wrong, and
                // the run's owner can only read it from the output. A failed
                // job therefore uploads what the engine wrote, so the failure
                // can be recorded per reason instead of as one message.
                try {
                    if (fs::is_directory(output_dir) &&
                        fs::directory_iterator(output_dir) != fs::directory_iterator{}) {
                        const fs::path output_archive = job_dir / "output.tar.gz";
                        ores::storage::filesystem::archiver::pack(output_dir, output_archive);
                        output_bytes = static_cast<std::int64_t>(fs::file_size(output_archive));
                        ores::storage::net::http_client::put(
                            make_url(cfg.http_base_url, evt.output_uri),
                            output_archive,
                            evt.storage_token);
                    }
                } catch (const std::exception& upload) {
                    // The engine's verdict is the reason the run failed, and a
                    // failed upload of the log must not replace it.
                    ORES_LOG_SEV(lg, warn) << "The log of failed job " << evt.result_id
                                           << " was not uploaded: " << upload.what();
                }
                // ClientError.
                outcome = 3;
            } else {
                // 4. Upload output.
                // ORE writes multiple files to Output/ as specified in ore.xml.
                // Pack the whole directory into a tar.gz and upload it as one blob.
                const fs::path output_archive = job_dir / "output.tar.gz";
                ores::storage::filesystem::archiver::pack(output_dir, output_archive);

                output_bytes = static_cast<std::int64_t>(fs::file_size(output_archive));
                ORES_LOG_SEV(lg, debug) << "Uploading output archive: " << output_archive.string()
                                        << " (" << output_bytes << " bytes)";
                ores::storage::net::http_client::put(
                    make_url(cfg.http_base_url, evt.output_uri), output_archive, evt.storage_token);

                upload_output_files(lg, cfg, evt, output_dir);

                ORES_LOG_SEV(lg, info) << "Job complete: " << evt.result_id;
                // Success.
                outcome = 1;
            }
        }

        // The engine's own account of the run, in the same shape whatever the
        // verdict: every line of every log it left, whatever its severity, each
        // row naming its file. A failed job's log is what the run's owner reads
        // to see why it stopped, so it is uploaded on that path too.
        upload_canonical_log(lg, cfg, evt, job_dir, exit_code != 0);
    } catch (const std::exception& e) {
        error_message = e.what();
        ORES_LOG_SEV(lg, error) << "Job failed: " << e.what();
        // ClientError.
        outcome = 3;
    }

    hb.stop();

    {
        const fs::path log_job_dir = fs::path(cfg.work_dir) / "jobs" / evt.result_id;
        publish_ore_logs(nats, evt.result_id, log_job_dir);
        publish_engine_logs(nats, evt.result_id, log_job_dir);
    }

    // Record outcome in the telemetry reporter.
    if (reporter) {
        if (outcome == 1)
            reporter->record_task_completed(duration_ms, input_bytes, output_bytes);
        else
            reporter->record_task_failed();
    }

    submit_result(nats,
                  evt.result_id,
                  evt.tenant_id,
                  cfg.host_id,
                  output_uri,
                  outcome,
                  error_message,
                  duration_ms,
                  lg);

    // The folder is scratch. A succeeded run's output is in the result's own
    // location and its log is in the log store by now, so the copy on this node
    // buys nothing and would stay for ever. A run that failed keeps its folder,
    // because on this node that folder is the only account of why it stopped.
    if (outcome == 1) {
        const fs::path job_folder = fs::path(cfg.work_dir) / "jobs" / evt.result_id;
        if (const auto released = release_job_folder(job_folder))
            ORES_LOG_SEV(lg, info) << "Released the folder of job " << evt.result_id << ", "
                                   << *released << " byte(s), once its output was uploaded.";
        else
            ORES_LOG_SEV(lg, warn) << "Could not release the folder of job " << evt.result_id
                                   << ": it stays on this node.";
    }
}

/**
 * @brief The device the node prices on, or none when it was given none or it is not there.
 *
 * ORE fails on a name it does not find, so a node whose device is missing takes no GPU work.
 */
opencl_device device_of_node(const std::string& name) {
    auto lg = make_logger("ores.compute.wrapper.app.application");
    if (name.empty())
        return {};
    const auto device = list_opencl_devices().and_then(
        [&](const auto& devices) { return find_opencl_device(devices, name); });
    if (!device) {
        ORES_LOG_SEV(lg, error) << "This node takes no GPU work until it is restarted. "
                                << device.error();
        return {};
    }
    ORES_LOG_SEV(lg, info) << "GPU       : " << device->name << " ("
                           << (device->gpu_double ? "single and double" : "single")
                           << " precision)";
    return *device;
}

} // namespace

boost::asio::awaitable<void> application::run(boost::asio::io_context& io_ctx,
                                              const config::options& cfg) const {

    ORES_LOG_SEV(lg(), info) << ores::utility::version::format_startup_message(
        "ores.compute.wrapper", 0, 1);
    ORES_LOG_SEV(lg(), info) << "Host ID   : " << cfg.host_id;
    ORES_LOG_SEV(lg(), info) << "Tenant ID : " << cfg.tenant_id;
    ORES_LOG_SEV(lg(), info) << "Work dir  : " << cfg.work_dir;
    ORES_LOG_SEV(lg(), info) << "Heartbeat : " << cfg.heartbeat_interval_seconds << "s";
    ORES_LOG_SEV(lg(), info) << "Telemetry : "
                             << (cfg.telemetry_interval_seconds > 0 ?
                                     std::to_string(cfg.telemetry_interval_seconds) + "s" :
                                     "disabled");
    ORES_LOG_SEV(lg(), info) << "HTTP Base : "
                             << (cfg.http_base_url.empty() ? "(none)" : cfg.http_base_url);

    ores::nats::service::client nats(cfg.nats);
    nats.connect();

    // Node telemetry reporter — publishes per-node metrics to
    // compute.v1.ops.node_sample at the configured interval.
    std::unique_ptr<node_stats_reporter> reporter;
    if (cfg.telemetry_interval_seconds > 0) {
        reporter = std::make_unique<node_stats_reporter>(
            nats, cfg.host_id, cfg.tenant_id, cfg.telemetry_interval_seconds);
    }
    node_stats_reporter* raw_reporter = reporter.get();

    const auto gpu = device_of_node(cfg.opencl_device);

    // Idle heartbeat — compute-domain signal; tells the compute service this
    // worker is alive even when no job is running (subject: compute.v1.ops.heartbeat).
    // It notifies the reporter too, so seconds_since_hb keeps counting from the
    // last heartbeat of any kind and not from the last one sent during a job.
    heartbeat_sender idle_hb(nats, cfg.host_id, cfg.heartbeat_interval_seconds, gpu, raw_reporter);

    // A node takes work by asking for it. The service rings a plain NATS doorbell when it
    // queues work, and the loop also asks every few seconds with jitter. --tenant-id is
    // this node's own identity for its host row and telemetry, not a filter on the work it
    // takes: the fleet is the shared pool for every tenant, and the service chooses fairly
    // across tenants when it hands out a job.
    const std::string triplet(ores::utility::version::platform_triplet());
    auto platforms = compute::service::node_platforms(triplet, !gpu.name.empty(), gpu.gpu_double);
    claim_loop claims(
        nats,
        cfg.host_id,
        std::move(platforms),
        std::chrono::seconds(std::max<std::uint32_t>(1, cfg.claim_poll_seconds)),
        [&nats, &cfg, &gpu, raw_reporter](const compute::messaging::work_assignment_event& job) {
            process_assignment(nats, job, cfg, gpu, raw_reporter, lg());
        });

    // Bound before the await, so no lambda of the call lives in this frame; see run().
    auto service_run = ores::service::service::run(
        io_ctx,
        nats,
        service_name,
        [&claims](auto& n, auto /*verifier*/) {
            std::vector<ores::nats::service::subscription> subs;
            subs.push_back(n.subscribe(compute::messaging::work_available_event::nats_subject,
                                       [&claims](ores::nats::message) { claims.ring(); }));
            return subs;
        },
        [&](boost::asio::io_context& ioc) {
            // Service-health heartbeat — standard subject used by the service
            // dashboard (telemetry.v1.ops.service_heartbeat).
            auto hb = std::make_shared<ores::service::service::heartbeat_publisher>(
                std::string(service_name), std::string(service_version), nats, cfg.host_id);
            boost::asio::co_spawn(ioc, [hb]() { return hb->run(); }, boost::asio::detached);

            // Compute-domain idle heartbeat and node telemetry reporter.
            idle_hb.start();
            ORES_LOG_SEV(lg(), info) << "Idle heartbeat sender started ("
                                     << cfg.heartbeat_interval_seconds << "s interval).";
            claims.start();
            if (reporter) {
                reporter->start();
                ORES_LOG_SEV(lg(), info) << "Node telemetry reporter started ("
                                         << cfg.telemetry_interval_seconds << "s interval).";
            }
        },
        [&]() {
            claims.stop();
            idle_hb.stop();
            if (reporter) {
                reporter->stop();
                ORES_LOG_SEV(lg(), info) << "Node telemetry reporter stopped.";
            }
        });
    co_await std::move(service_run);
    co_return;
}

}
