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
#include "ores.nats/service/client.hpp"
#include "nats_handle.hpp"
#include "nats_result.hpp"
#include "ores.logging/logger.hpp"
#include "ores.nats/domain/compression.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/buffered_subscription.hpp"
#include "ores.nats/service/jetstream_admin.hpp"
#include "ores.nats/service/nats_connect_error.hpp"
#include "ores.nats/service/subscription.hpp"
#include <boost/asio/any_io_executor.hpp>
#include <boost/asio/experimental/channel.hpp>
#include <boost/asio/this_coro.hpp>
#include <boost/asio/use_awaitable.hpp>
#include <boost/circular_buffer.hpp>
#include <boost/system/error_code.hpp>
#include <boost/system/system_error.hpp>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <condition_variable>
#include <csignal>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <filesystem>
#include <format>
#include <iostream>
#include <memory>
#include <mutex>
#include <nats/nats.h>
#include <stdexcept>
#include <string>
#include <thread>
#include <unordered_set>
#include <variant>
#include <vector>

namespace ores::nats::service {

using namespace ores::logging;

namespace {
inline static std::string_view logger_name = "ores.nats.service.client";
static auto& lg() {
    static auto instance = make_logger(logger_name);
    return instance;
}
}

// ---------------------------------------------------------------------------
// Subscription callback closure
// ---------------------------------------------------------------------------

/**
 * @brief Counts the deliveries a durable subscription handed out and that are
 * not yet settled or dropped.
 *
 * A cnats message keeps a raw pointer to its subscription and answers through
 * it, so the subscription is destroyed only once this count is zero.
 */
class open_deliveries final {
public:
    void open() {
        const std::lock_guard lock(mutex_);
        ++count_;
    }

    void close() noexcept {
        const std::lock_guard lock(mutex_);
        if (--count_ == 0)
            none_.notify_all();
    }

    /// @return the deliveries still open when the budget ran out, or zero.
    [[nodiscard]] std::size_t wait_until_none(std::chrono::milliseconds budget) {
        std::unique_lock lock(mutex_);
        none_.wait_for(lock, budget, [this] { return count_ == 0; });
        return count_;
    }

private:
    std::mutex mutex_;
    std::condition_variable none_;
    std::size_t count_ = 0;
};

/**
 * @brief What a subscription calls for each message.
 *
 * A core subscription takes a plain message, which has nothing to answer. A
 * durable one takes a delivery, which its holder must settle.
 */
struct sub_closure {
    std::variant<message_handler, delivery_handler> handler;
    std::shared_ptr<open_deliveries> open = std::make_shared<open_deliveries>();
};

// ---------------------------------------------------------------------------
// subscription::impl
// ---------------------------------------------------------------------------

struct subscription::impl {
    natsSubscription* sub = nullptr;
    std::unique_ptr<sub_closure> closure; // must outlive sub
};

// ---------------------------------------------------------------------------
// message_buffer — thread-safe circular buffer used by buffered_subscription
// ---------------------------------------------------------------------------

struct message_buffer {
    explicit message_buffer(std::size_t capacity)
        : buf_(capacity) {}

    void push(message msg) {
        std::lock_guard lock(mu_);
        buf_.push_back(std::move(msg));
    }

    std::vector<message> snapshot() const {
        std::lock_guard lock(mu_);
        return {buf_.begin(), buf_.end()};
    }

    std::size_t size() const {
        std::lock_guard lock(mu_);
        return buf_.size();
    }

private:
    mutable std::mutex mu_;
    boost::circular_buffer<message> buf_;
};

// ---------------------------------------------------------------------------
// buffered_subscription::impl
// ---------------------------------------------------------------------------

struct buffered_subscription::impl {
    explicit impl(subscription s, std::shared_ptr<message_buffer> b)
        : sub(std::move(s))
        , buffer(std::move(b)) {}
    subscription sub;
    std::shared_ptr<message_buffer> buffer;
};

/**
 * @brief What the connection's closed callback sets, and what drain() waits on.
 *
 * It exists so drain() can wait for a fact rather than for a time.
 *
 * It has a name rather than living in this file's anonymous namespace because
 * =client::impl= holds one: a subobject of a type with no linkage inside a class
 * with external linkage is what gcc's -Wsubobject-linkage refuses, and the
 * project builds with -Werror on every toolchain.
 */
struct connection_closed_latch {
    std::mutex mu;
    std::condition_variable cv;
    bool closed = false;
};

// ---------------------------------------------------------------------------
// client::impl
// ---------------------------------------------------------------------------

struct client::impl {
    config::nats_options opts;
    connection_closed_latch closed_latch;
    natsConnection* conn = nullptr;
    jsCtx* js = nullptr;
    std::atomic<bool> connected{false};
    std::mutex publish_log_mu;
    std::unordered_set<std::string> logged_publish_subjects;
};

// NATS subject logging lives here, in the common client, so a single grep
// across all service logs shows both sides of every subject: publishers log
// "NATS publish"/"NATS js-publish", listeners log "NATS subscribe" variants.
// The full (prefixed) subject is always logged, so one grep term matches both
// sides. Every one of these is a per-message notice, so all of them are debug:
// at info a caller that publishes or asks on a loop writes a line per call
// forever, and a caller whose subject is a fresh request/reply inbox cannot be
// throttled at all, because no two of its subjects are ever the same.
void client::log_publish(impl& impl, std::string_view op, const std::string& full_subject) {
    std::lock_guard lock(impl.publish_log_mu);
    if (impl.logged_publish_subjects.insert(full_subject).second)
        ORES_LOG_SEV(lg(), debug) << op << ": " << full_subject;
    else
        ORES_LOG_SEV(lg(), trace) << op << ": " << full_subject;
}

// ---------------------------------------------------------------------------
// Internal helpers (anonymous namespace)
// ---------------------------------------------------------------------------

namespace {

// NATS async error handler: forwards connection/subscription errors to
// Boost.Log instead of the library's default stderr print.
// NATS_CONNECTION_CLOSED is expected during orderly drain — suppress it.
void on_conn_error(natsConnection* nc,
                   natsSubscription* /*sub*/,
                   natsStatus err,
                   void* /*closure*/) {
    if (err == NATS_CONNECTION_CLOSED)
        return;
    try {
        // The live connection's last-error detail (e.g. a certificate-
        // verify reason after a reconnect attempt) beats the coarse
        // natsStatus_GetText category alone.
        char detail[256] = {0};
        if (nc != nullptr)
            natsConnection_ReadLastError(nc, detail, sizeof(detail));
        if (detail[0] != '\0')
            ORES_LOG_SEV(lg(), warn)
                << "NATS error: " << natsStatus_GetText(err) << " (" << detail << ")";
        else
            ORES_LOG_SEV(lg(), warn) << "NATS error: " << natsStatus_GetText(err);
    } catch (...) {
        // Boost.Log may already be torn down on a NATS internal thread.
    }
}

/**
 * @brief Reports losing the connection, and getting it back.
 *
 * Without these two lines a service that dropped its connection and
 * recovered is indistinguishable in the journal from one that never
 * dropped it. That is the question an unanswered message leaves behind,
 * and no other line in any log answers it.
 */
void on_conn_disconnected(natsConnection* /*nc*/, void* /*closure*/) {
    try {
        ORES_LOG_SEV(lg(), warn)
            << "NATS disconnected: the server is unreachable and subscriptions are not "
               "receiving.";
    } catch (...) {
        // Boost.Log may already be torn down on a NATS internal thread.
    }
}

void on_conn_reconnected(natsConnection* /*nc*/, void* /*closure*/) {
    try {
        ORES_LOG_SEV(lg(), warn)
            << "NATS reconnected: subscriptions are receiving again. Anything published "
               "while disconnected was delivered only if its subject is on a stream.";
    } catch (...) {
        // Boost.Log may already be torn down on a NATS internal thread.
    }
}

/**
 * @brief Reports that the connection has finished closing, and wakes drain().
 *
 * The connection object is still alive when this fires, so the latch it writes
 * to is alive too: the client destroys the connection, and the latch belongs to
 * the client.
 */
void on_conn_closed(natsConnection* /*nc*/, void* closure) {
    auto* latch = static_cast<connection_closed_latch*>(closure);
    // Notify under the lock: disconnect() destroys the latch as soon as it
    // sees closed, and a notify after the unlock would touch a dead condition
    // variable.
    std::lock_guard lock(latch->mu);
    latch->closed = true;
    latch->cv.notify_all();
}

/**
 * @brief Settles a JetStream delivery on the cnats message it arrived on.
 *
 * It owns the cnats message and frees it when it is destroyed. That holds only
 * because every durable subscription asks cnats for manual acks: with auto
 * ack, cnats destroys the message itself when the callback returns. It also
 * holds one count of its subscription's open deliveries, so the subscription
 * the message points to outlives it.
 */
class jetstream_settler final : public delivery_settler {
public:
    jetstream_settler(msg_handle msg, std::shared_ptr<open_deliveries> open)
        : msg_(std::move(msg))
        , open_(std::move(open)) {
        open_->open();
    }

    ~jetstream_settler() override {
        msg_.reset();
        open_->close();
    }

    jetstream_settler(const jetstream_settler&) = delete;
    jetstream_settler& operator=(const jetstream_settler&) = delete;

    [[nodiscard]] natsMsg* get() const noexcept {
        return msg_.get();
    }

    void ack() noexcept override {
        natsMsg_Ack(msg_.get(), nullptr);
    }

    void nak() noexcept override {
        natsMsg_Nak(msg_.get(), nullptr);
    }

    void nak_after(std::chrono::milliseconds delay) noexcept override {
        natsMsg_NakWithDelay(msg_.get(), static_cast<std::int64_t>(delay.count()), nullptr);
    }

    void term() noexcept override {
        natsMsg_Term(msg_.get(), nullptr);
    }

    void in_progress() noexcept override {
        natsMsg_InProgress(msg_.get(), nullptr);
    }

private:
    msg_handle msg_;
    std::shared_ptr<open_deliveries> open_;
};

/**
 * @brief Copies a cnats message into a plain message, which owns all it holds.
 */
message extract_message(natsMsg* msg) {
    message m;

    if (const char* s = natsMsg_GetSubject(msg))
        m.subject = s;
    if (const char* r = natsMsg_GetReply(msg))
        m.reply_subject = r;

    const int data_len = natsMsg_GetDataLength(msg);
    if (data_len > 0) {
        const auto* p = reinterpret_cast<const std::byte*>(natsMsg_GetData(msg));
        m.data.assign(p, p + data_len);
    }

    // Extract all headers; cnats allocates the keys array but the key strings
    // themselves are owned by the message — only free the array, not the keys.
    const char** keys = nullptr;
    int key_count = 0;
    if (natsMsgHeader_Keys(msg, &keys, &key_count) == NATS_OK && keys) {
        for (int i = 0; i < key_count; ++i) {
            const char* val = nullptr;
            if (natsMsgHeader_Get(msg, keys[i], &val) == NATS_OK && val)
                m.headers[keys[i]] = val;
        }
        // NOLINTNEXTLINE(cppcoreguidelines-no-malloc,hicpp-no-malloc)
        free(keys);
    }

    m.data = ores::nats::decompress_if_flagged(m.data, m.headers);
    return m;
}

// cnats message callback used by all subscribe variants.
//
// IMPORTANT: This is a C callback running on a NATS library thread.
// Exceptions must NOT propagate out — they would cross a C frame boundary
// and call std::terminate(), killing the service without any shutdown log.
void on_msg(natsConnection*, natsSubscription*, natsMsg* delivered, void* ud) {
    auto* cl = static_cast<sub_closure*>(ud);
    // The callback owns the delivery from here on. A core message is freed by
    // this handle when the callback returns; a durable one is handed to its
    // settler, which frees it when the delivery holding it is settled or
    // dropped, here or on a thread the handler gave it to.
    msg_handle owned(delivered);
    // Read the subject directly off msg (cheap, non-throwing) so it's
    // available for the catch blocks below even if extract_message()
    // itself throws -- e.g. decompress_if_flagged() on a message that
    // claims gzip encoding but isn't valid gzip (corrupted in transit,
    // or a malformed/malicious sender on a shared bus). That call must
    // stay inside this try: an uncaught exception here crosses a C frame
    // boundary into std::terminate(), killing the whole process with no
    // log line for what would otherwise be a single droppable bad message.
    const char* s = natsMsg_GetSubject(owned.get());
    const std::string subject = s ? s : std::string();
    try {
        if (const auto* core = std::get_if<message_handler>(&cl->handler)) {
            (*core)(extract_message(owned.get()));
        } else {
            const auto& durable = std::get<delivery_handler>(cl->handler);
            auto settler = std::make_unique<jetstream_settler>(std::move(owned), cl->open);
            message msg;
            try {
                msg = extract_message(settler->get());
            } catch (...) {
                // A message that cannot be read never can be, so it is not
                // delivered again.
                settler->term();
                throw;
            }
            durable(delivery(std::move(msg), std::move(settler)));
        }
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Unhandled exception in NATS message handler for subject '"
                                  << subject << "': " << e.what();
    } catch (...) {
        ORES_LOG_SEV(lg(), error) << "Unknown exception in NATS message handler for subject '"
                                  << subject << "'";
    }
}

// Build a message with data and optional headers.
msg_handle make_msg(std::string_view subject,
                    std::span<const std::byte> data,
                    std::unordered_map<std::string, std::string> headers,
                    const char* reply = nullptr) {

    const auto payload = ores::nats::compress_if_worthwhile(data, headers);

    natsMsg* created = nullptr;
    const natsStatus s = natsMsg_Create(&created,
                                        std::string(subject).c_str(),
                                        reply,
                                        reinterpret_cast<const char*>(payload.data()),
                                        static_cast<int>(payload.size()));

    ensure_result(s, "natsMsg_Create failed");

    msg_handle msg(created);
    for (const auto& [k, v] : headers)
        natsMsgHeader_Set(msg.get(), k.c_str(), v.c_str());

    return msg;
}

} // namespace

// ---------------------------------------------------------------------------
// subscription — methods defined here because subscription::impl lives here
// ---------------------------------------------------------------------------

subscription::subscription(std::unique_ptr<impl> i)
    : impl_(std::move(i)) {}

// ---------------------------------------------------------------------------
// Drain helpers — shared by ~subscription, move assignment and drain()
// ---------------------------------------------------------------------------

namespace {

/// The budget cnats gives a drain of its own. The wait that follows gets twice
/// this, so a wait cannot expire while the drain it is waiting for still runs.
constexpr int64_t drain_budget_ms = 30'000;

/**
 * @brief Drains @p sub and waits for its handler to return.
 *
 * The wait is what matters. A handler runs through the closure this handle
 * owns, and that closure calls into the state of whatever owns the
 * subscription, so a handle that returned after only asking for a drain would
 * let the owner destroy that state while a handler is inside it.
 */
natsStatus drain_and_wait(natsSubscription* sub) noexcept {
    // A closed connection cannot deliver, and closing it joined its dispatch
    // threads, so there is nothing left to wait for when it answers this way.
    const natsStatus drained = natsSubscription_DrainTimeout(sub, drain_budget_ms);
    if (drained == NATS_CONNECTION_CLOSED)
        return NATS_OK;
    if (drained != NATS_OK)
        return drained;
    const natsStatus waited = natsSubscription_WaitForDrainCompletion(sub, 2 * drain_budget_ms);
    return waited == NATS_CONNECTION_CLOSED ? NATS_OK : waited;
}

}

/**
 * @brief Ends a subscription, waiting first for any handler it is running.
 *
 * A drain that does not finish in time leaks the closure and the subscription
 * on purpose. Freeing them while a handler may still run is exactly the
 * use-after-free this function exists to prevent, and a leaked subscription at
 * shutdown is the cheaper failure.
 */
static void drain_and_release(subscription::impl* impl) noexcept {
    if (!impl || !impl->sub)
        return;
    natsSubscription* sub = impl->sub;
    impl->sub = nullptr;
    const natsStatus status = drain_and_wait(sub);
    if (status != NATS_OK) {
        try {
            ORES_LOG_SEV(lg(), error)
                << "NATS subscription drain did not complete (" << natsStatus_GetText(status)
                << "); leaking it rather than freeing memory a handler may still be using.";
        } catch (...) {
            // Boost.Log may already be torn down on a NATS internal thread.
        }
        return;
    }
    // Destroying the closure ends what the handler owns, such as a pool of
    // workers holding deliveries. A delivery still open after that answers
    // through the subscription, so the subscription waits for it.
    const auto open = impl->closure->open;
    impl->closure.reset();
    if (const auto still_open = open->wait_until_none(std::chrono::milliseconds(drain_budget_ms));
        still_open != 0) {
        try {
            ORES_LOG_SEV(lg(), error)
                << still_open
                << " NATS deliveries were still open when their subscription ended; leaking the "
                   "subscription rather than freeing memory the deliveries answer through.";
        } catch (...) {
            // Boost.Log may already be torn down on a NATS internal thread.
        }
        return;
    }
    natsSubscription_Destroy(sub);
}

subscription::~subscription() {
    drain_and_release(impl_.get());
}

subscription::subscription(subscription&&) noexcept = default;

subscription& subscription::operator=(subscription&& other) noexcept {
    if (this == &other)
        return *this;
    // The old subscription goes before the new one arrives.
    drain_and_release(impl_.get());
    impl_ = std::move(other.impl_);
    return *this;
}

std::string subscription::subject() const {
    if (!impl_ || !impl_->sub)
        return {};
    const char* s = natsSubscription_GetSubject(impl_->sub);
    return s ? s : std::string{};
}

void subscription::drain() {
    if (!impl_ || !impl_->sub)
        return;
    const natsStatus status = drain_and_wait(impl_->sub);
    if (status == NATS_OK)
        return;
    try {
        ORES_LOG_SEV(lg(), error) << "NATS subscription drain did not complete ("
                                  << natsStatus_GetText(status) << ").";
    } catch (...) {
        // Boost.Log may already be torn down on a NATS internal thread.
    }
}

// ---------------------------------------------------------------------------
// buffered_subscription — methods defined here because impl lives here
// ---------------------------------------------------------------------------

buffered_subscription::buffered_subscription(std::unique_ptr<impl> i)
    : impl_(std::move(i)) {}

buffered_subscription::~buffered_subscription() = default;
buffered_subscription::buffered_subscription(buffered_subscription&&) noexcept = default;
buffered_subscription& buffered_subscription::operator=(buffered_subscription&&) noexcept = default;

std::vector<message> buffered_subscription::snapshot() const {
    if (!impl_)
        return {};
    return impl_->buffer->snapshot();
}

std::size_t buffered_subscription::size() const {
    if (!impl_)
        return 0;
    return impl_->buffer->size();
}

// ---------------------------------------------------------------------------
// client
// ---------------------------------------------------------------------------

nats_connect_error::~nats_connect_error() = default;

namespace {

/**
 * @brief The process ignores a broken pipe, once, before any socket writes.
 *
 * nats.c writes a TLS close alert as it tears a connection down, and the peer has
 * usually gone by then: the write raises SIGPIPE, whose default action ends the
 * process. The write is meant to report a closed socket, which the library
 * handles as a write error, so the signal is ignored and the error is left to the
 * code that can act on it. The handler is process-wide, hence the guard.
 */
void ignore_a_broken_pipe() {
    static const bool ignored = [] {
        std::signal(SIGPIPE, SIG_IGN);
        return true;
    }();
    (void)ignored;
}

}

client::client(config::nats_options opts)
    : impl_(std::make_unique<impl>()) {
    impl_->opts = std::move(opts);
    ignore_a_broken_pipe();
    set_default_wire_codec(wire_codec(impl_->opts.format));
}

client::~client() {
    disconnect();
}

void client::connect() {
    if (impl_->connected.load(std::memory_order_acquire))
        return;

    if (impl_->opts.subject_prefix.empty())
        throw std::runtime_error("NATS subject_prefix must be set in configuration");

    {
        std::lock_guard lock(impl_->closed_latch.mu);
        impl_->closed_latch.closed = false;
    }

    natsOptions* created = nullptr;
    natsOptions_Create(&created);
    const options_handle owned_opts(created);
    natsOptions* opts = owned_opts.get();
    natsOptions_SetURL(opts, impl_->opts.url.c_str());
    natsOptions_SetErrorHandler(opts, on_conn_error, nullptr);
    natsOptions_SetDisconnectedCB(opts, on_conn_disconnected, nullptr);
    natsOptions_SetReconnectedCB(opts, on_conn_reconnected, nullptr);
    natsOptions_SetClosedCB(opts, on_conn_closed, &impl_->closed_latch);

    if (!impl_->opts.tls_ca_cert.empty()) {
        // Validate TLS files exist before attempting connection so we can log
        // a clear diagnostic instead of a cryptic SSL handshake error.
        auto check_file = [](const std::string& path, const char* role) {
            if (!std::filesystem::exists(path))
                throw std::runtime_error(std::string("NATS TLS ") + role + " not found: " + path);
        };
        check_file(impl_->opts.tls_ca_cert, "CA certificate");
        check_file(impl_->opts.tls_client_cert, "client certificate");
        check_file(impl_->opts.tls_client_key, "client key");

        natsOptions_SetSecure(opts, true);
        const natsStatus ca_status =
            natsOptions_LoadCATrustedCertificates(opts, impl_->opts.tls_ca_cert.c_str());
        if (ca_status != NATS_OK) {
            throw nats_connect_error(nats_error_kind::tls_error,
                                     std::string("Failed to load NATS CA certificate (") +
                                         impl_->opts.tls_ca_cert +
                                         "): " + natsStatus_GetText(ca_status) +
                                         " -- check the file is actually readable by this "
                                         "process's real uid (rootless podman without "
                                         "--userns=keep-id remaps uids, so a mode-600 file "
                                         "owned by the host user may be unreadable even "
                                         "though it exists)");
        }
        const natsStatus chain_status = natsOptions_LoadCertificatesChain(
            opts, impl_->opts.tls_client_cert.c_str(), impl_->opts.tls_client_key.c_str());
        if (chain_status != NATS_OK) {
            throw nats_connect_error(nats_error_kind::tls_error,
                                     std::string("Failed to load NATS client certificate/key (") +
                                         impl_->opts.tls_client_cert + ", " +
                                         impl_->opts.tls_client_key +
                                         "): " + natsStatus_GetText(chain_status) +
                                         " -- check the files are actually readable by this "
                                         "process's real uid (rootless podman without "
                                         "--userns=keep-id remaps uids, so a mode-600 file "
                                         "owned by the host user may be unreadable even "
                                         "though it exists)");
        }
        ORES_LOG_SEV(lg(), info) << "mTLS enabled (ca=" << impl_->opts.tls_ca_cert
                                 << ", cert=" << impl_->opts.tls_client_cert << ")";
    }

    natsStatus s = natsConnection_Connect(&impl_->conn, opts);
    if (s != NATS_OK) {
        nats_error_kind kind;
        switch (s) {
            case NATS_SSL_ERROR:
            case NATS_SECURE_CONNECTION_WANTED:
            case NATS_SECURE_CONNECTION_REQUIRED:
                kind = nats_error_kind::tls_error;
                break;
            case NATS_NO_SERVER:
            case NATS_IO_ERROR:
                kind = nats_error_kind::server_unreachable;
                break;
            case NATS_TIMEOUT:
                kind = nats_error_kind::connection_timeout;
                break;
            default:
                kind = nats_error_kind::other;
                break;
        }
        // natsStatus_GetText only yields the coarse category ("SSL Error").
        // The thread-local last error carries nats.c's fine-grained detail
        // (e.g. the OpenSSL certificate-verify reason with the peer cert
        // subject), which is what makes a failed handshake diagnosable.
        std::string detail;
        if (const char* last = nats_GetLastError(nullptr))
            detail = last;
        throw nats_connect_error(
            kind,
            std::string("NATS connect failed: ") + natsStatus_GetText(s) +
                (detail.empty() ? std::string() : std::string(" (") + detail + ")"));
    }

    // Note: natsConnection_JetStream(jsCtx**, natsConnection*, jsOptions*)
    s = natsConnection_JetStream(&impl_->js, impl_->conn, nullptr);
    if (s != NATS_OK) {
        natsConnection_Close(impl_->conn);
        natsConnection_Destroy(impl_->conn);
        impl_->conn = nullptr;
        throw nats_failure("NATS JetStream init failed", s);
    }

    impl_->connected.store(true, std::memory_order_release);
    ORES_LOG_SEV(lg(), info) << "NATS connect: " << impl_->opts.url << " (subject prefix: '"
                             << impl_->opts.subject_prefix << "')";
}

void client::disconnect() {
    if (!impl_->connected.exchange(false, std::memory_order_acq_rel))
        return;

    if (impl_->js) {
        jsCtx_Destroy(impl_->js);
        impl_->js = nullptr;
    }
    if (impl_->conn) {
        natsConnection_Close(impl_->conn);
        // cnats runs the closed callback on its own thread, after Close
        // returns. The latch it writes to belongs to this client, so the
        // client must not be destroyed before the callback has run.
        bool closed = false;
        {
            std::unique_lock lock(impl_->closed_latch.mu);
            closed = impl_->closed_latch.cv.wait_for(
                lock, std::chrono::seconds(5), [this] { return impl_->closed_latch.closed; });
        }
        if (!closed)
            ORES_LOG_SEV(lg(), warn) << "NATS closed callback did not run within 5s; "
                                        "destroying the connection regardless.";
        natsConnection_Destroy(impl_->conn);
        impl_->conn = nullptr;
    }
}

bool client::is_connected() const noexcept {
    return impl_->connected.load(std::memory_order_acquire);
}

std::string client::make_subject(std::string_view relative) const {
    // NATS inbox subjects (_INBOX.*) are created by the server for
    // request/reply and must never carry a user-defined prefix.
    if (relative.starts_with("_INBOX"))
        return std::string(relative);
    return impl_->opts.subject_prefix + '.' + std::string(relative);
}

std::string client::make_stream_name(std::string_view logical_suffix) const {
    // JetStream stream names cannot contain dots — replace with underscores.
    // Result is all-lowercase: e.g. "ores.dev.local2" + "workflow"
    //   → "ores_dev_local2_workflow"
    std::string name = impl_->opts.subject_prefix;
    std::replace(name.begin(), name.end(), '.', '_');
    if (!logical_suffix.empty()) {
        name += '_';
        name += logical_suffix;
    }
    return name;
}

std::string client::subjects_below(std::string_view subject) const {
    return make_subject(subject) + ".>";
}

std::vector<std::string>
client::covering_subjects(std::initializer_list<std::string_view> subjects) const {
    std::vector<std::string> filters;
    filters.reserve(subjects.size() * 2);
    for (const auto subject : subjects) {
        filters.push_back(make_subject(subject));
        filters.push_back(subjects_below(subject));
    }
    return filters;
}

void client::publish(std::string_view subject,
                     std::span<const std::byte> data,
                     std::unordered_map<std::string, std::string> headers) {

    const std::string full_subject(make_subject(subject));
    log_publish(*impl_, "NATS publish", full_subject);

    const auto msg = make_msg(full_subject, data, headers);
    const natsStatus s = natsConnection_PublishMsg(impl_->conn, msg.get());
    ensure_result(s, "NATS publish failed");
}

message client::request_sync(std::string_view subject,
                             std::span<const std::byte> data,
                             std::unordered_map<std::string, std::string> headers,
                             std::chrono::milliseconds timeout) {

    const std::string full_subject(make_subject(subject));
    ORES_LOG_SEV(lg(), debug) << "NATS request: " << full_subject;

    const auto req = make_msg(full_subject, data, headers);
    natsMsg* received = nullptr;
    const natsStatus s = natsConnection_RequestMsg(
        &received, impl_->conn, req.get(), static_cast<int64_t>(timeout.count()));
    const msg_handle reply(received);

    if (s != NATS_OK) {
        if (s == NATS_TIMEOUT)
            throw nats_connect_error(nats_error_kind::request_timeout,
                                     "NATS request timed out: no reply from '" + full_subject +
                                         "' within " + std::to_string(timeout.count()) + " ms");
        if (s == NATS_NO_RESPONDERS)
            throw nats_connect_error(nats_error_kind::services_unavailable,
                                     "NATS request failed: no service is handling subject '" +
                                         std::string(make_subject(subject)) + "'");
        throw nats_failure("NATS request failed", s);
    }

    return extract_message(reply.get());
}

boost::asio::awaitable<message>
client::request(std::string_view subject,
                std::span<const std::byte> data,
                std::unordered_map<std::string, std::string> headers,
                std::chrono::milliseconds timeout) {

    using chan_t = boost::asio::experimental::channel<boost::asio::any_io_executor,
                                                      void(boost::system::error_code, message)>;

    auto ex = co_await boost::asio::this_coro::executor;
    auto chan = std::make_shared<chan_t>(ex, 1);

    std::string subj(subject);
    std::vector<std::byte> payload(data.begin(), data.end());

    std::thread([this, subj, payload, hdrs = std::move(headers), timeout, chan]() mutable {
        try {
            auto result = request_sync(subj, payload, hdrs, timeout);
            chan->try_send(boost::system::error_code{}, std::move(result));
        } catch (const std::exception&) {
            chan->try_send(boost::system::error_code{boost::asio::error::operation_aborted},
                           message{});
        }
    }).detach();

    // use_awaitable throws on failure and returns the message alone. The as_tuple
    // adapter it replaces made gcc 16 warn about an uninitialised temporary in
    // the coroutine's frame, which was a false positive.
    try {
        co_return co_await chan->async_receive(boost::asio::use_awaitable);
    } catch (const boost::system::system_error& e) {
        throw std::runtime_error("NATS async request failed: " + e.code().message());
    }
}

subscription client::subscribe(std::string_view subject, message_handler handler) {
    auto cl = std::make_unique<sub_closure>();
    cl->handler = std::move(handler);

    const std::string full_subject(make_subject(subject));
    ORES_LOG_SEV(lg(), info) << "NATS subscribe: " << full_subject;

    natsSubscription* sub = nullptr;
    const natsStatus s =
        natsConnection_Subscribe(&sub, impl_->conn, full_subject.c_str(), on_msg, cl.get());

    ensure_result(s, "natsConnection_Subscribe failed");

    auto si = std::make_unique<subscription::impl>();
    si->sub = sub;
    si->closure = std::move(cl);
    return subscription(std::move(si));
}

buffered_subscription client::subscribe_buffered(std::string_view subject,
                                                 std::size_t capacity,
                                                 message_handler handler) {
    auto buf = std::make_shared<message_buffer>(capacity);

    // Wrap the caller's handler: push a copy to the buffer, then forward.
    auto sub = subscribe(subject, [buf, h = std::move(handler)](message msg) mutable {
        buf->push(msg); // copy before the potential move into h
        if (h)
            h(std::move(msg));
    });

    auto bi = std::make_unique<buffered_subscription::impl>(std::move(sub), std::move(buf));
    return buffered_subscription(std::move(bi));
}

subscription client::queue_subscribe(std::string_view subject,
                                     std::string_view queue_group,
                                     message_handler handler) {

    auto cl = std::make_unique<sub_closure>();
    cl->handler = std::move(handler);

    const std::string full_subject(make_subject(subject));
    ORES_LOG_SEV(lg(), info) << "NATS queue-subscribe: " << full_subject
                             << " (group: " << queue_group << ")";

    natsSubscription* sub = nullptr;
    const natsStatus s = natsConnection_QueueSubscribe(&sub,
                                                       impl_->conn,
                                                       full_subject.c_str(),
                                                       std::string(queue_group).c_str(),
                                                       on_msg,
                                                       cl.get());

    ensure_result(s, "natsConnection_QueueSubscribe failed");

    auto si = std::make_unique<subscription::impl>();
    si->sub = sub;
    si->closure = std::move(cl);
    return subscription(std::move(si));
}

void client::js_publish(std::string_view subject,
                        std::span<const std::byte> data,
                        std::unordered_map<std::string, std::string> headers,
                        std::chrono::milliseconds ack_wait) {

    const std::string full_subject(make_subject(subject));
    log_publish(*impl_, "NATS js-publish", full_subject);

    const auto msg = make_msg(full_subject, data, headers);
    jsPubOptions opts;
    jsPubOptions_Init(&opts);
    opts.MaxWait = ack_wait.count();
    jsPubAck* received = nullptr;
    // The JetStream error explains a refusal to store, so a full store reads as
    // a full store rather than as the timeout an absent ack looks like. A
    // timeout says only that no acknowledgement came back: the store may have
    // refused the message, or written it and lost the reply.
    jsErrCode jerr = static_cast<jsErrCode>(0);
    // js_PublishMsg(jsPubAck**, jsCtx*, natsMsg*, jsPubOptions*, jsErrCode*)
    const natsStatus s = js_PublishMsg(&received, impl_->js, msg.get(), &opts, &jerr);
    const pub_ack_handle ack(received);

    if (s == NATS_TIMEOUT && jerr == 0) {
        // A store that cannot write withholds the acknowledgement rather than
        // refusing it, so the caller learns nothing from the library's bare
        // "Timeout". Naming the wait and the absence of a confirmation says
        // what is known: the message was not stored, and nothing here can say
        // why, because only the server knows.
        throw std::runtime_error(
            std::format("JetStream publish failed: no acknowledgement within {}ms, so {} was "
                        "not confirmed stored; the store's own log states why it could not "
                        "accept it",
                        ack_wait.count(),
                        full_subject));
    }

    ensure_result(s, jerr, "JetStream publish failed");
}

namespace {

/**
 * @brief The filters a stored consumer holds, as a sorted list.
 *
 * The server stores one filter as @c FilterSubject and several as
 * @c FilterSubjects, so both spellings are read as the same set.
 */
std::vector<std::string> stored_filters(const jsConsumerConfig& config) {
    std::vector<std::string> stored;
    if (config.FilterSubjects != nullptr && config.FilterSubjectsLen > 0) {
        for (int i = 0; i < config.FilterSubjectsLen; ++i) {
            const char* filter = config.FilterSubjects[i];
            stored.emplace_back(filter != nullptr ? filter : "");
        }
    } else if (config.FilterSubject != nullptr) {
        stored.emplace_back(config.FilterSubject);
    }
    std::sort(stored.begin(), stored.end());
    return stored;
}

/**
 * @brief Set the filter fields of a consumer configuration.
 *
 * The server stores one filter as @c FilterSubject and several as
 * @c FilterSubjects. The client rejects a single @c FilterSubjects entry once
 * the server has normalised it, so one filter is always sent in the singular
 * form.
 *
 * @param raw Holds the pointer array alive for the call that reads @p config.
 */
void set_filters(jsConsumerConfig& config,
                 const std::vector<std::string>& filters,
                 std::vector<const char*>& raw) {
    raw.clear();
    raw.reserve(filters.size());
    for (const auto& filter : filters)
        raw.push_back(filter.c_str());

    if (raw.size() == 1) {
        config.FilterSubject = raw[0];
        config.FilterSubjects = nullptr;
        config.FilterSubjectsLen = 0;
        return;
    }
    config.FilterSubject = nullptr;
    config.FilterSubjects = raw.data();
    config.FilterSubjectsLen = static_cast<int>(raw.size());
}

/**
 * @brief Create the durable push consumer, or bring a stored one onto the
 *        configuration asked for.
 *
 * The consumer is created here, with @c js_AddConsumer, rather than by the
 * subscribe. A consumer created by @c js_Subscribe is removed by the server
 * when its subscription drains, even when it is marked durable, and every
 * service drains on shutdown; the consumer would then be gone while the
 * service restarts, and under interest retention a command published in that
 * window is dropped. Creating it explicitly and binding to it keeps the
 * consumer, and the position it holds, on the server across the restart.
 *
 * @c durable is the whole identity: the same name on every start attaches the
 * new subscription to the stored position. @c deliver_subject is stable for
 * the same reason, so the server publishes a held command to the subject the
 * next start binds. @c deliver_group is the queue group, so replicas share the
 * one consumer exactly as they shared the queue subscription before.
 *
 * Idempotent. An existing consumer whose configuration already matches is
 * reused as it stands, which is the normal restart path. One whose filter set,
 * ack policy, delivery bound, ack wait, delivery subject or delivery group
 * differs is updated in place, so the consumer keeps its position: a subject
 * rename or a widened filter set does not replay a backlog it had already
 * worked through. The stored configuration is the base of the update, so every
 * field this code does not set keeps the value the server holds.
 *
 * A message the stored consumer had already given up on is not pending, so the
 * update does not bring it back. Raising the bound changes what future
 * deliveries may do; it does not revive the work already discarded.
 *
 * A consumer that cannot be created or reconciled throws: the service would
 * otherwise run with a filter or a position it did not ask for, and silently
 * miss commands.
 */
void ensure_durable_consumer(jsCtx* js,
                             const std::string& stream,
                             const std::string& durable,
                             const std::string& deliver_subject,
                             const std::string& deliver_group,
                             const std::vector<std::string>& filters,
                             int max_deliver,
                             std::chrono::milliseconds ack_wait) {
    jsOptions opts;
    jsOptions_Init(&opts);

    auto read_consumer = [&]() -> consumer_info_handle {
        jsConsumerInfo* read = nullptr;
        auto jerr = jsErrCode(0);
        const natsStatus s =
            js_GetConsumerInfo(&read, js, stream.c_str(), durable.c_str(), &opts, &jerr);
        consumer_info_handle info(read);
        if (s == NATS_NOT_FOUND)
            return nullptr;
        // Any other failure is not "the consumer is absent": a permission or
        // connection problem read as absent would silently try to create a
        // consumer that already exists, and report the create's refusal.
        ensure_result(s, "js_GetConsumerInfo failed for '" + durable + "'");
        return info;
    };

    // Named `existing`, not `info`: `info` is a severity constant of this
    // logging facade, and a local of that name shadows it inside ORES_LOG_SEV.
    consumer_info_handle existing = read_consumer();

    if (existing == nullptr) {
        jsConsumerConfig config;
        jsConsumerConfig_Init(&config);
        config.Durable = durable.c_str();
        config.DeliverSubject = deliver_subject.c_str();
        config.DeliverGroup = deliver_group.empty() ? nullptr : deliver_group.c_str();
        config.AckPolicy = js_AckExplicit;
        config.DeliverPolicy = js_DeliverAll;
        config.ReplayPolicy = js_ReplayInstant;
        config.MaxDeliver = max_deliver;
        config.AckWait = ack_wait.count() * 1'000'000LL;

        // The add reads these pointers during the call, so they outlive it here.
        std::vector<const char*> raw;
        set_filters(config, filters, raw);

        jsConsumerInfo* created = nullptr;
        auto jerr = jsErrCode(0);
        const natsStatus cs = js_AddConsumer(&created, js, stream.c_str(), &config, &opts, &jerr);
        const consumer_info_handle created_info(created);
        if (cs == NATS_OK) {
            ORES_LOG_SEV(lg(), info) << "NATS durable '" << durable << "' on '" << stream
                                     << "' created for delivery to '" << deliver_subject << "'";
            return;
        }

        // Another replica may have created it between the read and the add, so
        // read again and reconcile rather than fail the start on that race.
        existing = read_consumer();
        if (existing == nullptr)
            throw nats_failure(
                "NATS durable '" + durable + "' on '" + stream + "' could not be created", cs);
    }

    jsConsumerConfig* config = existing->Config;
    if (config == nullptr) {
        throw std::runtime_error("NATS durable '" + durable + "' on '" + stream +
                                 "' has no configuration");
    }

    // Copied, because these fields are owned by the consumer info.
    std::vector<std::string> stored(stored_filters(*config));
    const jsAckPolicy stored_ack = config->AckPolicy;
    const int64_t stored_bound = config->MaxDeliver;
    const int64_t stored_ack_wait = config->AckWait;
    const std::string stored_deliver(config->DeliverSubject != nullptr ? config->DeliverSubject :
                                                                         "");
    const std::string stored_group(config->DeliverGroup != nullptr ? config->DeliverGroup : "");

    std::vector<std::string> want(filters);
    std::sort(want.begin(), want.end());
    const int64_t want_ack_wait = ack_wait.count() * 1'000'000LL;
    const bool stale = stored != want || stored_ack != js_AckExplicit ||
                       stored_bound != static_cast<int64_t>(max_deliver) ||
                       stored_ack_wait != want_ack_wait || stored_deliver != deliver_subject ||
                       stored_group != deliver_group;
    if (!stale)
        return;

    // The update reads these pointers during the call, so they outlive it here.
    // The stored configuration is copied rather than edited: its string fields
    // are owned by `existing`, and overwriting them would leave its handle
    // freeing pointers this function had put there.
    jsConsumerConfig updated_config = *config;
    std::vector<const char*> raw;
    set_filters(updated_config, filters, raw);

    updated_config.DeliverSubject = deliver_subject.c_str();
    updated_config.DeliverGroup = deliver_group.empty() ? nullptr : deliver_group.c_str();
    updated_config.AckPolicy = js_AckExplicit;
    updated_config.MaxDeliver = max_deliver;
    updated_config.AckWait = want_ack_wait;

    jsConsumerInfo* updated = nullptr;
    auto jerr = jsErrCode(0);
    const natsStatus us =
        js_UpdateConsumer(&updated, js, stream.c_str(), &updated_config, &opts, &jerr);
    const consumer_info_handle updated_info(updated);

    ensure_result(us,
                  "NATS durable '" + durable + "' on '" + stream +
                      "' holds a different configuration and could not be updated");

    ORES_LOG_SEV(lg(), info) << "NATS durable '" << durable << "' on '" << stream
                             << "' migrated in place from " << stored.size() << " filter(s), ack "
                             << static_cast<int>(stored_ack) << ", max-deliver " << stored_bound
                             << ", ack-wait " << stored_ack_wait << "ns, delivery to '"
                             << stored_deliver << "' to " << filters.size()
                             << " filter(s), max-deliver " << max_deliver << ", ack-wait "
                             << want_ack_wait << "ns, delivery to '" << deliver_subject << "'";
}

}

namespace {

/**
 * @brief The options of every durable subscription.
 *
 * The one place a durable subscription is configured, so manual acks cannot
 * be left out of one of them. Without manual acks, cnats acks and destroys
 * each delivery when the callback returns, while the delivery's settler still
 * owns it.
 *
 * The options point into the strings passed, which must outlive the subscribe.
 */
jsSubOptions durable_options(const std::string& stream,
                             const std::string& durable,
                             const std::string& queue,
                             int max_deliver,
                             std::chrono::milliseconds ack_wait) {
    jsSubOptions opts;
    jsSubOptions_Init(&opts);
    opts.Stream = stream.c_str();
    opts.Consumer = durable.c_str();
    opts.Config.Durable = durable.c_str();
    opts.Config.AckPolicy = js_AckExplicit;
    opts.Config.MaxDeliver = max_deliver;
    opts.Config.AckWait = ack_wait.count() * 1'000'000LL;
    opts.Queue = queue.c_str();
    opts.ManualAck = true;
    return opts;
}

}

subscription client::js_queue_subscribe(std::string_view subject,
                                        std::string_view durable_name,
                                        std::string_view queue_group,
                                        delivery_handler handler,
                                        std::string_view stream_name,
                                        int max_deliver,
                                        std::chrono::milliseconds ack_wait) {

    auto cl = std::make_unique<sub_closure>();
    cl->handler = std::move(handler);

    if (stream_name.empty())
        throw std::invalid_argument("js_queue_subscribe needs the name of the stream that holds "
                                    "the subject, because the durable consumer is created on it "
                                    "and has to outlive the subscription.");

    const std::string subj_str(make_subject(subject));
    const std::string durable_str(durable_name);
    const std::string queue_str(queue_group);
    const std::string stream_str(stream_name);
    const std::string deliver_str(
        make_subject(std::string("_deliver.") + stream_str + "." + durable_str));

    ORES_LOG_SEV(lg(), info) << "NATS js-queue-subscribe: " << subj_str
                             << " (durable: " << durable_str << ", group: " << queue_str
                             << ", max-deliver: " << max_deliver
                             << ", ack-wait: " << ack_wait.count() << "ms)";

    ensure_durable_consumer(impl_->js,
                            stream_str,
                            durable_str,
                            deliver_str,
                            queue_str,
                            {subj_str},
                            max_deliver,
                            ack_wait);

    auto sub_opts = durable_options(stream_str, durable_str, queue_str, max_deliver, ack_wait);

    natsSubscription* sub = nullptr;
    const natsStatus s = js_Subscribe(
        &sub, impl_->js, subj_str.c_str(), on_msg, cl.get(), nullptr, &sub_opts, nullptr);

    ensure_result(s, "js_QueueSubscribe failed");

    auto si = std::make_unique<subscription::impl>();
    si->sub = sub;
    si->closure = std::move(cl);
    return subscription(std::move(si));
}

subscription client::js_queue_subscribe_multi(std::span<const std::string_view> subjects,
                                              std::string_view durable_name,
                                              std::string_view queue_group,
                                              delivery_handler handler,
                                              std::string_view stream_name,
                                              int max_deliver,
                                              std::chrono::milliseconds ack_wait) {

    auto cl = std::make_unique<sub_closure>();
    cl->handler = std::move(handler);

    if (stream_name.empty())
        throw std::invalid_argument("js_queue_subscribe_multi needs the name of the stream that "
                                    "holds the subjects, because the durable consumer is created "
                                    "on it and has to outlive the subscription.");

    std::vector<std::string> full;
    full.reserve(subjects.size());
    for (const auto subject : subjects)
        full.push_back(make_subject(subject));

    const std::string durable_str(durable_name);
    const std::string queue_str(queue_group);
    const std::string stream_str(stream_name);
    const std::string deliver_str(
        make_subject(std::string("_deliver.") + stream_str + "." + durable_str));

    ORES_LOG_SEV(lg(), info) << "NATS js-queue-subscribe-multi: " << full.size()
                             << " subject(s) (durable: " << durable_str << ", group: " << queue_str
                             << ", max-deliver: " << max_deliver
                             << ", ack-wait: " << ack_wait.count() << "ms)";

    ensure_durable_consumer(
        impl_->js, stream_str, durable_str, deliver_str, queue_str, full, max_deliver, ack_wait);

    // The C API wants a null-terminated-style array of pointers that outlives
    // the call; the strings themselves live in `full`.
    std::vector<const char*> raw;
    raw.reserve(full.size());
    for (const auto& s : full)
        raw.push_back(s.c_str());

    auto sub_opts = durable_options(stream_str, durable_str, queue_str, max_deliver, ack_wait);

    natsSubscription* sub = nullptr;
    const natsStatus s = js_SubscribeMulti(&sub,
                                           impl_->js,
                                           raw.data(),
                                           static_cast<int>(raw.size()),
                                           on_msg,
                                           cl.get(),
                                           nullptr,
                                           &sub_opts,
                                           nullptr);

    ensure_result(s, "js_SubscribeMulti failed");

    auto si = std::make_unique<subscription::impl>();
    si->sub = sub;
    si->closure = std::move(cl);
    return subscription(std::move(si));
}

void client::drain() {
    if (!impl_->conn)
        return;

    // A close that happened before this call must not be mistaken for this
    // drain finishing, so the latch starts clear.
    {
        std::lock_guard lock(impl_->closed_latch.mu);
        impl_->closed_latch.closed = false;
    }

    // natsConnection_Drain only asks the connection to drain: it returns while
    // the dispatch threads are still handing messages to their handlers. The
    // closed callback is what says every delivery has finished, so waiting on
    // it is what makes this method's promise true.
    const natsStatus drained = natsConnection_DrainTimeout(impl_->conn, drain_budget_ms);
    // Already closed means already drained, and its dispatch threads are gone.
    bool closed = drained == NATS_CONNECTION_CLOSED;
    if (closed) {
        // The callback fired before the latch was cleared above and will not
        // fire again, so disconnect() must still find the latch set.
        std::lock_guard lock(impl_->closed_latch.mu);
        impl_->closed_latch.closed = true;
    }
    if (drained == NATS_OK) {
        std::unique_lock lock(impl_->closed_latch.mu);
        closed = impl_->closed_latch.cv.wait_for(lock,
                                                 std::chrono::milliseconds(2 * drain_budget_ms),
                                                 [this] { return impl_->closed_latch.closed; });
    }
    if (!closed)
        ORES_LOG_SEV(lg(), error) << "NATS connection drain did not complete ("
                                  << natsStatus_GetText(drained)
                                  << "); shutting down with deliveries possibly still in flight.";
}

jetstream_admin client::make_admin() {
    return jetstream_admin(impl_->js);
}

}
