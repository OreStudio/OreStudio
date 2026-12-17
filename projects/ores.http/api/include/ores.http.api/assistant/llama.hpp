/* -*- mode: c++; tab-width: 4; c-basic-offset: 4; indent-tabs-mode: nil -*-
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
#ifndef ORES_HTTP_API_ASSISTANT_LLAMA_HPP
#define ORES_HTTP_API_ASSISTANT_LLAMA_HPP

#include "ores.http.api/assistant/answer.hpp"
#include "ores.http.api/assistant/turn.hpp"
#include "ores.http.api/domain/awaitable_body_source.hpp"
#include "ores.http.api/export.hpp"
#include <boost/asio/any_io_executor.hpp>
#include <chrono>
#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

namespace ores::http::assistant {

/**
 * @brief Where the assistant's model answers: a llama.cpp server that the
 * deployment runs, and what it was started with.
 */
struct settings final {
    std::string host = "127.0.0.1";
    std::uint16_t port = 8081;
    /// The model file, named in the status and in the command that starts the server.
    std::string model = "model.gguf";
    std::uint32_t context_tokens = 65536;
};

/// Whether the model server answers.
enum class health { ready, loading, not_running, failing };

[[nodiscard]] ORES_HTTP_API_EXPORT std::string_view to_string(health h);

/**
 * @brief What a person is told about the model server.
 */
struct server_status final {
    health state = health::failing;
    std::string model;
    std::string server;
    /// The command that starts the server, for whoever runs the deployment.
    std::string start;
    std::string detail;
    std::uint32_t context_tokens = 0;
};

/// The status as the body of its route.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string to_json(const server_status& s);

/// The command that starts llama-server as @p s names it.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string start_command(const settings& s);

/**
 * @brief Whether llama-server answers at the address @p s names, asked on its
 * /health, and how to start it. The caller waits for the answer, three seconds
 * at most, after which the server counts as failing.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT server_status status(const settings& s);

/**
 * @brief The same question for a caller on the io thread: it suspends for the
 * answer and holds no thread while it waits.
 */
[[nodiscard]] ORES_HTTP_API_EXPORT boost::asio::awaitable<server_status> status_of(settings s);

/// A model's name as people are told it: the file of its path, without the directories.
[[nodiscard]] ORES_HTTP_API_EXPORT std::string file_name(std::string_view path);

/// A place among the streams the service answers at once, given back when let go.
using stream_slot = std::shared_ptr<void>;

struct answer_options final {
    /**
     * Whether a failure names llama-server's address and the command that
     * starts it, which is for whoever runs the service.
     */
    bool names_server = false;
    /// How long the stream stays silent before a comment keeps it open.
    std::chrono::milliseconds heartbeat = std::chrono::seconds(15);
    /// Held for as long as the stream lives.
    stream_slot slot;
    /// The conversation's earlier exchanges that the prompt holds, oldest first.
    std::vector<prior_exchange> history;
    /// What the history took, which the last event states.
    history_usage usage;
    /**
     * Where the exchange is stored, when it belongs to a conversation: every
     * @c snapshot_every a snapshot of the answer, and one record when it ends.
     * A client that leaves ends the exchange as stopped.
     */
    std::shared_ptr<turn_sink> sink;
    std::string tenant_id;
    std::string turn;
    std::chrono::milliseconds snapshot_every = std::chrono::seconds(2);
};

/**
 * @brief The assistant's answer as server-sent events, produced as it is read:
 * the passages, then llama-server's reasoning and answer a piece at a time as
 * it streams them, then the citations and the context used, or a failure when
 * the server cannot answer. The last event says whether the model wrote an
 * answer at all and whether it stopped at the token cap: a model may spend the
 * whole cap on its reasoning, and a reader must not take that for an answer
 * that cites nothing. While the model is silent, a comment line every
 * heartbeat keeps a proxy from closing the stream. The connection to
 * llama-server lives as long as the stream, so a client that goes away ends
 * the model's work too.
 */
class ORES_HTTP_API_EXPORT answer_stream final : public domain::awaitable_body_source {
public:
    /**
     * @param passages_frame the event sent as the stream's first frame.
     * @param asked when the question arrived, which the times count from.
     */
    answer_stream(settings server,
                  retrieval found,
                  std::string passages_frame,
                  std::string question,
                  std::chrono::steady_clock::time_point asked,
                  answer_options options = {});
    ~answer_stream() override;

    boost::asio::awaitable<std::size_t> read(std::span<char> into) override;

    /**
     * The exchange with llama-server, which runs beside the reads and hands
     * them each event: a read that gives up on a heartbeat or a client's close
     * then never cuts short a read of llama-server's connection.
     */
    struct exchange;

private:
    void start(const boost::asio::any_io_executor& on);

    settings server_;
    retrieval found_;
    std::string passages_frame_;
    std::string question_;
    std::chrono::steady_clock::time_point asked_;
    answer_options options_;
    bool started_ = false;
    bool ended_ = false;
    std::string out_;
    std::shared_ptr<exchange> exchange_;
};

}

#endif
