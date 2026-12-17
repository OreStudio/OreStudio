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
#ifndef ORES_IAM_CORE_REPOSITORY_ASSISTANT_CONVERSATION_STORE_HPP
#define ORES_IAM_CORE_REPOSITORY_ASSISTANT_CONVERSATION_STORE_HPP

#include "ores.database/domain/context.hpp"
#include "ores.iam.core/export.hpp"
#include "ores.logging/logger.hpp"
#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

namespace ores::iam::repository {

/**
 * @brief Who a conversation belongs to: a person, acting for one party, in a
 * tenant. A conversation of another owner is not found, as an absent one is.
 */
struct assistant_owner final {
    std::string tenant_id;
    std::string account_id;
    std::string party_id;
};

/// A conversation as a list names it. The times are UTC in ISO 8601.
struct assistant_conversation_summary final {
    std::string id;
    std::string title;
    std::string created_at;
    std::string updated_at;
};

/**
 * @brief One exchange as it is stored. @c retrieval, @c done and @c failure
 * are the events the stream sent, as JSON, or empty.
 */
struct assistant_stored_turn final {
    std::string id;
    int ord = 0;
    std::string question;
    std::string asked_at;
    std::string retrieval;
    std::string answer;
    std::string thought;
    std::string status;
    std::string done;
    std::string failure;
    std::string model;
};

/// A conversation with its exchanges, oldest first.
struct assistant_conversation_page final {
    assistant_conversation_summary summary;
    std::vector<assistant_stored_turn> turns;
};

/// A question and the answer it settled with.
struct assistant_answered final {
    std::string question;
    std::string answer;
};

/**
 * @brief What a new question needs from its conversation: the newest answered
 * exchanges, oldest first, how many answered exchanges there are in all, and
 * the last question asked, for the search of a follow-up.
 */
struct assistant_conversation_state final {
    std::vector<assistant_answered> answered;
    std::uint32_t answered_in_all = 0;
    std::string last_question;
};

/// The exchange a question opened: its id and its place in the conversation.
struct assistant_begun_turn final {
    std::string id;
    int ord = 0;
};

/**
 * @brief The conversations people hold with the assistant, and their
 * exchanges.
 *
 * Every call that names an owner answers for that owner alone, so a person
 * reads and deletes only their own conversations.
 *
 * An exchange is opened as streaming and settled once. A process that stops
 * leaves its exchange streaming; no other process may settle it, because a
 * second gateway cannot tell a dead stream from a live one. A read therefore
 * states an exchange that has streamed without a change for a long time as
 * cut.
 */
class ORES_IAM_CORE_EXPORT assistant_conversations {
public:
    static constexpr std::string_view streaming = "streaming";
    static constexpr std::string_view done = "done";
    static constexpr std::string_view failed = "failed";
    static constexpr std::string_view stopped = "stopped";
    static constexpr std::string_view cut = "cut";

    assistant_conversations() = default;
    virtual ~assistant_conversations() = default;
    assistant_conversations(const assistant_conversations&) = default;
    assistant_conversations& operator=(const assistant_conversations&) = default;

    /// Makes an empty conversation and returns its id.
    [[nodiscard]] virtual std::string create(const assistant_owner& who) const = 0;

    /// The owner's conversations, the one last asked in first.
    [[nodiscard]] virtual std::vector<assistant_conversation_summary>
    list(const assistant_owner& who) const = 0;

    [[nodiscard]] virtual std::optional<assistant_conversation_page>
    find(const assistant_owner& who, const std::string& conversation) const = 0;

    /// Deletes a conversation and its exchanges; false when the owner has no such conversation.
    [[nodiscard]] virtual bool remove(const assistant_owner& who,
                                      const std::string& conversation) const = 0;

    /**
     * @brief What a question asked in @p conversation needs, or nothing when
     * the owner has no such conversation. @p most_answered bounds the answered
     * exchanges read.
     */
    [[nodiscard]] virtual std::optional<assistant_conversation_state>
    state(const assistant_owner& who,
          const std::string& conversation,
          std::size_t most_answered) const = 0;

    /**
     * @brief Opens the conversation's next exchange as streaming, with the
     * retrieval event the stream will send. A conversation without a title
     * takes @p title. Nothing when the owner has no such conversation.
     */
    [[nodiscard]] virtual std::optional<assistant_begun_turn>
    begin_turn(const assistant_owner& who,
               const std::string& conversation,
               const std::string& question,
               const std::string& title,
               const std::string& retrieval,
               const std::string& model) const = 0;

    /// Replaces the answer and the reasoning of a streaming exchange with a snapshot.
    virtual void save_partial(const std::string& tenant_id,
                              const std::string& turn,
                              const std::string& answer,
                              const std::string& thought) const = 0;

    /**
     * @brief Settles a streaming exchange. An exchange already settled, or
     * deleted with its conversation, is left as it is, so a late record
     * changes nothing.
     */
    virtual void finish(const std::string& tenant_id,
                        const std::string& turn,
                        std::string_view status,
                        const std::string& answer,
                        const std::string& thought,
                        const std::string& done_event,
                        const std::string& failure_event) const = 0;
};

/**
 * @brief The conversations, in the database.
 *
 * Every read filters by the owner, and every write is preceded by a read of
 * the row that checks the owner. The writes go through the two generated
 * repositories. Each statement is one short transaction in the owner's
 * tenant, and none runs while the model answers.
 */
class ORES_IAM_CORE_EXPORT assistant_conversation_store final : public assistant_conversations {
private:
    inline static std::string_view logger_name = "ores.iam.repository.assistant_conversation_store";

    [[nodiscard]] static auto& lg() {
        using namespace ores::logging;
        static auto instance = make_logger(logger_name);
        return instance;
    }

public:
    using context = ores::database::context;

    /**
     * How long a streaming exchange may stay unchanged before a read states it
     * as cut. A model under load may think for minutes before it writes.
     */
    static constexpr std::string_view stale_after = "15 minutes";

    /// The most conversations a list gives.
    static constexpr std::size_t list_limit = 200;

    explicit assistant_conversation_store(const context& ctx);

    [[nodiscard]] std::string create(const assistant_owner& who) const override;
    [[nodiscard]] std::vector<assistant_conversation_summary>
    list(const assistant_owner& who) const override;
    [[nodiscard]] std::optional<assistant_conversation_page>
    find(const assistant_owner& who, const std::string& conversation) const override;
    [[nodiscard]] bool remove(const assistant_owner& who,
                              const std::string& conversation) const override;
    [[nodiscard]] std::optional<assistant_conversation_state>
    state(const assistant_owner& who,
          const std::string& conversation,
          std::size_t most_answered) const override;
    [[nodiscard]] std::optional<assistant_begun_turn>
    begin_turn(const assistant_owner& who,
               const std::string& conversation,
               const std::string& question,
               const std::string& title,
               const std::string& retrieval,
               const std::string& model) const override;
    void save_partial(const std::string& tenant_id,
                      const std::string& turn,
                      const std::string& answer,
                      const std::string& thought) const override;
    void finish(const std::string& tenant_id,
                const std::string& turn,
                std::string_view status,
                const std::string& answer,
                const std::string& thought,
                const std::string& done_event,
                const std::string& failure_event) const override;

private:
    context ctx_;
};

}

#endif
