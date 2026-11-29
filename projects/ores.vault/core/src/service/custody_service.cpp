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
#include "ores.vault.core/service/custody_service.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.logging/logger.hpp"
#include "ores.security/crypto/sealed_box.hpp"
#include "ores.security/crypto/secret_sealer.hpp"
#include "ores.utility/convert/base64_converter.hpp"
#include "ores.vault.api/domain/secret.hpp"
#include "ores.vault.api/domain/secret_use.hpp"
#include "ores.vault.api/messaging/custody_context.hpp"
#include "ores.vault.core/repository/consumer_repository.hpp"
#include "ores.vault.core/repository/secret_browse_repository.hpp"
#include "ores.vault.core/repository/secret_repository.hpp"
#include "ores.vault.core/repository/secret_use_repository.hpp"
#include <boost/json.hpp>
#include <boost/uuid/random_generator.hpp>
#include <boost/uuid/uuid.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <chrono>
#include <exception>
#include <map>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ores::vault::service {

using namespace ores::logging;
using ores::security::crypto::sealed_box;
using ores::security::crypto::secret_sealer;
using ores::utility::convert::base64_converter;

namespace {

[[nodiscard]] auto& lg() {
    static auto instance = make_logger("ores.vault.service.custody_service");
    return instance;
}

/// The outcome a write records. The record's whole point is that an act says
/// what it was, so the words are constants.
constexpr std::string_view written = "written";
constexpr std::string_view resolved = "resolved";
constexpr std::string_view removed = "deleted";
constexpr std::string_view rotated = "rotated";
constexpr std::string_view labeled = "labeled";
constexpr std::string_view refused_unknown_secret = "refused_unknown_secret";
constexpr std::string_view refused_not_owner = "refused_not_owner";
constexpr std::string_view refused_no_consumer_key = "refused_no_consumer_key";
constexpr std::string_view refused_no_challenge = "refused_no_challenge";
constexpr std::string_view refused_bad_answer = "refused_bad_answer";

/// The most labels one secret carries, so that a row's metadata stays metadata.
constexpr std::size_t max_labels = 32;

/// The longest key a label has, which is a word and not a sentence.
constexpr std::size_t max_label_key = 64;

/// The longest value a label has, which says what the secret is and never what
/// it holds.
constexpr std::size_t max_label_value = 256;

/**
 * @brief Whether a label key is a word the vault groups on.
 *
 * The same alphabet as one segment of a name, because a label is what a person
 * types beside a path and reads in the same column: lower case letters, digits
 * and the three separators a service name uses.
 */
bool is_label_key(std::string_view key) {
    if (key.empty() || key.size() > max_label_key)
        return false;
    for (const auto c : key) {
        const auto lower = c >= 'a' && c <= 'z';
        const auto digit = c >= '0' && c <= '9';
        if (!lower && !digit && c != '_' && c != '-' && c != '.')
            return false;
    }
    return true;
}

/// Whether a label value is text a person can read, and nothing else.
bool is_label_value(std::string_view value) {
    if (value.empty() || value.size() > max_label_value)
        return false;
    for (const auto c : value) {
        const auto byte = static_cast<unsigned char>(c);
        if (byte < 0x20 || byte == 0x7f)
            return false;
    }
    return true;
}

/**
 * @brief The sentence a set of labels is refused with, or nothing when it holds.
 *
 * The vault is the boundary a label crosses, whichever caller sends it, so the
 * rule lives here and the gateway forwards the sentence rather than repeating
 * the rule.
 */
std::string labels_problem(const std::map<std::string, std::string>& labels) {
    if (labels.size() > max_labels) {
        return "A secret carries at most " + std::to_string(max_labels) + " labels";
    }
    for (const auto& [key, value] : labels) {
        if (!is_label_key(key)) {
            return "A label's key is 1 to " + std::to_string(max_label_key) +
                   " lower case letters, digits or _ . -, and nothing else";
        }
        if (!is_label_value(value)) {
            return "The label " + key + " needs 1 to " + std::to_string(max_label_value) +
                   " characters of text as its value";
        }
    }
    return {};
}

/// The labels as the row stores them: one JSON object, its keys in order.
std::string labels_to_json(const std::map<std::string, std::string>& labels) {
    boost::json::object object;
    for (const auto& [key, value] : labels) {
        object[key] = value;
    }
    return boost::json::serialize(object);
}

/**
 * @brief The labels a row stores, read back as pairs.
 *
 * A stored object the vault cannot read is a row that no longer matches the
 * column's own check, so it is refused rather than read as no labels: a secret
 * that silently loses its labels is worse than a read that says it cannot.
 */
std::map<std::string, std::string> labels_from_json(std::string_view text) {
    std::map<std::string, std::string> labels;
    if (text.empty())
        return labels;

    const auto parsed = boost::json::parse(text);
    if (!parsed.is_object()) {
        throw std::runtime_error("A secret's stored labels are not an object");
    }
    for (const auto& [key, value] : parsed.as_object()) {
        if (!value.is_string()) {
            throw std::runtime_error("A secret's stored label '" + std::string(key) +
                                     "' is not text");
        }
        labels.emplace(std::string(key), std::string(value.as_string()));
    }
    return labels;
}

}

custody_service::custody_service(const ores::database::context& ctx, security::key_material keys)
    : ctx_(ctx)
    , keys_(std::move(keys)) {}

std::string custody_service::public_key() const {
    return base64_converter::convert(keys_.transport_public_key);
}

std::string custody_service::row_context(const std::string& name,
                                         const std::string& owner,
                                         int key_version) const {
    return ctx_.tenant_id().to_string() + "|" + name + "|" + owner + "|" +
           std::to_string(key_version);
}

custody_result custody_service::write(const std::string& subject,
                                      const std::string& name,
                                      const std::string& owner,
                                      const std::string& sealed_to_vault) {
    custody_result answer{.name = name};

    if (name.empty() || owner.empty()) {
        answer.message = "A secret needs a name and an owner";
        return answer;
    }

    try {
        // The value the caller sent is sealed to this process, and only this
        // process can open it: a broker, a log or a trace holds the ciphertext.
        const std::string value = sealed_box::open(keys_.transport_private_key,
                                                   sealed_to_vault,
                                                   messaging::custody_context::write(name, owner));

        const auto version = keys_.current_version;
        const secret_sealer sealer(keys_.current_key());
        const auto sealed = sealer.seal(value, row_context(name, owner, version));

        repository::secret_repository repo;
        const auto existing = repo.read_latest_by_name(ctx_, name);
        domain::secret row;
        if (!existing.empty()) {
            // The labels a secret already carries outlive a new value: saying
            // what a key is and storing a new version of it are separate acts.
            row = existing.front();
        } else {
            boost::uuids::random_generator generate;
            row.id = generate();
            row.name = name;
            row.labels = labels_to_json({});
        }
        row.tenant_id = ctx_.tenant_id();
        row.owner = owner;
        row.sealed_value = sealed;
        row.key_version = version;
        row.modified_by = ctx_.actor();
        row.performed_by = ctx_.actor();
        repo.write(ctx_, row);

        record_use(subject, name, std::string(written), version);

        ORES_LOG_SEV(lg(), info) << "Wrote secret " << name << " at key version " << version;
        answer.success = true;
        answer.key_version = version;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Write of " << name << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::store_consumer(const std::string& name,
                                               const std::string& actor,
                                               const std::string& public_key) {
    custody_result answer;

    if (name.empty() || public_key.empty()) {
        answer.message = "A consumer needs a subject and a public key";
        return answer;
    }

    try {
        const auto raw = base64_converter::convert(public_key);
        if (raw.size() != sealed_box::KEY_LEN) {
            answer.message = "A consumer's public key is 32 bytes";
            return answer;
        }

        repository::consumer_repository consumers;
        const auto existing = consumers.read_latest_by_name(ctx_, name);

        domain::consumer row;
        if (!existing.empty()) {
            row = existing.front();
        } else {
            boost::uuids::random_generator generate;
            row.id = generate();
            row.name = name;
        }
        row.tenant_id = ctx_.tenant_id();
        row.actor = actor;
        row.public_key = public_key;
        row.is_enabled = true;
        row.modified_by = ctx_.actor();
        row.performed_by = ctx_.actor();
        consumers.write(ctx_, row);

        answer.success = true;
        answer.subject = name;
        ORES_LOG_SEV(lg(), info) << "Registered consumer " << name << " running as " << actor;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Registration of " << name << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::register_consumer(const std::string& subject,
                                                  const std::string& public_key) {
    // The row is about the caller, so both its name and the account it runs as
    // are the caller's own.
    return store_consumer(subject, ctx_.actor(), public_key);
}

custody_result custody_service::provision_consumer(const std::string& name,
                                                   const std::string& actor,
                                                   const std::string& public_key) {
    // The deployment states both, because the consumer it registers is not the
    // one asking: the unit does not exist yet.
    return store_consumer(name, actor, public_key);
}

custody_result custody_service::provision_secret(const std::string& subject,
                                                 const std::string& name,
                                                 const std::string& owner,
                                                 const std::string& value,
                                                 const std::map<std::string, std::string>& labels) {
    // The value is sealed to the vault and then opened by the write below, so
    // provisioning runs the same path the bus does instead of a parallel one
    // that would drift from it.
    const auto sealed = sealed_box::seal(
        keys_.transport_public_key, value, messaging::custody_context::write(name, owner));
    const auto answer = write(subject, name, owner, sealed);
    if (!answer.success || labels.empty()) {
        return answer;
    }

    // A deployment states what it stores, so the labels go on in the same act.
    // A set that the vault refuses is the whole provisioning of this secret
    // failing, because a run that stored it unlabelled would not have done what
    // the document asked.
    const auto labeling = set_labels(subject, name, labels);
    return labeling.success ? answer : labeling;
}

custody_result custody_service::describe(const std::string& name) const {
    custody_result answer{.name = name};

    repository::secret_repository repo;
    const auto rows = repo.read_latest_by_name(ctx_, name);
    if (rows.empty()) {
        answer.message = "No such secret in this tenant";
        return answer;
    }

    const auto& row = rows.front();
    answer.success = true;
    answer.owner = row.owner;
    answer.key_version = row.key_version;
    answer.written_at = row.recorded_at;
    answer.labels = labels_from_json(row.labels);
    return answer;
}

custody_result
custody_service::browse(const std::string& path, std::int32_t offset, std::int32_t limit) const {
    custody_result answer;

    try {
        repository::secret_browse_repository repo;
        for (const auto& folder : repo.read_child_folders(ctx_, path)) {
            answer.folders.push_back(
                browsed_folder{.path = folder.path, .secrets = folder.secrets});
        }

        for (const auto& row : repo.read_secrets_at(ctx_, path, offset, limit)) {
            browsed_secret secret{.id = row.id,
                                  .name = row.name,
                                  .owner = row.owner,
                                  .description = row.description,
                                  .key_version = row.key_version,
                                  .modified_by = row.modified_by,
                                  .written_at = row.written_at};
            // A level answers the rows it can read: one row whose stored labels
            // are not text is reported and left out, because a level nobody can
            // list hides the secrets beside it too.
            try {
                secret.labels = labels_from_json(row.labels);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), error) << "Leaving " << row.name << " out of the listing of "
                                          << path << ": " << e.what();
                continue;
            }
            answer.secrets.push_back(std::move(secret));
        }
        answer.total = repo.count_secrets_at(ctx_, path);
        answer.success = true;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Browse of " << path << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::set_labels(const std::string& subject,
                                           const std::string& name,
                                           const std::map<std::string, std::string>& labels) {
    custody_result answer{.name = name};

    if (const auto problem = labels_problem(labels); !problem.empty()) {
        answer.message = problem;
        return answer;
    }

    repository::secret_repository repo;
    const auto rows = repo.read_latest_by_name(ctx_, name);
    if (rows.empty()) {
        record_use(subject, name, std::string(refused_unknown_secret), 0);
        answer.message = "No such secret in this tenant";
        return answer;
    }

    try {
        // The row is written back as it stands with one member changed, so the
        // value stays sealed under the version that sealed it and no plaintext
        // is opened to label it.
        auto row = rows.front();
        row.labels = labels_to_json(labels);
        row.modified_by = ctx_.actor();
        row.performed_by = ctx_.actor();
        repo.write(ctx_, row);

        // The act opened nothing, so the record states no key version: the
        // version is what a value was opened under, and labelling reads none.
        record_use(subject, name, std::string(labeled), 0);

        ORES_LOG_SEV(lg(), info) << "Labelled secret " << name << " with " << labels.size()
                                 << " labels";
        answer.success = true;
        answer.key_version = row.key_version;
        answer.labels = labels;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Labelling of " << name << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::resolve(const std::string& subject,
                                        const std::string& name,
                                        bool may_resolve_any) {
    custody_result answer{.name = name};

    repository::secret_repository repo;
    const auto rows = repo.read_latest_by_name(ctx_, name);
    if (rows.empty()) {
        record_use(subject, name, std::string(refused_unknown_secret), 0);
        answer.message = "No such secret in this tenant";
        return answer;
    }

    const auto& row = rows.front();
    // A consumer resolves the secret it owns: the owner is the consumer's own
    // name, the actor its token carries, so a person can name the service a
    // secret is for without knowing which process of it answers today. A caller
    // whose handler checked vault::secrets:resolve may resolve any secret of its
    // tenant, which is how the gateway asks for a person: the value is the
    // tenant's and the permission is the person's. The key still comes from the
    // row the subject names.
    if (!may_resolve_any && row.owner != ctx_.actor()) {
        record_use(subject, name, std::string(refused_not_owner), row.key_version);
        answer.message = "This secret belongs to another consumer";
        return answer;
    }

    repository::consumer_repository consumers;
    const auto consumer_rows = consumers.read_latest_by_name(ctx_, subject);
    if (consumer_rows.empty() || !consumer_rows.front().is_enabled) {
        record_use(subject, name, std::string(refused_no_consumer_key), row.key_version);
        answer.message = "The consumer that asked has no registered key, or is disabled";
        return answer;
    }

    try {
        const secret_sealer sealer(keys_.key_of(row.key_version));
        const std::string value =
            sealer.open(row.sealed_value, row_context(row.name, row.owner, row.key_version));

        const auto delivered = base64_converter::convert(consumer_rows.front().public_key);
        answer.sealed_value =
            sealed_box::seal(std::vector<unsigned char>(delivered.begin(), delivered.end()),
                             value,
                             messaging::custody_context::delivery(subject, name, row.key_version));
        answer.key_version = row.key_version;
        answer.subject = subject;
        answer.success = true;

        record_use(subject, name, std::string(resolved), row.key_version);
        ORES_LOG_SEV(lg(), info) << "Resolved " << name << " to " << subject << " at version "
                                 << row.key_version;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Resolve of " << name << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::remove(const std::string& subject, const std::string& name) {
    custody_result answer{.name = name};

    repository::secret_repository repo;
    const auto rows = repo.read_latest_by_name(ctx_, name);
    if (rows.empty()) {
        record_use(subject, name, std::string(refused_unknown_secret), 0);
        answer.message = "No such secret in this tenant";
        return answer;
    }

    try {
        repo.remove(ctx_, boost::uuids::to_string(rows.front().id));
        record_use(subject, name, std::string(removed), 0);
        answer.success = true;
        ORES_LOG_SEV(lg(), info) << "Removed secret " << name;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Delete of " << name << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::rotate(const std::string& subject) {
    custody_result answer;
    const auto version = keys_.current_version;
    answer.key_version = version;

    repository::secret_repository repo;
    secret_sealer current(keys_.current_key());

    try {
        for (const auto& row : repo.read_latest(ctx_)) {
            if (row.key_version == version) {
                continue;
            }

            const secret_sealer previous(keys_.key_of(row.key_version));
            const std::string value =
                previous.open(row.sealed_value, row_context(row.name, row.owner, row.key_version));
            const auto sealed = current.seal(value, row_context(row.name, row.owner, version));

            domain::secret resealed = row;
            resealed.tenant_id = ctx_.tenant_id();
            resealed.sealed_value = sealed;
            resealed.key_version = version;
            resealed.modified_by = ctx_.actor();
            resealed.performed_by = ctx_.actor();
            repo.write(ctx_, resealed);

            record_use(subject, row.name, std::string(rotated), version);
            ++answer.rotated;
            ORES_LOG_SEV(lg(), info) << "Re-wrapped " << row.name << " from version "
                                     << row.key_version << " to " << version;
        }

        answer.success = true;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Rotation failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::issue_challenge(security::challenge_registry& registry,
                                                const std::string& consumer) {
    custody_result answer;

    if (consumer.empty()) {
        answer.message = "A challenge needs a consumer";
        return answer;
    }

    try {
        repository::consumer_repository consumers;
        const auto rows = consumers.read_latest_by_name(ctx_, consumer);
        if (rows.empty() || !rows.front().is_enabled) {
            answer.message = "The vault holds no enabled consumer by that name";
            return answer;
        }

        boost::uuids::random_generator generate;
        const auto challenge_id = boost::uuids::to_string(generate());

        // Two generated uuids carry the 256 bits a nonce needs, and neither the
        // clock nor a counter is involved.
        const auto first = generate();
        const auto second = generate();
        std::string nonce_text(reinterpret_cast<const char*>(&first.data[0]), first.size());
        nonce_text.append(reinterpret_cast<const char*>(&second.data[0]), second.size());

        const auto raw = base64_converter::convert(rows.front().public_key);
        answer.sealed_value =
            sealed_box::seal(std::vector<unsigned char>(raw.begin(), raw.end()),
                             nonce_text,
                             messaging::custody_context::challenge(consumer, challenge_id));

        if (!registry.issue(challenge_id, consumer, nonce_text)) {
            answer.message = "The vault holds as many challenges as it will issue at once";
            return answer;
        }
        answer.challenge_id = challenge_id;
        answer.success = true;
        ORES_LOG_SEV(lg(), info) << "Issued a challenge to " << consumer;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Challenge to " << consumer << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

custody_result custody_service::redeem_credential(security::challenge_registry& registry,
                                                  const std::string& consumer,
                                                  const std::string& challenge_id,
                                                  const std::string& name,
                                                  const std::string& sealed_answer) {
    custody_result answer{.name = name};

    try {
        // The challenge is retired before anything is answered, so a wrong answer
        // costs the caller a fresh exchange rather than another guess.
        const auto issued = registry.redeem(challenge_id, consumer);
        if (!issued) {
            record_use(consumer, name, std::string(refused_no_challenge), 0);
            answer.message = "The challenge is unknown, spent or belongs to another consumer";
            return answer;
        }

        const std::string opened =
            sealed_box::open(keys_.transport_private_key,
                             sealed_answer,
                             messaging::custody_context::credential(consumer, challenge_id, name));
        if (opened != *issued) {
            record_use(consumer, name, std::string(refused_bad_answer), 0);
            answer.message = "The answer does not open the challenge it names";
            return answer;
        }

        repository::consumer_repository consumers;
        const auto consumer_rows = consumers.read_latest_by_name(ctx_, consumer);
        if (consumer_rows.empty() || !consumer_rows.front().is_enabled) {
            record_use(consumer, name, std::string(refused_no_consumer_key), 0);
            answer.message = "The consumer that proved itself holds no registered key";
            return answer;
        }

        repository::secret_repository repo;
        const auto rows = repo.read_latest_by_name(ctx_, name);
        if (rows.empty()) {
            record_use(consumer, name, std::string(refused_unknown_secret), 0);
            answer.message = "No such secret in this tenant";
            return answer;
        }

        const auto& row = rows.front();
        if (row.owner != consumer_rows.front().actor) {
            record_use(consumer, name, std::string(refused_not_owner), row.key_version);
            answer.message = "This secret belongs to another consumer";
            return answer;
        }

        const secret_sealer sealer(keys_.key_of(row.key_version));
        const std::string value =
            sealer.open(row.sealed_value, row_context(row.name, row.owner, row.key_version));

        const auto delivered = base64_converter::convert(consumer_rows.front().public_key);
        answer.sealed_value =
            sealed_box::seal(std::vector<unsigned char>(delivered.begin(), delivered.end()),
                             value,
                             messaging::custody_context::delivery(consumer, name, row.key_version));
        answer.key_version = row.key_version;
        answer.subject = consumer;
        answer.success = true;

        record_use(consumer, name, std::string(resolved), row.key_version);
        ORES_LOG_SEV(lg(), info) << "Introduced " << consumer << " with " << name << " at version "
                                 << row.key_version;
        return answer;
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "The introduction of " << consumer << " failed: " << e.what();
        answer.message = e.what();
        return answer;
    }
}

void custody_service::record_use(const std::string& subject,
                                 const std::string& name,
                                 const std::string& outcome,
                                 std::int32_t key_version) const {
    repository::secret_use_repository repo;

    domain::secret_use use;
    boost::uuids::random_generator generate;
    use.tenant_id = ctx_.tenant_id();
    use.id = generate();
    use.name = name;
    use.subject = subject;
    use.outcome = outcome;
    use.key_version = key_version;
    use.used_at = std::chrono::system_clock::now();

    try {
        repo.write(ctx_, use);
    } catch (const std::exception& e) {
        // An act that cannot be recorded is an act that did not happen: the
        // caller hears about it rather than receiving a value nobody logged.
        ORES_LOG_SEV(lg(), error) << "Could not record the use of " << name << ": " << e.what();
        throw;
    }
}

}
