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
#include "ores.synthetic.service/app/application.hpp"
#include "../derived_fx_vol_adapter.hpp"
#include "../derived_ir_projection_handler.hpp"
#include "../derived_ir_vol_adapter.hpp"
#include "../feed_kind_registry.hpp"
#include "../feed_node_journal.hpp"
#include "../fixing_inputs.hpp"
#include "../generator_fleet.hpp"
#include "../generator_runner.hpp"
#include "../inputs_awaited.hpp"
#include "../latent_market_handler.hpp"
#include "../latent_series_writer.hpp"
#include "../registrar.hpp"
#include "../simulated_source_handler.hpp"
#include "../simulator_adapter.hpp"
#include "../simulator_offers.hpp"
#include "../source_control.hpp"
#include "ores.analytics.quant/math/rng_stream.hpp"
#include "ores.database/service/context_factory.hpp"
#include "ores.database/service/tenant_context.hpp"
#include "ores.eventing.api/service/event_bus.hpp"
#include "ores.eventing.core/service/postgres_event_source.hpp"
#include "ores.iam.client/client/service_token_provider.hpp"
#include "ores.marketdata.api/domain/market_series.hpp"
#include "ores.marketdata.api/domain/tick_subjects.hpp"
#include "ores.marketdata.client/market_data_client.hpp"
#include "ores.nats/domain/wire_codec.hpp"
#include "ores.nats/service/client.hpp"
#include "ores.nats/service/nats_client.hpp"
#include "ores.nats/service/retry.hpp"
#include "ores.platform/concurrency/stoppable_thread.hpp"
#include "ores.service/service/domain_service_runner.hpp"
#include "ores.service/service/heartbeat_publisher.hpp"
#include "ores.synthetic.api/domain/step_subjects.hpp"
#include "ores.synthetic.api/feeds/feed_factory.hpp"
#include "ores.synthetic.api/feeds/fx_spot_feed.hpp"
#include "ores.synthetic.api/feeds/fx_vol_surface_feed.hpp"
#include "ores.synthetic.api/feeds/ir_curve_template_resolver.hpp"
#include "ores.synthetic.core/messaging/registrar.hpp"
#include "ores.synthetic.core/repository/ir_curve_generation_config_repository.hpp"
#include "ores.synthetic.core/repository/stopped_feed_node_repository.hpp"
#include "ores.synthetic.service/app/application_exception.hpp"
#include "ores.synthetic.service/messaging/event_registrar.hpp"
#include "ores.telemetry.core/messaging/logs_protocol.hpp"
#include "ores.utility/version/version.hpp"
#include <boost/asio/any_io_executor.hpp>
#include <boost/asio/awaitable.hpp>
#include <boost/asio/co_spawn.hpp>
#include <boost/asio/detached.hpp>
#include <boost/uuid/string_generator.hpp>
#include <boost/uuid/uuid_io.hpp>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <format>
#include <functional>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <span>
#include <thread>
#include <utility>
#include <vector>

namespace ores::synthetic::service::app {

using namespace ores::logging;
namespace ev = ores::eventing;
namespace feed = ores::synthetic::feed;

namespace {
constexpr std::string_view service_name = "ores.synthetic.service";
constexpr std::string_view service_version = ORES_VERSION;
/// The session the catalogue files the platform's own derived sources under.
constexpr std::string_view derived_session_code = "derived-local";
} // namespace

// Named, and outside the anonymous namespace, because application::run() is a
// coroutine and its frame holds the fleet: a type with no linkage in the frame
// is what gcc refuses under -Wsubobject-linkage.
namespace detail {

/**
 * @brief Asks a runner's last demand again, with backoff, while one of its generators waits for
 * reference data that a later provisioning step writes, such as the dates of a calendar.
 *
 * The runner says when a generator begins to wait, and the retry runs on the service's executor.
 * A retry that finds nothing waiting ends, so a source an operator stops is not started again.
 */
class input_wait final : public std::enable_shared_from_this<input_wait> {
public:
    input_wait(boost::asio::any_io_executor executor, generator_runner& runner, std::string source)
        : executor_(std::move(executor))
        , runner_(&runner)
        , operation_("The start of the generators of " + source +
                     " that wait for their reference data") {}

    /** Starts the retry, unless one runs already. Safe from any thread. */
    void begin() {
        if (retrying_.exchange(true))
            return;
        boost::asio::co_spawn(
            executor_,
            [self = shared_from_this()] { return self->retry(); },
            boost::asio::detached);
    }

    /** Called before the runner goes, so a pending retry finds nothing to ask. */
    void end() {
        const std::lock_guard lock(mu_);
        runner_ = nullptr;
    }

private:
    boost::asio::awaitable<void> retry() {
        using namespace std::chrono_literals;
        co_await ores::nats::service::retry_with_backoff(
            [this]() -> boost::asio::awaitable<void> {
                attempt();
                co_return;
            },
            operation_,
            2s,
            60s,
            -1,
            ores::logging::info);
        retrying_.store(false);
        // A wait that began while the last attempt ended would otherwise go unseen.
        if (waiting())
            begin();
    }

    void attempt() {
        const std::lock_guard lock(mu_);
        if (runner_ == nullptr || !runner_->awaits_inputs())
            return;
        runner_->reapply();
        if (runner_->awaits_inputs())
            throw inputs_awaited("a generator still waits for its reference data");
    }

    bool waiting() {
        const std::lock_guard lock(mu_);
        return runner_ != nullptr && runner_->awaits_inputs();
    }

    boost::asio::any_io_executor executor_;
    std::mutex mu_;
    generator_runner* runner_;
    std::string operation_;
    std::atomic<bool> retrying_{false};
};

// An adapter serves one source of the catalogue. Its id is the name of the source, and the provider
// of the source is the one whose notation its ticks use.
struct simulated_adapter final {
    std::string name;
    std::string provider_code;
    std::unique_ptr<generator_runner> runner;
    /// The runner's place in the generator fleet. Declared after the runner, so it ends first.
    generator_fleet::attachment held;
    std::unique_ptr<simulator_adapter> adapter;
    std::shared_ptr<input_wait> wait;
    /// An operator stopped it, so it is built but not running.
    bool stopped = false;
    /// Held while the adapter re-applies its demand and while an operator stops or starts it,
    /// so the two never run beside each other. Taken before the lock of the fleet.
    std::shared_ptr<std::mutex> busy = std::make_shared<std::mutex>();
};

// The simulator serves each source of the catalogue whose kind is simulated, one adapter for each.
// The simulator is the implementation of that kind, so it is the one place that reads the kind.
// The catalogue belongs to marketdata, so the sources come through its client.
std::vector<simulated_adapter>
make_adapters(const std::vector<ores::marketdata::domain::feed>& sources,
              const ores::database::context& db_ctx,
              ores::nats::service::client& nats,
              generator_fleet& generators,
              const feed_kind_registry& registry,
              const ores::synthetic::feed::feed_build_context& build,
              const std::shared_ptr<ores::synthetic::feed::fault_state>& faults,
              const node_halted_fn& node_halted,
              const fixing_offer_inputs* fixings) {
    std::vector<simulated_adapter> out;
    for (const auto& source : sources) {
        if (source.session_code != "synthetic-local")
            continue;
        simulated_adapter one;
        one.name = source.name;
        one.provider_code = source.publisher_code;
        one.runner = std::make_unique<generator_runner>(
            [&registry,
             &build,
             ctx = db_ctx,
             faults,
             surfaces = &generators.surfaces(),
             swaption_surfaces = &generators.swaption_surfaces(),
             cap_floor_surfaces = &generators.cap_floor_surfaces(),
             name = source.name,
             provider = source.publisher_code,
             node_halted,
             fixings] {
                return system_generator_offers(registry,
                                               ctx,
                                               build,
                                               name,
                                               provider,
                                               faults,
                                               surfaces,
                                               node_halted,
                                               fixings,
                                               swaption_surfaces,
                                               cap_floor_surfaces);
            },
            &generators.running_names());
        one.runner->set_journal(build.journal, source.name);
        one.adapter = std::make_unique<simulator_adapter>(nats,
                                                          *one.runner,
                                                          source.name,
                                                          source.publisher_code,
                                                          simulator_adapter_timing{},
                                                          faults);
        out.push_back(std::move(one));
    }
    return out;
}

/// The derived sources of the simulator: one adapter for every feed of the derived session, of
/// the derivation its items name.
struct derived_fleet final {
    std::vector<std::unique_ptr<ores::synthetic::service::derived_fx_vol_adapter>> fx;
    std::vector<std::unique_ptr<ores::synthetic::service::derived_ir_vol_adapter>> ir;
    /// The derived feeds this run has read, so a catalogue read again serves only what is new.
    std::set<boost::uuids::uuid> attempted;
    /// Guards the two lists, which the worker fills and the graph's read walks.
    mutable std::mutex mu;
};

/// What the simulator knows of the nodes an operator stopped, and of those their stops starve.
struct node_stops final {
    mutable std::mutex mu;
    std::set<std::string> stopped;
    std::set<std::string> halted;
};

// The adapters of the simulator, started once marketdata answers. The services of an installation
// start in no fixed order, so the simulator asks again until the catalogue is readable. An
// operator stops and starts one through the source control; a source stopped before the service
// started is built but left stopped.
class adapter_fleet final : public ores::synthetic::service::source_control {
private:
    static auto& lg() {
        static auto instance =
            ores::logging::make_logger("ores.synthetic.service.app.adapter_fleet");
        return instance;
    }

public:
    adapter_fleet(ores::nats::service::client& nats,
                  ores::nats::service::nats_client& svc_nats,
                  const ores::database::context& db_ctx,
                  generator_fleet& generators,
                  const feed_kind_registry& registry,
                  const ores::synthetic::feed::feed_build_context& build,
                  std::shared_ptr<ores::synthetic::feed::fault_state> faults,
                  std::shared_ptr<feed_node_journal> journal,
                  boost::asio::any_io_executor executor)
        : nats_(nats)
        , svc_nats_(svc_nats)
        , db_ctx_(db_ctx)
        , generators_(generators)
        , registry_(registry)
        , build_(build)
        , faults_(std::move(faults))
        , journal_(std::move(journal))
        , executor_(std::move(executor))
        , worker_([this](ores::platform::concurrency::stop_token stop) { run(stop); }) {}

    ~adapter_fleet() override {
        for (auto& one : derived_.ir)
            one->stop();
        worker_.request_stop();
        if (worker_.joinable())
            worker_.join();
        for (auto& one : derived_.fx)
            one->stop();
        release_adapters();
    }

    adapter_fleet(const adapter_fleet&) = delete;
    adapter_fleet& operator=(const adapter_fleet&) = delete;

    [[nodiscard]] std::vector<ores::synthetic::messaging::simulated_source>
    sources() const override {
        const std::lock_guard lock(mu_);
        std::vector<ores::synthetic::messaging::simulated_source> out;
        out.reserve(adapters_.size());
        for (const auto& one : adapters_) {
            const auto holds =
                one.runner->running_count_of(ores::synthetic::feed::fx_vol_surface_feed_kind) +
                one.runner->running_count_of(
                    ores::synthetic::feed::swaption_vol_surface_feed_kind) +
                one.runner->running_count_of(
                    ores::synthetic::feed::cap_floor_vol_surface_feed_kind);
            auto effect = generators_.surfaces().effect_of_releasing(one.name);
            const auto swaptions = generators_.swaption_surfaces().effect_of_releasing(one.name);
            const auto caps = generators_.cap_floor_surfaces().effect_of_releasing(one.name);
            effect.held += swaptions.held + caps.held;
            effect.only_here += swaptions.only_here + caps.only_here;
            out.push_back({.source_name = one.name,
                           .provider_code = one.provider_code,
                           .stopped = one.stopped,
                           .served_feeds = static_cast<int>(one.runner->running_count() - holds),
                           .held_surfaces = static_cast<int>(effect.held),
                           .surfaces_only_held_here = static_cast<int>(effect.only_here)});
        }
        std::ranges::sort(out, {}, &ores::synthetic::messaging::simulated_source::source_name);
        return out;
    }

    bool stop(const std::string& source_name) override {
        const auto whole = build_graph();
        const auto before = with_states(whole);
        const auto done = stop_source(source_name);
        if (done)
            seal_and_ask_for_a_reapply(whole);
        journal_->say_changes(before, with_states(whole));
        return done;
    }

    bool start(const std::string& source_name) override {
        const auto whole = build_graph();
        const auto before = with_states(whole);
        const auto done = start_source(source_name);
        if (done)
            seal_and_ask_for_a_reapply(whole);
        journal_->say_changes(before, with_states(whole));
        return done;
    }

    bool stop_source(const std::string& source_name) {
        const auto busy = busy_of(source_name);
        if (!busy)
            return false;
        const std::lock_guard working(*busy);
        const std::lock_guard lock(mu_);
        auto* one = find(source_name);
        if (one == nullptr)
            return false;
        if (!one->stopped) {
            one->adapter->stop();
            one->runner->stop_all();
            one->stopped = true;
            ORES_LOG_SEV(lg(), info) << "Simulated source " << source_name << " stopped";
        }
        return true;
    }

    bool start_source(const std::string& source_name) {
        const auto busy = busy_of(source_name);
        if (!busy)
            return false;
        const std::lock_guard working(*busy);
        const std::lock_guard lock(mu_);
        auto* one = find(source_name);
        if (one == nullptr)
            return false;
        if (one->stopped) {
            one->adapter->start();
            one->stopped = false;
            ORES_LOG_SEV(lg(), info) << "Simulated source " << source_name << " started";
        }
        return true;
    }

    [[nodiscard]] std::optional<feed_node> node(const std::string& name) const override {
        const auto found = graph_node(build_graph(), name);
        if (!found)
            return std::nullopt;
        return feed_node{.name = found->name,
                         .kind = found->kind,
                         .provider_code = found->provider_code,
                         .stopped = node_stopped(found->name)};
    }

    bool stop_node(const std::string& name) override {
        return change_node(name, true);
    }

    bool start_node(const std::string& name) override {
        return change_node(name, false);
    }

    [[nodiscard]] feed_graph graph(const std::string& around_node) const override {
        auto whole = with_states(build_graph());
        return around_node.empty() ? whole : around(whole, around_node);
    }

    [[nodiscard]] std::vector<latent_node> latent_nodes() const override {
        const auto sys_ctx = ores::database::service::tenant_context::with_system_tenant(db_ctx_);
        const auto targets = registry_.targets(sys_ctx);
        return latent_nodes_of(targets, with_states(build_graph(targets, derived_sources())));
    }

    [[nodiscard]] std::string node_of_series(const std::string& uri,
                                             const std::string& provider_code) const override {
        const auto derived = derived_sources();
        return ores::synthetic::service::node_of_series(
            build_graph(derived), derived, uri, provider_code);
    }

    // How a currency's derived swaption surface was projected, from the source that quotes it.
    // The lock is held to list the sources and not while one reads its history; a source is never
    // dropped, so the list outlives the lock.
    [[nodiscard]] std::expected<ores::synthetic::feed::derived_ir_explanation, std::string>
    explain_derived_ir(const std::string& ccy,
                       std::optional<std::chrono::year_month_day> as_of) const {
        std::vector<ores::synthetic::service::derived_ir_vol_adapter*> sources;
        {
            const std::lock_guard lock(derived_.mu);
            for (const auto& one : derived_.ir)
                sources.push_back(one.get());
        }
        std::optional<std::string> why;
        for (auto* source : sources) {
            if (!source->quotes(ccy))
                continue;
            auto found = source->explain(ccy, as_of);
            if (found)
                return found;
            if (!why)
                why = found.error();
        }
        return std::unexpected(
            why.value_or(std::format("no derived interest rate source quotes {}", ccy)));
    }

private:
    // A stop or a start of one node. The graph is read once: its nodes and edges do not change
    // with a stop, only their states, and a read costs seconds on a loaded machine.
    bool change_node(const std::string& name, bool stopped) {
        const auto whole = build_graph();
        const auto before = with_states(whole);
        const auto done = set_node(whole, name, stopped);
        journal_->say_changes(before, with_states(whole));
        return done;
    }

    // The graph with the state of each node, as the stops and the diagnostics stand now.
    [[nodiscard]] feed_graph with_states(feed_graph whole) const {
        std::set<std::string> stopped;
        {
            const std::lock_guard lock(nodes_.mu);
            stopped = nodes_.stopped;
        }
        {
            const std::lock_guard lock(mu_);
            for (const auto& one : adapters_)
                if (one.stopped)
                    stopped.insert(one.name);
        }
        auto diagnostics = journal_->diagnostics();
        diagnostics.merge(derived_diagnostics());
        derive_states(whole, stopped, diagnostics, stop_reasons());
        return whole;
    }

    // The graph of the system collections' feeds and the sources the service serves, without
    // states.
    [[nodiscard]] feed_graph build_graph() const {
        return build_graph(derived_sources());
    }

    // The same graph, over derived sources the caller has read, so that one read of them
    // serves the graph and what the caller does with them.
    [[nodiscard]] feed_graph build_graph(const std::vector<derived_graph_source>& derived) const {
        const auto sys_ctx = ores::database::service::tenant_context::with_system_tenant(db_ctx_);
        return build_graph(registry_.targets(sys_ctx), derived);
    }

    // The same graph, over feeds the caller has read.
    [[nodiscard]] feed_graph build_graph(const std::vector<feed_start_target>& targets,
                                         const std::vector<derived_graph_source>& derived) const {
        std::vector<graph_source> served;
        {
            const std::lock_guard lock(mu_);
            for (const auto& one : adapters_)
                served.push_back({.name = one.name, .provider_code = one.provider_code});
        }
        return build_feed_graph(targets, served, derived);
    }

    // The derived sources as the graph reads them. The lock is held to copy what each source
    // last read, and not while the curves are read from the database.
    [[nodiscard]] std::vector<derived_graph_source> derived_sources() const {
        namespace repo = ores::synthetic::repository;
        std::vector<derived_graph_source> out;
        std::vector<derived_ir_reading> readings;
        {
            const std::lock_guard lock(derived_.mu);
            for (const auto& one : derived_.fx)
                out.push_back(derived_fx_graph_source(one->source_name(), one->provider_code()));
            for (const auto& one : derived_.ir) {
                auto inputs = one->inputs();
                readings.push_back({.name = one->source_name(),
                                    .provider_code = one->provider_code(),
                                    .terms = std::move(inputs.terms),
                                    .waiting = std::move(inputs.waiting)});
            }
        }
        if (readings.empty())
            return out;
        const auto curves = repo::ir_curve_generation_config_repository{}.read_latest(db_ctx_);
        for (const auto& reading : readings)
            out.push_back(derived_ir_graph_source(reading, curves));
        return out;
    }

    // What stops each derived source from serving, by its name.
    [[nodiscard]] std::map<std::string, std::string> derived_diagnostics() const {
        std::map<std::string, std::string> out;
        const std::lock_guard lock(derived_.mu);
        const auto say = [&out](const auto& one) {
            if (auto why = one->diagnostic(); !why.empty())
                out.emplace(one->source_name(), std::move(why));
        };
        for (const auto& one : derived_.fx)
            say(one);
        for (const auto& one : derived_.ir)
            say(one);
        return out;
    }

    [[nodiscard]] static std::optional<ores::synthetic::messaging::feed_graph_node>
    graph_node(const feed_graph& whole, const std::string& name) {
        const auto found = std::ranges::find(
            whole.nodes, name, &ores::synthetic::messaging::feed_graph_node::name);
        if (found == whole.nodes.end() || found->kind == node_kind::source)
            return std::nullopt;
        return *found;
    }

    bool set_node(const feed_graph& whole, const std::string& name, bool stopped) {
        const auto found = graph_node(whole, name);
        // A derived source and a stored series are no feed of the simulator, so a stop of one
        // would be recorded and would stop nothing.
        if (!found || found->kind == node_kind::derived || found->kind == node_kind::stored)
            return false;
        {
            const std::lock_guard lock(nodes_.mu);
            if (stopped)
                nodes_.stopped.insert(name);
            else
                nodes_.stopped.erase(name);
        }
        // The halts land now, so the node states nothing from its next tick. The adapters
        // re-apply their demand on the worker: it takes them minutes on a loaded machine, and
        // the operator's request must answer before the web server gives up on it.
        seal_and_ask_for_a_reapply(whole);
        ORES_LOG_SEV(lg(), info) << "Feed node " << name << " (" << found->kind << ")"
                                 << (stopped ? " stopped" : " started");
        return true;
    }

    // The offers withhold every node the operators' stops leave not running, the stopped nodes
    // and every node they starve, so a surface whose curve stopped stops too rather than run on
    // the curve's last value. A diagnostic halts nothing: a surface withheld for failing would
    // never run again to clear it. Every running adapter then re-applies its demand, so the halts
    // land at once and lift at once.
    void halt_what_the_stops_starve() {
        seal_the_halts(build_graph());
        reapply_adapters();
    }

    // Works out the halted nodes and gives them to the generators.
    // One caller at a time: a request thread and the worker both seal, and the set a later
    // caller derives must be the one that stays.
    void seal_the_halts(feed_graph whole) {
        const std::lock_guard sealing(halts_mu_);
        std::set<std::string> stopped;
        {
            const std::lock_guard lock(nodes_.mu);
            stopped = nodes_.stopped;
        }
        {
            const std::lock_guard lock(mu_);
            for (const auto& one : adapters_)
                if (one.stopped)
                    stopped.insert(one.name);
        }
        derive_states(whole, stopped);
        std::set<std::string> halted;
        for (const auto& n : whole.nodes)
            if (n.state != node_state::running)
                halted.insert(n.name);
        {
            const std::lock_guard lock(nodes_.mu);
            nodes_.halted = halted;
        }
        // A feed reads the set on every tick, so a node a stop starves states nothing from
        // that moment rather than publishing the last value its input left on the board.
        generators_.set_halted(std::move(halted));
    }

    // The halts land at once; the worker re-applies the demand of the adapters within a second.
    void seal_and_ask_for_a_reapply(const feed_graph& whole) {
        seal_the_halts(whole);
        reapply_due_.store(true);
    }

    [[nodiscard]] std::shared_ptr<std::mutex> busy_of(const std::string& name) const {
        const std::lock_guard lock(mu_);
        const auto found = std::ranges::find(adapters_, name, &simulated_adapter::name);
        return found == adapters_.end() ? nullptr : found->busy;
    }

    // Each running adapter applies its last demand against the offers as they are now. Only the
    // worker calls this, and only the worker adds or removes an adapter, so a runner found here
    // lives until the call returns. A re-apply takes many seconds on a loaded machine: it holds
    // the adapter's own lock, and the lock of the fleet only to find the adapter, so a read of
    // the graph never waits for it.
    void reapply_adapters() {
        std::vector<std::string> names;
        {
            const std::lock_guard lock(mu_);
            for (const auto& one : adapters_)
                names.push_back(one.name);
        }
        for (const auto& name : names) {
            const auto busy = busy_of(name);
            if (!busy)
                continue;
            const std::lock_guard working(*busy);
            generator_runner* runner = nullptr;
            {
                const std::lock_guard lock(mu_);
                const auto* one = find(name);
                if (one != nullptr && !one->stopped)
                    runner = one->runner.get();
            }
            if (runner != nullptr)
                runner->reapply();
        }
    }

    // Stopped is what an operator stopped; halted is that and every node it starves, which the
    // offers withhold.
    [[nodiscard]] bool node_stopped(const std::string& name) const {
        const std::lock_guard lock(nodes_.mu);
        return nodes_.stopped.contains(name);
    }

    [[nodiscard]] bool node_halted(const std::string& name) const {
        const std::lock_guard lock(nodes_.mu);
        return nodes_.halted.contains(name);
    }

    simulated_adapter* find(const std::string& source_name) {
        const auto found = std::ranges::find(adapters_, source_name, &simulated_adapter::name);
        return found == adapters_.end() ? nullptr : &*found;
    }

    // Who stopped each stopped node and why, as its stored row says.
    std::map<std::string, std::string> stop_reasons() const {
        std::map<std::string, std::string> out;
        const auto sys_ctx = ores::database::service::tenant_context::with_system_tenant(db_ctx_);
        for (const auto& row :
             ores::synthetic::repository::stopped_feed_node_repository().read_latest(sys_ctx))
            out.emplace(row.node_name,
                        "Stopped by " + row.modified_by + " (" + row.change_reason_code + ")" +
                            (row.change_commentary.empty() ? std::string(".") :
                                                             ": " + row.change_commentary));
        return out;
    }

    // The nodes an operator stopped, which stay stopped across a restart: the sources, or the
    // others.
    std::set<std::string> stopped_rows(bool sources) const {
        std::set<std::string> out;
        const auto sys_ctx = ores::database::service::tenant_context::with_system_tenant(db_ctx_);
        for (const auto& row :
             ores::synthetic::repository::stopped_feed_node_repository().read_latest(sys_ctx))
            if ((row.kind == node_kind::source) == sources)
                out.insert(row.node_name);
        return out;
    }

    /**
     * @brief Stops every adapter the fleet keeps and gives its runner back.
     *
     * A start that threw after it kept its adapters leaves them served, so the start that
     * follows releases them before it builds its own.
     */
    void release_adapters() {
        std::vector<simulated_adapter> kept;
        {
            const std::lock_guard lock(mu_);
            kept = std::exchange(adapters_, {});
        }
        for (auto& one : kept) {
            one.wait->end();
            one.held.release();
            try {
                one.adapter->stop();
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "An adapter did not stop cleanly: " << e.what();
            }
            // The runner stops whatever the adapter's stop did, so no generator outlives it.
            try {
                one.runner->stop_all();
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn) << "A runner did not stop cleanly: " << e.what();
            }
        }
    }

    // Builds and starts every adapter before any is kept, so a failed start leaves none running.
    // A source an operator stopped is built and kept, but not started.
    void start_all(const std::vector<ores::marketdata::domain::feed>& sources) {
        release_adapters();
        // The simulated fixing publisher reads each pair's cut and the days the market holds.
        fixing_inputs_ = read_fixing_offer_inputs(db_ctx_, svc_nats_);
        {
            const std::lock_guard lock(nodes_.mu);
            nodes_.stopped = stopped_rows(false);
        }
        // Seeded before the adapters are built, so no halted node is offered even once; the
        // sources' own stops join once the adapters are in.
        halt_what_the_stops_starve();
        auto built = make_adapters(
            sources,
            db_ctx_,
            nats_,
            generators_,
            registry_,
            build_,
            faults_,
            [this](const std::string& name) { return node_halted(name); },
            &fixing_inputs_);
        for (auto& one : built)
            watch_inputs(one);
        const auto stopped = stopped_rows(true);
        std::size_t attempted = 0;
        try {
            for (auto& one : built) {
                ++attempted;
                if (stopped.contains(one.name)) {
                    one.stopped = true;
                    ORES_LOG_SEV(lg(), info) << "Simulated source " << one.name
                                             << " stays stopped, as an operator left it";
                    continue;
                }
                one.adapter->start();
            }
        } catch (...) {
            // The adapter that threw is stopped too, because it may be half started.
            for (std::size_t i = 0; i < attempted; ++i) {
                try {
                    built[i].adapter->stop();
                    built[i].runner->stop_all();
                } catch (const std::exception& e) {
                    ORES_LOG_SEV(lg(), warn) << "An adapter did not stop cleanly: " << e.what();
                }
            }
            for (auto& one : built)
                one.wait->end();
            throw;
        }
        {
            const std::lock_guard lock(mu_);
            adapters_ = std::move(built);
        }
        for (auto& one : adapters_)
            one.held = generators_.attach(*one.runner);
        // The stops an operator left read back from the table halt what they starve.
        halt_what_the_stops_starve();
        // A derived source serves what the store already holds, so it runs beside the
        // simulator on the same catalogue: one for each feed of its session.
        for (const auto& source : sources)
            if (source.session_code == derived_session_code)
                start_derived(source);
        if (adapters_.empty())
            ORES_LOG_SEV(lg(), warn)
                << "The catalogue holds no simulated source, so the simulator serves no adapter.";
        else
            ORES_LOG_SEV(lg(), info)
                << adapters_.size() << " simulated source(s) served as adapters";
    }

    /**
     * @brief Runs the derivation that writes the notation @p source's own items are named in.
     *
     * A derived feed carries items, its scopes state which, and an item's id scheme is the
     * notation its source writes. So the scheme says which derivation serves the feed: a feed
     * whose items no derivation of this service writes is named and left alone, because an
     * adapter that does not write its notation would carry nothing.
     */
    void start_derived(const ores::marketdata::domain::feed& source) {
        // A feed is attempted once per run, so a derivation whose items cannot be read is named
        // once rather than on every re-read of the catalogue.
        if (!derived_.attempted.insert(source.id).second)
            return;
        try {
            serve_derived(source);
        } catch (...) {
            // A start that threw served nothing, so the next start attempts the feed again.
            derived_.attempted.erase(source.id);
            throw;
        }
    }

    void serve_derived(const ores::marketdata::domain::feed& source) {
        ores::marketdata::client::market_data_client catalogue(svc_nats_);
        const auto scopes = catalogue.list_feed_scopes(source.id);
        if (!scopes) {
            // The items a feed carries are what says which derivation serves it, so a feed whose
            // items cannot be read is served by nothing: the alternative is an adapter that
            // announces one notation under a feed that carries another.
            ORES_LOG_SEV(lg(), error) << "The derived source '" << source.name
                                      << "' has no items to read: " << scopes.error()
                                      << ", so no derived source serves it. Reading them needs the "
                                      << "grant marketdata::feed_scopes:read for this service.";
            return;
        }
        const auto instruments = catalogue.list_vendor_instruments(source.publisher_code);
        if (!instruments) {
            ORES_LOG_SEV(lg(), warn)
                << "Cannot read the notation of '" << source.name << "': " << instruments.error();
            return;
        }
        std::map<boost::uuids::uuid, std::string> notation_of;
        for (const auto& instrument : *instruments)
            notation_of.emplace(instrument.id, instrument.id_scheme);
        std::set<std::string> notations;
        for (const auto& scope : *scopes) {
            const auto found = notation_of.find(scope.vendor_instrument_id);
            if (found != notation_of.end())
                notations.insert(found->second);
        }

        if (notations.size() != 1) {
            ORES_LOG_SEV(lg(), warn)
                << "The derived source '" << source.name << "' serves " << notations.size()
                << " notation(s) of the " << scopes->size() << " item(s) it carries: a "
                << "derivation serves one, so no adapter serves it";
            return;
        }
        const auto& notation = *notations.begin();
        if (notation == ores::synthetic::feed::derived_fx_id_scheme) {
            auto one = std::make_unique<ores::synthetic::service::derived_fx_vol_adapter>(
                nats_, svc_nats_, db_ctx_, source.name, source.publisher_code, source.id);
            one->set_watch(generators_.latent());
            one->start();
            const std::lock_guard lock(derived_.mu);
            derived_.fx.push_back(std::move(one));
        } else if (notation == ores::synthetic::feed::derived_ir_id_scheme) {
            auto one = std::make_unique<ores::synthetic::service::derived_ir_vol_adapter>(
                nats_, svc_nats_, db_ctx_, source.name, source.publisher_code, source.id);
            one->set_watch(generators_.latent());
            one->start();
            const std::lock_guard lock(derived_.mu);
            derived_.ir.push_back(std::move(one));
        } else {
            ORES_LOG_SEV(lg(), warn) << "The derived source '" << source.name << "' carries items "
                                     << "of the notation '" << notation
                                     << "', which no derivation of this service writes";
        }
    }

    // Serves a source the catalogue has gained since the adapters were built. The catalogue is
    // the record of what the installation publishes, and it grows while the service runs: a
    // provisioning run registers the synthetic sources of the feeds it publishes. An adapter is
    // never dropped here, because a source that leaves the catalogue stops being demanded and its
    // ticks carry no target.
    void follow(const std::vector<ores::marketdata::domain::feed>& sources) {
        // A derived source is a feed of its own, so the catalogue that grew may have gained one;
        // start_derived reads each feed once and answers nothing for one it already served.
        for (const auto& source : sources)
            if (source.session_code == derived_session_code)
                start_derived(source);

        std::vector<std::string> added;
        {
            const std::lock_guard lock(mu_);
            const auto stopped = stopped_rows(true);
            auto built = make_adapters(
                sources,
                db_ctx_,
                nats_,
                generators_,
                registry_,
                build_,
                faults_,
                [this](const std::string& name) { return node_halted(name); },
                &fixing_inputs_);
            for (auto& one : built) {
                if (find(one.name) != nullptr)
                    continue;
                watch_inputs(one);
                one.stopped = stopped.contains(one.name);
                try {
                    if (!one.stopped)
                        one.adapter->start();
                } catch (const std::exception& e) {
                    ORES_LOG_SEV(lg(), warn)
                        << "A simulated source that appeared did not start: " << e.what();
                    one.wait->end();
                    continue;
                }
                ORES_LOG_SEV(lg(), info) << "Simulated source " << one.name
                                         << " appeared in the catalogue and is served";
                added.push_back(one.name);
                adapters_.push_back(std::move(one));
            }
        }
        for (auto& one : adapters_) {
            if (std::ranges::find(added, one.name) == added.end())
                continue;
            one.held = generators_.attach(*one.runner);
        }
        if (!added.empty())
            halt_what_the_stops_starve();
    }

    void watch_inputs(simulated_adapter& one) {
        one.wait = std::make_shared<input_wait>(executor_, *one.runner, one.name);
        one.runner->set_awaiting_hook([wait = std::weak_ptr(one.wait)] {
            if (const auto w = wait.lock())
                w->begin();
        });
    }

    // The re-apply a node stop or start asked for. It must not end the worker.
    void reapply_wanted() {
        try {
            reapply_adapters();
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn)
                << "The adapters did not re-apply their demand after a node change: " << e.what();
        }
    }

    void run(ores::platform::concurrency::stop_token stop) {
        using namespace std::chrono_literals;
        auto wait = 2s;
        while (!stop.stop_requested()) {
            std::string failure;
            try {
                ores::marketdata::client::market_data_client client(svc_nats_);
                const auto sources = client.list_feeds();
                if (sources) {
                    start_all(*sources);
                    break;
                }
                failure = sources.error();
                if (failure.find("denied") != std::string::npos)
                    failure += " (an environment populated before the grant of "
                               "market_data_sources:read needs the IAM roles populated again)";
            } catch (const std::exception& e) {
                failure = e.what();
            }
            ORES_LOG_SEV(lg(), warn) << "The simulator serves no adapter yet: " << failure
                                     << ". Trying again in " << wait.count() << " s.";
            ores::platform::concurrency::wait_for(
                stop, std::chrono::duration_cast<std::chrono::milliseconds>(wait));
            wait = std::min(wait * 2, std::chrono::seconds(30));
        }

        // The catalogue changes while the service runs, so it is read again: a source that
        // appears later is served then.
        constexpr int reread_seconds = 10;
        while (!stop.stop_requested()) {
            // A stop or a start of a node asks for the adapters to re-apply their demand. The
            // wait is cut in seconds so the request is served within one.
            for (int waited = 0; waited < reread_seconds && !stop.stop_requested(); ++waited) {
                ores::platform::concurrency::wait_for(stop, std::chrono::milliseconds{1000});
                if (reapply_due_.exchange(false))
                    reapply_wanted();
            }
            if (stop.stop_requested())
                return;
            try {
                ores::marketdata::client::market_data_client client(svc_nats_);
                if (const auto sources = client.list_feeds())
                    follow(*sources);
            } catch (const std::exception& e) {
                ORES_LOG_SEV(lg(), warn)
                    << "The catalogue could not be read again, so no source was added: "
                    << e.what();
            }
        }
    }

    ores::nats::service::client& nats_;
    ores::nats::service::nats_client& svc_nats_;
    ores::database::context db_ctx_;
    generator_fleet& generators_;
    /// The derived sources of one notation each, and the feeds they were read from.
    derived_fleet derived_;
    const feed_kind_registry& registry_;
    const ores::synthetic::feed::feed_build_context& build_;
    std::shared_ptr<ores::synthetic::feed::fault_state> faults_;
    std::shared_ptr<feed_node_journal> journal_;
    /// Where a generator that waits for its reference data is asked for again.
    boost::asio::any_io_executor executor_;
    /// What the simulated fixing publisher's offers read: each pair's cut and the held days.
    fixing_offer_inputs fixing_inputs_;
    // Guards the adapters against an operator's stop or start while the worker builds them.
    mutable std::mutex mu_;
    /// Orders the callers that work out the halted nodes. Taken before nodes_.mu and mu_.
    std::mutex halts_mu_;
    /// Set by a stop or a start of a node; the worker re-applies the adapters' demand.
    std::atomic<bool> reapply_due_{false};
    std::vector<simulated_adapter> adapters_;
    /// What an operator left stopped, and what those stops starve.
    node_stops nodes_;
    ores::platform::concurrency::jthread worker_;
};

/// Stops the scheduler when the run leaves, however it leaves.
struct stop_scheduler_on_exit final {
    ores::analytics::quant::service::tick_scheduler& scheduler;
    ~stop_scheduler_on_exit() {
        scheduler.stop();
    }
};
} // namespace detail

ores::database::context application::make_context(const ores::database::database_options& db_opts) {
    using ores::database::context_factory;

    context_factory::configuration cfg{.database_options = db_opts,
                                       .pool_min = static_cast<std::size_t>(db_opts.pool_min),
                                       .pool_max = static_cast<std::size_t>(db_opts.pool_max),
                                       .pool_idle_seconds =
                                           static_cast<std::size_t>(db_opts.pool_idle),
                                       .num_attempts = 10,
                                       .wait_time_in_seconds = 1,
                                       .service_account = db_opts.user};

    return context_factory::make_context(cfg);
}

application::application() = default;

boost::asio::awaitable<void> application::run(boost::asio::io_context& io_ctx,
                                              const config::options& cfg) const {

    ORES_LOG_SEV(lg(), info) << ores::utility::version::format_startup_message(
        "ores.synthetic.service", 0, 1);

    ores::nats::service::client nats(cfg.nats);
    nats.connect();

    // Authenticated client for service-to-service calls. The synthetic service
    // talks to the marketdata service (series + observations), all of which
    // require authentication and the marketdata permissions granted to the
    // SyntheticService IAM role. The token provider authenticates with the
    // service's own database account credentials, and is kept beside the client
    // because a provisioning step enters a tenant with it.
    auto service_token = ores::iam::client::make_service_token_provider(
        nats, cfg.database.user, cfg.database.password);
    ores::nats::service::nats_client svc_nats(nats, service_token);

    auto db_ctx = make_context(cfg.database);

    // =========================================================================
    // Entity change event pipeline: PostgreSQL LISTEN/NOTIFY → NATS publish
    // =========================================================================
    ev::service::event_bus event_bus;
    ev::service::postgres_event_source event_source(make_context(cfg.database), event_bus);
    auto generated_event_subs =
        messaging::event_registrar::register_event_mappings(event_source, event_bus, nats);
    event_source.start();
    ORES_LOG_SEV(lg(), info) << "Entity change event pipeline started.";

    try {
        auto admin = nats.make_admin();
        // A tick is perishable and goes out on core NATS. The two streams that
        // used to store every tick for seven days had no consumer, and each
        // publish waited for their acknowledgement. A server that still holds them
        // from an earlier run loses them here. The delete is idempotent.
        admin.delete_stream(nats.make_stream_name("synthetic_ticks"));
        admin.delete_stream(nats.make_stream_name("synthetic_sandbox_ticks"));
        // synthetic_steps is not ensured here. The service's own registrar
        // declares it, from the same table it subscribes, so the stream's
        // coverage and the consumer's filters cannot disagree.
        ORES_LOG_SEV(lg(), info) << "JetStream streams ready: the tick streams are retired";
    } catch (const std::exception& e) {
        ORES_LOG_SEV(lg(), error) << "Failed to ensure JetStream stream: " << e.what();
        throw;
    }

    // The source a feed publishes as, read from the catalogue through its own client: a start
    // the demand set does not already serve still needs an adapter, or the ingest drops every
    // tick it makes. A provider the catalogue serves no simulated source for has none, and a
    // feed under its collection is refused rather than started silently.
    std::function<std::optional<feed::feed_adapter>(std::string_view)> adapter_of_provider =
        [&svc_nats](std::string_view provider_code) -> std::optional<feed::feed_adapter> {
        try {
            ores::marketdata::client::market_data_client client(svc_nats);
            const auto sources = client.list_feeds();
            if (!sources)
                return std::nullopt;
            for (const auto& source : *sources)
                if (source.publisher_code == provider_code &&
                    source.session_code == "synthetic-local" && source.is_default)
                    return feed::feed_adapter{.id = source.name,
                                              .provider_code = std::string(provider_code)};
        } catch (const std::exception& e) {
            ORES_LOG_SEV(lg(), warn) << "The adapter of provider '" << provider_code
                                     << "' could not be read: " << e.what();
        }
        return std::nullopt;
    };

    // The one per-kind registry: the config-plane dispatch table every
    // control-plane verb reads.
    const auto registry = make_default_feed_kind_registry(adapter_of_provider);

    // One loop for the whole run. It owns the market, the regime chain and the
    // heat, and decides when every feed ticks, so a busy market lifts every feed
    // at once and one seed reproduces the run.
    // The heat adds half a rate per event and fades at twenty a second, so its
    // loop gain is a fortieth. Zero jump would leave the heat inert, so the
    // default is explicit here.
    ores::analytics::quant::service::steady_run_clock run_clock;
    const ores::analytics::quant::domain::market_config market{.wake_rate = 1.0 / 600.0,
                                                               .calm_rate = 1.0 / 300.0,
                                                               .active_multiplier = 2.0,
                                                               .jump = 0.5,
                                                               .decay = 20.0,
                                                               .speed = cfg.market_speed};
    ORES_LOG_SEV(lg(), info) << "SYNTHETIC RUN SEED: " << cfg.run_seed
                             << ", MARKET SPEED: " << cfg.market_speed;
    // The run's one market: its loop decides when every feed ticks, its noise is the
    // correlation between them, and its values are what they publish for each other. The
    // aggregate owns all three, so the driver hook it installs points at what it outlives.
    // The board holds a curve for each currency, a spot for each pair, the rate of each index
    // a curve fixes and the volatility state of each process that states one. A feed takes at
    // most three of those, so the board is sized from the feeds the run knows when it starts,
    // with room for those started after.
    const auto feed_rows = registry.rows(db_ctx);
    constexpr std::size_t members_per_feed = 3;
    constexpr std::size_t board_headroom = 512;
    ores::analytics::quant::service::run_market run_market_of_the_run(
        run_clock, market, cfg.run_seed, board_headroom + members_per_feed * feed_rows.size());
    auto& scheduler = run_market_of_the_run.loop();
    scheduler.set_hooks([](std::uint64_t, const std::string&) {},
                        [](const std::exception& ex) {
                            ORES_LOG_SEV(lg(), error) << "SYNTHETIC TICK FAILED: " << ex.what();
                        });
    /*
     * The market is built here, before the loop starts, for two reasons. A block's loadings
     * are written in one pass while the market is made, so it cannot gain one later; and the
     * loop reads its driver source without a lock, so the source must be in place before the
     * loop runs.
     *
     * A surface hangs off the feed it is struck against, the anchor of its latent surface
     * contract: the block's anchor is that feed's series, so the surface's forward variances,
     * skew and curvature load on the very series its underlying publishes, the same feed whose
     * level the surface reads. A surface whose anchor is no feed of the run, or is the surface
     * itself, is left out with a warning rather than started to move on its own.
     */
    {
        std::map<std::string, std::uint64_t> feed_series;
        for (const auto& row : feed_rows)
            feed_series[row.candidate.source_name] =
                ores::analytics::quant::math::series_key(row.candidate.source_name);

        for (const auto& row : feed_rows) {
            const auto& source = row.candidate.source_name;
            // Every block of a feed is struck against one anchor, so a feed whose anchor is not
            // in the run has none of its blocks, rather than some of them read out of order.
            for (const auto& block : row.candidate.blocks) {
                const auto anchor = feed_series.find(block.anchor);
                if (block.anchor.empty() || block.anchor == source || anchor == feed_series.end()) {
                    ORES_LOG_SEV(lg(), warn)
                        << "Synthetic surface '" << source
                        << "' is struck against no feed of the run, so it is not in the run's "
                           "market";
                    break;
                }
                // A feed of several blocks reads all their drivers, so each names the feed.
                const auto& name = block.name.empty() ? source : block.name;
                try {
                    run_market_of_the_run.add_block(anchor->second,
                                                    name,
                                                    block.segments,
                                                    block.correlation.underlying_skew,
                                                    block.correlation.neighbour,
                                                    source);
                } catch (const std::exception& e) {
                    ORES_LOG_SEV(lg(), warn) << "Synthetic surface '" << source << "' has no block "
                                             << name << ": " << e.what();
                }
            }
        }
        // A second is the finest gap this run can produce until the arrival laws are read
        // here. Every configured rate is far slower, so no tick is interpolated.
        run_market_of_the_run.build(3600.0, 0.0, 1.0);
        ORES_LOG_SEV(lg(), info) << "SYNTHETIC MARKET: "
                                 << run_market_of_the_run.noise().factors.size()
                                 << " factor(s) over "
                                 << run_market_of_the_run.noise().series_id.size() << " series";
    }

    ores::platform::concurrency::jthread scheduler_thread([&scheduler] { scheduler.run(); });

    // The scheduler runs until something stops it, so this guard stops it on
    // every exit path, including a throw. Declared after the thread, it is
    // destroyed first, which is what makes the thread joinable when its own
    // destructor runs: a startup failure reports itself instead of hanging
    // until systemd kills the process.
    detail::stop_scheduler_on_exit stop_on_exit{scheduler};

    // The simulator is an adapter of the market data service for each simulated source. It
    // serves the system collections of the provider of the source, and it starts a generator for
    // each id that the demand names.
    // Each feed node's messages go to telemetry, tagged with its name, so its page reads its
    // log by its name.
    const auto journal = std::make_shared<ores::synthetic::service::feed_node_journal>(
        [&nats, &run_market_of_the_run](
            const std::string& node, std::string_view level, const std::string& message) {
            ores::telemetry::messaging::publish_log_entries_request req;
            req.source_name = "ores.synthetic.service";
            req.tag = node;
            req.entries.push_back(
                {.level = std::string(level),
                 .timestamp_ms = std::chrono::duration_cast<std::chrono::milliseconds>(
                                     std::chrono::system_clock::now().time_since_epoch())
                                     .count(),
                 .component = "ores.synthetic.feed_graph",
                 .message = message + std::format(" [market time {:.1f}]",
                                                  run_market_of_the_run.loop().snapshot().tau)});
            nats.publish(ores::telemetry::messaging::publish_log_entries_request::nats_subject,
                         ores::nats::default_wire_codec().encode(req));
        });
    // Every runner of the service claims its feeds here, so one set answers what runs now and
    // one stop reaches a feed whichever run holds it. It outlives the fleet that owns the runners.
    generator_fleet generators;
    const ores::synthetic::feed::feed_build_context adapter_build{.nats = nats,
                                                                  .auth_nats = svc_nats,
                                                                  .market = run_market_of_the_run,
                                                                  .journal = journal,
                                                                  .watch = generators.latent()};
    const auto faults = std::make_shared<ores::synthetic::feed::fault_state>();
    detail::adapter_fleet fleet(nats,
                                svc_nats,
                                db_ctx,
                                generators,
                                registry,
                                adapter_build,
                                faults,
                                journal,
                                io_ctx.get_executor());

    // Bound before the await, so no lambda of the call lives in this frame; see run().
    auto service_run = ores::service::service::run(
        io_ctx,
        nats,
        db_ctx,
        "ores.synthetic.service",
        [&generators, faults, &svc_nats, service_token, &registry, &run_market_of_the_run, &fleet](
            auto& n, auto c, auto v) {
            auto subs = ores::synthetic::messaging::registrar::register_handlers(n, c, v);
            auto market_subs =
                ores::synthetic::service::registrar::register_handlers(n,
                                                                       svc_nats,
                                                                       service_token,
                                                                       generators,
                                                                       faults,
                                                                       c,
                                                                       v,
                                                                       registry,
                                                                       run_market_of_the_run);
            subs.insert(subs.end(),
                        std::make_move_iterator(market_subs.begin()),
                        std::make_move_iterator(market_subs.end()));
            // The simulated sources are the fleet's, which lives here rather than in the
            // registrar, so their verbs are subscribed here.
            using ores::synthetic::service::simulated_source_handler;
            namespace msgs = ores::synthetic::messaging;
            constexpr auto queue = "ores.synthetic.service";
            subs.push_back(
                n.queue_subscribe(std::string(msgs::list_simulated_sources_request::nats_subject),
                                  queue,
                                  [&n, c, v, &fleet](ores::nats::message msg) {
                                      simulated_source_handler(n, c, v, fleet).list(std::move(msg));
                                  }));
            // Every latent object with its state, its values now and its checks, and each node
            // of the graph that holds no sample. The read of any kind's feed configs opens it,
            // for the system tenant only.
            subs.push_back(n.queue_subscribe(
                std::string(msgs::get_latent_market_request::nats_subject),
                queue,
                [&n, &generators, c, v, &registry, &fleet](ores::nats::message msg) {
                    ores::synthetic::service::latent_market_handler h(
                        n, generators, c, v, registry, fleet);
                    h.get(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(msgs::get_latent_trace_request::nats_subject),
                queue,
                [&n, &generators, c, v, &registry, &fleet](ores::nats::message msg) {
                    ores::synthetic::service::latent_market_handler h(
                        n, generators, c, v, registry, fleet);
                    h.trace(std::move(msg));
                }));
            // How a derived swaption surface was projected, from the source that quotes it.
            subs.push_back(n.queue_subscribe(
                std::string(msgs::get_derived_ir_projection_request::nats_subject),
                queue,
                [&n, c, v, &fleet](ores::nats::message msg) {
                    ores::synthetic::service::derived_ir_projection_handler(
                        n,
                        c,
                        v,
                        [&fleet](const std::string& ccy, auto as_of) {
                            return fleet.explain_derived_ir(ccy, as_of);
                        })
                        .get(std::move(msg));
                }));
            subs.push_back(n.queue_subscribe(
                std::string(msgs::get_feed_graph_request::nats_subject),
                queue,
                [&n, c, v, &fleet](ores::nats::message msg) {
                    simulated_source_handler(n, c, v, fleet).graph(std::move(msg));
                }));
            subs.push_back(
                n.queue_subscribe(std::string(msgs::stop_feed_node_request::nats_subject),
                                  queue,
                                  [&n, c, v, &fleet](ores::nats::message msg) {
                                      simulated_source_handler(n, c, v, fleet).stop(std::move(msg));
                                  }));
            subs.push_back(n.queue_subscribe(
                std::string(msgs::start_feed_node_request::nats_subject),
                queue,
                [&n, c, v, &fleet](ores::nats::message msg) {
                    simulated_source_handler(n, c, v, fleet).start(std::move(msg));
                }));
            return subs;
        },
        [&nats, &generators, db_ctx](boost::asio::io_context& ioc) {
            auto hb = std::make_shared<ores::service::service::heartbeat_publisher>(
                std::string(service_name), std::string(service_version), nats);
            boost::asio::co_spawn(ioc, [hb]() { return hb->run(); }, boost::asio::detached);
            auto series = std::make_shared<latent_series_writer>(db_ctx, generators);
            boost::asio::co_spawn(ioc, [series]() { return series->run(); }, boost::asio::detached);
        });
    co_await std::move(service_run);

    scheduler.stop();
    generators.stop_all();
    event_source.stop();
    co_return;
}

}
