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
#include "ores.marketdata.service/app/published_surface_shapes.hpp"
#include "ores.analytics.quant/domain/date_convention.hpp"
#include "ores.database/domain/context.hpp"
#include "ores.database/query_builder/execute.hpp"
#include "ores.logging/logger.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.service/app/published_curve_reader.hpp"
#include "ores.platform/numeric/floating_point.hpp"
#include "ores.refdata.core/mapping/fx_option_convention_mapping.hpp"
#include <algorithm>
#include <optional>

namespace ores::marketdata::service::app {

using namespace ores::logging;

namespace published_surface_shapes {

[[nodiscard]] auto& shapes_lg() {
    static auto instance = make_logger("ores.marketdata.service.published_surface_shapes");
    return instance;
}

namespace qd = ores::analytics::quant::domain;

struct placed_point final {
    qd::date_period expiry;
    qd::date_period term;
    std::string term_text;
    double volatility = 0.0;
};

}

std::vector<double> surface_shape_of(std::vector<surface_shape_point> points) {
    using published_surface_shapes::placed_point;
    namespace qd = ores::analytics::quant::domain;

    std::vector<placed_point> placed;
    placed.reserve(points.size());
    for (auto& p : points) {
        const auto expiry = ores::refdata::mapping::parse_tenor_text(p.expiry);
        if (!expiry)
            return {};
        qd::date_period term{};
        if (!p.term.empty()) {
            const auto read = ores::refdata::mapping::parse_tenor_text(p.term);
            if (!read)
                return {};
            term = *read;
        }
        placed.push_back({.expiry = *expiry,
                          .term = term,
                          .term_text = std::move(p.term),
                          .volatility = p.volatility});
    }

    std::vector<placed_point> terms;
    for (const auto& p : placed)
        if (std::ranges::none_of(terms, [&](const auto& t) { return t.term_text == p.term_text; }))
            terms.push_back(p);
    if (terms.empty())
        return {};
    std::ranges::sort(terms, [](const auto& a, const auto& b) {
        return qd::compare_periods(a.term, b.term) < 0;
    });
    const auto& middle = terms[terms.size() / 2].term_text;

    std::erase_if(placed, [&](const auto& p) { return p.term_text != middle; });
    std::ranges::stable_sort(placed, [](const auto& a, const auto& b) {
        return qd::compare_periods(a.expiry, b.expiry) < 0;
    });

    std::vector<double> shape;
    shape.reserve(placed.size());
    for (const auto& p : placed)
        shape.push_back(p.volatility);
    return shape;
}

std::map<std::string, std::vector<double>>
read_surface_shapes(const ores::database::context& ctx,
                    std::string_view publishes_table,
                    shape_axis axis,
                    const std::vector<std::string>& publish_ids) {
    using published_surface_shapes::shapes_lg;
    std::map<std::string, std::vector<double>> shapes;
    if (publish_ids.empty())
        return shapes;

    // The points of a set are the observations of its series at its own
    // instant. The at the money point of each expiry of a surface names that
    // strike in a field of its address, wherever the field stands in it; every
    // point of a curve is a pillar.
    const std::string wanted =
        axis == shape_axis::term ? "" : "   and o.oresmd_uri ~ '[?&](strike|dimension)=ATM(&|$)'";
    const auto sql = std::string("select sp.id::text, o.oresmd_uri, o.value from ") +
                     std::string(publishes_table) +
                     " sp join ores_marketdata_market_observations_tbl o"
                     "   on o.tenant_id = sp.tenant_id"
                     "  and o.series_id = sp.output_series_id"
                     "  and o.observation_datetime = sp.as_of"
                     "  and o.valid_to = ores_utility_infinity_timestamp_fn()"
                     " where sp.tenant_id = $1::uuid"
                     "   and sp.valid_to = ores_utility_infinity_timestamp_fn()"
                     "   and sp.id = any($2::uuid[])" +
                     wanted;

    std::map<std::string, std::vector<surface_shape_point>> points;
    try {
        const auto rows = ores::database::query_builder::execute_parameterized_multi_column_query(
            ctx,
            sql,
            {ctx.tenant_id().to_string(), id_array_of(publish_ids)},
            shapes_lg(),
            "Reading the shapes of the published surfaces");
        for (const auto& row : rows) {
            if (row.size() < 3 || !row[0] || !row[1] || !row[2])
                continue;
            const auto named = datum::oresmd_uri_codec::read(*row[1]);
            const auto value = ores::platform::numeric::parse_double(*row[2]);
            const auto* term = named && named->holds(datum::field::term) ?
                                   named->get<datum::field::term>() :
                                   nullptr;
            // A point that does not read is kept as an empty one, which gives
            // the whole set no shape: a plot with a point left out would state a
            // shape the set does not have.
            if (axis == shape_axis::term) {
                points[*row[0]].push_back(!value || term == nullptr ?
                                              surface_shape_point{} :
                                              surface_shape_point{.expiry = term->text(),
                                                                  .term = {},
                                                                  .volatility = *value});
                continue;
            }
            const auto* expiry = named && named->holds(datum::field::expiry) ?
                                     named->get<datum::field::expiry>() :
                                     nullptr;
            if (!value || expiry == nullptr) {
                points[*row[0]].push_back({});
                continue;
            }
            points[*row[0]].push_back({.expiry = expiry->text(),
                                       .term = term == nullptr ? std::string{} : term->text(),
                                       .volatility = *value});
        }
    } catch (const std::exception& e) {
        ORES_LOG_SEV(shapes_lg(), warn)
            << "The shapes of the published surfaces were not read: " << e.what();
        return {};
    }

    for (auto& [publish_id, held] : points) {
        auto shape = surface_shape_of(std::move(held));
        if (!shape.empty())
            shapes.emplace(publish_id, std::move(shape));
    }
    return shapes;
}

}
