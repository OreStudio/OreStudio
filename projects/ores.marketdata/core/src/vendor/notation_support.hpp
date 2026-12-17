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
#ifndef ORES_MARKETDATA_CORE_SRC_VENDOR_NOTATION_SUPPORT_HPP
#define ORES_MARKETDATA_CORE_SRC_VENDOR_NOTATION_SUPPORT_HPP

#include "ores.marketdata.api/datum/market_index.hpp"
#include "ores.marketdata.api/datum/oresmd_uri_codec.hpp"
#include "ores.marketdata.core/vendor/provider_notation.hpp"
#include <boost/spirit/home/x3.hpp>
#include <algorithm>
#include <array>
#include <charconv>
#include <cmath>
#include <expected>
#include <format>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

namespace ores::marketdata::vendor::detail {

namespace x3 = boost::spirit::x3;

/// An error of the given kind.
inline std::unexpected<notation_error> fail(notation_error::kind reason, std::string message) {
    return std::unexpected(notation_error{reason, std::move(message)});
}

/**
 * @brief Refuses an id whose scheme or field belongs to another notation, before it is read.
 *
 * Every fixing notation opens this way, and an id of another scheme read as one of its own would
 * name a quote it never stated.
 */
inline std::expected<void, notation_error> check_scheme_and_field(const messaging::vendor_id& id,
                                                                  std::string_view scheme,
                                                                  std::string_view field) {
    if (id.id_scheme != scheme)
        return fail(notation_error::kind::wrong_scheme,
                    "The scheme '" + id.id_scheme + "' is not '" + std::string(scheme) + "'.");
    if (id.field != field)
        return fail(notation_error::kind::wrong_field,
                    "The field '" + id.field + "' is not '" + std::string(field) + "'.");
    return {};
}

/**
 * @brief The fixing @p item names, in the codec's own spelling, or why it names none.
 *
 * @param family The family the notation writes, or nothing when it writes a fixing of any family.
 * @param noun What the notation calls the fixing, for the message a reader sees.
 *
 * The codec writes an address in one spelling, so an item that reads back in another spelling is
 * refused: two ids would otherwise name one fixing.
 */
inline std::expected<datum::market_index, notation_error> canonical_fixing_of(
    const std::string& item, std::optional<datum::index_family> family, std::string_view noun) {
    const auto index = datum::oresmd_uri_codec::read_index(item);
    if (!index)
        return fail(notation_error::kind::unsupported,
                    "'" + item + "' names no fixing: " + index.error());
    if (family && index->family() != *family)
        return fail(notation_error::kind::unsupported,
                    "'" + item + "' is not the fixing this notation writes: " + std::string(noun) +
                        ".");
    const auto written = datum::oresmd_uri_codec::write_index(*index);
    if (!written)
        return fail(notation_error::kind::not_representable,
                    "'" + item + "' cannot be written back: " + written.error());
    if (*written != item)
        return fail(notation_error::kind::malformed,
                    "'" + item + "' is not written as the codec writes it, '" + *written + "'.");
    return *index;
}

/// Whether @p code is a currency code: three upper case ASCII letters.
inline bool is_currency_code(std::string_view code) {
    return code.size() == 3 &&
           std::ranges::all_of(code, [](unsigned char c) { return c >= 'A' && c <= 'Z'; });
}

/// Three upper case letters, kept as text.
inline const auto currency_code = x3::raw[x3::repeat(3)[x3::upper]];

/// The text a currency_code matched, written into @p out.
inline auto assign_to(std::string& out) {
    return [&out](auto& ctx) {
        const auto& range = x3::_attr(ctx);
        out.assign(range.begin(), range.end());
    };
}

/// Parses all of @p text with @p grammar. Anything left over is a failure.
template <typename Grammar>
bool parse_all(std::string_view text, const Grammar& grammar) {
    auto first = text.begin();
    return x3::parse(first, text.end(), grammar >> x3::eoi);
}

/// The fx_spot_quote of a description, or an error when it holds another alternative.
inline std::expected<fx_spot_quote, notation_error> fx_spot_of(const quote_description& d) {
    if (const auto* fx = std::get_if<fx_spot_quote>(&d))
        return *fx;
    return fail(notation_error::kind::not_representable,
                "The notation writes only the spot quote of a currency pair.");
}

/// A pair that can be written: two different currency codes.
inline std::expected<void, notation_error> check_pair(const fx_spot_quote& q) {
    if (!is_currency_code(q.base) || !is_currency_code(q.quote))
        return fail(notation_error::kind::not_representable,
                    "A currency is three upper case letters: " + q.base + "/" + q.quote + ".");
    if (q.base == q.quote)
        return fail(notation_error::kind::not_representable,
                    "A pair holds two different currencies: " + q.base + "/" + q.quote + ".");
    return {};
}

/**
 * @brief A tenor of a curve template: a count of days, weeks, months or years, such as 1D, 3M or
 * 2Y.
 *
 * The count is one to three digits and does not begin with a zero, because a tenor the catalogue
 * holds is written one way. A template names its pillars by these codes and by SPOT, so the
 * grammar keeps to them and a date is not a tenor.
 */
inline const auto period_tenor =
    x3::raw[x3::char_("1-9") >> x3::repeat(0, 2)[x3::digit] >> x3::char_("DWMY")];

/// A pillar's start: SPOT, or a period. A pillar never starts and ends nowhere.
inline const auto start_tenor =
    x3::raw[x3::string("SPOT") |
            (x3::char_("1-9") >> x3::repeat(0, 2)[x3::digit] >> x3::char_("DWMY"))];

/**
 * @brief A refdata instrument code, such as DEPO, FRA or IRS: two to eight upper case letters.
 *
 * The grammar stops at the shape of the code and not at the codes the catalogue happens to hold,
 * so the notation does not carry a second copy of that catalogue.
 */
inline const auto instrument_code = x3::raw[x3::repeat(2, 8)[x3::upper]];

/**
 * @brief An index family, such as sofr: one to eight lower case letters, in the catalogue's own
 * spelling.
 *
 * A provider that writes the family in upper case does so in its id and reads it back to lower
 * case, so the description holds one spelling whichever provider wrote the id.
 */
inline const auto index_family = x3::raw[x3::repeat(1, 8)[x3::lower]];

/// The same family as a provider that spells it in upper case writes it.
inline const auto upper_index_family = x3::raw[x3::repeat(1, 8)[x3::upper]];

/// @p text in lower case, as the catalogue spells an index family.
inline std::string lower_case(std::string text) {
    std::ranges::transform(text, text.begin(), [](unsigned char c) {
        return static_cast<char>(c >= 'A' && c <= 'Z' ? c - 'A' + 'a' : c);
    });
    return text;
}

/// @p text in upper case, as a provider that spells an index family so writes it.
inline std::string upper_case(std::string text) {
    std::ranges::transform(text, text.begin(), [](unsigned char c) {
        return static_cast<char>(c >= 'a' && c <= 'z' ? c - 'a' + 'A' : c);
    });
    return text;
}

/// The ir_curve_pillar of a description, or an error when it holds another alternative.
inline std::expected<ir_curve_pillar, notation_error> ir_pillar_of(const quote_description& d) {
    if (const auto* pillar = std::get_if<ir_curve_pillar>(&d))
        return *pillar;
    return fail(notation_error::kind::not_representable,
                "The notation writes only one pillar of an interest rate curve.");
}

/**
 * @brief Reads the pillar spelling that a provider separates with dots and ends with an equals
 * sign: the currency and the index family together, then the instrument, the start tenor and the
 * end tenor. The family is read back in the catalogue's lower case.
 *
 * @return Whether @p text is one such pillar; @p pillar holds it when it is.
 */
inline bool parse_dot_pillar(std::string_view text, ir_curve_pillar& pillar) {
    std::string family;
    const auto grammar = currency_code[assign_to(pillar.currency)] >>
                         upper_index_family[assign_to(family)] >> x3::lit('.') >>
                         instrument_code[assign_to(pillar.instrument_code)] >> x3::lit('.') >>
                         start_tenor[assign_to(pillar.start_tenor)] >> x3::lit('.') >>
                         period_tenor[assign_to(pillar.end_tenor)] >> x3::lit('=');
    if (!parse_all(text, grammar))
        return false;
    pillar.index_family = lower_case(std::move(family));
    return true;
}

/// The same pillar as a provider that writes it with dots and a final equals sign writes it.
inline std::string write_dot_pillar(const ir_curve_pillar& p) {
    return p.currency + upper_case(p.index_family) + "." + p.instrument_code + "." + p.start_tenor +
           "." + p.end_tenor + "=";
}

/**
 * @brief Reads the same pillar spelling with the tenor of the index itself run into the family
 * word: the currency, the index family and its tenor, then the instrument and the two tenors.
 *
 * The family is the leading upper case letters and the index tenor begins with a digit, so the
 * two read apart without a second separator: USDLIBOR3M.DEPO.SPOT.6M= is the USD LIBOR curve of
 * three month tenor, and its pillar from SPOT to 6M.
 *
 * @return Whether @p text is one such pillar; @p pillar holds it when it is.
 */
inline bool parse_dot_pillar_with_tenor(std::string_view text, ir_curve_pillar& pillar) {
    std::string family;
    const auto grammar = currency_code[assign_to(pillar.currency)] >>
                         upper_index_family[assign_to(family)] >>
                         period_tenor[assign_to(pillar.index_tenor)] >> x3::lit('.') >>
                         instrument_code[assign_to(pillar.instrument_code)] >> x3::lit('.') >>
                         start_tenor[assign_to(pillar.start_tenor)] >> x3::lit('.') >>
                         period_tenor[assign_to(pillar.end_tenor)] >> x3::lit('=');
    if (!parse_all(text, grammar))
        return false;
    pillar.index_family = lower_case(std::move(family));
    return true;
}

/// The same pillar as a provider that runs the index tenor into the family word writes it.
inline std::string write_dot_pillar_with_tenor(const ir_curve_pillar& p) {
    return p.currency + upper_case(p.index_family) + p.index_tenor + "." + p.instrument_code + "." +
           p.start_tenor + "." + p.end_tenor + "=";
}

/**
 * @brief Refuses a pillar whose index tenor the provider's id does not name.
 *
 * A notation that cannot write the tenor would write an id that reads back without it, and two
 * curves of one currency and family would then share an id. It refuses instead.
 */
inline std::expected<void, notation_error> check_no_index_tenor(const ir_curve_pillar& p,
                                                                std::string_view provider) {
    if (!p.index_tenor.empty())
        return fail(notation_error::kind::not_representable,
                    "The id of " + std::string(provider) +
                        " does not name the tenor of the curve's index: '" + p.index_tenor + "'.");
    return {};
}

/**
 * @brief A pillar that can be written: a currency, an index family, an instrument code and two
 * tenors, the first of which the pillar ends after.
 */
inline std::expected<void, notation_error> check_pillar(const ir_curve_pillar& p) {
    const auto text = p.currency + "/" + p.index_family + "/" + p.instrument_code + "/" +
                      p.start_tenor + "/" + p.end_tenor;
    if (!is_currency_code(p.currency))
        return fail(notation_error::kind::not_representable,
                    "A currency is three upper case letters: '" + text + "'.");
    if (!parse_all(p.index_family, index_family))
        return fail(notation_error::kind::not_representable,
                    "An index family is one to eight lower case letters: '" + text + "'.");
    if (!parse_all(p.instrument_code, instrument_code))
        return fail(notation_error::kind::not_representable,
                    "An instrument code is two to eight upper case letters: '" + text + "'.");
    if (!parse_all(p.start_tenor, start_tenor) || !parse_all(p.end_tenor, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "A pillar starts at SPOT or at a period and ends at a period: '" + text + "'.");
    if (p.start_tenor == p.end_tenor)
        return fail(notation_error::kind::not_representable,
                    "A pillar ends after it starts: '" + text + "'.");
    if (!p.index_tenor.empty() && !parse_all(p.index_tenor, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "An index tenor is a period such as 3M: '" + p.index_tenor + "'.");
    return {};
}

/// The five strike labels a broker shows on an FX volatility surface.
inline const auto strike_label =
    x3::raw[x3::string("ATM") | x3::string("25RR") | x3::string("10RR") | x3::string("25BF") |
            x3::string("10BF")];

/**
 * @brief Reads the volatility point that a provider separates with dots and ends with an equals
 * sign: the pair run together, the word VOL, the strike label and the expiry, as in
 * EURUSD.VOL.25RR.1Y=.
 *
 * The first word is six letters and no index tenor, so a pillar never reads as a point and a
 * point never reads as a pillar.
 *
 * @return Whether @p text is one such point; @p option holds it when it is.
 */
inline bool parse_dot_option(std::string_view text, fx_option_quote& option) {
    const auto grammar = currency_code[assign_to(option.base)] >>
                         currency_code[assign_to(option.quote)] >> x3::lit(".VOL.") >>
                         strike_label[assign_to(option.strike_label)] >> x3::lit('.') >>
                         period_tenor[assign_to(option.expiry)] >> x3::lit('=');
    return parse_all(text, grammar);
}

/// The same point as a provider that writes it with dots and a final equals sign writes it.
inline std::string write_dot_option(const fx_option_quote& o) {
    return o.base + o.quote + ".VOL." + o.strike_label + "." + o.expiry + "=";
}

/**
 * @brief A volatility point that can be written: a pair, one of the five strike labels, and an
 * expiry that is a period.
 */
inline std::expected<void, notation_error> check_option(const fx_option_quote& o) {
    if (const auto ok = check_pair(fx_spot_quote{o.base, o.quote}); !ok)
        return ok;
    if (!parse_all(o.strike_label, strike_label))
        return fail(notation_error::kind::not_representable,
                    "A strike label is ATM, 25RR, 10RR, 25BF or 10BF, not '" + o.strike_label +
                        "'.");
    if (!parse_all(o.expiry, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "An expiry is a period such as 1M or 10Y, not '" + o.expiry + "'.");
    return {};
}

/*
 * A swaption point's strike level, in the word a provider's id spells it with: ATM, or P and M
 * for a strike above and below the forward, then the ATM deviations. A provider's id spells no
 * sign, so the words are the notation's own. The ids are synthetic: they follow each provider's
 * style and are not checked against a provider's own catalogue.
 */
inline constexpr std::array<std::pair<std::string_view, std::string_view>, 5> swaption_level_words{
    {{"ATM", "ATM"}, {"-2", "M2"}, {"-1", "M1"}, {"+1", "P1"}, {"+2", "P2"}}};

/// The word a provider spells @p level with, or none for a level the surface does not quote.
inline std::optional<std::string_view> swaption_word_of(std::string_view level) {
    for (const auto& [l, word] : swaption_level_words)
        if (l == level)
            return word;
    return std::nullopt;
}

/// The level a provider's @p word spells, or none for a word that is no level.
inline std::optional<std::string_view> swaption_level_of(std::string_view word) {
    for (const auto& [level, w] : swaption_level_words)
        if (w == word)
            return level;
    return std::nullopt;
}

inline const auto swaption_word = x3::raw[x3::string("ATM") | x3::string("M2") | x3::string("M1") |
                                          x3::string("P1") | x3::string("P2")];

/**
 * @brief Reads the swaption point that a provider separates with dots and ends with an equals
 * sign: the currency, the word SWVOL, the level's word, the expiry and the term, as in
 * USD.SWVOL.ATM.1Y.10Y=.
 *
 * @return Whether @p text is one such point; @p swaption holds it when it is.
 */
inline bool parse_dot_swaption(std::string_view text, swaption_quote& swaption) {
    std::string word;
    const auto grammar = currency_code[assign_to(swaption.currency)] >> x3::lit(".SWVOL.") >>
                         swaption_word[assign_to(word)] >> x3::lit('.') >>
                         period_tenor[assign_to(swaption.expiry)] >> x3::lit('.') >>
                         period_tenor[assign_to(swaption.term)] >> x3::lit('=');
    if (!parse_all(text, grammar))
        return false;
    swaption.strike_level = std::string(*swaption_level_of(word));
    return true;
}

/**
 * @brief A swaption point that can be written: a currency, a level the surface quotes, and an
 * expiry and a term that are periods.
 */
inline std::expected<void, notation_error> check_swaption(const swaption_quote& s) {
    if (!parse_all(s.currency, currency_code))
        return fail(notation_error::kind::not_representable,
                    "A swaption's currency is three capital letters, not '" + s.currency + "'.");
    if (!swaption_word_of(s.strike_level))
        return fail(notation_error::kind::not_representable,
                    "A swaption's strike level is ATM, -2, -1, +1 or +2, not '" + s.strike_level +
                        "'.");
    if (!parse_all(s.expiry, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "A swaption's expiry is a period such as 1M or 10Y, not '" + s.expiry + "'.");
    if (!parse_all(s.term, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "A swaption's term is a period such as 1Y or 30Y, not '" + s.term + "'.");
    return {};
}

/// The same point as a provider that writes it with dots and a final equals sign writes it.
inline std::string write_dot_swaption(const swaption_quote& s) {
    return s.currency + ".SWVOL." + std::string(*swaption_word_of(s.strike_level)) + "." +
           s.expiry + "." + s.term + "=";
}

/*
 * A cap point's strike, in the word a provider's id spells it with: ATM, or K and the strike in
 * whole basis points, as K300 for 0.03. A rate spelled in its own digits would carry a dot, which
 * the dotted ids use as their separator. The ids are synthetic: they follow each provider's style
 * and are not checked against a provider's own catalogue.
 */

/// The most basis points a strike word spells: K and at most five digits.
inline constexpr long long cap_most_basis_points = 99999;

/// The word a provider spells @p strike with, or none for a strike no word spells.
inline std::optional<std::string> cap_word_of(std::string_view strike) {
    if (strike == "ATM")
        return std::string("ATM");
    double rate = 0.0;
    const auto [end, error] = std::from_chars(strike.data(), strike.data() + strike.size(), rate);
    if (error != std::errc{} || end != strike.data() + strike.size() || !std::isfinite(rate) ||
        rate <= 0.0)
        return std::nullopt;
    const auto bp = std::llround(rate * 10000.0);
    // The strike is the shortest text of a whole number of basis points, so the word reads back
    // to the same text the surface's row and its quote's address spell.
    if (bp <= 0 || bp > cap_most_basis_points ||
        std::format("{}", static_cast<double>(bp) / 10000.0) != strike)
        return std::nullopt;
    return "K" + std::to_string(bp);
}

/// The strike a provider's @p word spells, which cap_word_of writes back to the same word.
inline std::string cap_strike_of(std::string_view word) {
    if (word == "ATM")
        return std::string("ATM");
    long long bp = 0;
    std::from_chars(word.data() + 1, word.data() + word.size(), bp);
    return std::format("{}", static_cast<double>(bp) / 10000.0);
}

inline const auto cap_word = x3::raw[x3::string("ATM") | (x3::char_('K') >> x3::char_("1-9") >>
                                                          x3::repeat(0, 4)[x3::digit])];

/// The parts of a cap's index: its currency, family and tenor, as USD-LIBOR-3M names them.
struct cap_index_parts final {
    std::string currency;
    std::string family;
    std::string tenor;
};

/// The parts of @p index, or none for a name that is not CCY-FAMILY or CCY-FAMILY-TENOR.
inline std::optional<cap_index_parts> cap_index_of(std::string_view index) {
    cap_index_parts parts;
    const auto grammar = currency_code[assign_to(parts.currency)] >> x3::lit('-') >>
                         upper_index_family[assign_to(parts.family)] >>
                         -(x3::lit('-') >> period_tenor[assign_to(parts.tenor)]);
    if (!parse_all(index, grammar))
        return std::nullopt;
    return parts;
}

/// The index name @p parts spell.
inline std::string cap_index_name(const cap_index_parts& parts) {
    return parts.currency + "-" + parts.family + (parts.tenor.empty() ? "" : "-" + parts.tenor);
}

/**
 * @brief A cap point that can be written: an index named CCY-FAMILY or CCY-FAMILY-TENOR, a
 * maturity that is a period, and a strike a word spells.
 */
inline std::expected<void, notation_error> check_cap(const cap_floor_quote& c) {
    if (!cap_index_of(c.index))
        return fail(notation_error::kind::not_representable,
                    "A cap's index is named as USD-LIBOR-3M or USD-SOFR, not '" + c.index + "'.");
    if (!parse_all(c.maturity, period_tenor))
        return fail(notation_error::kind::not_representable,
                    "A cap's maturity is a period such as 1Y or 10Y, not '" + c.maturity + "'.");
    if (!cap_word_of(c.strike))
        return fail(notation_error::kind::not_representable,
                    "A cap's strike is ATM or a positive whole number of basis points written as "
                    "a rate, such as 0.03, not '" +
                        c.strike + "'.");
    return {};
}

/**
 * @brief Reads the cap point that a provider separates with dots and ends with an equals sign:
 * the currency, the word CAPVOL, the family, the index tenor when the index has one, the maturity
 * and the strike's word, as in USD.CAPVOL.LIBOR.3M.5Y.K300=.
 *
 * @return Whether @p text is one such point; @p cap holds it when it is.
 */
inline bool parse_dot_cap(std::string_view text, cap_floor_quote& cap) {
    cap_index_parts index;
    std::string word;
    const auto head = currency_code[assign_to(index.currency)] >> x3::lit(".CAPVOL.") >>
                      upper_index_family[assign_to(index.family)] >> x3::lit('.');
    const auto tail = period_tenor[assign_to(cap.maturity)] >> x3::lit('.') >>
                      cap_word[assign_to(word)] >> x3::lit('=');
    // An index with a tenor has one more period before the maturity; a period is never a word, so
    // the two forms cannot be read as each other.
    if (!parse_all(text, head >> period_tenor[assign_to(index.tenor)] >> x3::lit('.') >> tail)) {
        index.tenor.clear();
        if (!parse_all(text, head >> tail))
            return false;
    }
    cap.index = cap_index_name(index);
    cap.strike = cap_strike_of(word);
    return true;
}

/// The same point as a provider that writes it with dots and a final equals sign writes it.
inline std::string write_dot_cap(const cap_floor_quote& c) {
    const auto index = *cap_index_of(c.index);
    return index.currency + ".CAPVOL." + index.family + "." +
           (index.tenor.empty() ? "" : index.tenor + ".") + c.maturity + "." +
           *cap_word_of(c.strike) + "=";
}

}

#endif
