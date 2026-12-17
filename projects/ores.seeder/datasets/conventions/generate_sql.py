#!/usr/bin/env python3
# -*- coding: utf-8 -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
"""Generate the DQ populate SQL of the refdata.conventions dataset.

Input:  conventions.tsv, beside this script: the curated convention set, one
        row per (kind, id), with the source of each row. methodology.txt,
        beside it, states how the set is curated.
Output: projects/ores.sql/populate/refdata/refdata_conventions_artefact_populate.sql

One artefact row is written per canonical entry, into the artefact table of the
entry's kind. The publish function resolves the artefact table to the live table
by name, so the generator only has to map the ORE XML field names in the
signature to the live table's columns.

The mapping and the value normalisers mirror
projects/ores.ore/core/src/domain/conventions_mapper.cpp, which is the
authority for how an ORE convention reaches the store. A value the mapper would
not accept makes this generator fail loudly instead of writing a bad row.

Each seeded row's oresmd_uri comes from oresmd_index_map.tsv in this directory:
the ORE index name the row carries, mapped to the oresmd fixing URI the codecs
produce for it. The map is generated once from the codecs and checked by the
marketdata codec tests, so it cannot drift from them silently. A name the map
does not hold fails the run and is named. A row whose id is not an ORE index
name, such as the OreStudio id EUR-ESTR, states its oresmd_uri in the table.
"""

import argparse
import csv
import re
import sys
from pathlib import Path

# --- Normalisers ------------------------------------------------------------
# Each mirrors a normalize_* function in conventions_mapper.cpp.

DAY_COUNTER = {
    "A360": "ACT/360",
    "ACT/360": "ACT/360",
    "Actual/360": "ACT/360",
    "Act/360": "ACT/360",
    "A360 (incl. last)": "ACT/360 (Incl Last)",
    "A365": "ACT/365.FIXED",
    "A365F": "ACT/365.FIXED",
    "ACT/365": "ACT/365.FIXED",
    "ACT/365.FIXED": "ACT/365.FIXED",
    "ACT/365L": "ACT/365L",
    "ACT/365 (Canadian Bond)": "Act/365 (Canadian Bond)",
    "T360": "T360",
    "30/360": "30/360",
    "ACT/nACT": "ACT/nACT",
    "30E/360": "30E/360",
    "30E/360.ISDA": "30E/360.ISDA",
    "30/360 (German)": "30/360 (German)",
    "30/360 (Italian)": "30/360 (Italian)",
    "ACT/ACT": "ACT/ACT.ISDA",
    "ACT/ACT.ISDA": "ACT/ACT.ISDA",
    "Actual/Actual (ISDA)": "ACT/ACT.ISDA",
    "ACT/ACT.ISMA": "ACT/ACT.ISMA",
    "ACT/ACT (ISMA)": "ACT/ACT.ISMA",
    "ACT/ACT (ICMA)": "ACT/ACT.ISMA",
    "ACT/ACT.AFB": "ACT/ACT.AFB",
    "1/1": "1/1",
    "BUS/252": "BUS/252",
    "Business/252": "BUS/252",
    "NL/365": "NL/365",
    "ACT/365 (JGB)": "Actual/365 (JGB)",
    "Simple": "Simple",
    "Year": "Year",
    "Month": "Month",
    "ACT/364": "ACT/364",
}

BDC = {
    "F": "Following",
    "Following": "Following",
    "MF": "ModifiedFollowing",
    "ModifiedFollowing": "ModifiedFollowing",
    "Modified Following": "ModifiedFollowing",
    "P": "Preceding",
    "Preceding": "Preceding",
    "MP": "ModifiedPreceding",
    "ModifiedPreceding": "ModifiedPreceding",
    "Modified Preceding": "ModifiedPreceding",
    "HMMF": "HalfMonthModifiedFollowing",
    "HalfMonthModifiedFollowing": "HalfMonthModifiedFollowing",
    "Half Month Modified Following": "HalfMonthModifiedFollowing",
    "Nearest": "Nearest",
    "Unadjusted": "Unadjusted",
    "U": "Unadjusted",
}

FREQUENCY = {
    "Once": "Once",
    "Z": "Once",
    "Annual": "Annual",
    "A": "Annual",
    "Semiannual": "Semiannual",
    "S": "Semiannual",
    "Quarterly": "Quarterly",
    "Q": "Quarterly",
    "Bimonthly": "Bimonthly",
    "B": "Bimonthly",
    "Monthly": "Monthly",
    "M": "Monthly",
    "Lunarmonth": "Lunarmonth",
    "L": "Lunarmonth",
    "Weekly": "Weekly",
    "W": "Weekly",
    "Daily": "Daily",
    "D": "Daily",
}

COMPOUNDING = {
    "Simple": "Simple",
    "Compounded": "Compounded",
    "Continuous": "Continuous",
    "SimpleThenCompounded": "SimpleThenCompounded",
}

DATE_RULE = {
    "Backward": "Backward",
    "Forward": "Forward",
    "Zero": "Zero",
    "ThirdWednesday": "ThirdWednesday",
    "Twentieth": "Twentieth",
    "TwentiethIMM": "TwentiethIMM",
    "OldCDS": "OldCDS",
    "CDS": "CDS",
    "CDS2015": "CDS2015",
    "ThirdThursday": "ThirdThursday",
    "ThirdFriday": "ThirdFriday",
    "MondayAfterThirdFriday": "MondayAfterThirdFriday",
    "TuesdayAfterThirdFriday": "TuesdayAfterThirdFriday",
    "LastWednesday": "LastWednesday",
    "EveryThursday": "EveryThursday",
}


class CalendarRefused(Exception):
    """A calendar the convention names stands for no platform calendar."""


# --- Calendars ---------------------------------------------------------------
# conventions.tsv keeps ORE's words, being a curation of ORE XML. The store holds
# platform calendar codes, so each calendar is translated here through the same
# calendar names data the ORE boundary reads, as calendar_names::to_platform does.

CALENDAR_SEED = Path(__file__).resolve().parents[4] / (
    "projects/ores.sql/populate/refdata/refdata_calendars_seed_populate.sql")
NAME_SEED = Path(__file__).resolve().parents[4] / (
    "projects/ores.sql/populate/refdata/refdata_calendar_names_populate.sql")
NULL_CALENDAR = "NullCalendar"
CALENDAR_JOINS = ("JoinHolidays", "JoinBusinessDays")
NAME_ROW = re.compile(
    r"\(ores_utility_system_tenant_id_fn\(\), '((?:[^']|'')+)', (?:null|'(?:[^']|'')*'), "
    r"(null|'(?:[^']|'')*'), \d+,")
CALENDAR_CODE_ROW = re.compile(r"^\s*\(v_dataset_id, v_tenant_id, '([^']+)', \d+,", re.M)

# The decoded columns that hold a calendar.
DECODED_CALENDARS = {"peak_calendar", "averaging_pricing_calendar"}

# A joint calendar column is held as one row per member, in a table of its own.
# kind -> (xml field, member table stem)
JOINT_CALENDARS = {
    "IborIndex": ("FixingCalendar", "ibor_index_convention_fixing_calendars"),
    "Swap": ("FixedCalendar", "swap_convention_fixed_calendars"),
}


def load_calendar_codes(name_seed=NAME_SEED, calendar_seed=CALENDAR_SEED):
    """Each name ORE accepts for one platform calendar, with that calendar's code."""
    codes = set(CALENDAR_CODE_ROW.findall(calendar_seed.read_text(encoding="utf-8")))
    if not codes:
        raise GenError(f"found no calendar in {calendar_seed.name}; its layout changed")
    found = {NULL_CALENDAR: NULL_CALENDAR}
    for name, expression in NAME_ROW.findall(name_seed.read_text(encoding="utf-8")):
        if expression == "null":
            continue
        expression = expression[1:-1].replace("''", "'")
        if not expression or "," in expression:
            continue
        if expression not in codes and expression != NULL_CALENDAR:
            raise GenError(f"{name_seed.name} resolves {name!r} to {expression}, "
                           f"which {calendar_seed.name} does not define")
        found[name.replace("''", "'")] = expression
    if len(found) == 1:
        raise GenError(f"found no calendar name in {name_seed.name}; its layout changed")
    return found


def calendar_members(ore_calendar, codes):
    """The platform codes of the calendar ORE states, in its order."""
    text = ore_calendar.strip()
    if not text:
        return []
    for join in CALENDAR_JOINS:
        rest = text[len(join):].strip() if text.startswith(join) else ""
        if rest.startswith("(") and rest.endswith(")"):
            text = rest[1:-1]
            break
    members = []
    for member in (m.strip() for m in text.split(",")):
        if member not in codes:
            raise CalendarRefused(
                f"the ORE calendar {member!r} stands for no calendar the platform defines")
        members.append(codes[member])
    return members


def platform_calendar(ore_calendar, codes):
    """The platform calendar expression for the calendar ORE states."""
    return ",".join(calendar_members(ore_calendar, codes))


class GenError(Exception):
    pass


def norm(table, kind, field, value):
    try:
        return table[value]
    except KeyError:
        raise GenError(
            f"{kind}.{field}: cannot normalise {value!r}; "
            "extend the table in generate_sql.py"
        )


def parse_int(kind, field, value):
    try:
        return str(int(value))
    except ValueError:
        raise GenError(f"{kind}.{field}: {value!r} is not an integer")


def parse_float(kind, field, value):
    try:
        return repr(float(value))
    except ValueError:
        raise GenError(f"{kind}.{field}: {value!r} is not a number")


def parse_bool(kind, field, value):
    return "true" if value.strip().lower() in ("true", "y", "yes", "1") else "false"


def parse_text(kind, field, value):
    return value


PARSERS = {
    "text": parse_text,
    "int": parse_int,
    "float": parse_float,
    "bool": parse_bool,
    "daycounter": lambda k, f, v: norm(DAY_COUNTER, k, f, v),
    "bdc": lambda k, f, v: norm(BDC, k, f, v),
    "frequency": lambda k, f, v: norm(FREQUENCY, k, f, v),
    "compounding": lambda k, f, v: norm(COMPOUNDING, k, f, v),
    "daterule": lambda k, f, v: norm(DATE_RULE, k, f, v),
}

# --- Kind specifications ----------------------------------------------------
# kind -> (table stem, [(xml field, column, parser type), ...])
# The table stem expands to ores_refdata_<stem>_conventions_tbl and
# ores_dq_<stem>_conventions_artefact_tbl.

KINDS = {
    "AverageOIS": ("average_ois", [
        ("SpotLag", "spot_lag", "int"),
        ("FixedTenor", "fixed_tenor", "text"),
        ("FixedDayCounter", "fixed_day_count_fraction", "daycounter"),
        ("FixedCalendar", "fixed_calendar", "calendar"),
        ("FixedConvention", "fixed_convention", "bdc"),
        ("FixedPaymentConvention", "fixed_payment_convention", "bdc"),
        ("FixedFrequency", "fixed_frequency", "frequency"),
        ("Index", "index", "text"),
        ("OnTenor", "on_tenor", "text"),
        ("RateCutoff", "rate_cutoff", "text"),
    ]),
    "BMABasisSwap": ("bma_basis_swap", [
        ("Index", "index", "text"),
        ("BMAIndex", "bma_index", "text"),
        ("BMAPaymentLag", "bma_payment_lag", "int"),
        ("IndexPaymentLag", "index_payment_lag", "int"),
        ("IndexSettlementDays", "index_settlement_days", "int"),
        ("IndexPaymentPeriod", "index_payment_period", "text"),
        ("OvernightLockoutDays", "overnight_lockout_days", "int"),
    ]),
    "BondYield": ("bond_yield", [
        ("Compounding", "compounding", "compounding"),
        ("Frequency", "frequency", "frequency"),
        ("PriceType", "price_type", "text"),
        ("Accuracy", "accuracy", "float"),
        ("MaxEvaluations", "max_evaluations", "int"),
        ("Guess", "guess", "float"),
    ]),
    "CDS": ("cds", [
        ("SettlementDays", "settlement_days", "int"),
        ("Calendar", "calendar", "calendar"),
        ("Frequency", "frequency", "frequency"),
        ("PaymentConvention", "payment_convention", "bdc"),
        ("Rule", "rule", "daterule"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("SettlesAccrual", "settles_accrual", "bool"),
        ("PaysAtDefaultTime", "pays_at_default_time", "bool"),
    ]),
    "CmsSpreadOption": ("cms_spread_option", [
        ("ForwardStart", "forward_start", "text"),
        ("SpotDays", "spot_days", "text"),
        ("SwapTenor", "swap_tenor", "text"),
        ("FixingDays", "fixing_days", "int"),
        ("Calendar", "calendar", "calendar"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("RollConvention", "roll_convention", "bdc"),
    ]),
    "CommodityForward": ("commodity_forward", [
        ("SpotDays", "spot_days", "int"),
        ("PointsFactor", "points_factor", "float"),
        ("AdvanceCalendar", "advance_calendar", "calendar"),
        ("SpotRelative", "spot_relative", "bool"),
        ("DeliveryLocation", "delivery_location", "text"),
        ("BusinessDayConvention", "business_day_convention", "bdc"),
        ("Outright", "outright", "bool"),
    ]),
    "Deposit": ("deposit", [
        ("IndexBased", "index_based", "bool"),
        ("Index", "index", "text"),
        ("Calendar", "calendar", "calendar"),
        ("Convention", "convention", "bdc"),
        ("EOM", "end_of_month", "bool"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("SettlementDays", "settlement_days", "int"),
    ]),
    "FRA": ("fra", [
        ("Index", "index", "text"),
    ]),
    "Future": ("future", [
        ("Index", "index", "text"),
        ("DateGenerationRule", "date_generation_rule", "text"),
        ("OvernightIndexFutureNettingType", "netting_type", "text"),
        ("Calendar", "calendar", "calendar"),
        ("OvernightIndexTenor", "overnight_index_tenor", "text"),
    ]),
    "FxOption": ("fx_option", [
        ("FXConventionID", "fx_convention_id", "text"),
        ("AtmType", "atm_type", "text"),
        ("DeltaType", "delta_type", "text"),
        ("SwitchTenor", "switch_tenor", "text"),
        ("LongTermAtmType", "long_term_atm_type", "text"),
        ("LongTermDeltaType", "long_term_delta_type", "text"),
        ("RiskReversalInFavorOf", "risk_reversal_in_favor_of", "text"),
        ("ButterflyStyle", "butterfly_style", "text"),
    ]),
    "IborIndex": ("ibor_index", [
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("SettlementDays", "settlement_days", "int"),
        ("BusinessDayConvention", "business_day_convention", "bdc"),
        ("EndOfMonth", "end_of_month", "bool"),
    ]),
    "InflationSwap": ("inflation_swap", [
        ("FixCalendar", "fix_calendar", "calendar"),
        ("FixConvention", "fix_convention", "bdc"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("Index", "index", "text"),
        ("Interpolated", "interpolated", "bool"),
        ("ObservationLag", "observation_lag", "text"),
        ("AdjustInflationObservationDates", "adjust_inflation_observation_dates", "bool"),
        ("InflationCalendar", "inflation_calendar", "calendar"),
        ("InflationConvention", "inflation_convention", "bdc"),
        ("PublicationRoll", "publication_roll", "text"),
        ("StartDelay", "start_delay", "text"),
        ("StartDelayConvention", "start_delay_convention", "bdc"),
    ]),
    # PowerLoadProfileData is decoded by decode_intraday_power_load, not by a
    # one-to-one field map.
    "IntradayPowerLoad": ("intraday_power_load", []),
    "OIS": ("ois", [
        ("SpotLag", "spot_lag", "int"),
        ("Index", "index", "text"),
        ("FixedDayCounter", "fixed_day_count_fraction", "daycounter"),
        ("FixedCalendar", "fixed_calendar", "calendar"),
        ("PaymentLag", "payment_lag", "int"),
        ("EOM", "end_of_month", "bool"),
        ("FixedFrequency", "fixed_frequency", "frequency"),
        ("FixedConvention", "fixed_convention", "bdc"),
        ("FixedPaymentConvention", "fixed_payment_convention", "bdc"),
        ("Rule", "rule", "daterule"),
        ("PaymentCalendar", "payment_calendar", "calendar"),
        ("RateCutoff", "rate_cutoff", "int"),
    ]),
    "OvernightIndex": ("overnight_index", [
        ("FixingCalendar", "fixing_calendar", "calendar"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("SettlementDays", "settlement_days", "int"),
    ]),
    "Swap": ("swap", [
        ("FixedFrequency", "fixed_frequency", "frequency"),
        ("FixedConvention", "fixed_convention", "bdc"),
        ("FixedDayCounter", "fixed_day_count_fraction", "daycounter"),
        ("Index", "index", "text"),
        ("FloatFrequency", "float_frequency", "frequency"),
        ("SubPeriodsCouponType", "sub_periods_coupon_type", "text"),
    ]),
    "SwapIndex": ("swap_index", [
        ("Conventions", "conventions", "text"),
        ("FixingCalendar", "fixing_calendar", "calendar"),
    ]),
    "TenorBasisTwoSwap": ("tenor_basis_two_swap", [
        ("Calendar", "calendar", "calendar"),
        ("LongFixedFrequency", "long_fixed_frequency", "frequency"),
        ("LongFixedConvention", "long_fixed_convention", "bdc"),
        ("LongFixedDayCounter", "long_fixed_day_count_fraction", "daycounter"),
        ("LongIndex", "long_index", "text"),
        ("ShortFixedFrequency", "short_fixed_frequency", "frequency"),
        ("ShortFixedConvention", "short_fixed_convention", "bdc"),
        ("ShortFixedDayCounter", "short_fixed_day_count_fraction", "daycounter"),
        ("ShortIndex", "short_index", "text"),
        ("LongMinusShort", "long_minus_short", "bool"),
    ]),
    "Zero": ("zero", [
        ("TenorBased", "tenor_based", "bool"),
        ("DayCounter", "day_count_fraction", "daycounter"),
        ("Compounding", "compounding", "compounding"),
        ("CompoundingFrequency", "compounding_frequency", "frequency"),
        ("TenorCalendar", "tenor_calendar", "calendar"),
        ("SpotLag", "spot_lag", "int"),
        ("SpotCalendar", "spot_calendar", "calendar"),
        ("RollConvention", "roll_convention", "bdc"),
        ("EOM", "end_of_month", "bool"),
    ]),
    "ZeroInflationIndex": ("zero_inflation_index", [
        ("RegionName", "region_name", "text"),
        ("RegionCode", "region_code", "text"),
        ("Revised", "revised", "bool"),
        ("Frequency", "frequency", "frequency"),
        ("AvailabilityLag", "availability_lag", "text"),
        ("Currency", "currency", "text"),
    ]),
}

# Kinds deliberately not seeded, with the reason stated in the generated file.
CUT_KINDS = {
    "FX": "FX conventions are world data already carried by the "
          "refdata.currency_pair_conventions dataset; there is no party-scoped "
          "FX convention table.",
    "IntradayPowerLoad": "the PowerLoadProfileData field is a nested load "
          "profile whose stored form is a bespoke encoding; mapping it is a "
          "task of its own.",
}

# Kinds whose live shape is a composite: one canonical entry becomes a central
# convention row plus one row in each part table its parts_of names. Each live
# table gets its own artefact table, and a part names the central row by its
# name and kind rather than by a uuid, because the uuid is made by the publish.
#
# A tenor basis swap fills exactly one of its two parts, and the form is the
# mapper's choice: a row that carries PayIndex or ReceiveIndex is the paying and
# receiving form, every other row is the long and short form. A cross-currency
# fix-float swap and a cross-currency basis swap each fill all three of their
# parts. A commodity future fills its contract terms, and each optional part
# only when the row states that block.
def tenor_basis_swap_parts(fields):
    pay_receive = (fields.get("PayIndex", "").strip()
                   or fields.get("ReceiveIndex", "").strip())
    return ["pay_receive" if pay_receive else "long_short"]


COMMODITY_FUTURE_OPTION_FIELDS = (
    "OptionExpiryMonthLag", "OptionContractFrequency", "OptionExpiryOffset",
    "OptionCalendarDaysBefore", "OptionMinBusinessDaysBefore", "OptionExpiryDay",
    "OptionExpiryLastWeekdayOfMonth", "OptionExpiryWeeklyDayOfTheWeek",
    "OptionBusinessDayConvention", "OptionUnderlyingFutureConvention",
)


def commodity_future_parts(fields):
    decoded = decode_commodity_future(fields)
    parts = ["contract_terms"]
    if any(c.startswith("anchor_") for c in decoded):
        parts.append("expiry_anchor")
    if (any(fields.get(f, "").strip() for f in COMMODITY_FUTURE_OPTION_FIELDS)
            or "option_continuation_mappings" in decoded):
        parts.append("option_expiry")
    if "off_peak_index" in decoded:
        parts.append("off_peak_index")
    if "averaging_commodity_name" in decoded:
        parts.append("averaging_terms")
    return parts


COMPOSITE_KINDS = {
    "CommodityFuture": {
        "kind_code": "COMMODITY_FUTURE",
        "central_table": "ores_dq_conventions_artefact_tbl",
        "parts_of": commodity_future_parts,
        "parts": {
            "contract_terms": {
                "table":
                    "ores_dq_commodity_future_contract_terms_artefact_tbl",
                "mapping": [
                    ("ContractFrequency", "contract_frequency", "frequency"),
                    ("Calendar", "calendar", "calendar"),
                    ("ExpiryCalendar", "expiry_calendar", "calendar"),
                    ("ExpiryMonthLag", "expiry_month_lag", "int"),
                    ("OneContractMonth", "one_contract_month", "text"),
                    ("OffsetDays", "offset_days", "int"),
                    ("BusinessDayConvention", "business_day_convention", "bdc"),
                    ("AdjustBeforeOffset", "adjust_before_offset", "bool"),
                    ("IsAveraging", "is_averaging", "bool"),
                    (None, "valid_contract_months", "decoded"),
                    ("HoursPerDay", "hours_per_day", "int"),
                    ("IndexName", "index_name", "text"),
                    ("SavingsTime", "savings_time", "text"),
                    ("DeliveryLocation", "delivery_location", "text"),
                    ("BalanceOfTheMonth", "balance_of_the_month", "bool"),
                    ("BalanceOfTheMonthPricingCalendar",
                     "balance_of_the_month_pricing_calendar", "calendar"),
                    (None, "prohibited_expiries", "decoded"),
                    (None, "future_continuation_mappings", "decoded"),
                ],
            },
            "expiry_anchor": {
                "table":
                    "ores_dq_commodity_future_expiry_anchors_artefact_tbl",
                "mapping": [
                    (None, "anchor_day_of_month", "decoded"),
                    (None, "anchor_calendar_days_before", "decoded"),
                    (None, "anchor_business_days_after", "decoded"),
                    (None, "anchor_nth_nth", "decoded"),
                    (None, "anchor_nth_weekday", "decoded"),
                    (None, "anchor_last_weekday", "decoded"),
                    (None, "anchor_weekly_day_of_the_week", "decoded"),
                ],
            },
            "option_expiry": {
                "table":
                    "ores_dq_commodity_future_option_expiries_artefact_tbl",
                "mapping": [
                    ("OptionExpiryMonthLag", "option_expiry_month_lag", "int"),
                    ("OptionContractFrequency", "option_contract_frequency",
                     "frequency"),
                    ("OptionExpiryOffset", "option_expiry_offset", "int"),
                    ("OptionCalendarDaysBefore", "option_calendar_days_before",
                     "int"),
                    ("OptionMinBusinessDaysBefore",
                     "option_min_business_days_before", "int"),
                    ("OptionExpiryDay", "option_expiry_day", "int"),
                    ("OptionExpiryLastWeekdayOfMonth",
                     "option_expiry_last_weekday_of_month", "text"),
                    ("OptionExpiryWeeklyDayOfTheWeek",
                     "option_expiry_weekly_day_of_the_week", "text"),
                    ("OptionBusinessDayConvention",
                     "option_business_day_convention", "bdc"),
                    ("OptionUnderlyingFutureConvention",
                     "option_underlying_future_convention", "text"),
                    (None, "option_continuation_mappings", "decoded"),
                ],
            },
            "off_peak_index": {
                "table":
                    "ores_dq_commodity_future_off_peak_indexes_artefact_tbl",
                "mapping": [
                    (None, "off_peak_index", "decoded"),
                    (None, "peak_index", "decoded"),
                    (None, "off_peak_hours", "decoded"),
                    (None, "peak_calendar", "decoded"),
                ],
            },
            "averaging_terms": {
                "table":
                    "ores_dq_commodity_future_averaging_terms_artefact_tbl",
                "mapping": [
                    (None, "averaging_commodity_name", "decoded"),
                    (None, "averaging_period", "decoded"),
                    (None, "averaging_pricing_calendar", "decoded"),
                    (None, "averaging_conventions", "decoded"),
                    (None, "averaging_use_business_days", "decoded"),
                    (None, "averaging_delivery_roll_days", "decoded"),
                    (None, "averaging_future_month_offset", "decoded"),
                    (None, "averaging_daily_expiry_offset", "decoded"),
                ],
            },
        },
    },
    "CrossCurrencyBasis": {
        "kind_code": "CROSS_CURRENCY_BASIS",
        "central_table": "ores_dq_conventions_artefact_tbl",
        "parts_of": lambda fields: ["swap_terms", "settlement_calendar", "flat_leg",
                                    "spread_leg"],
        "parts": {
            "settlement_calendar": {
                "table":
                    "ores_dq_cross_currency_basis_calendars_artefact_tbl",
                "members": "SettlementCalendar",
            },
            "swap_terms": {
                "table":
                    "ores_dq_cross_currency_basis_swap_terms_artefact_tbl",
                "mapping": [
                    ("SettlementDays", "settlement_days", "int"),
                    ("RollConvention", "roll_convention", "bdc"),
                    ("EOM", "eom", "bool"),
                    ("IsResettable", "is_resettable", "bool"),
                ],
            },
            "flat_leg": {
                "table":
                    "ores_dq_cross_currency_basis_flat_legs_artefact_tbl",
                "mapping": [
                    ("FlatIndex", "flat_index", "text"),
                    ("FlatIndexIsResettable", "flat_index_is_resettable",
                     "bool"),
                    ("FlatTenor", "flat_tenor", "text"),
                    ("FlatPaymentLag", "flat_payment_lag", "int"),
                    ("FlatIncludeSpread", "flat_include_spread", "bool"),
                    ("FlatLookback", "flat_lookback", "text"),
                    ("FlatFixingDays", "flat_fixing_days", "int"),
                    ("FlatRateCutoff", "flat_rate_cutoff", "int"),
                    ("FlatIsAveraged", "flat_is_averaged", "bool"),
                    ("FlatObservationShift", "flat_observation_shift", "bool"),
                ],
            },
            "spread_leg": {
                "table":
                    "ores_dq_cross_currency_basis_spread_legs_artefact_tbl",
                "mapping": [
                    ("SpreadIndex", "spread_index", "text"),
                    ("SpreadTenor", "spread_tenor", "text"),
                    ("SpreadPaymentLag", "spread_payment_lag", "int"),
                    ("SpreadIncludeSpread", "spread_include_spread", "bool"),
                    ("SpreadLookback", "spread_lookback", "text"),
                    ("SpreadFixingDays", "spread_fixing_days", "int"),
                    ("SpreadRateCutoff", "spread_rate_cutoff", "int"),
                    ("SpreadIsAveraged", "spread_is_averaged", "bool"),
                    ("SpreadObservationShift", "spread_observation_shift", "bool"),
                ],
            },
        },
    },
    "CrossCurrencyFixFloat": {
        "kind_code": "CROSS_CURRENCY_FIX_FLOAT",
        "central_table": "ores_dq_conventions_artefact_tbl",
        "parts_of": lambda fields: ["swap_terms", "settlement_calendar", "fixed_leg",
                                    "float_leg"],
        "parts": {
            "settlement_calendar": {
                "table":
                    "ores_dq_cross_currency_fix_float_calendars_artefact_tbl",
                "members": "SettlementCalendar",
            },
            "swap_terms": {
                "table":
                    "ores_dq_cross_currency_fix_float_swap_terms_artefact_tbl",
                "mapping": [
                    ("SettlementDays", "settlement_days", "int"),
                    ("SettlementConvention", "settlement_convention", "bdc"),
                    ("EOM", "eom", "bool"),
                    ("IsResettable", "is_resettable", "bool"),
                ],
            },
            "fixed_leg": {
                "table":
                    "ores_dq_cross_currency_fix_float_fixed_legs_artefact_tbl",
                "mapping": [
                    ("FixedCurrency", "fixed_currency", "text"),
                    ("FixedFrequency", "fixed_frequency", "frequency"),
                    ("FixedConvention", "fixed_convention", "bdc"),
                    ("FixedDayCounter", "fixed_day_count_fraction",
                     "daycounter"),
                ],
            },
            "float_leg": {
                "table":
                    "ores_dq_cross_currency_fix_float_float_legs_artefact_tbl",
                "mapping": [
                    ("Index", "index", "text"),
                    ("FloatIndexIsResettable", "float_index_is_resettable",
                     "bool"),
                    ("IncludeSpread", "include_spread", "bool"),
                    ("Lookback", "lookback", "text"),
                    ("FixingDays", "fixing_days", "int"),
                    ("RateCutoff", "rate_cutoff", "int"),
                    ("IsAveraged", "is_averaged", "bool"),
                    ("ObservationShift", "observation_shift", "bool"),
                ],
            },
        },
    },
    "TenorBasisSwap": {
        "kind_code": "TENOR_BASIS_SWAP",
        "central_table": "ores_dq_conventions_artefact_tbl",
        "parts_of": tenor_basis_swap_parts,
        "parts": {
            "pay_receive": {
                "table":
                    "ores_dq_tenor_basis_swap_pay_receives_artefact_tbl",
                "mapping": [
                    ("PayIndex", "pay_index", "text"),
                    ("PayFrequency", "pay_frequency", "text"),
                    ("ReceiveIndex", "receive_index", "text"),
                    ("ReceiveFrequency", "receive_frequency", "text"),
                    ("SpreadOnRec", "spread_on_rec", "bool"),
                    ("IncludeSpread", "include_spread", "bool"),
                    ("SubPeriodsCouponType", "sub_periods_coupon_type", "text"),
                    ("PayIsAveraged", "pay_is_averaged", "bool"),
                    ("RecIsAveraged", "rec_is_averaged", "bool"),
                ],
            },
            "long_short": {
                "table":
                    "ores_dq_tenor_basis_swap_long_shorts_artefact_tbl",
                "mapping": [
                    ("LongIndex", "long_index", "text"),
                    ("LongPayTenor", "long_pay_tenor", "text"),
                    ("ShortIndex", "short_index", "text"),
                    ("ShortPayTenor", "short_pay_tenor", "text"),
                    ("SpreadOnShort", "spread_on_short", "bool"),
                    ("IncludeSpread", "include_spread", "bool"),
                    ("SubPeriodsCouponType", "sub_periods_coupon_type", "text"),
                ],
            },
        },
    },
}

# Columns that are world data: the live table has no party_id.
WORLD_KINDS = {"ibor_index", "overnight_index"}

# --- The oresmd index map ---------------------------------------------------
# Every ORE index name the canonical set references maps to the oresmd fixing
# URI the two codecs produce for it:
# ore_index_codec::read(name) then oresmd_uri_codec::write_index(index), both in
# projects/ores.marketdata/core. The map is generated once from the codecs,
# committed beside this script, and round-tripped by the marketdata codec tests,
# so a codec change that moved a URI fails that test rather than the seed.

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
DEFAULT_MAP = HERE / "oresmd_index_map.tsv"
DEFAULT_TSV = HERE / "conventions.tsv"
DEFAULT_OUT = (ROOT / "projects" / "ores.sql" / "populate" / "refdata" /
               "refdata_conventions_artefact_populate.sql")
METHODOLOGY_FILE = HERE / "methodology.txt"

DATASET_CODE = "refdata.conventions"
METHODOLOGY = "Convention Curation Methodology"
METHODOLOGY_DESCRIPTION = ("How the one convention set is curated from the ORE examples, the "
                           "ORE engine and the index administrators, and how a change or an ORE "
                           "upgrade reaches it")
METHODOLOGY_URL = ("https://github.com/OreStudio/OreStudio/tree/main/projects/ores.seeder/"
                   "datasets/conventions")

# The signature fields that hold an ORE index name, and the kinds whose id is
# the index name itself. Together they are the canonical index reference set the
# map must cover.
INDEX_FIELDS = ("Index", "BMAIndex", "FlatIndex", "SpreadIndex", "IndexName",
                "PayIndex", "ReceiveIndex", "LongIndex", "ShortIndex")
INDEX_KINDS = ("IborIndex", "OvernightIndex", "ZeroInflationIndex", "SwapIndex")

# The field a row's single oresmd_uri is written from, in priority order, when
# the kind does not define the index in its id. The model doc string names the
# same field. A kind absent here names no index, so its rows carry no URI: it is
# a requirement, per the model doc string. An atomised kind is not a flat row
# and is not listed here: its central row stages no URI, because the index the
# kind names lives on one of its parts.
PRIMARY_INDEX = {
    "AverageOIS": ("Index",),
    "BMABasisSwap": ("Index", "BMAIndex"),
    "Deposit": ("Index",),
    "FRA": ("Index",),
    "Future": ("Index",),
    "InflationSwap": ("Index",),
    "OIS": ("Index",),
    "Swap": ("Index",),
    "TenorBasisTwoSwap": ("LongIndex", "ShortIndex"),
}


def load_index_map(path):
    """The committed ore_name -> oresmd URI table, or why it cannot be read."""
    try:
        lines = Path(path).read_text(encoding="utf-8").splitlines()
    except OSError as exc:
        raise GenError(f"cannot read the index map {path}: {exc}")
    index_map = {}
    for number, line in enumerate(lines, 1):
        if not line.strip():
            continue
        parts = line.split("\t")
        if len(parts) != 2 or not parts[0] or not parts[1]:
            raise GenError(
                f"{path}:{number}: not 'ore_name<TAB>oresmd_uri': {line!r}")
        index_map[parts[0]] = parts[1]
    return index_map


def primary_index_name(kind, id_value, fields):
    """The index name one row's oresmd_uri is written from, or None."""
    if kind in INDEX_KINDS:
        return id_value
    for field in PRIMARY_INDEX.get(kind, ()):
        if fields.get(field, "").strip():
            return fields[field]
    return None


def referenced_index_names(kind, id_value, fields):
    """Every index name one canonical row references."""
    names = {fields[f] for f in INDEX_FIELDS if fields.get(f, "").strip()}
    if kind in INDEX_KINDS:
        names.add(id_value)
    return names


def check_index_references(rows, index_map):
    """Fail on any index name a seeded row references but the map omits."""
    missing = {}
    for row in rows:
        kind = row["kind"]
        if kind not in KINDS and kind not in COMPOSITE_KINDS:
            continue
        fields = parse_signature(row["signature"])
        for name in referenced_index_names(kind, row["id"], fields):
            if name not in index_map:
                missing.setdefault(name, f"{kind} {row['id']}")
    if missing:
        detail = ", ".join(f"{n!r} ({w})" for n, w in sorted(missing.items()))
        raise GenError("index names not in the map: " + detail)


def parse_signature(signature):
    """Split a signature into {field: value}. The tool joins fields with ' ; '."""
    out = {}
    for part in signature.split(" ; "):
        if "=" not in part:
            continue
        name, value = part.split("=", 1)
        out[name] = value
    return out


def split_nested(value, sep="/"):
    """Split a nested value into [(key, value)] on the first '=' of each token."""
    pairs = []
    for token in value.split(sep):
        if "=" in token:
            k, v = token.split("=", 1)
            pairs.append((k, v))
    return pairs


def decode_commodity_future(fields):
    """Decode the nested CommodityFuture fields into their stored columns."""
    out = {}

    val = fields.get("AnchorDay")
    if val:
        for k, v in split_nested(val):
            if k == "NthWeekday":
                for k2, v2 in split_nested(v):
                    if k2 == "Nth":
                        out["anchor_nth_nth"] = str(int(v2))
                    elif k2 == "Weekday":
                        out["anchor_nth_weekday"] = v2
            elif k == "DayOfMonth":
                out["anchor_day_of_month"] = str(int(v))
            elif k == "CalendarDaysBefore":
                out["anchor_calendar_days_before"] = str(int(v))
            elif k == "BusinessDaysAfter":
                out["anchor_business_days_after"] = str(int(v))
            elif k == "LastWeekday":
                out["anchor_last_weekday"] = v
            elif k == "WeeklyDayOfTheWeek":
                out["anchor_weekly_day_of_the_week"] = v

    val = fields.get("ValidContractMonths")
    if val:
        months = [v for k, v in split_nested(val) if k == "Month"]
        if months:
            out["valid_contract_months"] = ",".join(months)

    val = fields.get("OffPeakPowerIndexData")
    if val:
        for k, v in split_nested(val):
            if k == "OffPeakHours":
                out["off_peak_hours"] = repr(float(v))
            elif k == "OffPeakIndex":
                out["off_peak_index"] = v
            elif k == "PeakCalendar":
                out["peak_calendar"] = v
            elif k == "PeakIndex":
                out["peak_index"] = v

    val = fields.get("AveragingData")
    if val:
        for k, v in split_nested(val):
            if k == "CommodityName":
                out["averaging_commodity_name"] = v
            elif k == "Conventions":
                out["averaging_conventions"] = v
            elif k == "Period":
                out["averaging_period"] = v
            elif k == "PricingCalendar":
                out["averaging_pricing_calendar"] = v
            elif k == "UseBusinessDays":
                out["averaging_use_business_days"] = parse_bool(
                    "CommodityFuture", "AveragingData.UseBusinessDays", v)
            elif k == "DeliveryRollDays":
                out["averaging_delivery_roll_days"] = str(int(v))
            elif k == "FutureMonthOffset":
                out["averaging_future_month_offset"] = str(int(v))
            elif k == "DailyExpiryOffset":
                out["averaging_daily_expiry_offset"] = str(int(v))

    val = fields.get("ProhibitedExpiries")
    if val:
        if val.startswith("Dates="):
            val = val[len("Dates="):]
        dates = [v for k, v in split_nested(val) if k == "Date"]
        if dates:
            out["prohibited_expiries"] = ",".join(dates)

    for field, column in (("FutureContinuationMappings", "future_continuation_mappings"),
                          ("OptionContinuationMappings", "option_continuation_mappings")):
        val = fields.get(field)
        if not val:
            continue
        pairs = []
        cur = {}
        for k, v in split_nested(val):
            if k == "ContinuationMapping":
                cur = {}
            elif k == "From":
                cur["from"] = v
            elif k == "To":
                cur["to"] = v
                if "from" in cur:
                    pairs.append(f"{int(cur['from'])}:{int(cur['to'])}")
        if pairs:
            out[column] = ",".join(pairs)

    return out


def decode_intraday_power_load(fields):
    """Decode PowerLoadProfileData into the two stored profile columns."""
    val = fields.get("PowerLoadProfileData")
    out = {}
    if not val:
        return out

    # explicit_load_profile: '<date>|<f>,<f>,...;<date>|...'
    explicit = []
    for m in re.finditer(
            r"LoadProfileDatum=Date=(\d{4}-\d{2}-\d{2})"
            r"((?:/LoadFactors=(?:LoadFactor=\d+/?)+)+)", val):
        factors = re.findall(r"LoadFactor=(\d+)", m.group(2))
        explicit.append(m.group(1) + "|" + ",".join(factors))
    if explicit:
        out["explicit_load_profile"] = ";".join(explicit)

    # business_day_load_rules: '<date>|<cal>|<f>,...|<f>,...'
    rules = []
    for m in re.finditer(
            r"LoadProfileBusinessDayRule="
            r"BusinessDayLoadFactors=(?:LoadFactor=\d+/?)+"
            r"/Calendar=([^/]+)/Date=(\d{4}-\d{2}-\d{2})", val):
        rules.append(m.group(2) + "|" + m.group(1) + "||")
    if rules:
        out["business_day_load_rules"] = ";".join(rules)
    return out


NESTED = {
    "CommodityFuture": decode_commodity_future,
    "IntradayPowerLoad": decode_intraday_power_load,
}


def sql_literal(value):
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, (int, float)):
        return repr(value)
    return "'" + value.replace("'", "''") + "'"


def parsed_field(kind, field, ptype, raw, codes):
    """A field's value as the store holds it."""
    if ptype == "text":
        return raw
    if ptype == "calendar":
        return platform_calendar(raw, codes) or None
    return PARSERS[ptype](kind, field, raw)


def platform_load_rules(raw, codes):
    """business_day_load_rules with the calendar of each rule in platform codes."""
    rules = []
    for rule in raw.split(";"):
        parts = rule.split("|")
        if len(parts) > 1:
            parts[1] = platform_calendar(parts[1], codes)
        rules.append("|".join(parts))
    return ";".join(rules)


def decoded_field(column, raw, codes):
    if raw is not None and column in DECODED_CALENDARS:
        return platform_calendar(raw, codes)
    if raw is not None and column == "business_day_load_rules":
        return platform_load_rules(raw, codes)
    return raw


def build_rows(rows, kind, spec, index_map, codes, refused):
    """Return [(id, {column: sql literal}, stem, members)] for one kind.

    members holds the platform codes of the kind's joint calendar, if it has one.
    A convention naming a calendar the platform lacks is left out and listed in
    refused with the reason.
    """
    stem, mapping = spec
    nested = NESTED.get(kind)
    joint = JOINT_CALENDARS.get(kind)
    out = []
    for row in rows:
        if row["kind"] != kind:
            continue
        fields = parse_signature(row["signature"])
        values = {"id": sql_literal(row["id"])}
        try:
            for field, column, ptype in mapping:
                if field not in fields:
                    continue
                values[column] = sql_literal(
                    parsed_field(kind, field, ptype, fields[field], codes))
            if nested:
                for column, raw in nested(fields).items():
                    values[column] = sql_literal(decoded_field(column, raw, codes))
            members = (calendar_members(fields[joint[0]], codes)
                       if joint and joint[0] in fields else [])
        except CalendarRefused as exc:
            refused.append((kind, row["id"], str(exc)))
            continue
        name = primary_index_name(kind, row["id"], fields)
        if name is not None:
            if name not in index_map:
                raise GenError(
                    f"{kind} {row['id']}: index {name!r} is not in the index "
                    f"map {DEFAULT_MAP.name}; regenerate it from the codec")
            values["oresmd_uri"] = sql_literal(index_map[name])
        out.append((row["id"], values, stem, members))
    return out


def build_composite_rows(rows, kind, codes, refused):
    """Return the staging blocks an atomised convention kind seeds.

    One canonical entry stages a central convention row and one row in each
    part table the kind's parts_of names for it. The part names the central row by the
    convention's name and kind, never by a uuid: the uuid is made by the
    publish, and the kind is part of the central identity.

    The central row stages no oresmd_uri. The central row is shared by every
    atomised kind, and the index a kind names lives on one of its parts. The
    live write path leaves the column null for every kind, so staging null here
    keeps the corpus and the store in agreement.
    """
    spec = COMPOSITE_KINDS[kind]
    kind_code = sql_literal(spec["kind_code"])
    blocks = {
        "central": {
            "table": spec["central_table"],
            "columns": ["dataset_id", "tenant_id", "kind_code", "name",
                        "oresmd_uri"],
            "rows": [],
            "guard": f" and kind_code = {kind_code}",
            "label": f"{kind} central",
        },
    }
    for part, part_spec in spec["parts"].items():
        blocks[part] = {
            "table": part_spec["table"],
            "columns": ["dataset_id", "tenant_id", "convention_name",
                        "kind_code"]
                       + (["calendar_code"] if "members" in part_spec
                          else [c for _, c, _ in part_spec["mapping"]]),
            "rows": [],
            "guard": "",
            "label": f"{kind} {part.replace('_', ' ')}",
        }

    for row in rows:
        if row["kind"] != kind:
            continue
        fields = parse_signature(row["signature"])
        name = sql_literal(row["id"])
        decoded = NESTED[kind](fields) if kind in NESTED else {}
        parts = []
        try:
            for part in spec["parts_of"](fields):
                part_spec = spec["parts"][part]
                if "members" in part_spec:
                    # A joint calendar is one row per member calendar.
                    for code in calendar_members(fields.get(part_spec["members"], ""),
                                                 codes):
                        parts.append((part, ["v_dataset_id", "v_tenant_id", name,
                                             kind_code, sql_literal(code)]))
                    continue
                cells = ["v_dataset_id", "v_tenant_id", name, kind_code]
                for field, column, ptype in part_spec["mapping"]:
                    if ptype == "decoded":
                        cells.append(sql_literal(
                            decoded_field(column, decoded.get(column), codes)))
                        continue
                    if field not in fields:
                        cells.append("null")
                        continue
                    cells.append(sql_literal(
                        parsed_field(kind, field, ptype, fields[field], codes)))
                parts.append((part, cells))
        except CalendarRefused as exc:
            refused.append((kind, row["id"], str(exc)))
            continue
        blocks["central"]["rows"].append(
            ["v_dataset_id", "v_tenant_id", kind_code, name, "null"])
        for part, cells in parts:
            blocks[part]["rows"].append(cells)
    return list(blocks.values())


def all_referenced_index_names(rows):
    """Every index name the seeded kinds reference, sorted and unique.

    This is the canonical set the index map must cover, and the input the
    shell's offline codec command turns into the map.
    """
    names = set()
    for row in rows:
        kind = row["kind"]
        if kind not in KINDS and kind not in COMPOSITE_KINDS:
            continue
        fields = parse_signature(row["signature"])
        referenced = referenced_index_names(kind, row["id"], fields)
        # A row that states its own oresmd_uri defines it: its id is not an
        # ORE index name for the codec to read.
        if row.get("oresmd_uri", "").strip():
            referenced.discard(row["id"])
        names |= referenced
    return sorted(names)


def read_canonical_rows(tsv_path):
    with open(tsv_path, newline="", encoding="utf-8") as fh:
        return [r for r in csv.DictReader(fh, delimiter="\t") if r.get("kind")]


def generate(tsv_path, index_map_path=DEFAULT_MAP, codes=None):
    """The seeded kinds, their rows, and each convention refused with its reason."""
    rows = read_canonical_rows(tsv_path)
    codes = load_calendar_codes() if codes is None else codes
    kinds = sorted({r["kind"] for r in rows})
    unknown = [k for k in kinds
               if k not in KINDS and k not in COMPOSITE_KINDS
               and k not in CUT_KINDS]
    if unknown:
        raise GenError(
            "kinds with no mapping: " + ", ".join(unknown)
            + "; add them to KINDS, COMPOSITE_KINDS or CUT_KINDS in "
            "generate_sql.py")

    index_map = load_index_map(index_map_path)
    for row in rows:
        stated = row.get("oresmd_uri", "").strip()
        if not stated:
            continue
        if row["kind"] not in INDEX_KINDS:
            raise GenError(f"{row['kind']} {row['id']}: only an index convention "
                           "states its oresmd_uri")
        if index_map.get(row["id"], stated) != stated:
            raise GenError(f"{row['kind']} {row['id']}: states {stated}, but the map "
                           f"holds {index_map[row['id']]}")
        index_map[row["id"]] = stated
    check_index_references(rows, index_map)

    seeded = [k for k in kinds if k in KINDS or k in COMPOSITE_KINDS]
    seeded.sort()
    per_kind = {}
    refused = []
    for k in seeded:
        if k in COMPOSITE_KINDS:
            per_kind[k] = build_composite_rows(rows, k, codes, refused)
        else:
            per_kind[k] = build_rows(rows, k, KINDS[k], index_map, codes, refused)
    return seeded, per_kind, refused


def count_rows(per_kind):
    """The number of artefact rows the seed writes, across every block."""
    total = 0
    for kind, value in per_kind.items():
        if kind in COMPOSITE_KINDS:
            total += sum(len(block["rows"]) for block in value)
        else:
            total += len(value) + sum(len(members) for *_, members in value)
    return total


HEADER = """/* -*- sql-product: postgres; tab-width: 4; indent-tabs-mode: nil -*-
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

-- AUTO-GENERATED FILE - DO NOT EDIT MANUALLY
-- Generated by projects/ores.seeder/datasets/conventions/generate_sql.py from
-- conventions.tsv and methodology.txt beside it. Regenerate with:
--   python3 projects/ores.seeder/datasets/conventions/generate_sql.py
--
-- The single refdata.conventions dataset carries the one curated convention
-- set: the index conventions and the instrument conventions every tenant
-- reads. One artefact table per live convention table holds the rows;
-- the publish function ores_refdata_publish_conventions_from_dq_fn resolves
-- each artefact table to its live table by name. The atomised kinds, the
-- tenor basis swap, the two cross-currency swaps and the commodity future,
-- stage into the central convention artefact table and their part artefact
-- tables. Each block is seeded only when its own table holds no rows for the
-- dataset, so a block added later still seeds. Each flat row's oresmd_uri is
-- the oresmd fixing URI of the ORE index the row names, read from
-- oresmd_index_map.tsv beside the generator, or from the row itself when its
-- id is not an ORE index name; a kind that names no index (a
-- requirement) carries null. An atomised convention's central row stages
-- null, because the central row is shared by every atomised kind and the live
-- write path leaves the column null.

"""


# Columns a flat kind contributes only through its nested decoder.
NESTED_COLUMNS = {
    "IntradayPowerLoad": ["explicit_load_profile", "business_day_load_rules"],
}


def _flat_block(kind, rows):
    """The one staging block a flat convention kind seeds."""
    stem, mapping = KINDS[kind]
    party = stem not in WORLD_KINDS
    base = ["dataset_id", "tenant_id", "id", "version"]
    if party:
        base.append("party_id")
    columns = base + [c for _, c, _ in mapping]
    for c in NESTED_COLUMNS.get(kind, []):
        if c not in columns:
            columns.append(c)
    if "oresmd_uri" not in columns:
        columns.append("oresmd_uri")

    tuples = []
    for _, values, _, _ in rows:
        cells = ["v_dataset_id", "v_tenant_id", values["id"], "1"]
        if party:
            cells.append("v_party_id")
        for c in columns[len(base):]:
            cells.append(values.get(c, "null"))
        tuples.append(cells)
    return {
        "table": f"ores_dq_{stem}_conventions_artefact_tbl",
        "columns": columns,
        "rows": tuples,
        "guard": "",
        "label": kind,
    }


def _member_block(kind, rows):
    """The member rows of a kind's joint calendar, one per member calendar."""
    _, stem = JOINT_CALENDARS[kind]
    party = KINDS[kind][0] not in WORLD_KINDS
    tuples = []
    for convention_id, _, _, members in rows:
        for code in members:
            tuples.append(["v_dataset_id", "v_tenant_id",
                           sql_literal(f"{convention_id}|{code}"), "1"]
                          + (["v_party_id"] if party else [])
                          + [sql_literal(convention_id), sql_literal(code)])
    return {
        "table": f"ores_dq_{stem}_artefact_tbl",
        "columns": ["dataset_id", "tenant_id", "id", "version"]
                   + (["party_id"] if party else [])
                   + ["convention_id", "calendar_code"],
        "rows": tuples,
        "guard": "",
        "label": f"{kind} calendar members",
    }


def _emit_block(out, block):
    """Emit one idempotent insert.

    Every block guards itself instead of the seed guarding the whole dataset on
    one table. A block added to the generator after the dataset was first
    seeded must still seed, and an early return on the first table would skip
    it forever. A block whose table is shared by several kinds guards on the
    kind as well, so a new kind's rows are not skipped when an earlier kind
    already filled that table.
    """
    rows = block["rows"]
    if not rows:
        return
    out.append(f"\n    -- {block['label']}: {len(rows)} rows\n")
    out.append(
        f"    if not exists (\n"
        f"        select 1 from {block['table']}\n"
        f"        where dataset_id = v_dataset_id{block['guard']}\n"
        f"    ) then\n")
    out.append(f"        insert into {block['table']} (\n            "
               + ", ".join(block["columns"]) + "\n        ) values\n")
    out.append(",\n".join(
        "            (" + ", ".join(cells) + ")" for cells in rows))
    out.append(";\n    end if;\n")


def render(seeded, per_kind, methodology_text, refused=()):
    out = [HEADER]
    if refused:
        out.append("\n-- Conventions left out, each naming a calendar the platform lacks:\n")
        out.extend(f"--   {kind} {cid}: {reason}\n" for kind, cid, reason in refused)
    out.append("""
-- =============================================================================
-- Methodology and Dataset Registration
-- =============================================================================

DO $$
BEGIN
    PERFORM ores_dq_methodologies_upsert_fn(ores_utility_system_tenant_id_fn(),
        '""" + METHODOLOGY + """',
        '""" + METHODOLOGY_DESCRIPTION + """',
        '""" + METHODOLOGY_URL + """',
        """ + sql_literal(methodology_text) + """
    );

    PERFORM ores_dq_datasets_upsert_fn(ores_utility_system_tenant_id_fn(),
        '""" + DATASET_CODE + """',
        'ORE Analytics',
        'Trading',
        'Reference Data',
        'NONE',
        'Primary',
        'Actual',
        'Raw',
        '""" + METHODOLOGY + """',
        'Conventions',
        'The curated index and instrument convention set every tenant reads: the conventions of the ORE examples, the index conventions ORE defines in code, and the conventions OreStudio adds, one row per (kind, id), each with its source in conventions.tsv.',
        'ORESTUDIO',
        'The conventions trade builders, curve bootstraps and ORE runs resolve an index or an instrument by',
        current_date,
        'Internal Use Only',
        'conventions'
    );
END $$;

-- =============================================================================
-- Artefact Seed Data
-- =============================================================================

do $$
declare
    v_dataset_id uuid;
    v_tenant_id uuid := ores_utility_system_tenant_id_fn();
    -- The live convention tables take their party from the publish, not from
    -- the artefact. The flat artefact tables carry a placeholder party_id for
    -- their not-null constraint. The atomised convention stages no party at
    -- all: its central row and its parts are written for the party the
    -- publish names.
    v_party_id uuid := ores_utility_nil_uuid_fn();
begin
    select id into v_dataset_id
    from ores_dq_datasets_tbl
    where tenant_id = v_tenant_id
      and code = '""" + DATASET_CODE + """'
      and valid_to = ores_utility_infinity_timestamp_fn();

    if v_dataset_id is null then
        raise exception 'Dataset not found: """ + DATASET_CODE + """';
    end if;
""")

    for kind in seeded:
        if kind in COMPOSITE_KINDS:
            for block in per_kind[kind]:
                _emit_block(out, block)
        else:
            _emit_block(out, _flat_block(kind, per_kind[kind]))
            if kind in JOINT_CALENDARS:
                _emit_block(out, _member_block(kind, per_kind[kind]))

    out.append("end $$;\n")
    return "".join(out)


def main(argv=None):
    default_tsv = str(DEFAULT_TSV)
    default_out = str(DEFAULT_OUT)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--tsv", default=default_tsv,
                        help=f"canonical TSV (default {default_tsv})")
    parser.add_argument("--map", default=str(DEFAULT_MAP),
                        help=f"ore_name to oresmd URI map (default {DEFAULT_MAP})")
    parser.add_argument("--out", default=default_out,
                        help=f"SQL output (default {default_out})")
    parser.add_argument("--dump-index-names",
                        help="write the sorted index names the canonical set "
                             "references and exit; feed the file to "
                             "'ores.shell marketdata oresmd-index' to rebuild "
                             "the map")
    args = parser.parse_args(argv)

    if args.dump_index_names:
        names = all_referenced_index_names(read_canonical_rows(args.tsv))
        Path(args.dump_index_names).write_text(
            "".join(f"{name}\n" for name in names), encoding="utf-8")
        print(f"wrote {args.dump_index_names}: index names={len(names)}")
        return 0

    try:
        seeded, per_kind, refused = generate(args.tsv, args.map)
    except GenError as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 1

    total = count_rows(per_kind)
    methodology_text = METHODOLOGY_FILE.read_text(encoding="utf-8").strip()
    Path(args.out).write_text(render(seeded, per_kind, methodology_text, refused),
                              encoding="utf-8")
    for kind, cid, reason in refused:
        print(f"refused {kind} {cid}: {reason}", file=sys.stderr)
    print(f"wrote {args.out}: kinds={len(seeded)} rows={total} refused={len(refused)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
