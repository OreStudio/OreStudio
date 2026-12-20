"""
Generates the report configuration source data for the ACME Corporation dataset:
the pricing engines document of each legal entity, read by generate_sql.py in this
same directory.

The documents are Acme's own, crafted for the reports each entity runs. They are
inspired by the ORE examples under external/ore/examples and are not ORE import
data. Which engine prices a product is a choice of the group, and the choice here
follows the desks an entity runs (rule D15 of the sprint 27 investigation "Which
reports each ACME party runs"). Every document prices every product type the ORE
guide documents an engine for, because a report binds one document and its book
holds every product type, whichever desk the trade sits on.

Each entity holds several documents, one for each job its reports do, and a report
binds exactly one of them. Each document is a header, its products and their parameters, staged in three
files that match the DQ artefact tables of the pricing engines document:
pricing_model_configs.json, pricing_model_products.json and
pricing_model_product_parameters.json. The staged ids are fixed by hashing, so a
regeneration reproduces them.

Usage:
    python3 generate_configuration_data.py
"""
import importlib.util
import json
import os
import re
import uuid

import generate_party_data as parties


def load_surfaces():
    """The FX volatility surface blueprint generator, loaded by its path under its own
    name, because its file name is the same as this directory's generate_sql.py."""
    path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "fx_vol_surfaces",
                        "generate_sql.py")
    spec = importlib.util.spec_from_file_location("fx_vol_surfaces_generate_sql", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


surfaces = load_surfaces()

NAMESPACE = uuid.UUID("6ba7b810-9dad-11d1-80b4-00c04fd430c8")
SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))

# The party the staged rows name. The publish stamps the party it is given, so
# the staged value is only a placeholder.
NO_PARTY = "00000000-0000-0000-0000-000000000000"

LABEL = {
    "acme_group": "Group",
    "acme_uk": "UK",
    "acme_us": "US",
    "acme_hk": "HK",
}

# The scripted trades priced with the computation graph on ORE's own CPU device, named as
# ORE qualifies an engine parameter: by trade type, or by product tag and trade type for a
# product ORE converts to a plain scripted trade. On the Acme UK book these took 206 s of
# sensitivity against 1201 s on the classic engine. The graph cannot build every script: a
# forward volatility agreement calls black(), which the graph does not support, and ORE
# drops a trade it cannot build. So the device is opted into per product, only for products
# seen to price on it, and every other scripted trade keeps the classic engine. Every ORE
# build carries this device, so any node can take the run. ORE turns the device off by
# itself for a run that asks for additional results.
# The device the listed products price on: ORE's own CPU device, which every build carries.
DEVICE = "BasicCpu/Default/Default"
DEVICE_QUALIFIERS = [
    "FxBasketOption",
    "FxBasketVarianceSwap",
    "FxBestEntryOption",
    "FxGenericBarrierOption",
    "FxPairwiseVarianceSwap",
    "FxRainbowOption",
    "FxStrikeResettableOption",
    "FxTaRF",
    "FxWindowBarrierOption",
    "FxWorstOfBasketSwap",
    # FxAsianOption, which Acme prices with a script.
    "SingleAssetOptionBwd(FX)_ScriptedTrade",
    # FxEuropeanBarrierOption, which Acme prices with a script.
    "MultiAssetOption(FX)_ScriptedTrade",
]

# Every product an Acme entity prices, with the model and engine that price it.
# (product type, model, model parameters, engine, engine parameters). The choices
# follow the ORE examples: discounted cash flows for linear products, a
# Garman-Kohlhagen model for FX options and Black-Bachelier for swaptions.
PRODUCTS = {
    "Swap": ("DiscountedCashflows", {}, "DiscountingSwapEngine", {}),
    "CrossCurrencySwap": ("DiscountedCashflows", {}, "DiscountingCrossCurrencySwapEngine", {}),
    "FxForward": ("DiscountedCashflows", {}, "DiscountingFxForwardEngine", {}),
    "CreditDefaultSwap": ("DiscountedCashflows", {}, "MidPointCdsEngine", {}),
    "Bond": ("DiscountedCashflows", {}, "DiscountingRiskyBondEngine", {"TimestepPeriod": "6M"}),
    "FxOption": ("GarmanKohlhagen", {}, "AnalyticEuropeanEngine", {}),
    # The Monte Carlo engine ORE lists first evolves the rate on the local volatility it
    # derives from the surface, which fails where the surface is not smooth enough, and the
    # Turnbull-Wakeman engine refuses an option whose averaging has begun. The script prices
    # both, as the ORE MarketRisk example configuration prices this product.
    "FxAsianOptionArithmeticPrice": ("ScriptedTrade", {}, "ScriptedTrade", {}),
    # Every scripted trade prices through this block, on the classic engine unless its
    # qualifier is listed in DEVICE_QUALIFIERS.
    "ScriptedTrade": ("Generic", {}, "Generic", {
        **{f"UseExternalComputeDevice_{q}": "true" for q in DEVICE_QUALIFIERS},
        "ExternalComputeDevice": DEVICE,
    }),
    "CapFloor": ("IborCapModel", {}, "IborCapEngine", {}),
    "EuropeanSwaption": ("BlackBachelier", {}, "BlackBachelierSwaptionEngine", {}),
    # ORE 1.8.18 stops with signal 11 while it builds the one model a global basket shares, so
    # each swaption the flexi swap replicates into gets its own model.
    "FlexiSwap": ("Replication", {"GlobalModel": "false"}, "Replication", {}),
}

# The pairs and settings ORE documents for every product type, extracted from the ORE user
# guide by ../ore_pricing_engines/generate_vocabulary_sql.py.
with open(os.path.join(SCRIPT_DIR, "..", "ore_pricing_engines", "pricing_vocabulary.json")) as handle:
    VOCABULARY = json.load(handle)


def usual_pair(product_type):
    """The model and engine ORE lists first for a product type, or None when it lists none."""
    pairs = VOCABULARY.get(product_type, {}).get("pairs", [])
    return next((p for p in pairs if p["usual"]), None)


def required_settings(product_type, model, engine):
    """The settings ORE needs for the pair, with the value its guide shows, as (model, engine)."""
    pair = next((p for p in VOCABULARY.get(product_type, {}).get("pairs", [])
                 if p["model"] == model and p["engine"] == engine), None)
    found = {"model": {}, "engine": {}}
    for setting in (pair or {"settings": []})["settings"]:
        if setting["required"] and setting["usual"] is not None and setting["scope"] in found:
            found[setting["scope"]][setting["name"]] = setting["usual"]
    return found["model"], found["engine"]


# The engine settings of the American Monte Carlo engine, as the ORE example
# AmericanMonteCarlo/Input/pricingengine_amc.xml sets them for a swap and for a
# cross currency swap: a training run on a fixed seed, then pricing on the
# Sobol sequence.
def amc(samples, order):
    return {
        "Training.Sequence": "MersenneTwisterAntithetic",
        "Training.Seed": "42",
        "Training.Samples": str(samples),
        "Pricing.Sequence": "SobolBrownianBridge",
        "Pricing.Seed": "17",
        "Pricing.Samples": "0",
        "Training.BasisFunction": "Monomial",
        "Training.BasisFunctionOrder": str(order),
    }


def on_amc(samples, order):
    return ("CrossAssetModel", {}, "AMC", amc(samples, order))


# The sensitivity method ORE offers a swap, and its key.
SENSITIVITIES = {"SensitivityTemplate": "IR_Analytical"}

# The pricing engine configurations a party holds. A report binds exactly one, so
# each is named for the job its reports do and not for the products it prices.
# The cycle (end of day or intraday), the risk question and the rule a regulator
# sets all change the model, the engine or its settings.
#
# Every configuration prices every product type ORE documents an engine for, each on
# its usual pair. A configuration says how a product is priced, and which trades
# arrive is the report's scope, not the configuration's: one configuration serves
# several reports, and the book holds every product type whichever desk it sits on.
#
# - bond_step: the step of the default probability grid of a bond. A finer step
#   costs more and is for the numbers that are booked or filed.
# - calibration_stops: whether a failed calibration stops the run. An official
#   number must not be built on a model that did not fit, and an intraday or
#   stress run must go on with the last fit it has.
# - replace: the (model, engine, engine settings) used in place of the usual
#   ones for a product type.
CONFIGURATIONS = {
    "EOD Official": {
        "description": "The numbers that are booked. Every product type ORE prices, each on its "
                       "usual pair, a fine grid for bonds and a stop on any calibration that "
                       "fails.",
        "bond_step": "6M",
        "calibration_stops": True,
    },
    "Intraday Indicative": {
        "description": "A fast view of the book during the day. The usual pair for each "
                       "product with a coarse bond grid. A failed calibration does not stop "
                       "the run. The numbers are not official.",
        "bond_step": "1Y",
        "calibration_stops": False,
    },
    "Pre-Trade Quick Price": {
        "description": "The price a trader sees while a trade is built. It answers at once, so "
                       "it uses a coarse bond grid and a failed calibration does not stop it.",
        "bond_step": "1Y",
        "calibration_stops": False,
    },
    "Risk Sensitivities": {
        "description": "The prices that the delta, gamma and DV01 reports bump. A swap offers its "
                       "analytic sensitivities, and a failed calibration stops the run so a "
                       "bump never mixes two fits.",
        "bond_step": "6M",
        "calibration_stops": True,
        "settings": {"Swap": SENSITIVITIES},
    },
    "XVA Overnight": {
        "description": "The overnight run that simulates exposure. Swaps and cross currency swaps "
                       "use the American Monte Carlo engine on a fixed seed, and the rest keep "
                       "the usual pair.",
        "bond_step": "3M",
        "calibration_stops": False,
        "replace": {"Swap": on_amc(50000, 6), "CrossCurrencySwap": on_amc(10000, 2)},
    },
    "Regulatory FRTB": {
        "description": "The prices behind the capital charge of the fundamental review. The "
                       "sensitivities are analytic, the bond grid is fine and a failed "
                       "calibration stops the run.",
        "bond_step": "3M",
        "calibration_stops": True,
        "settings": {"Swap": SENSITIVITIES},
    },
    "Regulatory SIMM": {
        "description": "The prices behind the initial margin of uncleared derivatives. The "
                       "sensitivities are analytic and a failed calibration stops the run.",
        "bond_step": "3M",
        "calibration_stops": True,
        "settings": {"Swap": SENSITIVITIES},
    },
    "Stress Test Shocked": {
        "description": "The prices under large shocks. The usual pair for each product, a fine "
                       "bond grid, and a failed calibration does not stop the run because a "
                       "shock can break a fit.",
        "bond_step": "3M",
        "calibration_stops": False,
    },
    "Quant Sandbox": {
        "description": "Where the quants try a model before it goes live. Swaps use a small "
                       "American Monte Carlo run. Nothing booked or filed uses it.",
        "bond_step": "6M",
        "calibration_stops": False,
        "replace": {"Swap": on_amc(5000, 2)},
    },
}

# Which configurations each entity holds. The holding company has no desk, so it
# holds the official numbers and the overnight exposure run. A trading entity
# holds what its desks and its regulator need. London alone holds the
# sensitivities, the margin prices and the sandbox: it has the quants (design rule
# D8), and the other entities take their sensitivities from the official numbers.
ENTITY_CONFIGURATIONS = {
    "acme_group": ["EOD Official", "XVA Overnight"],
    "acme_uk": list(CONFIGURATIONS),
    "acme_us": ["EOD Official", "Intraday Indicative", "Pre-Trade Quick Price",
                "XVA Overnight", "Regulatory FRTB", "Stress Test Shocked"],
    "acme_hk": ["EOD Official", "Intraday Indicative", "Pre-Trade Quick Price",
                "XVA Overnight", "Regulatory FRTB", "Stress Test Shocked"],
}

# The configuration a report prefers. A report not named here runs on the official
# numbers. An entity that does not hold the preferred configuration falls back to
# the official one.
#
# A trading desk report that reads the live cut runs on the indicative engines, because
# its figures are not booked and a slow calibration would delay the answer a desk wants
# now. The oversight, regulatory, valuation, cashflow and close reports run on the
# official engines. An engine set is named by what its numbers are worth and not by what
# a report asks of it, so this table holds no entry for a close twin.
DEFAULT_PRICING = "EOD Official"
REPORT_PRICING = {
    "Intraday Risk Monitor": "Intraday Indicative",
    "Headline Position": "Intraday Indicative",
    "Spot Greeks": "Intraday Indicative",
    "Triple Vol Spot Ladder": "Intraday Indicative",
    "Intraday Change": "Intraday Indicative",
    "Spot Ladder": "Intraday Indicative",
    "Spike Map": "Intraday Indicative",
    "Strike Map": "Intraday Indicative",
    "Option Map": "Intraday Indicative",
    "Trades Since Last In": "Intraday Indicative",
    "Exposure": "XVA Overnight",
    "CVA/DVA/FVA": "XVA Overnight",
    "Model Calibration": "XVA Overnight",
    "Group Consolidated Exposure": "XVA Overnight",
    "Cross-Entity Counterparty Concentration": "XVA Overnight",
    "Intercompany Exposure Matrix": "XVA Overnight",
    "Delta and Gamma": "Risk Sensitivities",
    "Bucketed DV01": "Risk Sensitivities",
    "Vega": "Risk Sensitivities",
    # A ladder bumps one factor and reprices the book, so it wants the prices that
    # carry analytic sensitivities for the same reason the delta, gamma and DV01
    # reports do. A close twin is left out on purpose: what a report's numbers are
    # worth does not change because the run reads the authorised cut.
    "Bump and Reprice Rho Ladder": "Risk Sensitivities",
    "Bump and Reprice Gamma Ladder": "Risk Sensitivities",
    "Bump and Reprice Theta Ladder": "Risk Sensitivities",
    "Bump and Reprice Cross-gamma Ladder": "Risk Sensitivities",
    "Bump and Reprice ATM Vega Ladder": "Risk Sensitivities",
    "Bump and Reprice Surface Vega Ladder": "Risk Sensitivities",
    "Bump and Reprice Risk-reversal Vega Ladder": "Risk Sensitivities",
    "Bump and Reprice Butterfly Vega Ladder": "Risk Sensitivities",
    "Bump and Reprice DV01 Ladder": "Risk Sensitivities",
    "Bump and Reprice Delta Ladder": "Risk Sensitivities",
    "Stressed VaR": "Stress Test Shocked",
    "FRTB SA Capital": "Regulatory FRTB",
}


def pricing_for_report(company, report_name):
    """The name of the one pricing engine configuration the report binds."""
    wanted = REPORT_PRICING.get(report_name, DEFAULT_PRICING)
    return wanted if wanted in ENTITY_CONFIGURATIONS[company] else DEFAULT_PRICING


# The global parameter that says whether a failed calibration stops the run.
CALIBRATION_PARAMETER = "ContinueOnCalibrationError"


# The configuration types a risk report binds a document of, and the name of an
# entity's document of each type. A binding names its document, so the name is fixed
# here and used by the report data too. The conventions have no document of their own:
# the binding means the conventions the entity sees, and the first binding creates the
# configuration that says so. The run settings are named per report, by
# generate_risk_config_data.py.
DOCUMENT_NAMES = {
    "conventions": "{label} conventions",
    "todays_market": "{label} today's market",
    "curve_configuration": "{label} curve configuration",
}

# The currencies an entity builds an overnight discount curve for, as (overnight
# index, OIS convention). The conventions are the ids of the instrument convention
# set, and each was checked against it. A currency with no OIS convention in that
# set, such as the Korean won and the Taiwan dollar, has no curve here, and neither
# has a currency whose FX books are all that the entity holds, such as the Chilean
# peso.
OVERNIGHT = {
    "USD": ("USD-SOFR", "USD-SOFR-OIS"),
    "EUR": ("EUR-ESTER", "EUR-ESTER-OIS"),
    "GBP": ("GBP-SONIA", "GBP-OIS-CONVENTIONS"),
    "JPY": ("JPY-TONAR", "JPY-OIS-CONVENTIONS"),
    "CHF": ("CHF-SARON", "CHF-OIS"),
    "CAD": ("CAD-CORRA", "CAD-OIS-CONVENTIONS"),
    "AUD": ("AUD-AONIA", "AUD-OIS"),
    "NZD": ("NZD-OCR", "NZD-OIS"),
    "SEK": ("SEK-SIOR", "SEK-OIS-CONVENTIONS"),
    "NOK": ("NOK-NOWA", "NOK-OIS"),
    "DKK": ("DKK-DESTR", "DKK-DESTR-OIS"),
    "HKD": ("HKD-HONIA", "HKD-OIS"),
    "SGD": ("SGD-SORA", "SGD-OIS"),
    "ZAR": ("ZAR-ZARONIA", "ZAR-ZARONIA-OIS"),
    "PLN": ("PLN-POLONIA", "PLN-OIS"),
    "CZK": ("CZK-CZEONIA", "CZK-OIS"),
    "HUF": ("HUF-HUFONIA", "HUF-OIS"),
    "ILS": ("ILS-SHIR", "ILS-OIS"),
    "TRY": ("TRY-TLREF", "TRY-OIS"),
    "BRL": ("BRL-CDI", "BRL-OIS"),
    "MXN": ("MXN-FTIIE", "MXN-OIS"),
    "INR": ("INR-MIBOROIS", "INR-OIS"),
}

def load_ibor_projection_curves():
    """The IBOR projection curves of the overnight family, as (name, currency) in the order the
    system refdata states them. Each party bootstraps and publishes every one of them, discounted
    on its currency's overnight curve, and the curve is named after the index it projects."""
    path = os.path.join(SCRIPT_DIR, "..", "..", "..", "ores.sql", "populate", "refdata",
                        "refdata_ir_curve_bootstrap_ibor_configs_populate.sql")
    with open(path) as handle:
        text = handle.read()
    found = re.findall(r"'([A-Z]{3}-[A-Z]+-\d+[DWMY])', '([A-Z]{3})', '\d+[DWMY]',\s*"
                       r"'PROJECTION',\s*'OIS'", text)
    stated = text.count("'PROJECTION',")
    if not found or len(found) != stated:
        raise ValueError(f"{path} states {stated} IBOR projection curves and the pattern "
                         f"matched {len(found)}")
    return found


IBOR_PROJECTION_CURVES = load_ibor_projection_curves()


def refdata_text(name):
    path = os.path.join(SCRIPT_DIR, "..", "..", "..", "ores.sql", "populate", "refdata", name)
    with open(path) as handle:
        return path, handle.read()


def load_overnight_funding_curves():
    """The overnight funding curves the system refdata names, as (name, currency). Each party
    bootstraps and publishes every one of them, named after the overnight index it projects."""
    path, text = refdata_text("refdata_ir_curve_overnight_configs_populate.sql")
    found = re.findall(r"'([A-Z]{3}-[A-Z]+)', '([A-Z]{3})', '1D',\s*'FUNDING', 'OIS'", text)
    stated = text.count("'FUNDING',")
    if not found or len(found) != stated:
        raise ValueError(f"{path} states {stated} overnight funding curves and the pattern "
                         f"matched {len(found)}")
    return found


OVERNIGHT_FUNDING_CURVES = load_overnight_funding_curves()


def load_reference_curves():
    """The curves each party publishes that are not an index, as (name, currency): the
    unsecured family of each IBOR projection curve whose currency has an anchor, and the
    USD-collateral family of each overnight funding curve the system refdata names. A bond
    names such a curve as its reference, and ORE reads a reference that is no index name as a
    YieldCurves key."""
    path, text = refdata_text("refdata_ir_curve_unsecured_families_populate.sql")
    anchored = set(re.findall(r"\('([A-Z]{3})', '[A-Z]{3}-[A-Z]+-\d+[DWMY]'\)", text))
    if not anchored:
        raise ValueError(f"No unsecured anchor found in {path}")
    unsecured = [(f"{name}-UNSECURED", c) for name, c in IBOR_PROJECTION_CURVES if c in anchored]

    path, text = refdata_text("refdata_ir_curve_usd_collateral_families_populate.sql")
    listed = re.search(r"currency_code in \(([^)]*)\)", text)
    if not listed:
        raise ValueError(f"No USD-collateral currency list found in {path}")
    collateralised = set(re.findall(r"'([A-Z]{3})'", listed.group(1)))
    usd = [(f"{name}-USD", c) for name, c in OVERNIGHT_FUNDING_CURVES if c in collateralised]
    if len(usd) != len(collateralised):
        raise ValueError(f"Expected one overnight funding curve per currency of {sorted(collateralised)}")
    return unsecured + usd


REFERENCE_CURVES = load_reference_curves()

# The holding company holds Group Treasury, whose intercompany loans and hedges
# are in the currencies of its subsidiaries. A trading entity builds a curve for
# each of its currencies that has an overnight convention.
ENTITY_CURRENCIES = {
    "acme_group": ["GBP", "USD", "HKD", "EUR"],
    "acme_uk": [c for c in parties.CURRENCIES["acme_uk"] if c in OVERNIGHT],
    "acme_us": [c for c in parties.CURRENCIES["acme_us"] if c in OVERNIGHT],
    "acme_hk": [c for c in parties.CURRENCIES["acme_hk"] if c in OVERNIGHT],
}

# The currencies an entity's market builds an overnight curve and a dollar spot for. A
# subsidiary's cross currency swap may float on the overnight index of any currency the group
# trades, because the trade generator draws a foreign leg from every index the market data
# serves, so each subsidiary builds a curve for each of them. The surfaces stay on the entity's
# own currencies, the ones it calibrates and publishes.
GROUP_OVERNIGHT_CURRENCIES = list(dict.fromkeys(
    c for company, currencies in ENTITY_CURRENCIES.items() if company != "acme_group"
    for c in currencies))
MARKET_CURRENCIES = {
    company: (currencies if company == "acme_group" else
              currencies + [c for c in GROUP_OVERNIGHT_CURRENCIES if c not in currencies])
    for company, currencies in ENTITY_CURRENCIES.items()
}

# The swaption volatility each currency is priced on, read from the surface its blueprint
# publishes. The grid is the blueprint's, in refdata_ir_vol_surface_blueprints_populate.sql,
# and the quote tag is the one its output series carries. Only the money is written to the
# run, so the curve is ATM. The swap index bases float on the overnight index, which every
# entity builds a curve for. A swaption names its floating index, so the surface is mapped
# under the currency and under each index of it a swaption may float on.
SWAPTION_SURFACES = {
    "USD": {
        "curve_id": "USD_SW_N",
        "quote_tag": "SURFACE-USD",
        "option_tenors": "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y",
        "swap_tenors": "2Y,5Y,10Y,30Y",
        "calendar": "US",
        "short_swap_index_base": "USD-CMS-SOFR-1Y",
        "swap_index_base": "USD-CMS-SOFR-30Y",
        "keys": ["USD", "USD-SOFR", "USD-LIBOR-1M", "USD-LIBOR-3M", "USD-LIBOR-6M"],
    },
    "GBP": {
        "curve_id": "GBP_SW_N",
        "quote_tag": "SURFACE-GBP",
        "option_tenors": "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y",
        "swap_tenors": "2Y,5Y,10Y,30Y",
        "calendar": "UK",
        "short_swap_index_base": "GBP-CMS-SONIA-1Y",
        "swap_index_base": "GBP-CMS-SONIA-30Y",
        "keys": ["GBP", "GBP-SONIA"],
    },
    # The surface quotes swaps on ESTER. A EURIBOR swaption, and a callable or flexi swap whose
    # model calibrates on a EURIBOR index, reads it too, and is priced without the basis between
    # the two.
    "EUR": {
        "curve_id": "EUR_SW_N",
        "quote_tag": "SURFACE-EUR",
        "option_tenors": "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y",
        "swap_tenors": "2Y,5Y,10Y,30Y",
        "calendar": "TARGET",
        "short_swap_index_base": "EUR-CMS-ESTER-1Y",
        "swap_index_base": "EUR-CMS-ESTER-30Y",
        "keys": ["EUR", "EUR-ESTER", "EUR-EURIBOR-1W", "EUR-EURIBOR-1M", "EUR-EURIBOR-3M",
                 "EUR-EURIBOR-6M", "EUR-EURIBOR-12M"],
    },
    # No vendor curve projects HIBOR, so an HKD-HIBOR swaption takes the HONIA surface and is
    # priced without the basis between the two. The convention catalogue holds no HONIA swap
    # index, so the bases are its HIBOR ones.
    "HKD": {
        "curve_id": "HKD_SW_N",
        "quote_tag": "SURFACE-HKD",
        "option_tenors": "1M,3M,6M,1Y,2Y,3Y,5Y,7Y,10Y",
        "swap_tenors": "2Y,5Y,10Y,30Y",
        "calendar": "HK",
        "short_swap_index_base": "HKD-CMS-1Y",
        "swap_index_base": "HKD-CMS-30Y",
        "keys": ["HKD", "HKD-HONIA", "HKD-HIBOR-1M", "HKD-HIBOR-2W", "HKD-HIBOR-3M"],
    },
}

# The cap and floor volatility each index a cap may reference is priced on, read from the surface
# its blueprint publishes (refdata_ir_vol_surface_blueprints_populate.sql). The surface quotes
# absolute strikes on the blueprint's grid and leaves the money out, so the curve does too. A deep
# cap the latent surface cannot price is left unquoted, so a quote may be missing. ORE looks a
# cap's volatility up by the index the trade names, and reads a quote that names its index.
CAP_FLOOR_SURFACES = {
    "USD": {
        "calendar": "US",
        "tenors": "1Y,2Y,3Y,4Y,5Y,7Y,10Y,12Y,15Y,20Y",
        "strikes": "0.01,0.02,0.03,0.04,0.05,0.06,0.07",
        "indices": {"USD-LIBOR-1M": "USD_LIBOR_1M_CF_N", "USD-LIBOR-6M": "USD_LIBOR_6M_CF_N",
                    "USD-SOFR": "USD_SOFR_CF_N"},
    },
    "GBP": {
        "calendar": "UK",
        "tenors": "1Y,2Y,3Y,4Y,5Y,7Y,10Y,12Y,15Y,20Y",
        "strikes": "0.01,0.02,0.03,0.04,0.05,0.06,0.07",
        "indices": {"GBP-SONIA": "GBP_SONIA_CF_N", "GBP-LIBOR-3M": "GBP_LIBOR_3M_CF_N"},
    },
    # No vendor curve projects HIBOR, so an HKD-HIBOR cap takes the HONIA surface and is priced
    # without the basis between the two.
    "HKD": {
        "calendar": "HK",
        "tenors": "1Y,2Y,3Y,4Y,5Y,7Y,10Y,12Y,15Y,20Y",
        "strikes": "0.01,0.02,0.03,0.04,0.05,0.06,0.07",
        "indices": {"HKD-HONIA": "HKD_HONIA_CF_N"},
        "aliases": {"HKD-HIBOR-2W": "HKD-HONIA", "HKD-HIBOR-1M": "HKD-HONIA",
                    "HKD-HIBOR-3M": "HKD-HONIA"},
    },
}

# The period an overnight cap's caplets compound over. Its quotes name the index's own tenor, 1D,
# as ORE keys them. A LIBOR cap's period is its index's tenor and states none.
CAP_FLOOR_RATE_COMPUTATION_PERIOD = {"USD-SOFR": "3M", "GBP-SONIA": "3M", "HKD-HONIA": "3M"}

# The inflation index each currency's curve is written on, named as the refdata
# zero inflation index conventions name it. A currency the catalogue carries no
# index for states no inflation curve, because a curve whose index nothing
# publishes could not be priced.
INFLATION_INDEX = {
    "GBP": "UKRPIX",
    "USD": "USCPIA",
    "EUR": "BECPIHL",
}

# The overnight swap tenors the curve is built from, and the days between the trade
# and the start of the swap. The synthetic feeds publish exactly this pillar ladder
# and start every pillar on the trade date: see the template entries of
# synthetic_feeds_bloomberg_populate.sql, which is the ladder a live deployment fills
# and so the ladder a curve has to name. One year is 12M and not 1Y, because the
# RATES_SPOT_FORWARD convention the feed resolves its pillars under names the year that
# way and would refuse a pillar code it has no resolution for. A deposit segment would
# name a money market quote no feed publishes, which is why an overnight curve here is
# swaps throughout.
OIS_TENORS = ["1M", "3M", "6M", "12M", "2Y", "3Y", "5Y", "7Y", "10Y", "15Y", "20Y", "30Y"]
SPOT_LAG = "0D"

# The currencies that quote against the dollar with the dollar as the base, and
# the ones that quote with the dollar as the quote. A pair follows market
# convention: euro, sterling, the Australian and New Zealand dollars quote
# against the dollar, and the rest the other way round.
DOLLAR_QUOTED = ["EUR", "GBP", "AUD", "NZD"]


def document_name(company, type_code):
    return DOCUMENT_NAMES[type_code].format(label=LABEL[company])


def new_uuid(key):
    return str(uuid.uuid5(NAMESPACE, key))


def write(name, records):
    path = os.path.join(SCRIPT_DIR, f"{name}.json")
    with open(path, "w") as f:
        json.dump(records, f, indent=2, ensure_ascii=False)
        f.write("\n")
    print(f"Wrote {path} ({len(records)} records)")


def pricing_engines():
    headers, products, parameters = [], [], []
    for company, names in ENTITY_CONFIGURATIONS.items():
        for name in names:
            spec = CONFIGURATIONS[name]
            key = f"pricing_engines:{company}:{name}"
            header_id = new_uuid(key)
            headers.append({
                "company_code": company,
                "id": header_id,
                "version": 0,
                "party_id": NO_PARTY,
                "name": name,
                "description": spec["description"],
                "config_variant": "",
                "configuration_id": new_uuid(f"configuration:{key}"),
            })
            for position, product_type in enumerate(sorted(VOCABULARY)):
                if product_type in spec.get("replace", {}) or product_type in PRODUCTS:
                    model, model_parameters, engine, engine_parameters = spec.get(
                        "replace", {}).get(product_type, PRODUCTS.get(product_type))
                else:
                    pair = usual_pair(product_type) or VOCABULARY[product_type]["pairs"][0]
                    model, model_parameters, engine, engine_parameters = (
                        pair["model"], {}, pair["engine"], {})
                needed_model, needed_engine = required_settings(product_type, model, engine)
                model_parameters = {**needed_model, **model_parameters}
                engine_parameters = {**needed_engine, **engine_parameters}
                if "TimestepPeriod" in engine_parameters:
                    engine_parameters["TimestepPeriod"] = spec["bond_step"]
                engine_parameters.update(spec.get("settings", {}).get(product_type, {}))
                product_id = new_uuid(f"{key}:{product_type}")
                products.append({
                    "company_code": company,
                    "id": product_id,
                    "version": 0,
                    "party_id": NO_PARTY,
                    "pricing_model_config_id": header_id,
                    "pricing_engine_type_code": product_type,
                    "model": model,
                    "engine": engine,
                    "position": position,
                })
                for scope, values in (("model", model_parameters), ("engine", engine_parameters)):
                    for index, (setting, value) in enumerate(values.items()):
                        parameters.append({
                            "company_code": company,
                            "id": new_uuid(f"{key}:{product_type}:{scope}:{setting}"),
                            "version": 0,
                            "party_id": NO_PARTY,
                            "pricing_model_config_id": header_id,
                            "pricing_model_product_id": product_id,
                            "parameter_scope": scope,
                            "parameter_name": setting,
                            "parameter_value": value,
                            "position": index,
                        })
            parameters.append({
                "company_code": company,
                "id": new_uuid(f"{key}:global:{CALIBRATION_PARAMETER}"),
                "version": 0,
                "party_id": NO_PARTY,
                "pricing_model_config_id": header_id,
                "pricing_model_product_id": None,
                "parameter_scope": "global",
                "parameter_name": CALIBRATION_PARAMETER,
                "parameter_value": "false" if spec["calibration_stops"] else "true",
                "position": 0,
            })
    return headers, products, parameters


def row(company, **values):
    return {"company_code": company, "version": 0, "party_id": NO_PARTY, **values}


def fx_pairs(company):
    """The pairs against the dollar of the currencies the entity's market builds, in market
    convention."""
    pairs = []
    for currency in MARKET_CURRENCIES[company]:
        if currency == "USD":
            continue
        pairs.append((currency, "USD") if currency in DOLLAR_QUOTED else ("USD", currency))
    return pairs


def fx_volatility_pairs(company):
    """The pairs the system calibrates a surface for whose two currencies the entity builds
    a curve for, in market quoting order. A surface needs both curves to turn a delta into
    a strike."""
    currencies = ENTITY_CURRENCIES[company]
    return [(base, quote) for base, quote, _delta in surfaces.PAIRS
            if base in currencies and quote in currencies]


def swaption_currencies(company):
    """The currencies of the entity that have a published swaption surface."""
    return [c for c in ENTITY_CURRENCIES[company] if c in SWAPTION_SURFACES]


def cap_floor_currencies(company):
    """The currencies of the entity that have a published cap and floor surface."""
    return [c for c in ENTITY_CURRENCIES[company] if c in CAP_FLOOR_SURFACES]


def todays_market():
    """One configuration, default, that discounts every trade on its own overnight curve and
    reads each FX volatility surface the entity calibrates and each swaption and cap and floor
    surface of its currencies."""
    headers, collections, entries, configurations, bindings = [], [], [], [], []
    for company in ENTITY_CURRENCIES:
        header_id = new_uuid(f"todays_market:{company}")
        headers.append(row(
            company, id=header_id, name=document_name(company, "todays_market"),
            description=f"How ACME Corporation {LABEL[company]} marks its trades: each currency "
                        "on its own overnight curve.",
            config_variant="",
            configuration_id=new_uuid(f"configuration:todays_market:{company}")))

        def collection(position, kind, collection_id, rows):
            cid = new_uuid(f"todays_market:{company}:{kind}:{collection_id}")
            collections.append(row(company, id=cid, todays_market_config_id=header_id,
                                   collection=kind, collection_id=collection_id,
                                   position=position))
            for index, (key, target, *discounting) in enumerate(rows):
                entries.append(row(
                    company, id=new_uuid(f"todays_market:{company}:{kind}:{key}"),
                    todays_market_config_id=header_id, todays_market_collection_id=cid,
                    key_value=key, key_value_2=None, target=target,
                    discounting=discounting[0] if discounting else None,
                    position=index))

        currencies = MARKET_CURRENCIES[company]
        collection(0, "DiscountingCurves", "ois",
                   [(c, f"Yield/{c}/{c}1D") for c in currencies])
        # An IBOR index projects on the curve the party publishes for it, so a cap surface
        # quoted on the index finds it whichever trades a run holds. The overnight index of a
        # currency the market builds no curve for projects on its published curve, because a
        # trade may still float on it.
        collection(1, "IndexForwardingCurves", "default",
                   [(OVERNIGHT[c][0], f"Yield/{c}/{c}1D") for c in currencies]
                   + [(name, f"Yield/{c}/{name}") for name, c in IBOR_PROJECTION_CURVES
                      if c in currencies]
                   + [(name, f"Yield/{c}/{name}") for name, c in OVERNIGHT_FUNDING_CURVES
                      if c not in OVERNIGHT])
        collection(2, "FxSpots", "default",
                   [(f"{b}{q}", f"FX/{b}/{q}") for b, q in fx_pairs(company)])
        collection(3, "FxVolatilities", "default",
                   [(f"{b}{q}", f"FXVolatility/{b}/{q}/{b}{q}")
                    for b, q in fx_volatility_pairs(company)])
        kinds = [("DiscountingCurves", "ois"), ("IndexForwardingCurves", "default"),
                 ("FxSpots", "default"), ("FxVolatilities", "default")]
        references = [(name, f"Yield/{c}/{name}") for name, c in REFERENCE_CURVES
                      if c in currencies]
        if references:
            collection(7, "YieldCurves", "default", references)
            kinds += [("YieldCurves", "default")]
        surfaces_of = [SWAPTION_SURFACES[c] | {"ccy": c} for c in swaption_currencies(company)]
        if surfaces_of:
            collection(4, "SwaptionVolatilities", "default",
                       [(key, f"SwaptionVolatility/{v['ccy']}/{v['curve_id']}")
                        for v in surfaces_of for key in v["keys"]])
            collection(5, "SwapIndexCurves", "default",
                       [(base, "", OVERNIGHT[v["ccy"]][0])
                        for v in surfaces_of
                        for base in (v["short_swap_index_base"], v["swap_index_base"])])
            kinds += [("SwaptionVolatilities", "default"), ("SwapIndexCurves", "default")]
        caps_of = [(c, index, curve_id) for c in cap_floor_currencies(company)
                   for index, curve_id in CAP_FLOOR_SURFACES[c]["indices"].items()]
        caps_of += [(c, alias, CAP_FLOOR_SURFACES[c]["indices"][target])
                    for c in cap_floor_currencies(company)
                    for alias, target in CAP_FLOOR_SURFACES[c].get("aliases", {}).items()]
        if caps_of:
            collection(6, "CapFloorVolatilities", "default",
                       [(index, f"CapFloorVolatility/{c}/{curve_id}")
                        for c, index, curve_id in caps_of])
            kinds += [("CapFloorVolatilities", "default")]

        configuration_id = new_uuid(f"todays_market:{company}:configuration:default")
        configurations.append(row(
            company, id=configuration_id, todays_market_config_id=header_id,
            configuration_id="default", position=0))
        for index, (kind, reference) in enumerate(kinds):
            bindings.append(row(
                company, id=new_uuid(f"todays_market:{company}:binding:{kind}"),
                todays_market_configuration_id=configuration_id, collection=kind,
                reference=reference, position=index))
    return headers, collections, entries, configurations, bindings


def curve_configuration():
    """An overnight discount curve for each currency of the entity, built from the
    overnight swap ladder the synthetic feeds publish."""
    headers, definitions, yields, segments, conventions, quotes = [], [], [], [], [], []
    for company, currencies in MARKET_CURRENCIES.items():
        header_id = new_uuid(f"curve_configuration:{company}")
        headers.append(row(
            company, id=header_id, name=document_name(company, "curve_configuration"),
            description=f"The curves ACME Corporation {LABEL[company]} marks its trades on.",
            configuration_id=new_uuid(f"configuration:curve_configuration:{company}")))
        for position, currency in enumerate(currencies):
            index, ois_convention = OVERNIGHT[currency]
            curve_id = f"{currency}1D"
            definition_id = new_uuid(f"curve_configuration:{company}:{curve_id}")
            definitions.append(row(
                company, id=definition_id, curve_configuration_id=header_id,
                section_code="YieldCurves", curve_id=curve_id,
                description=f"{currency} discount curve bootstrapped from {index} swap rates",
                position=position))
            yields.append(row(
                company, id=new_uuid(f"curve_configuration:{company}:{curve_id}:yield"),
                curve_definition_id=definition_id, currency=currency, discount_curve=curve_id,
                interpolation_variable="Discount", interpolation_method="LogLinear",
                day_counter="A365", tolerance=1e-12, has_report=False))

            def segment(segment_position, kind, convention, quote_keys):
                segment_id = new_uuid(f"curve_configuration:{company}:{curve_id}:{kind}")
                segments.append(row(
                    company, id=segment_id, curve_definition_id=definition_id,
                    segment_type=kind, position=segment_position))
                # A segment's convention is a part of the segment, keyed by its id.
                part_key = f"curve_configuration:{company}:{curve_id}:{kind}:conventions"
                conventions.append(row(
                    company, id=new_uuid(part_key), curve_segment_id=segment_id,
                    conventions=convention))
                for number, key in enumerate(quote_keys):
                    quotes.append(row(
                        company,
                        id=new_uuid(f"curve_configuration:{company}:{curve_id}:{kind}:{key}"),
                        curve_definition_id=definition_id, curve_segment_id=segment_id,
                        quote_text=key, position=number))

            segment(0, "OIS", ois_convention,
                    [f"IR_SWAP/RATE/{currency}/{SPOT_LAG}/1D/{tenor}" for tenor in OIS_TENORS])
    return headers, definitions, yields, segments, conventions, quotes


def inflation_curve_configuration():
    """A zero coupon inflation curve for each currency of the entity that the
    refdata catalogue carries an index for. The index is the curve's name, so a
    trade that names it resolves to this curve."""
    definitions, configs = [], []
    for company, currencies in ENTITY_CURRENCIES.items():
        for position, currency in enumerate(currencies):
            index = INFLATION_INDEX.get(currency)
            if index is None:
                continue
            definition_id = new_uuid(f"inflation_curve_configuration:{company}:{index}")
            definitions.append(row(
                company, id=definition_id,
                curve_configuration_id=new_uuid(f"curve_configuration:{company}"),
                section_code="InflationCurves", curve_id=index,
                description=f"{currency} zero coupon inflation curve on {index}",
                position=position))
            configs.append(row(
                company, id=new_uuid(f"inflation_curve_configuration:{company}:{index}:config"),
                curve_definition_id=definition_id, nominal_term_structure=f"{currency}1D",
                # The curve's type, by the code the ORE curve document states and
                # the tenant's own curve.inflation_type value set holds: ZC is a
                # zero coupon curve and YY a year on year one.
                inflation_type="ZC",
                conventions=f"{index}_INFLATIONSWAP",
                # No extrapolation: the guard refuses every value because the
                # curve.flag value set arrives empty, and a curve that states none
                # takes the engine's own default rather than a guessed word.
                has_quotes=False, calendar="TARGET",
                day_counter="A365", lag="3M", frequency="Monthly", base_rate=0.02,
                tolerance=1e-12, use_last_fixing_date=False,
                interpolation_variable="ZeroRate", interpolation_method="Linear"))
    return definitions, configs


def fx_volatility_configuration():
    """An FX volatility curve of dimension Smile and smile type Delta for each pair the
    entity calibrates a surface for. It reads the published grid as ORE quotes: the
    surface's expiries by its grid's deltas, under the pair's FX option convention,
    with the pair's spot and the two overnight curves of the entity. The calendar and the
    day counter are left to ORE, which takes the pair's joint calendar and A365."""
    definitions, configs, smiles = [], [], []
    for company in ENTITY_CURRENCIES:
        for position, (base, quote) in enumerate(fx_volatility_pairs(company)):
            curve_id = f"{base}{quote}"
            definition_id = new_uuid(f"fx_volatility_configuration:{company}:{curve_id}")
            definitions.append(row(
                company, id=definition_id,
                curve_configuration_id=new_uuid(f"curve_configuration:{company}"),
                section_code="FXVolatilities", curve_id=curve_id,
                description=f"{base}/{quote} volatility surface, read from the published "
                            f"{curve_id}_SSVI grid",
                position=position))
            config_id = new_uuid(f"fx_volatility_configuration:{company}:{curve_id}:config")
            configs.append(row(
                company, id=config_id, curve_definition_id=definition_id,
                dimension="Smile", deltas=surfaces.ore_deltas(),
                conventions=surfaces.fx_option_convention_id(base, quote),
                expiries=",".join(surfaces.EXPIRIES),
                fx_spot_id=f"FX/{base}/{quote}",
                fx_foreign_curve_id=f"Yield/{base}/{base}1D",
                fx_domestic_curve_id=f"Yield/{quote}/{quote}1D",
                calendar=None, day_counter=None, fx_index_tag=None,
                base_volatility_1=None, base_volatility_2=None))
            smiles.append(row(
                company, id=new_uuid(f"fx_volatility_configuration:{company}:{curve_id}:smile"),
                fx_volatility_config_id=config_id,
                smile_type="Delta", smile_interpolation="Cubic", smile_delta=None,
                smile_extrapolation="Flat", time_interpolation="V", time_weighting=None,
                butterfly_error_tolerance=0.01))
    return definitions, configs, smiles


def swaption_volatility_configuration():
    """An ATM normal swaption volatility curve for each currency of the entity with a published
    swaption surface. It reads the surface's money quotes, under the surface's quote tag."""
    definitions, configs = [], []
    for company in ENTITY_CURRENCIES:
        for position, ccy in enumerate(swaption_currencies(company)):
            v = SWAPTION_SURFACES[ccy]
            curve_id = v["curve_id"]
            definition_id = new_uuid(f"swaption_volatility_configuration:{company}:{curve_id}")
            definitions.append(row(
                company, id=definition_id,
                curve_configuration_id=new_uuid(f"curve_configuration:{company}"),
                section_code="SwaptionVolatilities", curve_id=curve_id,
                description=f"{ccy} normal swaption volatilities at the money, read from the "
                            f"published {v['quote_tag']} surface",
                position=position))
            configs.append(row(
                company, id=new_uuid(f"swaption_volatility_configuration:{company}:{curve_id}:config"),
                curve_definition_id=definition_id,
                dimension="ATM", volatility_type="Normal", interpolation=None,
                extrapolation="Flat", output_volatility_type=None, model_shift=None,
                output_shift=None, day_counter="A365", calendar=v["calendar"],
                business_day_convention="ModifiedFollowing",
                option_tenors=v["option_tenors"], swap_tenors=v["swap_tenors"],
                short_swap_index_base=v["short_swap_index_base"],
                swap_index_base=v["swap_index_base"], quote_tag=v["quote_tag"]))
    return definitions, configs


def cap_floor_volatility_configuration():
    """A normal cap and floor volatility curve for each index of each currency of the entity with
    a published cap and floor surface. It reads the surface's quotes at absolute strikes, each
    naming its index, and discounts on the currency's overnight curve."""
    definitions, configs = [], []
    for company in ENTITY_CURRENCIES:
        position = 0
        for ccy in cap_floor_currencies(company):
            v = CAP_FLOOR_SURFACES[ccy]
            for index, curve_id in v["indices"].items():
                definition_id = new_uuid(f"cap_floor_volatility_configuration:{company}:{curve_id}")
                definitions.append(row(
                    company, id=definition_id,
                    curve_configuration_id=new_uuid(f"curve_configuration:{company}"),
                    section_code="CapFloorVolatilities", curve_id=curve_id,
                    description=f"{index} normal cap and floor volatilities, read from the "
                                f"published {index} cap surface",
                    position=position))
                position += 1
                configs.append(row(
                    company,
                    id=new_uuid(f"cap_floor_volatility_configuration:{company}:{curve_id}:config"),
                    curve_definition_id=definition_id,
                    volatility_type="Normal", output_volatility_type=None, model_shift=None,
                    output_shift=None, extrapolation="Flat", interpolation_method="Bilinear",
                    include_atm="false", day_counter="A365", calendar=v["calendar"],
                    business_day_convention="ModifiedFollowing", tenors=v["tenors"],
                    strikes=v["strikes"], optional_quotes="true", ibor_index=None, index=index,
                    rate_computation_period=CAP_FLOOR_RATE_COMPUTATION_PERIOD.get(index),
                    on_cap_settlement_days=None,
                    discount_curve=f"Yield/{ccy}/{ccy}1D", atm_tenors=None,
                    settlement_days=None, interpolate_on=None, time_interpolation=None,
                    strike_interpolation=None, input_type=None,
                    quote_includes_index_name="true", flat_first_period=None,
                    use_effecive_volatility=None, use_effective_volatility=None))
    return definitions, configs


def main():
    headers, products, parameters = pricing_engines()
    write("pricing_model_configs", headers)
    write("pricing_model_products", products)
    write("pricing_model_product_parameters", parameters)

    names = ("todays_market_configs", "todays_market_collections", "todays_market_entries",
             "todays_market_configurations", "todays_market_configuration_bindings")
    for name, records in zip(names, todays_market()):
        write(name, records)

    # The inflation curves join the same curve configuration document, so they
    # publish through the artefact the tenant already reads.
    names = ("curve_configurations", "curve_definitions", "yield_curve_configs", "curve_segments",
             "curve_segment_conventions", "curve_quotes")
    records = list(curve_configuration())
    inflation_definitions, inflation_configs = inflation_curve_configuration()
    volatility_definitions, volatility_configs, volatility_smiles = fx_volatility_configuration()
    swaption_definitions, swaption_configs = swaption_volatility_configuration()
    cap_floor_definitions, cap_floor_configs = cap_floor_volatility_configuration()
    records[1] = (records[1] + inflation_definitions + volatility_definitions
                  + swaption_definitions + cap_floor_definitions)
    for name, rows in zip(names, records):
        write(name, rows)
    write("inflation_curve_configs", inflation_configs)
    write("fx_volatility_configs", volatility_configs)
    write("fx_volatility_smiles", volatility_smiles)
    write("swaption_volatility_configs", swaption_configs)
    write("cap_floor_volatility_configs", cap_floor_configs)


if __name__ == "__main__":
    main()
