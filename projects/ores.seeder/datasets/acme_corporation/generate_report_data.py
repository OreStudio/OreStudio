"""
Generates the report source data for the ACME Corporation dataset:
report_definitions.json, read by generate_sql.py in this same directory.

Each legal entity runs the reports it would run in a real group, and the
four entities do not share one list. The rules below follow the design in the
investigation "Which reports each ACME party runs" (sprint 27). A rule is
named by its number in that page so a reviewer can find the reason for it.

- D1: an entity runs a report when it is accountable for the output.
- D2: the holding company runs consolidation, group oversight and the
  consolidated ratios. It has no desk, so it runs no trading analytics.
- D3: a trading entity runs the analytics its desks need, scaled to its
  depth. London runs the full set. New York and Hong Kong run the core set.
- D4: the jurisdiction reports follow the entity.
- D5: the platform health report runs once, at the holding company.
- D6: a report runs only with the reports it depends on. The core set keeps
  every prerequisite of every report in it.
- D7: every trading entity runs Stressed VaR and P&L Attribution.
- D8: only London runs the Vega, Volatility Surfaces and option map reports.

The report texts, schedules, concurrency policies and cut selections come from
report_catalogue.json, which holds the report definitions the platform seeds.

London also holds an engine comparison of its Headline Position: the same
report pinned to the engine before the platform's default, and a composite of
type diff whose baseline is that pinned report and whose candidate is the
Headline Position itself, which runs the default. The pinned report is
configured as the Headline Position, so the two legs differ only in the
engine. Both run on demand, and the composite selects the LIVE cut, which each
leg retakes, so the two read one data body.

A report the catalogue marks as running on both cycles is seeded as two
definitions, because a definition states one cut selection and one selection is
one kind of cut: the plain name selects the LIVE cut and runs during the day,
and the same name with "(EOD)" selects the end of day cut and runs at the close.
The two are separate definitions so their schedules, figures and audiences do
not collide, and the run of one never replaces the record of the other.

Usage:
    python3 generate_report_data.py
"""
import json
import os

import generate_configuration_data as documents
import generate_risk_config_data as risk

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))

# The legal entities and what each one is.
ENTITIES = {
    "acme_group": {"role": "holding", "jurisdiction": None, "depth": None},
    "acme_uk": {"role": "trading", "jurisdiction": "GB", "depth": "full"},
    "acme_us": {"role": "trading", "jurisdiction": "US", "depth": "core"},
    "acme_hk": {"role": "trading", "jurisdiction": "HK", "depth": "core"},
}

# D5: the platform runs one health report, for the group.
PLATFORM_REPORTS = {"System Health"}

# D2: the capital and liquidity ratios the holding company files on a
# consolidated basis. The entities that hold the positions file their own.
CONSOLIDATED_REPORTS = {"Leverage Ratio", "Liquidity Coverage", "Large Exposures"}

# D8: the option risk reports, which only the full-depth entity runs. The maps
# and the triple vol ladder price the option surface, so they follow the same
# rule the Vega and Volatility Surfaces reports do.
OPTION_REPORTS = {"Vega", "Volatility Surfaces", "Triple Vol Spot Ladder",
                  "Triple Vol Spot Ladder (EOD)", "Spike Map", "Strike Map", "Option Map"}

# The ladder family, which the product owner overruled the design on: on
# 2026-11-04 they asked for the catalogue to state the ladders and let them fail
# at the engine like every other report that waits on its inputs. A definition
# that produces no figure costs nothing to hold, so every party runs the family,
# including the holding company, whose own scope holds no desk. What each party
# still cannot do is price it, and that is a fact about the data and the missing
# sensitivity document, not about the definition. The design's rows 11 to 14 stay
# out: they wait on swaption, cap and floor, credit and equity volatility data,
# and the catalogue states that backlog rather than a definition that names no
# document.
LADDER_REPORTS = {
    "Bump and Reprice Rho Ladder", "Bump and Reprice Rho Ladder (EOD)",
    "Bump and Reprice Gamma Ladder", "Bump and Reprice Theta Ladder",
    "Bump and Reprice Cross-gamma Ladder",
    "Bump and Reprice ATM Vega Ladder", "Bump and Reprice ATM Vega Ladder (EOD)",
    "Bump and Reprice Surface Vega Ladder", "Bump and Reprice Surface Vega Ladder (EOD)",
    "Bump and Reprice Risk-reversal Vega Ladder",
    "Bump and Reprice Risk-reversal Vega Ladder (EOD)",
    "Bump and Reprice Butterfly Vega Ladder",
    "Bump and Reprice Butterfly Vega Ladder (EOD)",
    "Bump and Reprice DV01 Ladder", "Bump and Reprice Delta Ladder",
}

# D6: what a report needs in the same entity, from the prerequisites its
# catalogue text states. Stressed VaR is left out on purpose: its text names
# the volatility surface as a prerequisite elsewhere, but it also states that it
# uses full revaluation, and the core set runs it without a surface (D7, D8).
PREREQUISITES = {
    "Exposure": {"Model Calibration", "Yield Curves"},
    "CVA/DVA/FVA": {"Exposure", "Credit Curves"},
    "NPV": {"Yield Curves", "FX Spot Rates"},
    "Delta and Gamma": {"NPV"},
    "Bucketed DV01": {"NPV"},
    "Vega": {"NPV", "Volatility Surfaces"},
    "Spot Greeks": {"NPV"},
    "Spot Greeks (EOD)": {"NPV"},
    "Triple Vol Spot Ladder": {"NPV", "Volatility Surfaces"},
    "Triple Vol Spot Ladder (EOD)": {"NPV", "Volatility Surfaces"},
}


# The engine comparison London holds: the engine the Headline Position ran
# before the platform's default moved, the report pinned to it, and the
# composite that compares the two.
COMPARISON_COMPANY = "acme_uk"
COMPARED_REPORT = "Headline Position"
PREVIOUS_ENGINE = "1.8.17.0"
PINNED_REPORT = f"{COMPARED_REPORT} on ORE {PREVIOUS_ENGINE}"
COMPARISON_REPORT = f"{COMPARED_REPORT} engine comparison"
# The catalogue's schedule for a report run only on demand: the 31st of February,
# which never comes.
ON_DEMAND = "0 0 31 2 *"


# The market factors each report shifts when its run asks for the sensitivity
# analytic, as ORE's SensitivityAnalysis sections name them. Each shifted bucket
# reprices the whole book, so a report shifts only what it reports: the delta
# ladder reads the FX spots, a vega ladder the volatility surfaces, a DV01 the
# curves. Gamma asks for the second order. The close-of-day twin of a report,
# named with " (EOD)", shifts what the report does. A report not listed shifts
# nothing; one that still asks for the analytic is refused before the engine
# runs, which is the Theta Ladder's case until the theta period is generated.
CURVES = "DiscountCurves,IndexCurves"
SURFACES = "FxVolatilities,SwaptionVolatilities,CapFloorVolatilities"
SENSITIVITY_TARGETS = {
    "Bump and Reprice Delta Ladder": "FxSpots",
    "Bump and Reprice Gamma Ladder": "FxSpots,Gamma",
    "Bump and Reprice Cross-gamma Ladder": "FxSpots,Gamma",
    "Bump and Reprice DV01 Ladder": CURVES,
    "Bucketed DV01": CURVES,
    "Bump and Reprice Rho Ladder": CURVES,
    "Bump and Reprice ATM Vega Ladder": "FxVolatilities",
    "Bump and Reprice Butterfly Vega Ladder": "FxVolatilities",
    "Bump and Reprice Risk-reversal Vega Ladder": "FxVolatilities",
    "Bump and Reprice Surface Vega Ladder": "FxVolatilities",
    "Vega": SURFACES,
    "Spot Greeks": "FxSpots,FxVolatilities,Gamma",
    "Delta and Gamma": f"{CURVES},FxSpots,Gamma",
    "Triple Vol Spot Ladder": "FxSpots,FxVolatilities",
    "Headline Position": f"{CURVES},FxSpots,FxVolatilities",
    "FRTB SA Capital": f"{CURVES},FxSpots,{SURFACES}",
    "Intraday Risk Monitor": f"{CURVES},FxSpots",
}


def sensitivity_targets(name):
    """The factors a report shifts, by its name or its live twin's."""
    return SENSITIVITY_TARGETS.get(name.removesuffix(" (EOD)"))


def configured_as(record):
    """The report whose configuration a definition binds: its own, or the one it
    is a copy of."""
    return record.get("configured_as", record["name"])


def engine_comparison(records):
    """The pinned copy of the compared report and the diff composite over it."""
    compared = next(r for r in records
                    if r["company_code"] == COMPARISON_COMPANY and r["name"] == COMPARED_REPORT)
    last = max(r["display_order"] for r in records if r["company_code"] == COMPARISON_COMPANY)
    pinned = {**compared,
              "name": PINNED_REPORT,
              "description": (f"The {COMPARED_REPORT} pinned to ORE {PREVIOUS_ENGINE}, the "
                              "baseline of the engine comparison."),
              "schedule_expression": ON_DEMAND,
              "display_order": last + 1,
              "engine_version": PREVIOUS_ENGINE,
              "configured_as": COMPARED_REPORT}
    composite = {**compared,
                 "name": COMPARISON_REPORT,
                 "description": (f"Compares the {COMPARED_REPORT} on the default engine with "
                                 f"the same report on ORE {PREVIOUS_ENGINE}, on one data body."),
                 "report_type": "diff",
                 "schedule_expression": ON_DEMAND,
                 "display_order": last + 2,
                 "members": [{"name": PINNED_REPORT, "role": "baseline", "mode": "launch"},
                             {"name": COMPARED_REPORT, "role": "candidate", "mode": "launch"}]}
    return [pinned, composite]


def load(name):
    with open(os.path.join(SCRIPT_DIR, f"{name}.json")) as f:
        return json.load(f)


def write(name, records):
    path = os.path.join(SCRIPT_DIR, f"{name}.json")
    with open(path, "w") as f:
        json.dump(records, f, indent=2, ensure_ascii=False)
        f.write("\n")
    print(f"Wrote {path} ({len(records)} records)")


def runs(entity, report):
    tier = report["tier"]
    name = report["name"]

    # The product owner's overrule on the ladder family: the catalogue states it
    # at every party, so it is decided before any rule that chooses a party's set.
    if name in LADDER_REPORTS:
        return True

    if entity["role"] == "holding":
        # D2: oversight, consolidation and the consolidated ratios. D5: the
        # platform report. The common tier is the reports every entity runs.
        return tier in ("strategic", "common") or name in CONSOLIDATED_REPORTS

    if name in PLATFORM_REPORTS:
        return False
    if tier == "strategic":
        return False
    jurisdiction = report["applicable_jurisdiction"]
    if jurisdiction is not None and jurisdiction != entity["jurisdiction"]:
        return False
    if name in OPTION_REPORTS and entity["depth"] != "full":
        return False
    return True


def check_prerequisites(company, records):
    names = {r["name"] for r in records}
    for name in names & PREREQUISITES.keys():
        missing = PREREQUISITES[name] - names
        if missing:
            raise SystemExit(f"{company} runs {name} without {sorted(missing)} (D6)")


def bindings(company, records):
    """Every definition binds the document of each type its entity holds, the run
    settings and the engine settings its report needs. The risk report type requires all of them.
    The run settings follow the cut the definition selects, so a report on the two
    cycles binds two settings rows."""
    return [{
        "company_code": company,
        "version": 0,
        "report_name": r["name"],
        "configuration_type_code": type_code,
        "configuration_name": name,
    } for r in records if r["report_type"] != "diff" for type_code, name in (
        [(t, documents.document_name(company, t)) for t in documents.DOCUMENT_NAMES]
        + [("pricing_engines", documents.pricing_for_report(company, configured_as(r)))]
        + [("risk_report_config",
            risk.configuration_name(company, configured_as(r), risk.market_data_type_of(r))),
           ("engine_settings", risk.engine_settings_name(company, configured_as(r)))])]


def report_definitions():
    catalogue = load("report_catalogue")
    records = []
    for company, entity in ENTITIES.items():
        chosen = [{"company_code": company, **r,
                   "sensitivity_targets": sensitivity_targets(r["name"])}
                  for r in catalogue if runs(entity, r)]
        check_prerequisites(company, chosen)
        records.extend(chosen)
    return records + engine_comparison(records)


def main():
    definitions = report_definitions()
    write("report_definitions", definitions)
    write("report_configurations", [
        b for company in ENTITIES
        for b in bindings(company, [r for r in definitions if r["company_code"] == company])])
    configs, analytics_rows, parameter_rows, market_rows = risk.risk_report_configs(
        definitions, risk.load("portfolios"))
    write("risk_report_configs", configs)
    write("configuration_analytics", analytics_rows)
    write("configuration_analytic_parameters", parameter_rows)
    write("configuration_market_bindings", market_rows)
    for table, rows in zip(("engine_settings", "engine_settings_fixings", "engine_settings_building",
                            "engine_settings_execution"), risk.engine_settings(definitions)):
        write(table, rows)


if __name__ == "__main__":
    main()
