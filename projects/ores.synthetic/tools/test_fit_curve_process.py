import math
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import fit_curve_process as fit


def test_kappa_and_sigma_are_recovered_from_their_own_term_structure():
    kappa, sigma, level = 0.03, 0.04, 0.05
    vols = {t: sigma * math.sqrt(level) * fit.loading(kappa, sigma, t) / t
            for t in (2, 3, 5, 7, 10, 20, 30)}
    found_kappa, found_sigma, rmse = fit.fit(vols, level, 0.01)
    assert abs(found_kappa - kappa) <= 0.02 * kappa
    assert abs(found_sigma - sigma) <= 0.02 * sigma
    assert rmse < 1e-6


def test_the_shift_is_recovered_from_the_square_root_law():
    shift = 0.0082
    blocks = [(level, 0.003 * math.sqrt(level + shift))
              for level in (0.001, 0.005, 0.01, 0.02, 0.03, 0.045)]
    assert abs(fit.fit_shift(blocks) - shift) <= 0.02 * shift


def test_the_kappa_floor_binds_a_history_that_wants_none():
    sigma, level = 0.04, 0.05
    vols = {t: sigma * math.sqrt(level) * fit.loading(0.0, sigma, t) / t for t in (2, 5, 10, 30)}
    found_kappa, _, _ = fit.fit(vols, level, 0.01)
    assert found_kappa == 0.01


def test_a_small_sigma_loads_as_a_gaussian_rate():
    kappa, tau = 0.05, 10.0
    gaussian = (1 - math.exp(-kappa * tau)) / kappa
    assert abs(fit.loading(kappa, 1e-6, tau) - gaussian) < 1e-9


def test_the_tool_reads_a_fixings_file_and_fits_it_the_same_way_twice(tmp_path, capsys):
    import datetime
    import random

    rng = random.Random(7)
    rows = ["item,fixing_date,value"]
    day = datetime.date(2020, 1, 2)
    levels = {t: 0.03 for t in fit.TERMS}
    for _ in range(600):
        shock = rng.gauss(0.0, 0.0006)
        for term, years in fit.TERMS.items():
            levels[term] += shock * fit.loading(0.05, 0.03, years) / years + rng.gauss(0.0, 0.0001)
            uri = f"oresmd://security/US-TREASURY?type=fixing&index=cmb&tenor={term}"
            rows.append(f"{uri},{day.isoformat()},{levels[term]:.6f}")
        day += datetime.timedelta(days=1)
    rows.append("oresmd://security/US-TREASURY?type=fixing&index=cmb,2020-01-02,0.03")
    path = tmp_path / "fixings.csv"
    path.write_text("\n".join(rows) + "\n")

    fit.main([str(path)])
    first = capsys.readouterr()
    fit.main([str(path)])
    second = capsys.readouterr()
    assert first.out == second.out
    assert "shift=" in first.out and "kappa=" in first.out
    assert "skipped 1 rows" in first.err
