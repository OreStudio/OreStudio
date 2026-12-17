"""Checks every logged live surface start against the eSSVI butterfly and calendar conditions.

Reads the synthetic service log named on the command line. The slices are logged to three or four
decimals, so each condition carries a tolerance of half a unit in the last logged place. The
condition that phi does not rise carries five percent, because a one-week psi near 0.0006 is
logged to one significant figure; the check is therefore coarse at the shortest expiries.
"""
import re
import sys

START = re.compile(r"SYNTHETIC SURFACE START: '([^']+)'.*?:((?: \S+=\(atm [\d.]+ rho [-\d.]+ psi [\d.]+\))+)")
SLICE = re.compile(r"(\S+)=\(atm ([\d.]+) rho ([-\d.]+) psi ([\d.]+)\)")
YEARS = {"1W": 7 / 365, "2W": 14 / 365, "1M": 1 / 12, "2M": 2 / 12, "3M": 0.25, "6M": 0.5,
         "9M": 0.75, "1Y": 1.0, "18M": 1.5, "2Y": 2.0, "3Y": 3.0, "4Y": 4.0, "5Y": 5.0,
         "7Y": 7.0, "10Y": 10.0}
tol_rho, tol_psi, tol_atm = 5e-4, 5e-5, 5e-5

surfaces = expiries = faults = 0
for line in open(sys.argv[1], encoding="utf-8"):
    m = START.search(line)
    if not m:
        continue
    surfaces += 1
    earlier = None
    for tenor, atm, rho, psi in SLICE.findall(m.group(2)):
        atm, rho, psi = float(atm), float(rho), float(psi)
        theta = atm * atm * YEARS[tenor]
        expiries += 1
        wing = 1 + abs(rho) - tol_rho
        butterfly = psi * wing < 4 and psi * psi * wing <= 4 * theta + 1e-9
        calendar = True
        if earlier:
            t1, r1, p1 = earlier
            calendar = (psi / theta <= p1 / t1 * (1 + 0.05) + 1e-9 and
                        abs(rho * psi - r1 * p1) <= psi - p1 + tol_rho * psi + 2 * tol_psi)
        if not (butterfly and calendar):
            faults += 1
            print(f"{m.group(1)} {tenor}: butterfly {butterfly} calendar {calendar}")
        earlier = (theta, rho, psi)
print(f"surfaces {surfaces} expiries {expiries} faults {faults}")
