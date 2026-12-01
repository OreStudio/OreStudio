"""How fast can an SSVI butterfly fall with expiry, against the 1/t of independent-day quotes?

SSVI total variance w(k) = theta/2 (1 + rho phi k + sqrt((phi k + rho)^2 + 1 - rho^2)), with the
power law phi(theta) = eta theta^-gamma (1 + theta)^(gamma - 1). gamma = 1 is the fastest decay
of phi that keeps theta phi(theta) from falling, which calendar arbitrage requires.
The 25-delta strikes are read as k = +/- 0.674 sigma sqrt(t), and the butterfly in vol points is
the mean of the two wing vols less the ATM vol.

Usage: python3 -I ssvi_butterfly_decay.py
"""
import math

SIGMA = 0.10
EXPIRIES = [("1W", 1 / 52), ("1M", 1 / 12), ("3M", 0.25), ("1Y", 1.0), ("5Y", 5.0)]


def vol(k, theta, rho, phi, t):
    w = theta / 2 * (1 + rho * phi * k + math.sqrt((phi * k + rho) ** 2 + 1 - rho ** 2))
    return math.sqrt(w / t)


def butterfly(t, rho, eta, gamma):
    theta = SIGMA ** 2 * t
    phi = eta * theta ** -gamma * (1 + theta) ** (gamma - 1)
    k = 0.674 * SIGMA * math.sqrt(t)
    atm = vol(0.0, theta, rho, phi, t)
    return (vol(k, theta, rho, phi, t) + vol(-k, theta, rho, phi, t)) / 2 - atm


def main():
    print("25-delta butterfly, vol points, relative to its 1W value")
    print(f"{'expiry':6} {'SSVI g=1':>10} {'SSVI g=0.5':>11} {'indep. days 1/t':>16}")
    base = {g: butterfly(EXPIRIES[0][1], -0.2, 0.5, g) for g in (1.0, 0.5)}
    for label, t in EXPIRIES:
        print(f"{label:6} {butterfly(t, -0.2, 0.5, 1.0) / base[1.0]:10.4f} "
              f"{butterfly(t, -0.2, 0.5, 0.5) / base[0.5]:11.4f} {EXPIRIES[0][1] / t:16.4f}")


if __name__ == "__main__":
    main()
