"""The smile of the Bergomi and Guyon (2012) expansion against a Monte Carlo of the law it reads.

The law is the diffusion limit of a GARCH variance, dV = k(L - V)dt + w V dW, with the log
spot dX = -V/2 dt + sqrt(V) dZ and corr(dW, dZ) = rho, started at V = L. A call is priced by
conditioning on the variance path (Willard 1997): given the path, the log spot is normal, so
each path gives a Black-Scholes price. The implied volatilities over a narrow band of
log-moneyness are fitted by a cubic, whose constant, linear and quadratic coefficients are the
ATM volatility, the skew and the curvature.

The expansion is read at the flat initial curve. C^{x xi} and C^{xi xi} are the covariance of
the log spot with the forward variances and of the forward variances with one another. C^mu is
the sensitivity of the spot-variance covariance mu(u) = rho w V_u^{3/2} G(u) to the forward
variance it is read at, integrated against the covariance of the spot with that forward
variance; the shock of this law scales with the spot variance, so the derivative falls at u
alone. The curvature is printed with and without C^mu, to show the term is needed.

Run: python3 bergomi_guyon_expansion_check.py
"""
import math

import numpy as np
from scipy.stats import norm


def black(s, k, var):
    sd = np.sqrt(var)
    d1 = (np.log(s / k) + 0.5 * var) / sd
    return s * norm.cdf(d1) - k * norm.cdf(d1 - sd)


def implied(price, k, T):
    lo, hi = 1e-4, 3.0
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if black(1.0, k, mid * mid * T) > price:
            hi = mid
        else:
            lo = mid
    return 0.5 * (lo + hi)


def monte_carlo(xi, k, w, rho, T, ks, steps=400, half_paths=1 << 17, seed=1234):
    rng = np.random.default_rng(seed)
    dt = T / steps
    dw = rng.standard_normal((steps, half_paths)) * math.sqrt(dt)
    dw = np.concatenate([dw, -dw], axis=1)
    lv = np.full(dw.shape[1], math.log(xi))
    i1 = np.zeros(dw.shape[1])
    i2 = np.zeros(dw.shape[1])
    for s in range(steps):
        v = np.exp(lv)
        i1 += np.sqrt(v) * dw[s]
        i2 += v * dt
        lv += (k * (xi / v - 1.0) - 0.5 * w * w) * dt + w * dw[s]
    s0 = np.exp(rho * i1 - 0.5 * rho * rho * i2)
    var = (1.0 - rho * rho) * i2
    vols = [implied(black(s0, math.exp(x), var).mean(), math.exp(x), T) for x in ks]
    cubic = np.polynomial.polynomial.polyfit(ks, vols, 3)
    return cubic[0], cubic[1], cubic[2]


def expansion(xi, k, w, rho, T, n=4000):
    t = np.linspace(0.0, T, n + 1)
    G = -np.expm1(-k * (T - t)) / k
    c_x_xi = np.trapezoid(rho * w * xi ** 1.5 * G, t)
    c_xi_xi = np.trapezoid((w * xi * G) ** 2, t)
    c_mu = np.trapezoid(1.5 * rho * rho * w * w * xi * xi * G * -np.expm1(-k * t) / k, t)
    v, sh = xi * T, math.sqrt(xi)
    atm = sh * (1 + c_x_xi / (4 * v)
                + (12 * c_x_xi ** 2 - v * (v + 4) * c_xi_xi + 4 * v * (v - 4) * c_mu) / (32 * v ** 3))
    skew = sh * (c_x_xi / (2 * v * v) + (4 * c_mu * v - 3 * c_x_xi ** 2) / (8 * v ** 3))
    curvature = sh * (4 * c_mu * v + c_xi_xi * v - 6 * c_x_xi ** 2) / (8 * v ** 4)
    no_mu = sh * (c_xi_xi * v - 6 * c_x_xi ** 2) / (8 * v ** 4)
    return atm, skew, curvature, no_mu


ks = np.linspace(-0.06, 0.06, 9)
cases = [
    (0.01, 1.0, 0.5, -0.5, 1.0),
    (0.01, 1.0, 0.75, -0.5, 1.0),
    (0.01, 1.0, 1.5, -0.5, 1.0),
    (0.01, 1.0, 1.5, 0.0, 1.0),
    (0.01, 4.0, 1.0, -0.7, 0.5),
    (0.01, 4.0, 2.0, -0.7, 0.5),
    (0.04, 0.5, 1.0, -0.6, 2.0),
]
print(f"{'xi':>5} {'k':>4} {'w':>5} {'rho':>5} {'T':>4} | {'MC atm':>8} {'BG atm':>8} | "
      f"{'MC skew':>8} {'BG skew':>8} | {'MC curv':>8} {'BG curv':>8} {'no C^mu':>8}")
for xi, k, w, rho, T in cases:
    m_atm, m_skew, m_curv = monte_carlo(xi, k, w, rho, T, ks)
    b_atm, b_skew, b_curv, b_no_mu = expansion(xi, k, w, rho, T)
    print(f"{xi:5.2f} {k:4.1f} {w:5.2f} {rho:5.1f} {T:4.1f} | {m_atm:8.5f} {b_atm:8.5f} | "
          f"{m_skew:+8.4f} {b_skew:+8.4f} | {m_curv:+8.4f} {b_curv:+8.4f} {b_no_mu:+8.4f}")
