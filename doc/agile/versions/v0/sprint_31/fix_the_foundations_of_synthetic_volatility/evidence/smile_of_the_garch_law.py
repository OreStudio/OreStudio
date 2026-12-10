"""The smile a one-factor lognormal forward-variance law implies, at the order of
Bergomi and Guyon (2012): the ATM skew at first order in the vol of vol, and the
curvature at second order with no spot-variance correlation.

Forward variances follow d xi_t^u = omega e^{-k(u-t)} xi_t^u dW_t, flat at xi, and the
log spot has correlation rho with W. omega and k come from the Nelson (1990) diffusion
limit of the system GJR-GARCH law (alpha 0.05, asymmetry gamma 0, persistence 0.95 a
day, normal shocks), so the figures are for the symmetric law the system calibrations
hold; and from a slow factor for comparison. The curvature omits the terms in the
correlation, so where the correlation is not zero the curvature and butterfly columns
are the zero-correlation curvature and only the skew and risk reversal are read.
"""
import math
from statistics import NormalDist


def integral(f, a, b, n=2000):
    h = (b - a) / n
    s = f(a) + f(b) + sum((4 if i % 2 else 2) * f(a + i * h) for i in range(1, n))
    return s * h / 3


def smile(xi, omega, k, rho, T):
    v = xi * T
    g = lambda s: (1 - math.exp(-k * (T - s))) / k
    c_x_xi = integral(lambda s: rho * omega * xi ** 1.5 * g(s), 0, T)
    c_xi_xi = integral(lambda s: (omega * xi * g(s)) ** 2, 0, T)
    svs = math.sqrt(xi)
    skew = svs * c_x_xi / (2 * v ** 2)
    curvature = svs * c_xi_xi * v / (8 * v ** 4)
    return skew, curvature


def log_moneyness(sigma, T, delta):
    return sigma * math.sqrt(T) * NormalDist().inv_cdf(1 - delta) + 0.5 * sigma ** 2 * T


alpha, persistence, days = 0.05, 0.95, 252
laws = {
    "system GJR-GARCH": (-days * math.log(persistence), math.sqrt(2) * alpha * math.sqrt(days)),
    "a slow factor": (1.0, 1.5),
}
vol = 0.10
for name, (k, omega) in laws.items():
    for rho in (0.0, -0.3):
        print(f"\n{name}: reversion {k:.2f} a year, vol of variance {omega:.2f}, "
              f"volatility {vol:.0%}, correlation {rho}")
        print(f"{'T':>6} {'skew':>8} {'curv':>8} {'25RR':>7} {'25BF':>7}  (RR, BF in vol points)")
        for T in (1 / 52, 1 / 12, 0.25, 1.0, 5.0):
            s, c = smile(vol ** 2, omega, k, rho, T)
            kc = log_moneyness(vol, T, 0.25)
            kp = -kc + vol ** 2 * T
            rr = s * (kc - kp) + c * (kc ** 2 - kp ** 2)
            bf = 0.5 * (s * (kc + kp) + c * (kc ** 2 + kp ** 2))
            print(f"{T:6.3f} {s:8.4f} {c:8.4f} {rr*100:7.2f} {bf*100:7.2f}")
