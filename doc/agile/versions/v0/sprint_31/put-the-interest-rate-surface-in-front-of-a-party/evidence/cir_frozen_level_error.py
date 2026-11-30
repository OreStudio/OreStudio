"""How far the frozen-level Gaussian projection is from the exact normal volatility of a displaced
square-root (CIR) short rate.

x = r + shift follows dx = kappa (theta_x - x) dt + sigma sqrt(x) dW. A zero yield of term tau at
the expiry T is affine in x_T, y = (B_cir(tau) x_T - ln A(tau)) / tau - shift, so its normal
volatility a year over the expiry is exact: B_cir(tau) / tau * sqrt(Var(x_T) / T), with
  Var(x_T) = x0 sigma^2 / kappa (e^{-kT} - e^{-2kT}) + theta_x sigma^2 / (2 kappa) (1 - e^{-kT})^2.
The frozen-level projection reads the same volatility as the Gaussian factor at kappa carried by
the instantaneous normal volatility sigma sqrt(x0):
  sigma sqrt(x0) * sqrt((1 - e^{-2kT}) / (2kT)) * (1 - e^{-k tau}) / (k tau).
At x0 = theta_x the variances agree exactly, so the error is the distance of the level from its
long-run mean and the difference of the CIR loading from the Gaussian one.

Usage: python3 -I cir_frozen_level_error.py
"""
import math


def b_cir(kappa, sigma, tau):
    g = math.sqrt(kappa * kappa + 2 * sigma * sigma)
    e = math.exp(g * tau)
    return 2 * (e - 1) / ((g + kappa) * (e - 1) + 2 * g)


def exact(kappa, sigma, x0, theta, expiry, tau):
    var = (x0 * sigma ** 2 / kappa * (math.exp(-kappa * expiry) - math.exp(-2 * kappa * expiry))
           + theta * sigma ** 2 / (2 * kappa) * (1 - math.exp(-kappa * expiry)) ** 2)
    return b_cir(kappa, sigma, tau) / tau * math.sqrt(var / expiry)


def frozen(kappa, sigma, x0, expiry, tau):
    per_year = math.sqrt((1 - math.exp(-2 * kappa * expiry)) / (2 * kappa * expiry))
    loading = (1 - math.exp(-kappa * tau)) / (kappa * tau)
    return sigma * math.sqrt(x0) * per_year * loading


def main():
    shift = 0.01
    normal_vol = 0.0085
    print("relative error of the frozen-level projection, |frozen / exact - 1|, worst over the grid")
    print("expiries 1M..10Y, terms 1Y..30Y; sigma set so the normal vol is 85bp at theta")
    print(f"{'kappa':>6} {'x0 / theta':>11} {'worst error':>12} {'at expiry x term':>18}")
    for kappa in (0.01, 0.05, 0.2):
        for ratio in (0.5, 0.8, 1.0, 1.25, 2.0):
            theta = 0.04 + shift
            sigma = normal_vol / math.sqrt(theta)
            x0 = ratio * theta
            worst = (0.0, None)
            for expiry in (1 / 12, 0.25, 1, 2, 5, 10):
                for tau in (1, 2, 5, 10, 30):
                    e = exact(kappa, sigma, x0, theta, expiry, tau)
                    f = frozen(kappa, sigma, x0, expiry, tau)
                    err = abs(f / e - 1)
                    if err > worst[0]:
                        worst = (err, (expiry, tau))
            print(f"{kappa:6.2f} {ratio:11.2f} {worst[0] * 100:11.2f}% {str(worst[1]):>18}")


if __name__ == "__main__":
    main()
