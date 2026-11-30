"""Simulate a calibrated Vasicek short rate, derive CMS fixings per term each business day, measure
their realized normal vol, project to swaption cells with the same kappa, and compare to the closed
form. Also shows what an independent walk per term (today's backfill) produces instead."""
import math
import random

K, SIGMA, THETA, R0 = 0.034, 0.0120, 0.035, 0.04
DT = 1 / 252
TERMS = [1, 2, 5, 10, 20, 30]
YEARS = 30


def b(k, m):
    return (1 - math.exp(-k * m)) / k


def zero_rate(r, m):
    # Vasicek zero rate of maturity m given short rate r (affine form).
    bm = b(K, m)
    a = (THETA - SIGMA ** 2 / (2 * K ** 2)) * (bm - m) - SIGMA ** 2 * bm ** 2 / (4 * K)
    return (-a + bm * r) / m


def damp(k, t):
    return math.sqrt((1 - math.exp(-2 * k * t)) / (2 * k * t))


def main():
    rng = random.Random(7)
    n = YEARS * 252
    r = R0
    path = []
    for _ in range(n):
        r += K * (THETA - r) * DT + SIGMA * math.sqrt(DT) * rng.gauss(0, 1)
        path.append(r)
    print("term  measured_bp  closed_form_bp  walk_bp   (daily-change vol, annualised)")
    measured = {}
    for m in TERMS:
        levels = [zero_rate(x, m) for x in path]
        d = [levels[i] - levels[i - 1] for i in range(1, len(levels))]
        mean = sum(d) / len(d)
        sd = math.sqrt(sum((x - mean) ** 2 for x in d) / (len(d) - 1)) * math.sqrt(252)
        measured[m] = sd
        print(f"{m:>3}Y  {sd * 1e4:11.1f}  {SIGMA * b(K, m) / m * 1e4:14.1f}  {0.0002 * math.sqrt(252) * 1e4:7.1f}")
    print("cell     projected_from_measured_bp  closed_form_bp")
    for e, m in [(1, 1), (5, 5), (10, 10), (10, 30)]:
        print(f"{e:>2}Yx{m:<2}Y  {measured[m] * damp(K, e) * 1e4:26.1f}  {SIGMA * b(K, m) / m * damp(K, e) * 1e4:14.1f}")


if __name__ == "__main__":
    main()
