import numpy as np
rng = np.random.default_rng(11)
k = np.linspace(-8, 8, 4001)
def w(theta, rho, psi):
    phi = psi / theta
    return 0.5 * theta * (1 + rho * phi * k + np.sqrt((phi * k + rho) ** 2 + 1 - rho * rho))
counts = {"both": [0, 0], "phi only": [0, 0], "rho only": [0, 0]}
for _ in range(150000):
    t1 = rng.uniform(1e-4, 0.5); t2 = t1 * rng.uniform(1.0, 3.0)
    r1, r2 = rng.uniform(-0.99, 0.99, 2)
    p1 = rng.uniform(1e-3, 1.0) * min(4 / (1 + abs(r1)), np.sqrt(4 * t1 / (1 + abs(r1))))
    p2 = p1 * rng.uniform(0.8, 1.2 * t2 / t1)
    rho_ok = abs(r2 * p2 - r1 * p1) <= p2 - p1
    phi_ok = p2 / t2 <= p1 / t1
    cross = (w(t2, r2, p2) - w(t1, r1, p1)).min() < -1e-12
    for name, ok in (("both", rho_ok and phi_ok), ("phi only", phi_ok and not rho_ok), ("rho only", rho_ok and not phi_ok)):
        if ok:
            counts[name][0] += 1; counts[name][1] += cross
for n, (a, c) in counts.items():
    print(f"{n:9s} accepted {a:6d} crossed {c}")
