#!/usr/bin/env -S uv run --quiet --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["mpmath", "scipy"]
# ///
"""Independent positive-interval/first-moment proof, no fitting.

Intervals use high-precision Bessel-density integrals. First moments use
an independent noncentral-chi-square identity with df=4, and scaled positive
Bessel-tail integration when the SciPy probability is below double range.
"""

import argparse
import json
import math
from pathlib import Path

import mpmath as mp
from scipy.stats import ncx2


def log_density(lam, beta, y):
    if not y:
        return mp.log(lam * beta) - lam
    return (
        -lam
        - beta * y
        + mp.log(lam * beta / y) / 2
        + mp.log(mp.besseli(1, 2 * mp.sqrt(lam * beta * y)))
    )


def interval_log_integral(lam, beta, lo, hi, moment):
    with mp.workdps(70):
        lam, beta, lo, hi = map(mp.mpf, [lam, beta, lo, hi])
        shift = log_density(lam, beta, (lo + hi) / 2)
        if moment:
            shift += mp.log((lo + hi) / 2)

        def function(y):
            if moment and not y:
                return mp.mpf(0)
            return mp.exp(
                log_density(lam, beta, y) + (mp.log(y) if moment else 0) - shift
            )

        mean, sd = lam / beta, mp.sqrt(2 * lam) / beta
        points = sorted(
            set(
                [lo, hi]
                + [
                    mean + k * sd
                    for k in [-8, -4, -2, -1, 0, 1, 2, 4, 8]
                    if lo < mean + k * sd < hi
                ]
            )
        )
        return float(shift + mp.log(mp.quad(function, points)))


def log_moment(lam, beta, y, tail):
    value = (ncx2.logsf if tail else ncx2.logcdf)(2 * beta * y, 4, 2 * lam)
    if math.isfinite(value):
        return math.log(lam / beta) + float(value)
    if not tail:
        return interval_log_integral(lam, beta, 0, y, True)
    with mp.workdps(70):
        lam, beta, y = map(mp.mpf, [lam, beta, y])
        shift = mp.log(y) + log_density(lam, beta, y)

        def integrand(z):
            t = y + z / beta
            return mp.exp(mp.log(t) + log_density(lam, beta, t) - shift) / beta

        # Sub-double survival is far above the mean, so the positive
        # integrand decays from its lower endpoint on the beta*y scale.
        return float(shift + mp.log(mp.quad(integrand, [0, 1, 4, 16, 64, mp.inf])))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixtures", type=Path)
    args = parser.parse_args()
    cases = json.loads(args.fixtures.read_text())
    maximum = 0.0
    for case in cases:
        lam, beta, lo, hi = (case[key] for key in ["lambda", "beta", "lo", "hi"])
        expected = {
            "log-interval": interval_log_integral(lam, beta, lo, hi, False),
            "log-interval-moment": interval_log_integral(lam, beta, lo, hi, True),
            "log-truncated-moment": log_moment(lam, beta, hi, False),
            "log-tail-moment": log_moment(lam, beta, hi, True),
        }
        for field, value in expected.items():
            error = abs(case[field] - value)
            maximum = max(maximum, error)
            if error > 2e-7:
                raise AssertionError((case, field, value, error))
    print(
        json.dumps(
            {
                "cases": len(cases),
                "max_log_error": maximum,
                "scientific_adoption": False,
            },
            indent=2,
        )
    )


if __name__ == "__main__":
    main()
