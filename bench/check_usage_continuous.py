#!/usr/bin/env -S uv run --quiet --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["scipy", "mpmath"]
# ///
"""Independent analytic oracle for experimental continuous-jump emissions.

Input is synthetic JSON from cch.usage-continuous-test/write-oracle-fixtures.
No fitting or sampling is performed here. Single-piece tails use the distinct
noncentral-chi-square identity; arbitrary-precision Gamma-Poisson mixtures cover
values below SciPy's double range. Unequal-rate convolution uses SciPy quad.
"""

import argparse
import json
import math
from pathlib import Path

import mpmath as mp
from scipy.integrate import quad
from scipy.special import ive
from scipy.stats import ncx2


def log_density(lam, beta, y):
    if not lam:
        return -math.inf
    if not y:
        return math.log(lam * beta) - lam
    z = 2 * math.sqrt(lam * beta * y)
    return -lam - beta * y + 0.5 * math.log(lam * beta / y) + z + math.log(ive(1, z))


def high_precision_log_probability(lam, beta, y, tail):
    with mp.workdps(70):
        lam, x = mp.mpf(lam), mp.mpf(beta) * mp.mpf(y)
        probability = mp.mpf(0) if tail else mp.exp(-lam)
        poisson = mp.exp(-lam)
        previous = mp.mpf(0)
        for n in range(1, 2000):
            poisson *= lam / n
            gamma = (
                mp.gammainc(n, x, mp.inf, regularized=True)
                if tail
                else mp.gammainc(n, 0, x, regularized=True)
            )
            term = poisson * gamma
            probability += term
            if previous and term < previous and term < mp.mpf("1e-50") * probability:
                return float(mp.log(probability))
            previous = term
        raise AssertionError("arbitrary-precision oracle did not converge")


def log_probability(lam, beta, y, tail):
    if not y:
        return math.log(-math.expm1(-lam)) if tail else -lam
    # If N~Pois(lam), M~Pois(beta*y), P(Y>y)=P(N>M).
    # This equals CDF_{noncentral chi²(df=2,nc=2*beta*y)}(2*lam).
    value = (ncx2.logcdf if tail else ncx2.logsf)(2 * lam, 2, 2 * beta * y)
    if math.isfinite(value):
        return float(value)
    return high_precision_log_probability(lam, beta, y, tail)


def probability(lam, beta, y, tail):
    """Double probabilities for quadrature; sub-double tails contribute zero.

    Standalone log-tail fixtures still use the high-precision oracle above.
    """
    if not y:
        return -math.expm1(-lam) if tail else math.exp(-lam)
    value = (ncx2.cdf if tail else ncx2.sf)(2 * lam, 2, 2 * beta * y)
    if not math.isfinite(value):
        raise AssertionError("nonfinite independent probability oracle")
    return float(value)


def convolution_oracle(pieces, y):
    (la, ba), (lb, bb) = pieces
    atom_a, atom_b = math.exp(-la), math.exp(-lb)
    density_a = lambda x: math.exp(log_density(la, ba, x))
    density_b = lambda x: math.exp(log_density(lb, bb, x))
    tail_b = lambda x: probability(lb, bb, x, True)
    cdf_b = lambda x: probability(lb, bb, x, False)

    # Scale error control by an independent rough magnitude so rare tails
    # are still compared relatively instead of using quad's default atol.
    def integrate(function):
        # Seed the independent adaptive oracle at narrow component scales.
        # Without these points both routines can miss a peak entirely.
        knots = []
        for lam, beta, reflect in [(la, ba, False), (lb, bb, True)]:
            mean, sd = lam / beta, math.sqrt(2 * lam) / beta
            candidates = [mean + k * sd for k in [-8, -4, -2, -1, 0, 1, 2, 4, 8]]
            candidates += [k / beta for k in [0.25, 0.5, 1, 2, 4, 8, 16]]
            knots += [(y - point if reflect else point) for point in candidates]
        knots = sorted({point for point in knots if 0 < point < y})
        probes = knots + [y * i / 16 for i in range(17)]
        scale = max(function(x) for x in probes)
        if not scale:
            raise AssertionError("independent quadrature has no positive scale")
        return (
            scale
            * quad(
                lambda x: function(x) / scale,
                0,
                y,
                points=knots,
                epsabs=1e-11,
                epsrel=1e-11,
                limit=500,
            )[0]
        )

    density = (
        atom_a * density_b(y)
        + atom_b * density_a(y)
        + integrate(lambda x: density_a(x) * density_b(y - x))
    )
    tail = (
        probability(la, ba, y, True)
        + atom_a * tail_b(y)
        + integrate(lambda x: density_a(x) * tail_b(y - x))
    )
    cdf = atom_a * cdf_b(y) + integrate(lambda x: density_a(x) * cdf_b(y - x))
    return {
        "log-density": math.log(density),
        "log-tail": math.log(tail),
        "log-cdf": math.log(cdf),
        "log-atom": -la - lb,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("fixtures", type=Path)
    args = parser.parse_args()
    data = json.loads(args.fixtures.read_text())
    max_error = 0.0
    for case in data["single"]:
        lam, beta, y = case["lambda"], case["beta"], case["y"]
        expected = {
            "log-density": log_density(lam, beta, y),
            "log-tail": log_probability(lam, beta, y, True),
            "log-cdf": log_probability(lam, beta, y, False),
        }
        for field, value in expected.items():
            error = abs(case[field] - value)
            max_error = max(max_error, error)
            if error > 2e-8:
                raise AssertionError((case, field, value, error))
    convolution_error = 0.0
    for case in data["convolution"]:
        expected = convolution_oracle(case["pieces"], case["y"])
        for field, value in expected.items():
            error = abs(case[field] - value)
            convolution_error = max(convolution_error, error)
            if error > 2e-7:
                raise AssertionError((case, field, value, error))
    print(
        json.dumps(
            {
                "single_cases": len(data["single"]),
                "max_log_error": max_error,
                "convolution_cases": len(data["convolution"]),
                "max_convolution_log_error": convolution_error,
                "scientific_adoption": False,
            },
            indent=2,
        )
    )


if __name__ == "__main__":
    main()
