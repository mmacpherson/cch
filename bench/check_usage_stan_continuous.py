#!/usr/bin/env -S uv run --quiet --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["mpmath"]
# ///
"""Independent scalar CP Stan log_prob and gradient fixtures, never a fit.

Input: cch.usage-stan-continuous-test/write-parity-fixtures synthetic JSON.
Compare likelihood-on minus likelihood-off, including gradients, with an
80-digit Bessel/Gamma-Poisson oracle and independent central differences.
No multiblock convolution, hierarchy pooling, forecasting, or adoption claim.
"""

import argparse
import copy
import csv
import json
import math
import subprocess
import tempfile
from pathlib import Path

import mpmath as mp


def on_log_emission(log_lambda, log_beta, amount, censored):
    lam, beta = mp.exp(log_lambda), mp.exp(log_beta)
    y = mp.mpf(amount)
    if censored:
        if not y:
            return mp.mpf(0)
        x = beta * y
        poisson, probability, previous = mp.exp(-lam), mp.mpf(0), mp.mpf(0)
        for n in range(1, 2000):
            poisson *= lam / n
            term = poisson * mp.gammainc(n, x, mp.inf, regularized=True)
            probability += term
            if previous and term < previous and term < mp.mpf("1e-50") * probability:
                return mp.log(probability)
            previous = term
        raise AssertionError("CP survival oracle did not converge")
    if not y:
        return -lam
    z = 2 * mp.sqrt(lam * beta * y)
    return (
        -lam
        - beta * y
        + (log_lambda + log_beta - mp.log(y)) / 2
        + mp.log(mp.besseli(1, z))
    )


def log_likelihood(data, parameters):
    with mp.workdps(80):
        log_c, log_k, logit = (
            mp.mpf(parameters[key])
            for key in ["cp_log_mean_rate", "cp_log_burst_frequency", "cp_logit_on"]
        )
        pi = 1 / (1 + mp.exp(-logit))
        total = mp.mpf(0)
        for group in range(data["G"]):
            log_beta = (
                log_k + mp.log(pi) - log_c - mp.mpf(parameters["cp_log_pace"][group])
            )
            on = mp.mpf(0)
            off_allowed = True
            for i in range(
                data["group_start"][group] - 1,
                data["group_start"][group] - 1 + data["group_len"][group],
            ):
                amount = data["amount"][i]
                on += on_log_emission(
                    log_k + mp.log(data["mass"][i]),
                    log_beta,
                    amount,
                    data["censored"][i],
                )
                off_allowed &= amount == 0
            total += mp.log(pi * mp.exp(on) + (1 - pi if off_allowed else 0))
        return float(total)


def cmdstan_log_prob(model, directory, data, parameters, enabled):
    data_path, params_path = (
        directory / f"data-{enabled}.json",
        directory / "parameters.json",
    )
    output = directory / f"log-prob-{enabled}.csv"
    data_path.write_text(json.dumps(dict(data, likelihood_enabled=enabled)))
    params_path.write_text(json.dumps(parameters))
    result = subprocess.run(
        [
            str(model),
            "log_prob",
            f"constrained_params={params_path}",
            "jacobian=0",
            "data",
            f"file={data_path}",
            "output",
            f"file={output}",
            "sig_figs=18",
        ],
        check=False,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if result.returncode:
        raise RuntimeError(result.stdout + result.stderr)
    rows = list(
        csv.DictReader(
            line
            for line in output.read_text().splitlines()
            if line and not line.startswith("#")
        )
    )
    if len(rows) != 1 or not all(
        math.isfinite(float(value)) for value in rows[0].values()
    ):
        raise AssertionError(f"nonfinite scalar CP log_prob/gradient: {directory.name}")
    return {key: float(value) for key, value in rows[0].items()}


def independent_gradient(data, parameters, key, index=None):
    epsilon = 1e-5
    plus, minus = copy.deepcopy(parameters), copy.deepcopy(parameters)
    if index is None:
        plus[key] += epsilon
        minus[key] -= epsilon
    else:
        plus[key][index] += epsilon
        minus[key][index] -= epsilon
    return (log_likelihood(data, plus) - log_likelihood(data, minus)) / (2 * epsilon)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--fixtures", type=Path, required=True)
    args = parser.parse_args()
    fixtures = json.loads(args.fixtures.read_text())
    results = []
    with tempfile.TemporaryDirectory(prefix="cch-cp-stan-parity-") as scratch:
        for index, fixture in enumerate(fixtures):
            directory = Path(scratch, str(index))
            directory.mkdir()
            data, parameters = fixture["data"], fixture["parameters"]
            before = cmdstan_log_prob(
                args.model.resolve(), directory, data, parameters, 0
            )
            after = cmdstan_log_prob(
                args.model.resolve(), directory, data, parameters, 1
            )
            expected = log_likelihood(data, parameters)
            actual = after["lp__"] - before["lp__"]
            error = abs(actual - expected)
            if error > 2e-8:
                raise AssertionError((fixture["name"], actual, expected, error))
            max_gradient_error = 0.0
            for key in [
                "cp_log_mean_rate",
                "cp_log_burst_frequency",
                "cp_logit_on",
                "cp_log_pace",
            ]:
                indices = range(data["G"]) if key == "cp_log_pace" else [None]
                for item in indices:
                    field = f"g_{key}" + (f".{item + 1}" if item is not None else "")
                    derivative = independent_gradient(data, parameters, key, item)
                    observed = after[field] - before[field]
                    gradient_error = abs(observed - derivative) / (1 + abs(derivative))
                    max_gradient_error = max(max_gradient_error, gradient_error)
                    if gradient_error > 3e-6:
                        raise AssertionError(
                            (
                                fixture["name"],
                                field,
                                observed,
                                derivative,
                                gradient_error,
                            )
                        )
            results.append(
                {
                    "name": fixture["name"],
                    "log_likelihood": actual,
                    "absolute_log_error": error,
                    "max_scaled_gradient_error": max_gradient_error,
                }
            )
    print(
        json.dumps(
            {
                "scalar_mixed_measure_only": True,
                "multiblock_support": False,
                "scientific_adoption": False,
                "fixtures": results,
            },
            indent=2,
        )
    )


if __name__ == "__main__":
    main()
