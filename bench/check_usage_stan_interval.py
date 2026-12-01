#!/usr/bin/env -S uv run --quiet --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["scipy"]
# ///
"""Tiny conditional-pace likelihood check; never starts sampling or optimization.

Generate synthetic fixtures with cch.usage-stan-interval-test/write-parity-fixtures,
compile resources/stan/usage_interval.stan to a scratch directory, then run:
  uv run bench/check_usage_stan_interval.py --model /tmp/model --fixtures /tmp/fixtures.json

For <=5 observed blocks enumerate every block's Bernoulli on/off assignment,
independently convolve counts, and compare with CmdStan log_prob differences
(likelihood enabled minus disabled, identical parameters). This validates the
conditional likelihood and exporter, not continuous-versus-grid marginal parity,
posterior calibration, convergence, or production acceptance.
"""

import argparse
import csv
import itertools
import json
import math
import pathlib
import subprocess
import tempfile

from scipy.special import betainc


def conditional_pace(data, parameters):
    theta = []
    pace = [0.0] * data["B"]
    for cell in range(data["C"]):
        window = data["ctype"][cell] - 1
        th = [
            data["x0"][window][k]
            + parameters["mu"][window][k]
            + parameters["tau"][window][k] * parameters["z_cell"][cell][k]
            for k in range(5)
        ]
        theta.append((math.exp(th[0]), math.exp(th[1]), 1 / (1 + math.exp(-th[2]))))
        spread, half_life = math.exp(th[3]), math.exp(th[4])
        start = data["cell_block_start"][cell] - 1
        for b in range(start, start + data["cell_block_len"][cell]):
            z = parameters["z_pace"][b]
            if b == start:
                pace[b] = spread * z
            else:
                phi = 0.5 ** (data["block_gap"][b] / half_life)
                pace[b] = phi * pace[b - 1] + spread * math.sqrt(1 - phi * phi) * z
    return theta, pace


def branch_probability(data, branch, threshold, censored, on, pace, natural):
    c, kappa, pi = natural
    counts = [1.0] + [0.0] * threshold
    for p in range(data["piece_ptr"][branch] - 1, data["piece_ptr"][branch + 1] - 1):
        b = data["piece_block"][p] - 1
        if not on[b]:
            continue
        # The tiny fixtures deliberately fix the harmonic profile to uniform.
        mass = sum(data["live"][data["hour_ptr"][p] - 1 : data["hour_ptr"][p + 1] - 1])
        shape = kappa * mass
        rate = c / pi * math.exp(pace[b])
        success = rate / (rate + kappa)
        pmf = [math.exp(shape * math.log1p(-success))]
        for k in range(threshold):
            pmf.append(pmf[-1] * success * (shape + k) / (k + 1))
        updated = [0.0] * (threshold + 1)
        for y in range(threshold + 1):
            if censored and y == threshold:
                updated[y] = counts[threshold] + sum(
                    counts[k] * float(betainc(threshold - k, shape, success))
                    for k in range(threshold)
                )
            else:
                updated[y] = sum(counts[k] * pmf[y - k] for k in range(y + 1))
        counts = updated
    return counts[threshold]


def brute_log_likelihood(data, parameters):
    if any(data["g_init"]) or any(parameters["z_profile"]):
        raise ValueError("tiny reference requires a fixed uniform profile")
    if data["B"] > 5:
        raise ValueError("reference intentionally limited to five blocks")
    natural, pace = conditional_pace(data, parameters)
    total = 0.0
    for cell in range(data["C"]):
        start = data["cell_block_start"][cell] - 1
        blocks = range(start, start + data["cell_block_len"][cell])
        pi = natural[cell][2]
        probability = 0.0
        for assignment in itertools.product([False, True], repeat=len(blocks)):
            on = dict(zip(blocks, assignment))
            weight = math.prod(pi if x else 1 - pi for x in assignment)
            for i in range(
                data["cell_obs_start"][cell] - 1,
                data["cell_obs_start"][cell] - 1 + data["cell_obs_len"][cell],
            ):
                constraint = sum(
                    data["branch_weight"][q]
                    * branch_probability(
                        data,
                        q,
                        data["observed_count"][i],
                        data["censored"][i],
                        on,
                        pace,
                        natural[cell],
                    )
                    for q in range(
                        data["branch_ptr"][i] - 1, data["branch_ptr"][i + 1] - 1
                    )
                )
                weight *= constraint
            probability += weight
        total += math.log(probability)
    return total


def rare_mean_log_likelihood(data, parameters):
    """Independent leading NB term when mean < exp(-799).

    Remaining exact/cap series terms are smaller by <exp(-799), so the
    difference is far below double precision without rounding parameters.
    """
    _, pace = conditional_pace(data, parameters)
    window = data["ctype"][0] - 1
    theta = data["x0"][window]
    pi = 1 / (1 + math.exp(-theta[2]))
    mass = sum(data["live"])
    shape = math.exp(theta[1]) * mass
    count = data["observed_count"][0]
    log_mean = theta[0] - math.log(pi) + pace[0] + math.log(mass)
    return (
        math.log(pi)
        + math.lgamma(shape + count)
        - math.lgamma(shape)
        - math.lgamma(count + 1)
        + count * (log_mean - math.log(shape))
    )


def log_prob(model, directory, data, parameters, enabled):
    data_path = directory / f"data-{enabled}.json"
    param_path = directory / "parameters.json"
    output = directory / f"log-prob-{enabled}.csv"
    data_path.write_text(json.dumps(dict(data, likelihood_enabled=enabled)))
    param_path.write_text(json.dumps(parameters))
    process = subprocess.run(
        [
            str(model),
            "log_prob",
            f"constrained_params={param_path}",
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
    if process.returncode:
        raise RuntimeError(process.stdout + process.stderr)
    rows = list(
        csv.DictReader(
            line
            for line in output.read_text().splitlines()
            if line and not line.startswith("#")
        )
    )
    if len(rows) != 1:
        raise AssertionError("expected one log_prob row")
    nonfinite = [
        key for key, value in rows[0].items() if not math.isfinite(float(value))
    ]
    if nonfinite:
        raise AssertionError(
            f"nonfinite log_prob/gradient in {directory.name}, enabled={enabled}: {nonfinite}"
        )
    return float(rows[0]["lp__"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=pathlib.Path, required=True)
    parser.add_argument("--fixtures", type=pathlib.Path, required=True)
    args = parser.parse_args()
    fixtures = json.loads(args.fixtures.read_text())
    results = []
    with tempfile.TemporaryDirectory(prefix="cch-stan-parity-") as scratch:
        for index, fixture in enumerate(fixtures):
            directory = pathlib.Path(scratch, str(index))
            directory.mkdir()
            data, parameters = fixture["data"], fixture["parameters"]
            expected = (
                rare_mean_log_likelihood(data, parameters)
                if fixture.get("log-mean-stress")
                else brute_log_likelihood(data, parameters)
            )
            grid = fixture.get("grid-log-likelihood")
            if grid is not None and abs(expected - grid) > 1e-8:
                raise AssertionError(
                    f"{fixture['name']}: narrow-grid={grid}, reference={expected}"
                )
            actual = log_prob(
                args.model.resolve(), directory, data, parameters, 1
            ) - log_prob(args.model.resolve(), directory, data, parameters, 0)
            error = abs(expected - actual)
            if error > 1e-8:
                raise AssertionError(
                    f"{fixture['name']}: Stan={actual}, reference={expected}"
                )
            result = {
                "name": fixture["name"],
                "log_likelihood": actual,
                "absolute_error": error,
            }
            if grid is not None:
                result["narrow_grid_error"] = abs(actual - grid)
            results.append(result)
    print(json.dumps({"conditional_parity_only": True, "fixtures": results}, indent=2))


if __name__ == "__main__":
    main()
