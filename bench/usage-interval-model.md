# Interval usage model experiments

These namespaces are outside the production classpath. The experimental Stan
resource is separate from `resources/stan/usage_model.stan`; the scheduled fit
and production forecast remain unchanged.

## Observations and models

`cch.usage-intervals` builds observations from raw cumulative readings available
strictly before an origin. It preserves fractional timestamps and raw percentages.
A known increment constrains the total over its whole interval. The filter
integrates possible allocations across latent blocks; time outside observed
intervals advances the latent state without a zero-usage emission. Exact zeros
constrain the entire interval between their readings. Native integer levels allow
only narrow floating-point representation corrections, recorded in diagnostics.

At the quota cap, the observation is a lower bound on demand. Overlapping reset
starts retain their known totals and use an explicit uniform start-time prior,
integrated by quadrature split at profile hours. Orders 3, 5 and 9 are available
for sensitivity checks. Zero-only reset reports remain provisional until positive
evidence identifies their counter; this avoids treating idle-provider moving
reset timestamps as authoritative. Raw data and diagnostic counts remain available.

The native R8 candidate retains the finite pace grid and block on/off process.
`cch.usage-coverage` is the slower integer reference implementation used by its
exact-allocation fixtures. The separate Stan candidate uses continuous AR(1)
pace: conditional emission parity does not imply identical marginal likelihoods
between continuous and finite-grid models.

`cch.usage-interval-cache` keys data-only calculations by immutable source cursor,
strict visible prefix, model/profile/parameter versions and explicit data bounds.
Late corrections and sliding lookbacks invalidate their entries. Old asynchronous
completions stay under their own keys. Cached values must retain their accepted
raw-reading anchor; a thinned or newer live sample cannot be substituted for it.
The owner supplies a cursor that changes for every source mutation. Capacity
bounds the entry count, not the byte size of caller-supplied values.

AGY's cumulative-floor candidate differences floored cumulative levels rather
than independently rounding increments. Its fixed-phase forecast requires the
explicit `:fixed-phase-experimental` option and is provisional. It is not a
full-precision fractional-meter model. `cch.usage-continuous` instead tests a
compound-Poisson process with exponential positive jumps, a true zero atom, and
raw fractional increments. Its burst-frequency parameter has a different meaning
from native R8's NB shape parameter. The atom-aware convolution implementation
is a reference quadrature with explicit numerical limits, not a certified bound
for arbitrary extreme mixtures.

`usage_continuous_scalar.stan` and `cch.usage-stan-continuous` provide a separate
scalar mixed-measure proof with CP-specific priors. Shared on/off state within a
block, raw fractional densities, zero atoms and cap survival are tested together
with gradients. Its groups have independent pace; it is not a multiblock AR(1)
AGY posterior fitter and does not reuse the native count hierarchy.

`cch.usage-interval-profile` is a separate Poisson working model for shared daily
harmonics and cell scales. It fits interval totals without assigning them to an
hour. It requires integer counts and does not supply a fractional cap law or
claim joint R8 maximum likelihood. Initial comparisons hold the legacy profile
identical across arms; the interval-aware profile is a separate candidate.

## Replay and adoption

`cch.usage-coverage-backtest` opens an explicit SQLite snapshot read-only and
rebuilds each origin's observations from its raw prefix. Evaluation endpoints
are terminal native readings. An uncapped final reading before reset is not
treated as the unobserved reset-time outcome. The harness reports endpoint gaps,
lead-time strata, near-reset cohorts, unsupported cases and pilot exclusions.
Refits use a shared daily-floor schedule; profiles use the production timing.
Raw AGY outcomes are retained. Coverage uses only a floating-point ULP boundary
tolerance, without the former percentage-point widening.

Paired aggregates require explicit convergence in every arm. Execution-only
scores, unknown convergence and failed fits remain separately reported. Seeds,
draw counts, measurement policies and fit diagnostics accompany results.
Calendar-week uncertainty is unavailable below the existing minimum week count.
One case, an unconverged fit, or a tiny Stan smoke run cannot justify adoption.

The parent bead's adoption requirement is: "not worse on Claude and better on
AGY/Codex." Seven-day performance is primary; five-hour performance is a
guardrail. Synthetic likelihood agreement establishes numerical correctness,
not forecast improvement or reset calibration.

## Reproducing synthetic checks

Run the bench namespaces with isolated test configuration:

```sh
clj -Sdeps '{:aliases {:interval {:extra-paths ["bench" "bench/test"]}}}' \
  -M:test:interval -e '
(require (quote cch.usage-intervals-test)
         (quote cch.usage-coverage-test)
         (quote cch.usage-coverage-backtest-test)
         (quote cch.usage-interval-inputs-test)
         (quote cch.usage-continuous-test)
         (quote cch.usage-stan-interval-test)
         (quote cch.usage-interval-profile-test)
         (quote cch.usage-stan-continuous-test)
         (quote cch.usage-interval-cache-test)
         (quote cch.usage-continuous-buckets-test)
         (quote cch.usage-continuous-filter-test)
         (quote cch.usage-continuous-prediction-test)
         (quote cch.usage-continuous-product-filter-test))
(let [r (clojure.test/run-tests
          (quote cch.usage-intervals-test)
          (quote cch.usage-coverage-test)
          (quote cch.usage-coverage-backtest-test)
          (quote cch.usage-interval-inputs-test)
          (quote cch.usage-continuous-test)
          (quote cch.usage-stan-interval-test)
          (quote cch.usage-interval-profile-test)
          (quote cch.usage-stan-continuous-test)
          (quote cch.usage-interval-cache-test)
          (quote cch.usage-continuous-buckets-test)
          (quote cch.usage-continuous-filter-test)
          (quote cch.usage-continuous-prediction-test)
          (quote cch.usage-continuous-product-filter-test))]
  (shutdown-agents)
  (System/exit (if (pos? (+ (:fail r) (:error r))) 1 0)))'
```

The test namespaces expose `write-oracle-fixtures` and `write-parity-fixtures`
for the independent Python checks. Compile a copy of the experimental Stan
resource with CmdStan, then run:

```sh
uv run bench/check_usage_continuous.py /tmp/continuous-fixtures.json
uv run bench/check_usage_continuous_moments.py /tmp/continuous-moments.json
uv run bench/check_usage_stan_interval.py \
  --model /tmp/usage_interval --fixtures /tmp/interval-fixtures.json
uv run bench/check_usage_stan_continuous.py \
  --model /tmp/usage_continuous_scalar --fixtures /tmp/continuous-stan-fixtures.json
```

Only synthetic fixtures belong in the repository. Native snapshots, source
inventories, fitted parameters and replay results stay outside it.
