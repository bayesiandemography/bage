# Under-coverage of effects in simulation studies: diagnosis

Status: step 1 done; next step to be agreed. Work on `dev` (diagnostic scripts only,
in `dev/coverage/`; no change to the package unless a programming
error is found, in which case the fix is planned separately).

## Problem

In the validation of t-distributed innovations
(`spec/rw-robust.md`, step 9, part 2), `report_sim()` showed
under-coverage of the time effect even in the baseline with normal
innovations, where the estimation model is the data-generating
model:

- Model: `mod_pois(deaths ~ time)`, 30 periods, population 20
  (about 20 deaths per period), `` `(Intercept)` ~ Known(0) ``,
  `time ~ RW(s = 0.1)`, default dispersion. 200 simulated datasets.
- Time effect: 50% intervals cover 0.28, 95% intervals cover 0.72.
- `.fitted` from `augment()`: 0.51 and 0.95 (about nominal).
- Hyper-parameter `sd`: 95% coverage 1.0.

When estimation and simulation models agree, and the posterior is
computed correctly, coverage should be nominal on average over
datasets drawn from the prior.

## Question

Is the under-coverage caused by a programming error (simulation,
log density, or the comparison of truth and estimate), or by
approximation in the estimation method (for instance, of the
posterior for the highest-level variance terms: `sd` of the random
walk and dispersion)?

## How `report_sim()` works (as of 60a72b9)

- `mod_sim` (unfitted) with `n_draw = n_sim`. `components(mod_sim)`
  gives the simulation truth for effects and hyper-parameters;
  `augment(mod_sim)` gives the simulated outcomes and the truth for
  `.fitted` and `.expected`. These are two separate calls.
- For each simulation, `mod_est` is fitted to one column of
  simulated outcomes; `perform_comp()` merges estimates and truth by
  `term`, `component` and `level`, and computes point-estimate error,
  interval coverage and interval length.

## Plan

1. **Look more closely at the baseline (this step).** Scripts in
   `dev/coverage/`.
   a. **Truth consistency.** Check that, for an unfitted model,
      `components()` and `augment()` use the same draws: with the
      intercept known to be 0, `log(.expected)` should equal the
      time effect, draw by draw. If not, the simulated data do not
      come from the effects used as the truth: a programming error.
   b. **Bias.** Mean error of point estimates of the time effect,
      by period. Bias suggests a programming error (mismatched
      truth, ordering of levels, centring); narrow but unbiased
      intervals fit approximation better.
   c. **`.expected`.** Coverage of `.expected`, the quantity that
      corresponds to the time effect (`.fitted` includes cell-level
      dispersion, so its coverage is not comparable).
   d. **Rank histograms** (simulation-based calibration): rank of
      the true value among posterior draws, for the time effect at
      a few periods, `sd`, and dispersion. Uniform if calibrated;
      U-shaped if intervals are too narrow; skewed if biased.
2. **One change at a time** (only if step 1 does not settle the
   question): no dispersion; longer series; more deaths per period;
   normal likelihood. Approximation error should shrink as
   information grows; programming errors usually do not.
3. **Exact posterior with `tmbstan`** (only if needed): NUTS on the
   TMB objective bage builds (`laplace = FALSE`), same simulated
   data. Nominal coverage under MCMC means approximation; under-
   coverage under MCMC means a programming error. Then, if
   approximation, fix hyper-parameters at their true values (TMB
   `map`) to locate it.

Each step's results are recorded here before the next starts.

## Results

### Step 1 (2026-12-03)

Scripts: `dev/coverage/check-truth.R`, `check-report-sim.R`,
`check-nsim1.R`, `check-baseline.R`.

**The under-coverage of the time effect was an error in the
validation script, not in bage.** `report_sim()` simulates truth and
data from seeds stored in the model object (`seed_components`,
`seed_augment`), not from the global random number stream. The
validation script called `set.seed()` and then `report_sim(n_sim = 1)`
200 times on the same model object, so every call used the same
simulated dataset; the "coverage" was coverage for one dataset.
Corrected by calling `set_seeds(mod_sim)` for each simulation, and
`spec/rw-robust.md` (step 9, part 2) updated.

- 1a. Truth consistency: `components()` and `augment()` on the
  unfitted model use the same draws (`log(.expected)` equals the time
  effect to 1e-16, column by column).
- `report_sim()` attaches results to the right rows: fitted and
  unfitted `components()` have the same row order, and the merges in
  `perform_comp()` and `make_report_comp()` agree.
- One call, `report_sim(n_sim = 100)`: time effect 0.49 / 0.94
  (50% / 95%), `sd` 0.49 / 0.84, dispersion 0.47 / 0.92.
- 1b-1d, direct calculation with 200 simulated datasets
  (`check-baseline.R`):
  - time effect 0.52 / 0.96; `.expected` 0.52 / 0.96;
  - bias of the posterior median of the time effect small (mean
    -0.014, against mean absolute error 0.19), slightly larger at
    the last periods (about -0.04);
  - rank histograms (10 bins, 20 expected per bin): uniform for the
    time effect at periods 1, 10, 20, 30, for dispersion, and for
    `.expected`; for `sd`, skewed: 52 25 18 19 14 21 21 11 13 6.
    The true `sd` tends to lie low in the posterior: when the true
    `sd` is small, the posterior puts too much weight on larger
    values (smallest true `sd` 0.0013, smallest posterior median
    0.046).
- Corrected validation (`spec/rw-robust.md`, part 2): 95% coverage of
  `sd` 0.81 with normal innovations, of `scale` 0.71 with t.

**Remaining question.** The effects and `.expected` are calibrated.
The highest-level variance term (`sd` of the random walk) is not:
its intervals are too often above the truth, mainly when the truth is
small. That is consistent with approximation of the posterior for
`sd`, and steps 2 and 3 of the plan can now be aimed at it.

**Side observation (not a bug).** Repeated calls to `report_sim()` on
the same model object simulate the same data. This follows from
storing seeds in the model, which makes results reproducible, but it
is easy to miss; the help for `report_sim()` does not mention it.
