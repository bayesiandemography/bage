# Under-coverage of effects in simulation studies: diagnosis

Status: step 1 in progress. Work on `dev` (diagnostic scripts only,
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

(To come.)
