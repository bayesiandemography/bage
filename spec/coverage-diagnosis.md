# Under-coverage of effects in simulation studies: diagnosis

Status: steps 1 and 3 done (step 2 skipped); question answered.
AR1 with small `s` checked 2026-12-14: same approximation error,
which here also reaches the effects (see the last section).
Investigation paused (2026-12-03): effects of the approximation error
are likely to be application-specific. Follow-up: issue #128
(simulation studies of forecasts). Work on `dev` (diagnostic scripts only,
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

### Step 3 (2026-12-03)

Scripts: `dev/coverage/check-tmbstan.R`, `dev/coverage/rw-pois.stan`.
Step 2 was skipped: after step 1, only `sd` was in question, and
step 3 answers that directly.

**Method.** Same baseline model and 200 datasets simulated from the
prior. Each dataset fitted with bage and with MCMC (NUTS in rstan, 4
chains of 2,000 draws after warm-up).

- The MCMC model is written independently of bage, in Stan, with a
  non-centred random walk.
- NUTS via `tmbstan` on bage's own TMB objective, which is centred,
  was tried first and abandoned: divergent transitions on every
  dataset tried, Rhat above 1.01, effective sample size about 55 for
  `sd`.
- MCMC diagnostics for the Stan model: 162 of 200 datasets had no
  divergent transitions, 27 had 1-4, 11 had 5 or more; one dataset
  had Rhat above 1.01; smallest effective sample size for `sd` 639.
  95% coverage of `sd` is 0.98 on the datasets with no divergences,
  so the divergences do not drive the results.

**Results.** Rank histograms (10 bins, 20 expected per bin) and
coverage:

| quantity | method | rank histogram | 50% | 95% |
|---|---|---|---|---|
| `sd` | bage | 60 17 22 17 19 19 19 14 10 3 | 0.45 | 0.83 |
| `sd` | MCMC | 15 20 24 16 23 20 26 20 23 13 | 0.55 | 0.97 |
| dispersion | bage | 18 19 21 19 22 19 17 21 17 27 | 0.48 | 0.94 |
| dispersion | MCMC | 19 20 23 18 20 17 16 19 25 23 | 0.48 | 0.95 |
| effect, period 1 | bage | 13 17 17 18 23 25 30 19 23 15 | 0.58 | 0.97 |
| effect, period 1 | MCMC | 16 19 21 19 19 30 21 15 22 18 | 0.53 | 0.98 |
| effect, period 15 | bage | 17 21 18 21 19 22 28 22 15 17 | 0.53 | 0.95 |
| effect, period 15 | MCMC | 25 20 20 18 20 24 22 22 14 15 | 0.51 | 0.93 |
| effect, period 30 | bage | 17 19 18 23 12 32 22 23 18 16 | 0.53 | 0.95 |
| effect, period 30 | MCMC | 22 21 23 18 20 20 21 15 24 16 | 0.50 | 0.93 |

Posterior for `sd`, averaged within quarters of the true `sd`:

| true `sd` (mean) | median, bage | median, MCMC | 2.5%, bage | 2.5%, MCMC | 97.5%, bage | 97.5%, MCMC |
|---|---|---|---|---|---|---|
| 0.018 | 0.078 | 0.055 | 0.020 | 0.0028 | 0.30 | 0.18 |
| 0.049 | 0.092 | 0.066 | 0.026 | 0.0043 | 0.34 | 0.21 |
| 0.085 | 0.093 | 0.068 | 0.028 | 0.0053 | 0.33 | 0.20 |
| 0.159 | 0.115 | 0.090 | 0.043 | 0.0135 | 0.34 | 0.23 |

**Answer.** The miscalibration of `sd` is approximation error, not a
programming error.

- MCMC, on the same simulated data, from a model written
  independently of bage, is calibrated for `sd`.
- bage's posterior for `sd` is shifted upwards relative to the exact
  posterior, at every level of the true `sd`. Its lower 2.5% bound
  is 3 to 7 times MCMC's, and its upper 97.5% bound about 1.6 times.
  So the true `sd` falls below bage's interval too often, mainly
  when it is small.
- Dispersion and the effects are calibrated under both methods, and
  bage's ranks for them are close to MCMC's. The error in `sd` does
  not reach the effects in this model.
- The simulation, the log density and `report_sim()`'s comparison are
  consistent with an independent implementation; no programming error
  was found.

### AR1 with small `s` (2026-12-14)

Scripts: `dev/coverage/check-tmbstan-ar1.R`, `dev/coverage/ar1-pois.stan`.

**Problem.** The December 2026 bug sweep found, with `report_sim()`,
that coverage drifts as `s` gets small in an AR1 model.

- Model: `mod_pois(deaths ~ time)`, 50 periods, population 2000,
  `` `(Intercept)` ~ NFix(sd = 0.01) ``, `time ~ AR1(s = s)`,
  dispersion with mean 0.01.
- Rerun on dev with 400 simulations. 50% coverage of the time effect:
  0.69 (`s = 0.01`), 0.57 (`s = 0.05`), 0.53 (`s = 0.3`). 95%
  coverage of the hyper-parameters (coefficient and `sd` together):
  0.86, 0.88, 0.93.

**Method.** As in Step 3: 100 datasets simulated from the prior with
`s = 0.01`, each fitted with bage and with MCMC (NUTS in rstan, 4
chains of 2,000 draws after warm-up), using a Stan model written
independently of bage (non-centred stationary AR1). Three datasets
where MCMC mixed badly (Rhat above 1.01 or effective sample size for
`sd` below 400) are excluded; including them changes no figure by
more than 0.01.

**Results.**

| quantity | method | 50% | 95% |
|---|---|---|---|
| `sd` | bage | 0.43 | 0.81 |
| `sd` | MCMC | 0.49 | 0.97 |
| coefficient | bage | 0.55 | 0.95 |
| coefficient | MCMC | 0.54 | 0.99 |
| effects (all 50 periods) | bage | 0.69 | 0.95 |
| effects (all 50 periods) | MCMC | 0.51 | 0.96 |

Rank histograms (all 100 datasets, 10 bins): `sd`, bage
29 9 12 9 13 7 5 11 3 2, MCMC 10 7 10 11 11 11 12 10 8 10; effects at
periods 1, 25 and 50 pooled, bage 19 17 24 38 49 52 36 30 19 16
(hump-shaped: intervals too wide), MCMC 28 31 36 36 25 21 30 32 31 30.

Posterior for `sd`, averaged within quarters of the true `sd`:

| true `sd` (mean) | median, bage | median, MCMC | 2.5%, bage | 2.5%, MCMC | 97.5%, bage | 97.5%, MCMC |
|---|---|---|---|---|---|---|
| 0.0015 | 0.0094 | 0.0064 | 0.0025 | 0.0003 | 0.037 | 0.021 |
| 0.0049 | 0.0093 | 0.0063 | 0.0024 | 0.0003 | 0.036 | 0.021 |
| 0.0084 | 0.0094 | 0.0063 | 0.0024 | 0.0003 | 0.037 | 0.021 |
| 0.0162 | 0.0111 | 0.0079 | 0.0034 | 0.0006 | 0.038 | 0.023 |

50% coverage of the effects under bage, by quarter of the true `sd`:
0.96, 0.79, 0.58, 0.42.

**Answer.** Approximation error again, not a programming error, and
the same error as with the random walk.

- MCMC is calibrated for `sd`, the coefficient, and the effects.
- bage's posterior for `sd` is shifted upwards, and its lower 2.5%
  bound is about 8 times MCMC's. The posterior for `sd` barely moves
  with the true `sd`: the data say little about it, so the posterior
  is mostly prior, and the normal approximation on the log scale cuts
  off the long left tail that the prior has on that scale.
- Unlike the random walk, the error reaches the effects: with `sd`
  overstated, the effects are allowed to vary too much, so their 50%
  intervals are too wide (0.96 coverage when the true `sd` is in the
  lowest quarter). 95% intervals are about right.
- The coefficient is close to calibrated under bage.

### Grid correction for one hyper-parameter (2026-12-14)

Scripts: `dev/hyper-grid/`.

**Motivation.** Held-back forecasts from the user's covid excess-deaths
models (`../multi-covid-model`) over-cover, increasingly with the
horizon (90% intervals: 90.3% at 1 year, 96.1% at 6). Variance
decompositions in that project show that the time main effect
(`RW2_AR`) accounts for most of the forecast variation, and its RW2
`sd` (`sd_rw`) drives growth with the horizon.

**Method.** `fit_grid_hyper()` evaluates the Laplace marginal posterior
of one hyper-parameter on a grid of 25 values of its log, holding it
fixed with TMB `map` at each value and integrating the other
hyper-parameters with a Laplace approximation. Draws are a mixture of
bage's conditional draws at each grid value, weighted by the marginal.

**Synthetic test** (`check-forecast-rw2.R`): `mod_pois(deaths ~ time)`,
`RW2(s = 0.01, sd_slope = 0.02)`, population 2000, dispersion mean
0.001; 100 datasets of 26 periods simulated from the prior; fit to 20
periods; forecast 6. Five datasets where MCMC mixed badly excluded.

| horizon | 1 | 2 | 3 | 4 | 5 | 6 |
|---|---|---|---|---|---|---|
| 90% width, standard | 0.126 | 0.174 | 0.230 | 0.293 | 0.363 | 0.438 |
| 90% width, grid | 0.123 | 0.167 | 0.218 | 0.276 | 0.338 | 0.407 |
| 90% width, MCMC | 0.124 | 0.168 | 0.219 | 0.276 | 0.339 | 0.406 |
| 90% coverage, standard | 0.92 | 0.93 | 0.93 | 0.94 | 0.93 | 0.95 |
| 90% coverage, grid | 0.86 | 0.89 | 0.89 | 0.88 | 0.91 | 0.91 |
| 90% coverage, MCMC | 0.88 | 0.91 | 0.91 | 0.89 | 0.88 | 0.89 |

The grid correction reproduces MCMC's forecast widths to within 0.001
at every horizon; the standard fit is up to 8% too wide. Rank
histograms for `sd`: standard 14 5 15 11 8 8 10 14 9 1, grid
9 7 8 6 14 13 4 15 13 6, MCMC 8 8 10 7 13 10 10 11 11 7. The grid
took about 1 second (standard fit 0.06 seconds).

**Covid model** (AUS, `strong_strong`, 20-year window from 1960):
the grid marginal for `sd_rw` is close to bage's normal approximation
(2.5%, 50%, 97.5%: standard 0.0031, 0.0064, 0.0142; grid 0.0030,
0.0060, 0.0164). There is no long left tail: the data identify
`sd_rw` well. The correction would slightly widen forecasts, so it
does not explain the over-coverage in this case. 25 fits took 20
minutes, with another job competing for the CPU (about 7 seconds
each otherwise).

**Conclusion so far.** The grid correction works where the
approximation is poor (prior-dominated sds), but in the one covid fit
checked, `sd_rw` is not prior-dominated. The covid over-coverage may
come from other hyper-parameters, or from the model rather than the
approximation.


**Covid model, data simulated from the fitted model**
(`check-covid-sim.R`, `strong_strong`, 20-year window from 1960).
The posterior draws from one fit are treated as true worlds. For
each of 100 draws: Poisson deaths are simulated for the fitted
years, the true deaths for the forecast years are taken from the
matching forecast draw, the model is refitted, and the forecast
yearly totals are compared with the truth. Because the truths are
posterior draws rather than prior draws, calibration is approximate.
There were no failed fits.

| horizon | 1 | 2 | 3 | 4 | 5 | 6 |
|---|---|---|---|---|---|---|
| AUS 50% coverage | 0.45 | 0.46 | 0.47 | 0.47 | 0.45 | 0.47 |
| AUS 90% coverage | 0.87 | 0.88 | 0.88 | 0.89 | 0.86 | 0.92 |
| AUS 90% width, % of truth | 9.2 | 11.0 | 15.8 | 19.8 | 25.1 | 30.4 |
| ISL 50% coverage | 0.50 | 0.46 | 0.49 | 0.46 | 0.45 | 0.43 |
| ISL 90% coverage | 0.89 | 0.92 | 0.90 | 0.85 | 0.85 | 0.84 |
| ISL 90% width, % of truth | 17.9 | 21.9 | 27.1 | 33.6 | 41.6 | 50.6 |

For comparison, here is the real held-back coverage for all windows
and models. AUS 90%: 0.95, 0.94, 1.00, 0.97, 1.00, 1.00; AUS 50%:
0.57–0.77. ISL 90%: 0.94, 0.92, 0.99, 0.99, 1.00, 1.00; ISL 50%:
0.50–0.68.

Both simulations are close to nominal, or slightly under it. Over-
coverage does not appear in either. In Iceland at horizons 4–6, the
truth lies above the 95% quantile 10–13% of the time. True forecast
draws have a heavy upper tail: a few have Poisson means above 1e8.
Refits are narrower than that tail. So bage's approximation does
not cause over-coverage in these models, even in a small country.
The real-data over-coverage comes from the model. Mortality stays
closer to trend than the model allows, which points to the prior
on `sd_rw`.

### Thicker-tailed priors for `sd_rw` (2026-12-15)

Script: `dev/hyper-grid/check-covid-prior.R`. It reweights grid fits
of `sd_rw` (`grid-hyper.R`, argument `log_prior_ratio`) under four
priors with the same median: half-normal (bage's), exponential, and
gamma with shape 3/4 or 1/2. The run was stopped after one window
(ISL, 1960–79), because each window took about 70 minutes. That
window was enough to settle the question:

| prior | `sd_rw` median | 97.5% | 90% width h1 | 90% width h6 |
|---|---|---|---|---|
| standard fit | 0.0096 | 0.023 | 16.3 | 45.4 |
| half-normal, grid | 0.0091 | 0.021 | 16.4 | 45.2 |
| exponential | 0.0091 | 0.026 | 17.1 | 49.3 |
| gamma 3/4 | 0.0091 | 0.026 | 16.4 | 50.5 |
| gamma 1/2 | 0.0113 | 0.026 | 17.6 | 52.6 |

Values near zero are already excluded by the likelihood, so extra
prior weight there does nothing. The thicker upper tails raise
`sd_rw` and widen forecasts, which makes over-coverage worse.

### Priors for the covid time effect (2026-12-15)

Script: `dev/coverage/check-covid-noise.R`. Model `strong_strong`
from `../multi-covid-model`, with 20-year windows starting every
second year and six-year held-back forecasts of yearly total deaths.
The countries are AUS, FRA, ISL and LVA (18 windows each) and GRC
(7 windows, from 1981). The windows overlap, so the forecasts are
strongly correlated and the effective sample is small. There were
no failed fits. Three priors on the time main effect were compared:

- `RW2_AR(s_rw = 0.01)` (project);
- RW2 plus noise, approximated by
  `RW2_AR1(s_rw = 0.01, min = 0, max = 0.001)`;
- `RW2_AR(s_rw = 0.005)`.

| | RW2_AR 0.01 | RW2+noise | RW2_AR 0.005 |
|---|---|---|---|
| 90% coverage, all | 0.905 | 0.903 | 0.886 |
| 90% coverage, AUS FRA ISL | 0.957 | 0.960 | 0.944 |
| 90% coverage, LVA GRC | 0.793 | 0.780 | 0.760 |
| 50% coverage, all | 0.584 | 0.616 | 0.546 |
| 50% coverage, AUS FRA ISL | 0.590 | 0.623 | 0.590 |
| 50% coverage, LVA GRC | 0.573 | 0.600 | 0.453 |
| 90% width at h6, % of truth | 43.5 | 44.0 | 34.1 |

Median `sd_rw` across windows, for RW2_AR 0.01, RW2+noise and
RW2_AR 0.005 in turn:

| | RW2_AR 0.01 | RW2+noise | RW2_AR 0.005 |
|---|---|---|---|
| AUS | 0.0053 | 0.0054 | 0.0041 |
| FRA | 0.0041 | 0.0043 | 0.0031 |
| GRC | 0.0031 | 0.0032 | 0.0028 |
| ISL | 0.0074 | 0.0078 | 0.0050 |
| LVA | 0.0129 | 0.0160 | 0.0059 |

Mean absolute error of the median is almost the same under all
three priors: AUS 3.1%, FRA 3.4%, GRC 2.8%, ISL 4.4–4.9%, LVA
11.1–11.9%.

- RW2+noise is equivalent to RW2_AR. The noise sd matches `sd_ar`,
  and `sd_rw` barely changes.
- `sd_rw` is sensitive to its prior scale. Halving `s_rw` lowers
  the fitted `sd_rw` by 10–30% in stable countries and by 55% in
  Latvia. Twenty years of data identify it only weakly.
- Halving `s_rw` narrows six-year intervals by about a fifth, but
  barely changes coverage in the stable countries. Their truths sit
  near the centre of the intervals. It does lower coverage in LVA
  (50% coverage 0.57 to 0.45).
- Over the 35 countries in the project (`strong_strong`, all
  windows), held-back coverage rises with the horizon. At 90% it is
  0.90, 0.91, 0.94, 0.94, 0.95 and 0.96 for horizons 1 to 6. At 50%
  it is 0.53, 0.54, 0.56, 0.58, 0.61 and 0.63. The five countries
  here include two of the four turbulent ones (Baltics and GRC), so
  their pooled coverage understates the over-coverage.
- Coverage averaged over countries is the right test. Choosing a
  prior for each country would use hindsight. Across countries,
  coverage is right at horizon 1 and too high by horizon 6. So
  forecast intervals widen faster than real errors grow. With the
  model correct, coverage is near nominal (see the section on data
  simulated from the fitted model). That points to the RW2's
  extrapolation of the trend: undamped, its forecast sd grows like
  h^(3/2). A damped trend (`DRW2()`) for the time main effect may
  fit the growth better. User's note: in an earlier comparison,
  `s_rw = 0.05` and `s_rw = 0.01` gave almost the same results.

### `Lin_AR` for the covid time effect (2026-12-15)

Same script (`PRIORS=linar BY=4`). `Lin_AR()` is the φ = 0 end of a
mean-reverting slope: a fixed slope with AR departures. The countries
are AUS, FRA, ISL and LVA (9 windows each) and GRC (4 windows).
`RW2_AR(s_rw = 0.01)` is fitted to the same windows.

| horizon | 1 | 2 | 3 | 4 | 5 | 6 |
|---|---|---|---|---|---|---|
| 90% coverage, Lin_AR | 0.85 | 0.75 | 0.88 | 0.78 | 0.73 | 0.75 |
| 90% coverage, RW2_AR | 0.90 | 0.85 | 0.95 | 0.93 | 0.93 | 0.90 |
| 50% coverage, Lin_AR | 0.30 | 0.40 | 0.43 | 0.35 | 0.33 | 0.43 |
| 50% coverage, RW2_AR | 0.50 | 0.50 | 0.63 | 0.60 | 0.63 | 0.63 |
| 90% width, Lin_AR | 11.4 | 13.6 | 15.3 | 16.3 | 18.1 | 19.6 |
| 90% width, RW2_AR | 12.8 | 16.9 | 22.1 | 27.6 | 34.6 | 42.0 |
| abs error, Lin_AR | 3.3 | 4.3 | 4.5 | 5.7 | 6.5 | 6.9 |
| abs error, RW2_AR | 3.0 | 4.2 | 4.8 | 5.6 | 6.3 | 8.2 |

`Lin_AR` under-covers at every horizon, including horizon 1. Its
widths grow roughly linearly and are less than half of RW2_AR's by
horizon 6. Its errors are about the same. They are biased towards
over-predicting deaths in FRA, GRC and LVA, where improvement sped
up within the windows and one 20-year slope misses it. So RW2_AR is
too wide and `Lin_AR` too narrow. The truth lies between φ = 0 and
φ = 1, and the slope needs to adapt locally, as a mean-reverting
slope would.

### Prototype of a mean-reverting slope (2026-12-16)

Script: `dev/coverage/check-covid-phi.R`. The proposed prior replaces
the RW2 slope α_t = τ_t − τ_{t−1} of `RW2_AR`'s trend with an AR1
around a long-run slope D: α_t − D = φ(α_{t−1} − D) + ε_t. The
prototype does not implement the prior. It works as follows:

1. Fit `RW2_AR`.
2. For each posterior draw of the trend and each fixed φ, draw D and
   the innovation sd from their posterior given that draw (flat
   priors).
3. Forecast the trend.
4. Rescale expected yearly deaths by exp(τ_new − τ_old), which is
   exact because the year main effect is common to all cells in a
   year. Draw Poisson deaths.

The trend was estimated under the RW2 prior, and the other terms are
not refitted. On one window, φ = 1 reproduces the standard forecast.
The run covered all 35 countries, with 20-year windows starting
every fourth year (288 windows), `strong_strong`, and no errors.

| φ | 90% coverage h1–h6 | 50% coverage h1–h6 | 90% width h6 | abs error h6 | pooled 90% | pooled 50% | pooled abs error |
|---|---|---|---|---|---|---|---|
| standard | 0.88–0.95, rising | 0.49–0.58 | 35.2 | 6.5 | 0.922 | 0.536 | 4.32 |
| 0 | 0.87–0.78, falling | 0.46–0.38 | 16.9 | 5.5 | 0.817 | 0.430 | 3.81 |
| 0.5 | 0.87–0.82 | 0.49–0.42 | 19.0 | 5.4 | 0.843 | 0.466 | 3.74 |
| 0.75 | 0.87–0.90, flat | 0.48–0.51, flat | 23.9 | 5.7 | 0.881 | 0.499 | 3.90 |
| 0.9 | 0.88–0.92 | 0.49–0.57 | 30.4 | 6.3 | 0.908 | 0.531 | 4.24 |
| 1 | 0.87–0.93, rising | 0.48–0.56 | 32.2 | 6.6 | 0.911 | 0.528 | 4.35 |

- At φ = 0.75, coverage is about flat across horizons and close to
  nominal at both levels. Six-year intervals are a third narrower
  than the standard ones.
- Lower φ also gives more accurate point forecasts. Mean absolute
  error at h6 is 5.4–5.7% for φ ≤ 0.75 against 6.5% for the standard
  forecast. Reverting to the long-run slope beats extrapolating the
  recent slope.
- In the Baltics and GRC, 90% coverage is 0.83 at φ = 0.75 against
  0.85 for the standard forecast. In the other countries it is 0.89
  against 0.93.
- As φ → 1, D's posterior sd grows like 1/(1 − φ). With flat priors a
  few draws exploded (Poisson means above 1e8 at φ = 0.95). The real
  prior needs a proper prior on D.
- In the real prior, φ is estimated, not fixed. These results suggest
  centring its prior near 0.75. With 20 years of data, φ will be
  weakly identified, so the prior will matter.
