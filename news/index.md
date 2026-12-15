# Changelog

## bage 0.11.0

- Two detailed AI-assisted bug-sweeps were carried out for this
  release - one using Cursor and one using Claude. Most of the interface
  changes and bug fixes below are the result of these sweeps.

### New features

- Priors built on random walks have a new argument, `df`, which gives
  t-distributed innovations. See the help for
  [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
  and the Mathematical Details vignette.

### Changes to priors

- [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md),
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md),
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
  and
  [`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  now guarantee that the AR process is stationary. Previously, each AR
  coefficient had its own prior on (-1, 1), which, when `n_coef` is 2 or
  more, allowed non-stationary values, which was inconsistent with the
  way that marginal variances and initial values were calculated.

### Interface

- Errors and warnings now name the function the user called, such as
  [`set_n_draw()`](https://bayesiandemography.github.io/bage/reference/set_n_draw.md)
  or
  [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md),
  rather than an internal helper such as
  [`check_n()`](https://bayesiandemography.github.io/poputils/reference/check_n.html).
- [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  and
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  now warn when a variable on the right-hand side of the formula, such
  as age or time, has `NA`s.
- Formulas can no longer be used for the `exposure`, `size`, or
  `weights` arguments of
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  and
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md).
  Use the name of a variable in `data`. Passing a formula has been an
  error since version 0.10.6.
- [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  gives a warning when the future periods supplied through `labels` or
  `newdata` are probably not the periods that follow the data.
- [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md),
  and
  [`set_var_age()`](https://bayesiandemography.github.io/bage/reference/set_var_age.md)
  give a warning when the age variable is a character vector whose
  labels, in the order in which they first appear in `data`, are not in
  age order.
- [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
  gives an informative error when a categorical covariate has fewer than
  two categories in the cells that enter the likelihood.
- Messages about numerical problems in
  [`fit()`](https://generics.r-lib.org/reference/fit.html) (Cholesky
  factorization, and posterior means or variances that TMB returns as
  `NA`) have been rewritten. They no longer advise simplifying the model
  or using more informative priors, which often does not help, and
  errors are now reported as coming from
  [`fit()`](https://generics.r-lib.org/reference/fit.html).
- In normal models, rows with a weight of 0 now give `NA` values in
  [`augment()`](https://generics.r-lib.org/reference/augment.html)
  (unfitted models) and
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md),
  without warnings. A weight of 0 means the observation carries no
  information, and such rows are already left out of the likelihood.
  Previously these rows gave `NaN`, with “NAs produced” warnings.
- When the optimizer fails inside
  [`fit()`](https://generics.r-lib.org/reference/fit.html), the error
  now explains what happened, and includes the optimizer’s own message,
  in place of a bare error from
  [`stats::nlminb()`](https://rdrr.io/r/stats/nlminb.html) or
  [`stats::optim()`](https://rdrr.io/r/stats/optim.html), such as
  “NA/NaN gradient evaluation”.
- [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  and
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  now give an error when exposure, size, or weights include infinite
  values, as they already did for the outcome. Previously the model was
  created, and [`fit()`](https://generics.r-lib.org/reference/fit.html)
  failed with “NA/NaN gradient evaluation”.
- Printed models no longer show the message returned by the optimizer,
  which is mostly uninformative. The message is still available through
  computations().
- [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md)
  no longer fail with “too few positive probabilities” for models with
  [`set_confidential_rr3()`](https://bayesiandemography.github.io/bage/reference/set_confidential_rr3.md)
  when, in some draws, the expected count is far from the reported count
  (eg reported counts of 0 with large expected counts).
- [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  with `newdata` now accepts values of numeric covariates that do not
  appear in `data`. Categorical covariates must still use categories
  found in `data`.
- The help for [`fit()`](https://generics.r-lib.org/reference/fit.html)
  now says that, in Poisson and binomial models with dispersion,
  `method = "inner-outer"` understates uncertainty about expected values
  and about the terms returned by
  [`components()`](https://generics.r-lib.org/reference/components.html).

### Bug fixes

- Minor correction to the way that offsets are calculated for SVD
  priors. SSVD objects, eg `HMD`, calculated to use the corrected
  offsets.
- SVD priors with `con = "by"` no longer fail with older versions of
  Matrix, such as 1.5-1, when the term has only one ‘by’ level.
- In a Poisson miscount model with positive dispersion, draws of the
  unobserved true events now condition on the whole observed count,
  rather than just on true counts.
- Bug in calculating likelihood with random rounding to multiples of 3
  (RR3) corrected. The bug only had a noticeable impact on results with
  very small counts and weak priors.
- The help for [`fit()`](https://generics.r-lib.org/reference/fit.html)
  now lists the conjugate gradient optimizer as `"CG"`, the value
  [`fit()`](https://generics.r-lib.org/reference/fit.html) accepts. It
  was listed as `"GC"`.
- The error from
  [`fit()`](https://generics.r-lib.org/reference/fit.html) when the
  outcome variable is not in `data` now lists the variables in `data`.
  Previously the list was empty.
- [`computations()`](https://bayesiandemography.github.io/bage/reference/computations.md)
  now always has a `message` column. Previously the column was missing
  when [`fit()`](https://generics.r-lib.org/reference/fit.html) used
  `optimizer = "BFGS"` or `optimizer = "CG"` and the optimizer reported
  no message.
- `forecast(quiet = TRUE)` no longer shows progress messages.
- [`set_disp()`](https://bayesiandemography.github.io/bage/reference/set_disp.md)
  now gives an error when dispersion is set above 0 in a Poisson model
  with an exposure or noise data model.
- `fit(method = "inner-outer")` now uses `max_jitter`. Previously the
  argument was not passed on.
- [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
  and
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  no longer fail with “no rows to aggregate” when every outcome is
  missing and the model aggregates cells (normal models, and Poisson and
  binomial models with dispersion set to 0).
- [`components()`](https://generics.r-lib.org/reference/components.html),
  [`augment()`](https://generics.r-lib.org/reference/augment.html), and
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  no longer fail with unfitted models that use
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  or
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  without `con = "by"`, or
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md),
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md),
  or
  [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md)
  with `con = "by"`. Unfitted models now label these hyper-parameters in
  the same way as fitted models.
- When a Poisson or binomial outcome is so large that bage uses a
  deterministic approximation to generate it, the generated values are
  now rounded to integers. Previously they could be fractions, which
  gave `NA` values with undercount data models and errors with
  [`set_confidential_rr3()`](https://bayesiandemography.github.io/bage/reference/set_confidential_rr3.md).
- [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html) now
  give estimates when the time variable is a date-time (class `POSIXct`
  or `POSIXlt`). Previously they returned `NA`.
- Rows where a covariate is missing no longer cause errors or misaligned
  results outside
  [`fit()`](https://generics.r-lib.org/reference/fit.html). Previously
  these rows were dropped from the covariate matrix, so
  [`augment()`](https://generics.r-lib.org/reference/augment.html),
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md),
  and
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  failed with “non-conformable arrays” errors, or, with
  `augment(rows = )`, silently matched later rows to the wrong covariate
  values. Rows with missing covariates are still left out of the
  likelihood, and now get `NA` values for `.fitted` and `.expected`.
- With unfitted models,
  [`components()`](https://generics.r-lib.org/reference/components.html)
  for
  [`SVD_Lin()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  priors now reports values of `slope`, `trend`, and `error` that are
  consistent with the SVD coefficients. Previously the SVD coefficients
  were drawn separately.
- [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  attached the results for the hyper-parameters of
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
  and
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)
  priors to the wrong labels, because unfitted models returned the
  hyper-parameters in a different order from fitted models. Unfitted
  models now use the same order as fitted models (`sd_rw`, `coef`,
  `sd_ar`), in
  [`components()`](https://generics.r-lib.org/reference/components.html)
  as well as in
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md).
- [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  with an exposure data model
  ([`set_datamod_exposure()`](https://bayesiandemography.github.io/bage/reference/set_datamod_exposure.md))
  now fits each simulated data set using the simulated observed
  exposure. Previously it used the true exposure as if it were the
  observed exposure, so the model allowed for measurement error that was
  not there, and intervals were too wide.
- [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  with a normal model
  ([`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md))
  now fits each simulated data set on the scale used to simulate it.
  Previously each fit standardized the simulated outcome using its own
  mean and standard deviation, so the priors used in estimation differed
  from the priors used in simulation, and coverage for components was
  far too low.
- [`augment()`](https://generics.r-lib.org/reference/augment.html) with
  a value for `rows` now lines up the parameters of a data model with
  the selected rows. Previously the parameters were taken from the first
  rows of `data`, so results were wrong when parameters varied across
  rows (undercount, overcount, miscount, and noise data models), or
  [`augment()`](https://generics.r-lib.org/reference/augment.html) gave
  an error (binomial undercount, exposure, and models with RR3).
- The levels of `Date`, `POSIXct`, and `POSIXlt` classifying variables,
  such as time, are now sorted by value, like the levels of numeric
  variables. Previously they followed the order in which values first
  appeared in `data`, so, when the rows of `data` were not sorted by
  time, priors such as
  [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
  ran along time in row order. Estimates change for such data.
- [`forecast()`](https://generics.r-lib.org/reference/forecast.html) now
  builds future covariate rows with the mean, standard deviation, and
  treatment coding from the cells that enter the likelihood. Previously
  it recalculated these from the future rows alone. Forecasts with
  covariates change.
- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  now rejects priors other than
  [`NFix()`](https://bayesiandemography.github.io/bage/reference/NFix.md)
  and
  [`Known()`](https://bayesiandemography.github.io/bage/reference/Known.md)
  for the intercept. Previously
  [`N()`](https://bayesiandemography.github.io/bage/reference/N.md) was
  accepted. The Mathematical Details vignette already described this
  restriction.
- Fitting models with
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  priors now uses the model described in the help
  ([\#129](https://github.com/bayesiandemography/bage/issues/129)).
  Estimates change in the following cases:
  - [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
    with `sd > 0`, when `sd` differs from `sd_seas`: the initial value
    of the random walk had standard deviation `sd_seas`, not `sd`;
  - [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
    and
    [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
    with `sd > 0`, `s_seas = 0`, and an interaction: the last season was
    attached to the wrong element of the term;
  - [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
    and
    [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
    with `sd > 0` and `s_seas > 0`: one seasonal effect in the first
    year had the wrong standard deviation;
  - [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
    and
    [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
    with `sd = 0`: seasonal effects in the first year were correlated,
    and all but the first had too much variance.
- Draws of seasonal effects from
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  priors, as used by
  [`generate()`](https://generics.r-lib.org/reference/generate.html),
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md),
  and
  [`components()`](https://generics.r-lib.org/reference/components.html)
  and [`augment()`](https://generics.r-lib.org/reference/augment.html)
  with unfitted models, now follow the model in the help. Previously,
  seasonal effects in the first year were correlated, and, when seasonal
  effects varied over time (`s_seas > 0`), the first season of each
  later year was fixed at 0, and later years did not sum to zero.
- Forecasts of seasonal effects that vary over time
  ([`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  with `s_seas > 0`) now make each year sum to zero, as in the model:
  the last season of each year is minus the sum of the other seasons.
  Previously, every season was forecast as a random walk.
- When fitting models with `RW2_AR(sd = 0)` or `RW2_AR1(sd = 0)`, the
  second value of the trend (the first being fixed at 0) had the
  standard deviation of the innovations, rather than `sd_slope`, the
  change from the second to the third value had standard deviation
  `sd_slope`, and second differences started one step late. Estimates
  change for models with these priors.
- [`print()`](https://rdrr.io/r/base/print.html) showed `NULL` for some
  arguments of
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  priors with `sd = 0`: `s_seas` when `s_seas` was 0, and `sd`
  otherwise.
- Error messages about invalid values for `s_ar` in
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
  and
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)
  referred to `s_rw`, and error messages about invalid values for `sd`
  in
  [`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  referred to `s`.
- Corrected the help for
  [`RW2_Infant()`](https://bayesiandemography.github.io/bage/reference/RW2_Infant.md)
  (a paragraph described a nonexistent `sd` argument, and the range of
  the general term was wrong),
  [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md)
  (range of the general term), and the dynamic SVD priors
  ([`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  was listed as
  [`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  and the
  [`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  equation had beta where it should have had alpha), and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  (the prior for the second value of the random walk left out the first
  value), and corrected errors in the Mathematical Details vignette,
  including the description of forecasts of seasonal effects in
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md).
- Forecasts for terms with AR components
  ([`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md),
  [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md),
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md),
  [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md),
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md),
  [`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  [`SVD_AR1()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md))
  used the marginal standard deviation of the AR process as the standard
  deviation of the innovations. Forecasts now use the innovation
  standard deviation implied by the AR coefficients. This narrows
  prediction intervals for models wwhere absolute values of coefficients
  were near 1.
- Corrected the formula for the prior on AR coefficients in the help for
  [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md),
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md),
  and
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
  and the formula for coefficients with limits `min` and `max` in the
  help for
  [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md),
  [`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md),
  [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md),
  [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md),
  and
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md).
- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  now evaluates the prior in the environment where the formula was
  created. Previously, it evaluated the prior inside
  [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  itself, so variables defined inside functions were not found. Prior
  functions are now found only if bage is attached, or if called as, for
  example,
  [`bage::RW()`](https://bayesiandemography.github.io/bage/reference/RW.md);
  the error message says so.
- Fixed a segfault when fitting models with `AR(con = "by")` or
  `AR1(con = "by")` priors
  ([\#127](https://github.com/bayesiandemography/bage/issues/127)).
- Fixed incorrect indexing and segfaults when fitting interaction terms
  with
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md),
  or
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  priors, including cases with `con = "by"`.
- Corrected reconstruction of trend and AR-error components for
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
  and
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)
  priors with `con = "by"`.
- [`fit()`](https://generics.r-lib.org/reference/fit.html) no longer
  aggregates normal models across rows with identical values for the
  variables in the formula and covariate formula.

### Maintenance

- bage now requires R 4.3.0 or later (previously 4.2.0). R 4.3.0
  introduced the generic that lets rvecs use `%*%`, and bage now uses it
  directly.
- Replaced deprecated
  [`poputils::check_n()`](https://bayesiandemography.github.io/poputils/reference/check_n.html)
  calls with an internal validator. Count arguments now require exact
  whole numbers, avoiding unintended truncation of nearly whole values.

## bage 0.10.11

CRAN release: 2026-10-03

### Bug fixes

- Fixed cell/year alignment when
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html) is
  called with multiple `labels`. Each forecast year now contains every
  observed combination of classification variables once, without
  duplicate or missing cells. This bug affected versions 0.10.9 and
  0.10.10.
- Forecast labels are checked for empty, missing, infinite, and
  duplicated values. Overlap with historical periods is checked after
  label conversion.

### Changes to internal calculations

- `make_linpred_from_components()` now accumulates the linear predictor
  in one matrix, adding each term in blocks of draw columns. This lowers
  peak memory use when
  [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html) are
  applied to large datasets.
- `draw_fitted_given_outcome()` for Poisson and binomial models now
  generates `.fitted` in blocks of draws. This lowers peak memory use
  when [`augment()`](https://generics.r-lib.org/reference/augment.html)
  is applied to large datasets with dispersion.

## bage 0.10.10

CRAN release: 2026-08-21

### Bug fix

- Fixed bug in ’forecast()`, which was failing if`labels\` was a
  character vector and the original time variable was a numeric vector,
  or vice versa. Forecast now tries to retain the original class of the
  time variable, but coerces it to character when necessary to
  accommodate character labels.

## bage 0.10.9

CRAN release: 2026-05-20

### Interface

- Added priors
  [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md)
  and `RW2_AR`(), which combine a RW2 trend and an AR residual: a
  generalization of
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  and
  [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md).
- Stricter testing of `newdata` argument to
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html).
  `newdata` cannot contain values (except for times) not found in
  `data`.
- Change to the behaviour of the
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  function when the `label` argument is used. Previously, if called with
  a `labels` argument,
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  returned values for all possible combinations of non-time-varying
  classification variables. Now, if called with a `labels` argument,
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  returns values for the combinations of non-time-varying classification
  variables that are found in `data`. With the previous behavior,
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  could return values for structural zeros, or other unwanted
  combinations of variables.

### Documentation

- Changed `bage-package` help page to a normal (ie non-internal) page,
  with `bage` as an alias.

### Computation

- In the “noise” data model for the Poisson distribution, which uses a
  Skellam distribution to represent errors, we previously used an exact
  formula for the Skellam density for small means, and a normal
  approximation for large means. However, the exact formula requires the
  use of the IBessel function, and some compilers complain when IBessel
  is used in TMB. We have therefore switched to using a saddlepoint
  approximation for small means, which avoids the use of the IBessel
  function.

## bage 0.10.8

CRAN release: 2026-02-22

### Interface

- Added prior
  [`SVD_Lin()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  in which SVD coefficients evolve according to a
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  prior.
- Changed rule for default for `n_comp` argument of SVD priors.
  Previously `n_comp` was half the number of components of the `ssvd`
  argument (rounded up), giving a value of `3` for the SSVD objects
  implemented in `bage`. It is now simply `3`, with no link to the
  `ssvd` argument.

## bage 0.10.7

### Interface

- Added `rows` argument to
  [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html)
  allowing users to request results for a subset of `data`.
  ([\#106](https://github.com/bayesiandemography/bage/issues/106))
- Removed warning about rules for aggregation changing. The warning was
  introduced in version 0.9.9.
- Removed the default for the `s_seas` argument in
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  priors, which was previous `0`. In practice, the default of `0` was
  not intuivitely obvious, but neither was any other value (eg `1`), so
  it is safest to force the user to specify explicitly.

## bage 0.10.6

### Interface

- Model construction functions
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  and
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  no longer insist that the outcome variable is included in `data`.
  Specifying models where the outcome model is not included in `data` is
  useful when carrying out simulations or when drawing from the prior
  distribution but not the posterior distribution. The outcome variable
  in `data` is now checked when function
  [`fit()`](https://generics.r-lib.org/reference/fit.html) is called.
  ([\#109](https://github.com/bayesiandemography/bage/issues/109))
- In function
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  the expression `exposure = NULL` is now equivalent to `exposure = 1`,
  and `weights = NULL`, or the omission of the `weights` arugment, is
  equivalent to `weights = 1`.
- Using a formula to specify exposure now throws an error, not a
  warning, and the possibility of specifying a formula has been removed
  from help.

### Documentation

- Added ROADMAP.md document.

## bage 0.10.5

### Added ‘damped random walk’ priors

- Added priors
  [`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md),
  [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md)
  implementing damped versions of random walks and second-order random
  walks. In the
  [`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md)
  case, the basic idea is `x[t] = phi * x[t-1] + error[t]`. In the
  [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md)
  case it is `x[t] = x[t-1] + phi * (x[t-1] - x[t-2]) + error[t]`. These
  priors are useful for forecasting.
- Added priors
  [`SVD_DRW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  and
  [`SVD_DRW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md).
  As above, but the random walks are on the coefficients for SVDs.

## bage 0.10.3

### Bug fix

- Fixed bug in “inner-outer” calculation method reported by Daniel
  Timothy (issue
  [\#106](https://github.com/bayesiandemography/bage/issues/106)). The
  calculations were doing an indirect check of whether the user has
  specified an offset, where it would have been better to have done a
  direct check, leading to failure in some edge cases.

## bage 0.10.3

### Articles

- Tidying of package website
- Tidying of description of data model in Mathematical Details article.

## bage 0.10.2

CRAN release: 2025-11-19

### Bug fix

- A test was leaving a file behind in the R_USER_CACHE_DIR. Problem
  fixed.

### vignettes

- Removed numbers from titles, and used pkgdown yaml, rather than
  numbers in front of files, to control the order of articles in the
  website.

## bage 0.10.1

CRAN release: 2025-11-17

### vignettes

- All but the first vignette have been changed to ‘articles’, so that
  they appear on the pkgdown-derived website on GitHub, but are not part
  of the package itself. Rebuilding the vignettes was taking too long,
  and checking times were exceeding CRAN limits.

### datasets

- Fixed bug in `prt_deaths` where deaths and population datasets had not
  merged properly.
- Fixed bug in `usa_deaths`, where the deaths column had class `"ts"`
  rather than `"numeric"`.
- Added a \`datasets’ overview page.

## bage 0.10.0

### Extending facilities for scaled SVD priors

- Added new scaled SVDs `CSA`, `HIMD_R`, `HIMD_P1`, `HIMD_P5`, `WMD_C`,
  `WMD_E`, for use in modeling school attendance, internal migration,
  and marriage. Also added help page for all scaled SVDs.
- Function
  [`ssvd()`](https://bayesiandemography.github.io/bage/reference/ssvd.md),
  for creating scaled SVDs is now exported. (Previously it was an
  internal function.)
- Version information has been added to scaled SVDs. Functions for
  creating SVD-based priors, such as \[SVD()\] and \[SVD_AR()\] now
  include an argument `v` that can be used to specify a version.

### Changes to interface

- [`generate()`](https://generics.r-lib.org/reference/generate.html)
  method for scaled SVDs now use the term `sex` rather than`sexgender`
  in results, for consistency with
  [`components()`](https://generics.r-lib.org/reference/components.html).
- [`generate()`](https://generics.r-lib.org/reference/generate.html) and
  [`components()`](https://generics.r-lib.org/reference/components.html)
  methods for scaled SVDs now default to showing results disaggregated
  by sex/gender. Previously the default was to show results for the
  total population.

## bage 0.9.10

### Changes to internal calculations

- Covariates (as created by
  [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
  now use sparse rather than dense matrices, which has significantly
  speeded up computations, and reduced memory usage, for models with
  categorical covariates.
- Internal calculations for post-processing results from TMB have been
  refactored to speed them up, and reduce memory usage. (More outputs
  are built piece-by-piece rather than in one go.) Some large models now
  run significantly faster, and models that previously could not be
  fitted because of memory limitations now can.

## bage 0.9.9

### Changes to model behavior

- Up to version 0.9.8,
  [`fit()`](https://generics.r-lib.org/reference/fit.html) silently
  aggregated rows with duplicated values for the predictors (ie the
  variables to the right side of the `~` in the model formula. From
  0.9.9 this aggregation only occurs with Poisson models where
  dispersion has been set to 0, or with Normal models. Even in these
  cases, aggregation no longer happens if the model includes a data
  model. In cases where aggregation would previously have occurred,
  [`fit()`](https://generics.r-lib.org/reference/fit.html) warns users
  about the behavior change. Thank you to Salah Merad for pointing out
  that the aggregation was leading to unexpected results.

### Changes to interface

- The `"inner-outer"` fitting method can now be used with models that
  include covariates.
- A function called
  [`dispersion()`](https://bayesiandemography.github.io/bage/reference/dispersion.md)
  has been added, which returns prior or posterior values of the `disp`
  parameters. (Previously the only ways to obtain values of `disp` was
  to use function
  [`components()`](https://generics.r-lib.org/reference/components.html).)

## bage 0.9.8

CRAN release: 2025-10-16

### Changes to internal calculations

- The update of the TMB to version 1.9.18 appears to have changed
  outputs, which caused a test involving replicate data to fail. The
  test has been make more robust, by generating more draws.

### Bug fixes

- Function
  [`unfit()`](https://bayesiandemography.github.io/bage/reference/unfit.md)
  was not previously removing information on the `"inner-outer"` fitting
  method, making it appear that a model had been fit using this method,
  when it had in fact been re-fit using the standard method. This has
  been corrected.

## bage 0.9.7

CRAN release: 2025-10-07

### Changes to internal calculations

- The process for carrying out the Cholesky factorization and then
  drawing from the multivariate normal has been made more robust. When
  carrying out the Cholesky decomposition, small values are added to the
  diagonal at each failure, up to a limit that can be controlled by the
  user. Fallbacks (eg to using dense matrix calculations) have also been
  added to the function for generating multiple draws.

## bage 0.9.6

CRAN release: 2025-10-01

### Data models

- Added data models, also known as measurement error models. The main
  user-visible functions are
  [`set_datamod_exposure()`](https://bayesiandemography.github.io/bage/reference/set_datamod_exposure.md),
  [`set_datamod_miscount()`](https://bayesiandemography.github.io/bage/reference/set_datamod_miscount.md),
  [`set_datamod_noise()`](https://bayesiandemography.github.io/bage/reference/set_datamod_noise.md),
  `set_datamod_over()`, and `set_datamod_under()`. In introduction to
  data models is given in vignette 10.

### Interface

- Extra checking of inputs for model constructor functions, eg checking
  that factors have at least two levels.

### Changes to internal calculations

- Improved efficiency of some C++ code in the TMB template, through
  greater use of call by reference.

## bage 0.9.5

### Interface

- Added method
  [`n_draw()`](https://bayesiandemography.github.io/rvec/reference/n_draw.html)
  for querying the `n_draw` value of a model object.
- Deprecated the use of formulas for specifying exposure, size, or
  weights. Formulas complicate measurement error models and forecasts.
  Formulas will be completely removed in future.
- In
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md),
  changed the default for `condition_on` to `"fitted"` in cases where
  dispersion is zero, since the `"expected"` option is not permitted in
  these cases.
- Extra checking of inputs for model constructor functions, eg checking
  that factors have at least two levels.

### Documentation

- Extended documentation of
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  prior in Mathematical Details vignette, and on online help, to
  describe case where `s = 0`. Also updated description of prior in
  online help to match current implementation.

### Bug fixes

- Fixed bug in RR3, where values for rates were being calculated from
  confidentialized values of the outcome variable, rather than (imputed)
  true values.
- Fixed bug in aggregation of exposure for Poisson where `exposure = 1`,
  and aggregation of weights in normal models where `weights = 1`.

## bage 0.9.4

CRAN release: 2025-07-20

### Interface

- Modified help for
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md),
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md),
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  to clarify prior for dispersion. Added default value (of 1) to
  [`set_disp()`](https://bayesiandemography.github.io/bage/reference/set_disp.md).
  This does not affect behaviour, but is a bit clearer for users.
  ([\#94](https://github.com/bayesiandemography/bage/issues/94))
- In
  [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md),
  added paragraph in online documentation to note that calling
  [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
  on a model that already has covariates deletes the existing
  covariates. Also added a warning message to
  [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md)
  when covariates being overwritten.
  ([\#95](https://github.com/bayesiandemography/bage/issues/95)).
- [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md)
  emits message (not warning) if one or more rates are suspiciously high
  (which is often a sympton of inaccurate exposures.)
  ([\#96](https://github.com/bayesiandemography/bage/issues/96))
- Added a guarded version of
  [`rpois_rvec()`](https://bayesiandemography.github.io/rvec/reference/dpois_rvec.html),
  which sets x\[i\] equal to lambda\[i\] for lambda\[i\] \> 1e8. This
  avoids numeric problems which can lead to valgrind errors. The guarded
  version is called by
  [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  by
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md).
  The user is warned when the threshold of 1e8 is exceeded.

### Bug fix

- Fixed bug in
  [`set_n_draw()`](https://bayesiandemography.github.io/bage/reference/set_n_draw.md),
  which was failing to thin covariate coefficient draws.
  ([\#97](https://github.com/bayesiandemography/bage/issues/97))

## bage 0.9.3

### Interface

- In the online help for
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  and in the Mathematical Details vignette (vignette 2), give a new
  parameterisation of the
  [`mod_norm()`](https://bayesiandemography.github.io/bage/reference/mod_norm.md)
  model, expressed on the original scale, not the transformed scale (and
  closer to the paramterisation used by
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md)
  and
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md).)

### Bug fix

- Modify the `bage_mod_norm` method for
  [`replicate_data()`](https://bayesiandemography.github.io/bage/reference/replicate_data.md)
  so that it returns results on the original scale.
- Modify the `bage_mod_norm` methods for the helper functions for
  [`augment()`](https://generics.r-lib.org/reference/augment.html) so
  that they properly incorporate weights.

## bage 0.9.2

### Interface

- Added `original_scale` argument to
  [`components()`](https://generics.r-lib.org/reference/components.html),
  to be used with normal models. Also added message remining users that,
  with normal models, components were on a log scale
  ([\#88](https://github.com/bayesiandemography/bage/issues/88))
- Added more information on progress.
- Tidied printing of model objects.
- Added new checks for outcome variable: no `NaN` and no `Inf`
  permitted.

### Bug fixes

- Fixed bug introducted when `fit_default()` refactored in 0.9.1. Bug
  meant that when optimizer switched from
  [`nlminb()`](https://rdrr.io/r/stats/nlminb.html) to
  [`optim()`](https://rdrr.io/r/stats/optim.html) on non-convergence,
  [`optim()`](https://rdrr.io/r/stats/optim.html) was not starting from
  old parameter values.

### Documentation

- Added entry for
  [`RW2_Infant()`](https://bayesiandemography.github.io/bage/reference/RW2_Infant.md)
  to priors table. Hat-tip to Luke Morris for noticing that entry was
  missing.
  ([\#87](https://github.com/bayesiandemography/bage/issues/87))

## bage 0.9.1

### Changes to interface

- Added function
  [`set_covariates()`](https://bayesiandemography.github.io/bage/reference/set_covariates.md).
  Models can now include covariates. Covariates are predictors other
  than the cross-classifying dimensions such as age, sex, or time –
  though covariates can be formed from these dimensions.
- Added variables `gdp_pc_2023` and `dens_2020` to dataset `kor_births`.
- Added `prt_deaths` dataset.
- Added
  [`set_seeds()`](https://bayesiandemography.github.io/bage/reference/set_seeds.md)
  function, allowing users to reset random seeds (though this would be
  uncommon in normal use.)

### Changes to documentation

- Added covariates vignette.

### Changes to internal calculations

- More careful handling of `NA`s in offset and predictor variables.

## bage 0.9.0

CRAN release: 2025-01-08

- From 0.9.0 onwards we will use a formal deprecation make any breaking
  changes
- Tweaks to printing of `"bage_mod"` objects
- Started vignette replicating analyses from the book *Bayesian
  Demographic Estimation and Forecasting*

## bage 0.8.6

### Changes to interface

- Added `"multi"` option for `optimizer` argument to
  [`fit()`](https://generics.r-lib.org/reference/fit.html). With
  `"multi"`, the
  [`fit()`](https://generics.r-lib.org/reference/fit.html) function
  first tries [`nlminb()`](https://rdrr.io/r/stats/nlminb.html) and if
  that fails switches to [`optim()`](https://rdrr.io/r/stats/optim.html)
  with method `"BFGS"`.
- Added a warning if the calculations do not converge
- Modified the printout for `"bage_mod"` objects to show the time spent
  by [`TMB::sdreport`](https://rdrr.io/pkg/TMB/man/sdreport.html) rather
  than the time spent by drawing from the multivariate normal (which,
  since **bage** started using **sparseMVN**, is very short).
- Finished vignette 1.
- Added covariates
- Added `gdp_pc_2023` and `dens_2020` variables to `kor_births`

## bage 0.8.5

### Changes to internal calculations

- [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  excludes comparisons of `"hyper"` parameters (eg standard deviations)
  if the simulation model and estimation model use different priors with
  different classes for that term. For instance if the simulation model
  uses a
  [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
  prior for age and the estimation model uses a
  [`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md)
  prior for age, then
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  will not report on the standard deviation parameter for age.
- Added warning to documentation for
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  stating that the interface is still under development.

## bage 0.8.4

### Changes to interface

- Changed `zero_sum` argument to `con` (short for “constraint”).
  `con = "none"` corresponds to `zero_sum = FALSE`, and `con = "by"`
  corresponds to `zero_sum = TRUE`. Additional options will be added in
  future.
- Added `sd` argument to
  [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md),
  [`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md),
  [`SVD_RW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md)
  and
  [`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md).
  The initial value of the random walks are drawn from a `N(0, sd^2)`
  prior. By default `sd` equals `1`, but it can be set to
  0.  
- Loosened restrictions in
  [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md)
  and
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  priors so that the coefficients no longer need to be consistent with
  stationarity. The Stan user guide recommends against building in
  stationarity:
  <https://mc-stan.org/docs/stan-users-guide/time-series.html#autoregressive.section>
  Also, testing for stationarity often causes numerical problems.

## bage 0.8.3

### Changes to internal calculations

- Corrected bug in forecasting of
  [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md)
  and
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  priors.
- Modified prior for coefficients of
  [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md)
  and
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  priors, so that partical autocorrelation function (PACF), rather than
  the AR coefficients themselves, are restricted to (-1, 1). Restricting
  the PACF to (-1,1) ensures stationarity.

## bage 0.8.2

### Changes to interface

- Check to see that model object was created using current version of
  ‘bage’.
- Added `optimizer` argument to
  [`fit()`](https://generics.r-lib.org/reference/fit.html), giving
  choice between three ways of optimizing
- Modifed behaviour of `quiet` argument to
  [`fit()`](https://generics.r-lib.org/reference/fit.html) so that when
  it is `TRUE`, trace output from the optimizer is shown.
- Added `start_oldpar` argument to
  [`fit()`](https://generics.r-lib.org/reference/fit.html), to allow
  calculations to be restarted on a model that has already been fitted.
- Modified printing of `"bage_mod"` object.

## bage 0.8.1

### Changes to interface

- Modified construction of `computations` part of models so that it
  works with models fitted using the “inner-outer” method. Extended the
  [`print()`](https://rdrr.io/r/base/print.html) method for `"bage_mod"`
  so that it shows extra output for models fitted using the
  `"inner-outer"` method.

## bage 0.8.0

### Changes to interface

- Added ‘along’ column to tidy and print methods for `"bage_mod"`
  objects. (Thank you to Andrew Taylor for suggesting this.)
- Allow `s = 0` in
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  priors
- Added `zero_sum` argument to priors with an `along` dimension. When
  `zero_sum` is `TRUE`, values for each combination of a `by` variable
  and the `along` variable are constrained to sum to zero. This can
  allow better identification of higher-level terms in complicated
  models. It can also slow computations, and has virtually no effect on
  estimates of the lowest-level rates, probabilities, and means.
- Removed post-estimation standardization. We now rely on explicit
  constraints instead to give interpretable values for main effects and
  interactions.
- Added
  [`RW2_Infant()`](https://bayesiandemography.github.io/bage/reference/RW2_Infant.md)
  prior for modelling age-patterns of mortality rates.
- The `s_seas` parameter in
  [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  and
  [`RW2_Seas()`](https://bayesiandemography.github.io/bage/reference/RW2_Seas.md)
  now defaults to 0, rather than 1, so that seasonal effects are by
  default fixed over time rather than varying. Using varying seasonal
  effects can greatly increase computation times.
- Moved **rvec** from Imports to Depends, so that it loads when **bage**
  is loaded. Manipulating results from **bage** models without **rvec**
  loaded can lead to strange errors.
- Added information on computations to printout from fitted model
  objects.
- Added function
  [`computations()`](https://bayesiandemography.github.io/bage/reference/computations.md),
  which can be used to extract this information from fitted model
  objects.
- Added `quiet` argument to
  [`fit()`](https://generics.r-lib.org/reference/fit.html). When `quiet`
  is `TRUE` (the default), warnings generated by
  [`nlminb()`](https://rdrr.io/r/stats/nlminb.html) are suppressed.
  (These warnings are virtually always about NAs early in the
  optimization process and are nothing to worry about.)

### Changes to internal calculations

- Removed some unnecessary coercion of sparse matrices to dense matrices
  (which could sometimes cause memory problems)
- Added extra constraints to some priors - eg the first element of
  random walks is now zero. This often (but not always) helps make raw
  estimates of main effects and interactions more interpretable, and can
  speed up computations slightly.
- In the normal model, we now rescale the weights so that they have a
  mean of 1. This allows us to use the same default prior for dispersion
  (an exponential prior with mean 1), regardless of the original
  weights. The rescaling of the weights affects the estimated value for
  dispersion, but does not affect the estimates for any other
  parameters.
- Generation of posterior sample now using fast methods from package
  **sparseMVN** where possible.

## bage 0.7.8

### Datasets

- Added `HFD`, a scaled SVD object holding data from the Human Fertiltiy
  Database
- Changed names of data objects:
  - `deaths` –\> `isl_deaths`
  - `expenditure` –\> `nld_expenditure`
  - `divorces` –\> `nzl_divorces`
  - `injuries` –\> `nzl_injuries`
  - `us_acc_deaths` –\> `usa_deaths`
- Added new data object `kor_births`, births in South Korea

## bage 0.7.7

### Bug fixes

- [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)
  now works on fitted models. Thank you to Ollie Pike for pointing out
  that it previously did not.
- Removed redundant levels from `age` variable in `divorces`.

### Changes to internal calculations

- Removed internal **bage** function
  [`rr3()`](https://bayesiandemography.github.io/poputils/reference/rr3.html).
  Call **poputils** function
  [`rr3()`](https://bayesiandemography.github.io/poputils/reference/rr3.html)
  instead.

## bage 0.7.6

### Changes to interface

- Added `newdata` argument to
  [`forecast()`](https://generics.r-lib.org/reference/forecast.html).
- Added minimum version numbers for **rvec** and **poputils**.

## bage 0.7.5.1

### Bug fixes

- Fixed bug in code for simulating from
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  and
  [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  priors.

## bage 0.7.5

### Changes to interface

- Added arguments `method` and `vars_inner` to
  [`fit()`](https://generics.r-lib.org/reference/fit.html). When
  `method` is `"standard"` (the default)
  [`fit()`](https://generics.r-lib.org/reference/fit.html) uses the
  existing calculation methods. When `method` is `"inner-outer"`,
  [`fit()`](https://generics.r-lib.org/reference/fit.html) uses a new,
  somewhat experimental calculation method that involves fitting an
  inner model using a subset of variables, and then an outer model using
  the remaining variables. With big datasets, `"inner-outer"` can be
  faster, and use less memory, but give very similar results.
- Added information on numbers of parameters, and standard deviations to
  output for print. Thank you to Duncan Elliot for suggesting printing
  numbers of parameters.

### Changes to calculations

- [`fit()`](https://generics.r-lib.org/reference/fit.html) now
  internally aggregates input data before fitting, so that cells with
  the same combinations of predictor variables are combined. This
  increases speed and reduces memory usage.

### Changes to documentation

- Added help for `print.bage_mod`

## bage 0.7.4

CRAN release: 2024-08-28

### Changes to interface

- Function
  [`ssvd()`](https://bayesiandemography.github.io/bage/reference/ssvd.md)
  no longer exported. Will export once package **bssvd** matures.
- **bage** released on to CRAN

## bage 0.7.3

### Changes to data and examples

- Modified example for
  [`augment()`](https://generics.r-lib.org/reference/augment.html) so it
  runs faster
- Reduced size of `divorces` dataset

## bage 0.7.2

### Changes to interface

- Added first data model. New function is
  [`set_datamod_outcome_rr3()`](https://bayesiandemography.github.io/bage/reference/set_datamod_outcome_rr3.md),
  which deals with the case where the outcome variable has been randomly
  rounded to base 3.
- [`augment()`](https://generics.r-lib.org/reference/augment.html) now
  creates a new version of the outcome variable if (i) the outcome
  variable has `NA`s, or (ii) a data model is being applied to the
  outcome variable. The name of the new variable is created by added a
  `.` to the start of the name of the outcome variable.
- A help page summarising available data models

## bage 0.7.1

### Changes to interface

- There are now three choices for the `standardization` argument:
  `"terms"`, `"anova"`, and `"none"`. With `"terms"`, all effects, plus
  assoicated SVD coefficients, and trend, cyclical, and seasonal terms,
  are centered independently. With `"anova"`, the type of
  standardization descibed in Section 15.6 of Gelman et al (2014)
  Bayesian Data Analysis, is applied to the effects.

## bage 0.7.0

### Changes to calculations

- Further simplification of standardization, but likely in future to
  split into two types of standardization: one that gives an ANOVA-style
  decomposition of effects, and one that helps with understanding the
  dynamics of each term.

### Changes to infrastructure

- Added Makevars file.

### Changes to documentation

- Stopped referring to second-order walks as equivalent to random walks
  with drift. (A second-order random walk differs from a random walk in
  that the implied drift term in a second-order random walk can vary
  over time.)

## bage 0.6.3

### Changes to calculations

- Changed standardization of forecasts so that forecasts are
  standardized along the ‘along’ dimension by choosing the values that
  makes them consistent with time trends in the estimation period, and
  then standardizing within each value of the along dimensions.

## bage 0.6.2

### Changes to interface

- Removed `SVDS()`, `SVDS_AR()`, `SVDS_AR1()`, `SVDS_RW()`, and
  `SVDS_RW2()` priors. Added `indep` argument to corresponding `SVD`
  priors. `SVD` priors now choose between ‘total’, ‘independent’ and
  ‘joint’ models based on (1) the value of `indep` argument, (2) the
  value of `var_sexgender` and the name of the term.

### Changes to data

- Object `HMD` now contains 5 components, rather than 10.

## bage 0.6.1

### Changes to calculations

- Fixed problems with standardization of forecast
- Added an intercept term to
  [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  and `LinAR()` priors

## bage 0.6.0

### Issues

- Standardization of forecasts not working correctly.

### Changes to interface

- Added priors
  [`SVD_AR()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  `SVDS_AR()`,
  [`SVD_AR1()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  `SVDS_AR1()`,
  [`SVD_RW()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  `SVDS_RW()`,
  [`SVD_RW2()`](https://bayesiandemography.github.io/bage/reference/SVD_AR.md),
  `SVDS_RW2()`

### Internal calculations

- Changed values that are stored in object: removed `draws_linpred`,
  added `draws_effectfree`, `draws_spline`, and `draws_svd`.
  Modified/added downstream functions.
- Calculation of ‘along_by’ and ‘agesex’ matrices pushed downwards into
  lower-level functions.

## bage 0.5.1

### Changes to interface

- Moved HMD code to package **bssvd**.

## bage 0.5.0

### Changes to interface

- Combined interaction (eg ELin) and main effect (eg Lin) versions of
  priors
- Removed function `compose_time()`
- Added priors RWSeas and RW2Seas
- Improved
  [`report_sim()`](https://bayesiandemography.github.io/bage/reference/report_sim.md)

## bage 0.4.2

### Changes to interface

- Tidying of online help (not yet complete).

## bage 0.4.1

### New functions

- Added ‘bage_ssvd’ method for
  [`components()`](https://generics.r-lib.org/reference/components.html).

### Changes to interface

- [`augment()`](https://generics.r-lib.org/reference/augment.html)
  method for `bage_mod` objects now calculated value for `.fitted` in
  cases where the outcome or exposure/size is NA, rather than setting
  the value of `.fitted` to `NA`.

### Internal calculations

- Standardization of effects only done if
  [`components()`](https://generics.r-lib.org/reference/components.html)
  is called.
  [`augment()`](https://generics.r-lib.org/reference/augment.html) uses
  the linear predictor (which does not need standardization.)
- Internally, draws for the linear predictor, the hyper-parameters and
  (if included in model) `disp` are stored, rather than the full
  standardized components.
- Standardization algorithm repeats up to 100 times, or until all
  residuals are less than 0.0001.
- With the new configuration, calculations for large matrices that
  previously failed with error message “Internal error: Final residual
  not 0” are now running.

### Simulations

- When drawing from the prior, the intercept is always set to 0. Terms
  with SVD or Known priors are not touched. All other terms are
  centered.

## bage 0.4.0

### Changes to back-end for SVD priors

- Move most functions for creating ‘bage_ssvd’ objects to package
  ‘bssvd’.
- Allowed number of components of a ‘bage_ssvd’ object to differ from
  10. 

### Bug fixes

- Corrected error in calculation of logit in `ssvd_comp()`.

## bage 0.3.2

### New functions

- [`forecast.bage_mod()`](https://bayesiandemography.github.io/bage/reference/forecast.bage_mod.md)
  Forecasting. Interface not yet finalised.

### Bug fixes

- Corrected error in C++ template for Lin and ELin priors (due to use of
  integer arithmetic.)

## bage 0.2.2

### New functions

- [`generate.bage_ssvd()`](https://bayesiandemography.github.io/bage/reference/generate.bage_ssvd.md)
  Generate random age-sex profiles from SVD.

### Bug fixes

- Internal function `draw_vals_effect_mod()` was malfunctioning on
  models that contained SVD priors.
