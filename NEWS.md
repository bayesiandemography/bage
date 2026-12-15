# bage 0.10.11.9000

## New features

* Priors built on random walks have a new argument, `df`, which
  gives t-distributed innovations. The priors are `RW()`, `RW2()`,
  `DRW()`, `DRW2()`, `RW_Seas()`, `RW2_Seas()`, `RW2_AR()`,
  `RW2_AR1()`, `RW2_Infant()`, `SVD_RW()`, `SVD_RW2()`, `SVD_DRW()`,
  and `SVD_DRW2()`. With t-distributed innovations, a series can
  have occasional large jumps, such as those caused by wars,
  pandemics, or changes in definitions, without the rest of the
  series becoming less smooth. The default, `df = NULL`, gives
  normal innovations, as in previous versions. Values between 3 and
  7 suit series with occasional jumps, and `df = 1` gives a Cauchy
  distribution. Only the innovations in the random walk change:
  initial values, seasonal effects, and AR components keep normal
  distributions. Simulations and forecasts also use t-distributed
  innovations. When `df` is supplied, the parameter controlling the
  size of innovations is a scale rather than a standard deviation,
  and `components()` labels it `"scale"` rather than `"sd"`
  (`"scale_rw"` rather than `"sd_rw"` with `RW2_AR()` and
  `RW2_AR1()`). See the help for `RW()` and the Mathematical Details
  vignette.

## Changes to priors

* SVD priors use the offset for the components they keep.
  With `n_comp` components, `SVD()`, `SVD_AR()`, `SVD_AR1()`,
  `SVD_Lin()`, `SVD_RW()`, `SVD_RW2()`, `SVD_DRW()`, and
  `SVD_DRW2()` use element `n_comp` of the offset list in
  the scaled SVD. That element is calculated from the first
  `n_comp` components. The shipped scaled SVDs have been
  rebuilt on this definition, and rates and probabilities
  are trimmed to the most extreme observed interior values
  before the decomposition. Age profiles from these priors
  change. See the help for `SVD()` and the Mathematical
  Details vignette.
* `DRW()` and `DRW2()` now require `-1 < min < max < 1`. Previously
  `min` and `max` could equal `-1` and `1`.
* `AR()`, `Lin_AR()`, `RW2_AR()`, and `SVD_AR()` now guarantee that
  the AR process is stationary. Previously, each AR coefficient had
  its own prior on (-1, 1), which, when `n_coef` is 2 or more, allowed
  non-stationary values, even though the model assumes stationarity.
  The AR coefficients are now derived from partial autocorrelations,
  and `shape1` and `shape2` specify the prior for the partial
  autocorrelations. Estimates change for models where `n_coef` is 2
  or more. `AR1()`, `Lin_AR1()`, `RW2_AR1()`, `SVD_AR1()`, and priors
  where `n_coef` is 1, are unchanged. `components()` still reports
  AR coefficients.
* Draws from AR priors, as used by `generate()`, and by
  `components()` and `augment()` with unfitted models, now come
  exactly from the stationary distribution. Previously, the scale
  of the series was set approximately, from a pilot simulation, and
  non-stationary coefficients were rejected.

## Interface

* Errors and warnings now name the function the user called, such
  as `set_n_draw()` or `RW()`, rather than an internal helper such
  as `check_n()`. Internal errors now say that they are internal
  errors, and where to report them.
* `mod_pois()`, `mod_binom()`, and `mod_norm()` now warn when a
  variable on the right-hand side of the formula, such as age or
  time, has `NA`s. Rows with these `NA`s are left out of the model,
  as before, but an `NA` in such a variable is often a mistake in
  the data.
* Formulas can no longer be used for the `exposure`, `size`, or
  `weights` arguments of `mod_pois()`, `mod_binom()`, and
  `mod_norm()`. Use the name of a variable in `data`. Passing a
  formula has been an error since version 0.10.6.
* `forecast()` gives a warning when the future periods supplied
  through `labels` or `newdata` are probably not the periods that
  follow the data, for instance when labels are out of order, have
  gaps, or do not start one period after the last period in the
  data. `forecast()` treats the first label as one period ahead,
  the second as two periods ahead, and so on, whatever the values
  of the labels. The help for `labels` and `newdata` now says so.
* `mod_pois()`, `mod_binom()`, `mod_norm()`, and `set_var_age()`
  give a warning when the age variable is a character vector whose
  labels, in the order in which they first appear in `data`, are
  not in age order, for instance after the rows of `data` have been
  sorted alphabetically. The levels of a character variable follow
  that order, so priors such as `RW()` would treat age groups that
  are not adjacent as neighbours. A new section in the help for
  `mod_pois()` describes how levels are ordered.
* `set_covariates()` gives an informative error when a categorical
  covariate has fewer than two categories in the cells that enter
  the likelihood. Previously the error came from `contrasts()`.
  A logical covariate that is always `TRUE` or always `FALSE` in
  those cells is now an error. Previously it gave a column of
  zeros or a column identical to the intercept.

## Bug fixes

* SVD priors with `con = "by"` no longer fail with older versions
  of Matrix, such as 1.5-1, when the term has only one 'by' level.
  Previously, building an empty internal sparse matrix gave the
  error "assignment of an object of class "numeric" is not valid
  for @'Dim'".
* In a Poisson miscount model with positive dispersion, draws of
  the unobserved true events now condition on the whole observed
  count. Previously those draws treated the recorded true events
  as the only observation, so the spurious count did not update
  the rate. The likelihood for the observed count was already
  correct. Draws of the true count change when dispersion is
  positive; draws with dispersion 0 are unchanged.
* The RR3 likelihood is now the weighted sum of the five possible
  original counts. Previously, when the confidentialized count was
  3 or more, the contribution from the count two below was added
  to the log-likelihood instead of being included in the sum.
  Estimates change for a Poisson model with dispersion and RR3,
  including undercount, overcount, and miscount; for a Poisson
  model with an exposure data model and RR3; and for a binomial
  undercount model with RR3. A Poisson model with dispersion 0 and
  no exposure data model, a binomial model with no undercount data
  model, and a Poisson noise model were already using the weighted
  sum.
* Messages about numerical problems in `fit()` (Cholesky
  factorization, and posterior means or variances that TMB returns
  as `NA`) have been rewritten. They no longer advise simplifying
  the model or using more informative priors, which often does not
  help, and errors are now reported as coming from `fit()`.
* The help for `fit()` now lists the conjugate gradient optimizer
  as `"CG"`, the value `fit()` accepts. It was listed as `"GC"`.
* The error from `fit()` when the outcome variable is not in `data`
  now lists the variables in `data`. Previously the list was empty.
* In normal models, rows with a weight of 0 now give `NA` values in
  `augment()` (unfitted models) and `replicate_data()`, without
  warnings. A weight of 0 means the observation carries no
  information, and such rows are already left out of the likelihood.
  Previously these rows gave `NaN`, with "NAs produced" warnings.
* When the optimizer fails inside `fit()`, the error now explains
  what happened, and includes the optimizer's own message, in place
  of a bare error from `stats::nlminb()` or `stats::optim()`, such as
  "NA/NaN gradient evaluation".
* `computations()` now always has a `message` column. Previously
  the column was missing when `fit()` used `optimizer = "BFGS"` or
  `optimizer = "CG"` and the optimizer reported no message.
* `forecast(quiet = TRUE)` no longer shows progress messages.
* `augment()` and `replicate_data()` no longer fail with "too few
  positive probabilities" for models with `set_confidential_rr3()`
  when, in some draws, the expected count is far from the reported
  count (eg reported counts of 0 with large expected counts). The
  probabilities of all possible true values underflowed to 0. The
  value nearest the expected count is now used, which is the limit
  of the exact calculation.
* `mod_pois()`, `mod_binom()`, and `mod_norm()` now give an error when
  exposure, size, or weights include infinite values, as they already
  did for the outcome. Previously the model was created, and `fit()`
  failed with "NA/NaN gradient evaluation".
* `set_disp()` now gives an error when dispersion is set above 0 in a
  Poisson model with an exposure or noise data model. Previously the
  setting was accepted, and `fit()` failed with an internal error.
  The data model functions already set dispersion to 0 in these
  models; the problem arose when `set_disp()` was called afterwards.
* `fit(method = "inner-outer")` now uses `max_jitter`. Previously the
  argument was not passed on, so a fit that needed jitter to factorize
  the precision matrix failed with an error about a missing argument.
* `set_covariates()` and `report_sim()` no longer fail with "no rows
  to aggregate" when every outcome is missing and the model
  aggregates cells (normal models, and Poisson and binomial models
  with dispersion set to 0).
* `forecast()` with `newdata` now accepts values of numeric
  covariates that do not appear in `data`. Previously it raised an
  error unless every future value of a numeric covariate had
  already occurred in `data`. Categorical covariates must still use
  categories found in `data`. Rows of `newdata` with missing
  covariate values give `NA` forecasts.
* `components()`, `augment()`, and `report_sim()` no longer fail
  with unfitted models that use `RW_Seas()` or `RW2_Seas()` without
  `con = "by"`, or `Lin()`, `Lin_AR()`, or `Lin_AR1()` with
  `con = "by"`. Unfitted models now label these hyper-parameters
  in the same way as fitted models.
* When a Poisson or binomial outcome is so large that bage uses a
  deterministic approximation to generate it, the generated values
  are now rounded to integers. Previously they could be fractions,
  which gave `NA` values with undercount data models and errors with
  `set_confidential_rr3()`.
* `augment()` and `forecast()` now give estimates when the time
  variable is a date-time (class `POSIXct` or `POSIXlt`).
  Previously they returned `NA`. Unfitted models with a data model
  whose `by` variable is numeric, eg a data model for overcount that
  varies by time, no longer fail in `components()`, `augment()`, and
  `report_sim()`.
* Rows where a covariate is missing no longer cause errors or
  misaligned results outside `fit()`. Previously these rows were
  dropped from the covariate matrix, so `augment()`,
  `replicate_data()`, and `report_sim()` failed with
  "non-conformable arrays" errors, or, with `augment(rows = )`,
  silently matched later rows to the wrong covariate values. Rows
  with missing covariates are still left out of the likelihood,
  and now get `NA` values for `.fitted` and `.expected`.
  `report_sim()` leaves rows with `NA` values out of its averages.
* With unfitted models, `components()` for `SVD_Lin()` priors now
  reports values of `slope`, `trend`, and `error` that are
  consistent with the SVD coefficients. Previously the SVD
  coefficients were drawn separately, so the reported values had
  no connection with them, and `report_sim()` assessed estimates
  of these values against the wrong true values.
* `report_sim()` attached the results for the hyper-parameters of
  `RW2_AR()` and `RW2_AR1()` priors to the wrong labels, because
  unfitted models returned the hyper-parameters in a different
  order from fitted models. Unfitted models now use the same order
  as fitted models (`sd_rw`, `coef`, `sd_ar`), in `components()`
  as well as in `report_sim()`.
* `report_sim()` with an exposure data model
  (`set_datamod_exposure()`) now fits each simulated data set
  using the simulated observed exposure. Previously it used the
  true exposure as if it were the observed exposure, so the model
  allowed for measurement error that was not there, and intervals
  were too wide.
* `report_sim()` with a normal model (`mod_norm()`) now fits each
  simulated data set on the scale used to simulate it. Previously
  each fit standardized the simulated outcome using its own mean
  and standard deviation, so the priors used in estimation differed
  from the priors used in simulation, and coverage for components
  was far too low.
* `augment()` with a value for `rows` now lines up the parameters
  of a data model with the selected rows. Previously the parameters
  were taken from the first rows of `data`, so results were wrong
  when parameters varied across rows (undercount, overcount,
  miscount, and noise data models), or `augment()` gave an error
  (binomial undercount, exposure, and models with RR3).
* The levels of `Date`, `POSIXct`, and `POSIXlt` classifying
  variables, such as time, are now sorted by value, like the levels
  of numeric variables. Previously they followed the order in which
  values first appeared in `data`, so, when the rows of `data` were
  not sorted by time, priors such as `RW()` ran along time in row
  order. Estimates change for such data.
* `forecast()` now builds future covariate rows with the mean,
  standard deviation, and treatment coding from the cells that
  enter the likelihood. Previously it recalculated these from the
  future rows alone, so a numeric covariate used the future mean
  and standard deviation, a covariate that was constant over the
  future period was rejected, and a categorical level absent from
  the future rows could change the coding. Forecasts with covariates
  change. Where no cells enter the likelihood, as when every value
  of the outcome is missing in a model used only for simulation,
  the calculations use all rows of the data.
* `AR1()` now requires `-1 < min < max < 1`. Previously `min` and
  `max` could equal `-1` and `1`. The Mathematical Details vignette
  already required the strict inequality, which keeps the
  autocorrelation inside the stationary range.
* `set_prior()` now rejects priors other than `NFix()` and `Known()`
  for the intercept. Previously `N()` was accepted. The Mathematical
  Details vignette already described this restriction.
* Fitting models with `RW_Seas()` and `RW2_Seas()` priors now uses the
  model described in the help (#129). Estimates change in the
  following cases:
  - `RW_Seas()` with `sd > 0`, when `sd` differs from `sd_seas`:
    the initial value of the random walk had standard deviation
    `sd_seas`, not `sd`;
  - `RW_Seas()` and `RW2_Seas()` with `sd > 0`, `s_seas = 0`, and an
    interaction: the last season was attached to the wrong element
    of the term;
  - `RW_Seas()` and `RW2_Seas()` with `sd > 0` and `s_seas > 0`: one
    seasonal effect in the first year had the wrong standard
    deviation;
  - `RW_Seas()` and `RW2_Seas()` with `sd = 0`: seasonal effects in
    the first year were correlated, and all but the first had too
    much variance.
* Draws of seasonal effects from `RW_Seas()` and `RW2_Seas()` priors,
  as used by `generate()`, `report_sim()`, and `components()` and
  `augment()` with unfitted models, now follow the model in the help.
  Previously, seasonal effects in the first year were correlated, and,
  when seasonal effects varied over time (`s_seas > 0`), the first
  season of each later year was fixed at 0, and later years did not
  sum to zero.
* Forecasts of seasonal effects that vary over time (`RW_Seas()` and
  `RW2_Seas()` with `s_seas > 0`) now make each year sum to zero, as
  in the model: the last season of each year is minus the sum of the
  other seasons. Previously, every season was forecast as a random
  walk.
* When fitting models with `RW2_AR(sd = 0)` or `RW2_AR1(sd = 0)`,
  the second value of the trend (the first being fixed at 0) had
  the standard deviation of the innovations, rather than `sd_slope`,
  the change from the second to the third value had standard
  deviation `sd_slope`, and second differences started one step
  late. Fitting now uses the model described in the help, which
  simulation and forecasting already used. Estimates change for
  models with these priors.
* `print()` showed `NULL` for some arguments of `RW2_Seas()` priors
  with `sd = 0`: `s_seas` when `s_seas` was 0, and `sd` otherwise.
* Error messages about invalid values for `s_ar` in `RW2_AR()` and
  `RW2_AR1()` referred to `s_rw`, and error messages about invalid
  values for `sd` in `SVD_DRW2()` referred to `s`.
* Corrected the help for `RW2_Infant()` (a paragraph described a
  nonexistent `sd` argument, and the range of the general term was
  wrong), `DRW2()` (range of the general term), and the dynamic SVD
  priors (`SVD_DRW2()` was listed as `SVD_RW2()`, and the `SVD_AR()`
  equation had beta where it should have had alpha), and `RW2_Seas()`
  (the prior for the second value of the random walk left out the
  first value), and corrected errors in the Mathematical Details
  vignette, including the description of forecasts of seasonal
  effects in `RW_Seas()` and `RW2_Seas()`.
* Forecasts for terms with AR components (`AR()`, `AR1()`,
  `Lin_AR()`, `Lin_AR1()`, `RW2_AR()`, `RW2_AR1()`, `SVD_AR()`,
  `SVD_AR1()`) used the marginal standard deviation of the AR process
  as the standard deviation of the innovations. Forecasts now use the
  innovation standard deviation implied by the AR coefficients. This
  narrows prediction intervals: with an `AR1()` coefficient of 0.9,
  intervals for the AR term were previously about 2.3 times too wide.
  Models fitted with earlier versions of bage can have draws with
  non-stationary AR coefficients, which now give `NaN` in forecasts.
  Refitting the model fixes this.
* Corrected the formula for the prior on AR coefficients in the help
  for `AR()`, `Lin_AR()`, and `RW2_AR()`, and the formula for
  coefficients with limits `min` and `max` in the help for `AR1()`,
  `DRW()`, `DRW2()`, `Lin_AR1()`, and `RW2_AR1()`.
* `set_prior()` now evaluates the prior in the environment where the
  formula was created. Previously, it evaluated the prior inside
  `set_prior()` itself, so variables defined inside functions were
  not found, and variables whose names matched objects used
  internally by `set_prior()` (such as `i`) silently took the wrong
  values: for example, `i <- 0.5; set_prior(mod, time ~ RW(s = i))`
  could give a scale other than 0.5. Prior functions are now found
  only if bage is attached, or if called as, for example,
  `bage::RW()`; the error message says so.
* Fixed a segfault when fitting models with `AR(con = "by")` or
  `AR1(con = "by")` priors (#127).
* Fixed incorrect indexing and segfaults when fitting interaction terms
  with `RW2_AR()`, `RW2_AR1()`, or `RW2_Seas()` priors, including cases
  with `con = "by"`.
* Corrected reconstruction of trend and AR-error components for
  `RW2_AR()` and `RW2_AR1()` priors with `con = "by"`.

## Changes to internal calculations

* `fit()` no longer aggregates normal models across rows with
  identical values for the variables in the formula and covariate
  formula. Aggregation discarded variation within cells, which is
  information about dispersion, and, with unequal weights, used an
  unweighted mean. Results change only for normal models whose
  data have more than one row for some combination of predictor
  variables. In such models, estimates of dispersion are now more
  precise. With `method = "inner-outer"`, the inner model of a
  normal model is still aggregated, since its estimate of
  dispersion is not used, but now with a weighted mean of the
  outcome and the sum of the weights. The outer model is no longer
  aggregated, which makes inner-outer fits of normal models with
  repeated cells slower.

## Documentation

* The help for `fit()` now says that, in Poisson and binomial
  models with dispersion, `method = "inner-outer"` understates
  uncertainty about expected values and about the terms returned
  by `components()`.

## Maintenance

* bage now requires R 4.3.0 or later (previously 4.2.0). R 4.3.0
  introduced the generic that lets rvecs use `%*%`, and bage now
  uses it directly.
* Replaced deprecated `poputils::check_n()` calls with an internal
  validator. Count arguments now require exact whole numbers, avoiding
  unintended truncation of nearly whole values.




# bage 0.10.11

## Bug fixes

* Fixed cell/year alignment when `forecast()` is called with multiple
  `labels`. Each forecast year now contains every observed combination
  of classification variables once, without duplicate or missing cells.
  This bug affected versions 0.10.9 and 0.10.10.
* Forecast labels are checked for empty, missing, infinite, and duplicated
  values. Overlap with historical periods is checked after label conversion.

## Changes to internal calculations

* `make_linpred_from_components()` now accumulates the linear predictor
  in one matrix, adding each term in blocks of draw columns. This lowers
  peak memory use when `augment()` and `forecast()` are applied to large
  datasets.
* `draw_fitted_given_outcome()` for Poisson and binomial models now
  generates `.fitted` in blocks of draws. This lowers peak memory use
  when `augment()` is applied to large datasets with dispersion.

# bage 0.10.10

## Bug fix

* Fixed bug in 'forecast()`, which was failing if `labels` was
  a character vector and the original time variable was a numeric
  vector, or vice versa. Forecast now tries to retain the original
  class of the time variable, but coerces it to character when
  necessary to accommodate character labels.


# bage 0.10.9

## Interface

* Added priors `RW2_AR()` and `RW2_AR`(), which combine a RW2 trend
  and an AR residual: a generalization of `Lin_AR()` and `Lin_AR1()`.
* Stricter testing of `newdata` argument to `forecast()`. `newdata`
  cannot contain values (except for times) not found in `data`.
* Change to the behaviour of the `forecast()` function when the
  `label` argument is used. Previously, if called with a `labels`
  argument, `forecast()` returned values for all possible combinations
  of non-time-varying classification variables. Now, if called with a
  `labels` argument, `forecast()` returns values for the combinations
  of non-time-varying classification variables that are found in
  `data`. With the previous behavior, `forecast()` could return values
  for structural zeros, or other unwanted combinations of variables.

## Documentation

* Changed `bage-package` help page to a normal (ie non-internal) page,
  with `bage` as an alias.

## Computation

* In the "noise" data model for the Poisson distribution, which uses a
  Skellam distribution to represent errors, we previously used an
  exact formula for the Skellam density for small means,
  and a normal approximation for large means. However, the exact formula
  requires the use of the IBessel function, and some compilers
  complain when IBessel is used in TMB. We have therefore
  switched to using a saddlepoint approximation for small means,
  which avoids the use of the IBessel function.
  

# bage 0.10.8

## Interface

* Added prior `SVD_Lin()`, in which SVD coefficients evolve according
  to a `Lin()` prior.
* Changed rule for default for `n_comp` argument of
  SVD priors. Previously `n_comp` was half the number of components of
  the `ssvd` argument (rounded up), giving a value of `3` for the SSVD
  objects implemented in `bage`. It is now simply `3`, with no link
  to the `ssvd` argument.

# bage 0.10.7

## Interface

* Added `rows` argument to `augment()` and `forecast()` allowing users
  to request results for a subset of `data`. (#106)
* Removed warning about rules for aggregation changing. The warning
  was introduced in version 0.9.9.
* Removed the default for the `s_seas` argument in `RW_Seas()` and
  `RW2_Seas()` priors, which was previous `0`. In practice, the
  default of `0` was not intuivitely obvious, but neither was any
  other value (eg `1`), so it is safest to force the user to specify
  explicitly.


# bage 0.10.6

## Interface

* Model construction functions `mod_pois()`, `mod_binom()`, and
  `mod_norm()` no longer insist that the outcome variable is
  included in `data`. Specifying models where the outcome model is not
  included in `data` is useful when carrying out simulations or
  when drawing from the prior distribution but not the posterior
  distribution. The outcome variable in `data` is now checked when
  function `fit()` is called. (#109)
* In function `mod_pois()`, the expression `exposure = NULL` is now
  equivalent to `exposure = 1`, and `weights = NULL`, or the
  omission of the `weights` arugment, is equivalent to `weights = 1`.
* Using a formula to specify exposure now throws an error, not a
  warning, and the possibility of specifying a formula has been
  removed from help.

## Documentation

* Added ROADMAP.md document.
  

# bage 0.10.5

## Added 'damped random walk' priors

* Added priors `DRW()`, `DRW2()` implementing damped versions of
  random walks and second-order random walks. In the `DRW()` case,
  the basic idea is `x[t] = phi * x[t-1] + error[t]`. In the
  `DRW2()` case it is `x[t] = x[t-1] + phi * (x[t-1] - x[t-2]) +
  error[t]`. These priors are useful for forecasting.
* Added  priors `SVD_DRW()` and `SVD_DRW2()`. As above, but the random
  walks are on the coefficients for SVDs.
 

# bage 0.10.3

## Bug fix

* Fixed bug in "inner-outer" calculation method reported by
  Daniel Timothy (issue #106). The calculations were doing an indirect
  check of whether the user has specified an offset, where it would
  have been better to have done a direct check, leading to failure in
  some edge cases.

# bage 0.10.3

## Articles

* Tidying of package website
* Tidying of description of data model in Mathematical Details
  article.

# bage 0.10.2

## Bug fix

* A test was leaving a file behind in the R_USER_CACHE_DIR. Problem
  fixed.
  
## vignettes

* Removed numbers from titles, and used pkgdown yaml, rather than
  numbers in front of files, to control the order of articles in the
  website.

# bage 0.10.1

## vignettes

* All but the first vignette have been changed to 'articles', so that
  they appear on the pkgdown-derived website on GitHub, but are not
  part of the package itself. Rebuilding the vignettes was taking too
  long, and checking times were exceeding CRAN limits.

## datasets

* Fixed bug in `prt_deaths` where deaths and population datasets had
  not merged properly.
* Fixed bug in `usa_deaths`, where the deaths column had class `"ts"`
  rather than `"numeric"`.
* Added a `datasets' overview page.


# bage 0.10.0

## Extending facilities for scaled SVD priors

* Added new scaled SVDs `CSA`, `HIMD_R`, `HIMD_P1`, `HIMD_P5`,
  `WMD_C`, `WMD_E`, for use in modeling school attendance, internal
  migration, and marriage. Also added help page for all scaled SVDs.
* Function `ssvd()`, for creating scaled SVDs is now
  exported. (Previously it was an internal function.)
* Version information has been added to scaled SVDs. Functions for
  creating SVD-based priors, such as [SVD()] and [SVD_AR()] now
  include an argument `v` that can be used to specify a version.
  
## Changes to interface

* `generate()` method for scaled SVDs now use the term `sex` rather
  than`sexgender` in results, for consistency with `components()`.
* `generate()` and `components()` methods for scaled SVDs now default
  to showing results disaggregated by sex/gender. Previously the
  default was to show results for the total population.


# bage 0.9.10

## Changes to internal calculations

* Covariates (as created by `set_covariates()` now use sparse rather
  than dense matrices, which has significantly speeded up
  computations, and reduced memory usage, for models with categorical
  covariates.
* Internal calculations for post-processing results from TMB have been
  refactored to speed them up, and reduce memory usage. (More outputs
  are built piece-by-piece rather than in one go.) Some large models
  now run significantly faster, and models that previously could not
  be fitted because of memory limitations now can.

# bage 0.9.9

## Changes to model behavior

* Up to version 0.9.8, `fit()` silently aggregated rows with
  duplicated values for the predictors (ie the variables to the right
  side of the `~` in the model formula. From 0.9.9 this aggregation
  only occurs with Poisson models where dispersion has been set to 0,
  or with Normal models. Even in these cases, aggregation no longer
  happens if the model includes a data model. In cases where
  aggregation would previously have occurred, `fit()` warns users
  about the behavior change. Thank you to Salah Merad for pointing out
  that the aggregation was leading to unexpected results.

## Changes to interface

* The `"inner-outer"` fitting method can now be used with models that
  include covariates.
* A function called `dispersion()` has been added, which returns prior
  or posterior values of the `disp` parameters. (Previously the only
  ways to obtain values of `disp` was to use function `components()`.)
  
# bage 0.9.8

## Changes to internal calculations

* The update of the TMB to version 1.9.18 appears to have changed
  outputs, which caused a test involving replicate data to fail. The
  test has been make more robust, by generating more draws.
  
## Bug fixes

* Function `unfit()` was not previously removing information on the
  `"inner-outer"` fitting method, making it appear that a model had
  been fit using this method, when it had in fact been re-fit using
  the standard method. This has been corrected.



# bage 0.9.7

## Changes to internal calculations

* The process for carrying out the Cholesky factorization and then
  drawing from the multivariate normal has been made more robust. When
  carrying out the Cholesky decomposition, small values are added to
  the diagonal at each failure, up to a limit that can be controlled
  by the user. Fallbacks (eg to using dense matrix calculations) have
  also been added to the function for generating multiple draws.

# bage 0.9.6


## Data models

* Added data models, also known as measurement error models. The main
  user-visible functions are `set_datamod_exposure()`,
  `set_datamod_miscount()`, `set_datamod_noise()`,
  `set_datamod_over()`, and `set_datamod_under()`. In introduction to
  data models is given in vignette 10. 

## Interface

* Extra checking of inputs for model constructor functions, eg
  checking that factors have at least two levels.

## Changes to internal calculations

* Improved efficiency of some C++ code in the TMB template, through
  greater use of call by reference.



# bage 0.9.5


## Interface

* Added method `n_draw()` for querying the `n_draw` value of a model
  object.
* Deprecated the use of formulas for specifying exposure, size, or
  weights. Formulas complicate measurement error models and forecasts.
  Formulas will be completely removed in future.
* In `replicate_data()`, changed the default for `condition_on` to
  `"fitted"` in cases where dispersion is zero, since the
  `"expected"` option is not permitted in these cases.
* Extra checking of inputs for model constructor functions, eg
  checking that factors have at least two levels.

## Documentation 

* Extended documentation of `Lin()` prior in Mathematical Details
  vignette, and on online help, to describe case where `s = 0`. Also
  updated description of prior in online help to match current
  implementation.
  
## Bug fixes

* Fixed bug in RR3, where values for rates were being calculated from
  confidentialized values of the outcome variable, rather than
  (imputed) true values.
* Fixed bug in aggregation of exposure for Poisson where `exposure =
  1`, and aggregation of weights in normal models where `weights = 1`.
  

# bage 0.9.4

## Interface

* Modified help for `mod_pois()`, `mod_binom()`, `mod_norm()` to
  clarify prior for dispersion. Added default value (of 1) to
  `set_disp()`. This does not affect behaviour, but is a bit clearer
  for users. (#94)
* In `set_covariates()`, added paragraph in online documentation to
  note that calling `set_covariates()` on a model that already has
  covariates deletes the existing covariates. Also added a warning
  message to `set_covariates()` when covariates being
  overwritten. (#95).
* `mod_pois()` emits message (not warning) if one or more rates are
  suspiciously high (which is often a sympton of inaccurate
  exposures.) (#96)
* Added a guarded version of `rpois_rvec()`, which sets x[i] equal to
  lambda[i] for lambda[i] > 1e8. This avoids numeric problems which
  can lead to valgrind errors. The guarded version is called by
  `augment()` and by `replicate_data()`. The user is warned when the
  threshold of 1e8 is exceeded.
  

## Bug fix

* Fixed bug in `set_n_draw()`, which was failing to thin covariate
  coefficient draws. (#97)
  


# bage 0.9.3

## Interface

* In the online help for `mod_norm()` and in the Mathematical Details
  vignette (vignette 2), give a new parameterisation of the
  `mod_norm()` model, expressed on the original scale, not the
  transformed scale (and closer to the paramterisation used by
  `mod_pois()` and `mod_binom()`.)

## Bug fix

* Modify the `bage_mod_norm` method for `replicate_data()` so that it
  returns results on the original scale.
* Modify the `bage_mod_norm` methods for the helper functions for
  `augment()` so that they properly incorporate weights.

# bage 0.9.2

## Interface

* Added `original_scale` argument to `components()`, to be used with
  normal models. Also added message remining users that, with normal
  models, components were on a log scale (#88)
* Added more information on progress.
* Tidied printing of model objects.
* Added new checks for outcome variable: no `NaN` and no `Inf`
  permitted.

## Bug fixes

* Fixed bug introducted when `fit_default()` refactored in 0.9.1. Bug
  meant that when optimizer switched from `nlminb()` to `optim()` on
  non-convergence, `optim()` was not starting from old parameter
  values.

## Documentation

* Added entry for `RW2_Infant()` to priors table. Hat-tip to Luke
  Morris for noticing that entry was missing. (#87)

  

# bage 0.9.1

## Changes to interface

* Added function `set_covariates()`. Models can now include
  covariates. Covariates are predictors other than the
  cross-classifying dimensions such as age, sex, or time -- though
  covariates can be formed from these dimensions.
* Added variables `gdp_pc_2023` and `dens_2020` to dataset
  `kor_births`.
* Added `prt_deaths` dataset.
* Added `set_seeds()` function, allowing users to reset random seeds
  (though this would be uncommon in normal use.)

## Changes to documentation

* Added covariates vignette.
  
## Changes to internal calculations

* More careful handling of `NA`s in offset and predictor variables.
  
  
# bage 0.9.0

* From 0.9.0 onwards we will use a formal deprecation make any
  breaking changes
* Tweaks to printing of `"bage_mod"` objects
* Started vignette replicating analyses from the book *Bayesian
  Demographic Estimation and Forecasting*

# bage 0.8.6

## Changes to interface

* Added `"multi"` option for `optimizer` argument to `fit()`. With
  `"multi"`, the `fit()` function first tries `nlminb()` and if that
  fails switches to `optim()` with method `"BFGS"`. 
* Added a warning if the calculations do not converge
* Modified the printout for `"bage_mod"` objects to show the time
  spent by `TMB::sdreport` rather than the time spent by drawing from
  the multivariate normal (which, since **bage** started using
  **sparseMVN**, is very short).
* Finished vignette 1.
* Added covariates
* Added `gdp_pc_2023` and `dens_2020` variables to `kor_births`



# bage 0.8.5

## Changes to internal calculations

* `report_sim()` excludes comparisons of `"hyper"` parameters (eg
  standard deviations) if the simulation model and estimation model
  use different priors with different classes for that term. For
  instance if the simulation model uses a `RW()` prior for age and the
  estimation model uses a `RW2()` prior for age, then `report_sim()`
  will not report on the standard deviation parameter for age.
* Added warning to documentation for `report_sim()` stating that the
  interface is still under development.

# bage 0.8.4

## Changes to interface

* Changed `zero_sum` argument to `con` (short for "constraint"). `con
  = "none"` corresponds to `zero_sum = FALSE`, and `con = "by"`
  corresponds to `zero_sum = TRUE`. Additional options will be added
  in future.
* Added `sd` argument to `RW()`, `RW2()`, `SVD_RW()` and
  `SVD_RW2()`. The initial value of the random walks are drawn from a
  `N(0, sd^2)` prior. By default `sd` equals `1`, but it can be set to
  0.
* Loosened restrictions in `AR()` and `Lin_AR()` priors so that the
  coefficients no longer need to be consistent with stationarity. The
  Stan user guide recommends against building in stationarity:
  https://mc-stan.org/docs/stan-users-guide/time-series.html#autoregressive.section
  Also, testing for stationarity often causes numerical problems.


# bage 0.8.3

## Changes to internal calculations

* Corrected bug in forecasting of `AR()` and `Lin_AR()` priors. 
* Modified prior for coefficients of `AR()` and `Lin_AR()` priors, so
  that partical autocorrelation function (PACF), rather than the AR
  coefficients themselves, are restricted to (-1, 1). Restricting the
  PACF to (-1,1) ensures stationarity.


# bage 0.8.2

## Changes to interface

* Check to see that model object was created using current version of
  'bage'.
* Added `optimizer` argument to `fit()`, giving choice between three
  ways of optimizing
* Modifed behaviour of `quiet` argument to `fit()` so that when it is
  `TRUE`, trace output from the optimizer is shown.
* Added `start_oldpar` argument to `fit()`, to allow calculations to
  be restarted on a model that has already been fitted.
* Modified printing of `"bage_mod"` object.


# bage 0.8.1

## Changes to interface

* Modified construction of `computations` part of models so that it
  works with models fitted using the "inner-outer" method. Extended
  the `print()` method for `"bage_mod"` so that it shows extra output
  for models fitted using the `"inner-outer"` method.


# bage 0.8.0

## Changes to interface

* Added 'along' column to tidy and print methods for `"bage_mod"`
  objects. (Thank you to Andrew Taylor for suggesting this.)
* Allow `s = 0` in `Lin()` priors
* Added `zero_sum` argument to priors with an `along` dimension. When
  `zero_sum` is `TRUE`, values for each combination of a `by` variable
  and the `along` variable are constrained to sum to zero. This can
  allow better identification of higher-level terms in complicated
  models. It can also slow computations, and has virtually no effect on
  estimates of the lowest-level rates, probabilities, and means.
* Removed post-estimation standardization. We now rely on explicit
  constraints instead to give interpretable values for main effects
  and interactions.
* Added `RW2_Infant()` prior for modelling age-patterns of mortality
  rates.
* The `s_seas` parameter in `RW_Seas()` and `RW2_Seas()` now defaults
  to 0, rather than 1, so that seasonal effects are by default fixed
  over time rather than varying. Using varying seasonal effects can
  greatly increase computation times.
* Moved **rvec** from Imports to Depends, so that it loads when
  **bage** is loaded. Manipulating results from **bage** models
  without **rvec** loaded can lead to strange errors.
* Added information on computations to printout from fitted model
  objects.
* Added function `computations()`, which can be used to extract this
  information from fitted model objects.
* Added `quiet` argument to `fit()`. When `quiet` is `TRUE` (the
  default), warnings generated by `nlminb()` are suppressed. (These
  warnings are virtually always about NAs early in the optimization
  process and are nothing to worry about.)

## Changes to internal calculations

* Removed some unnecessary coercion of sparse matrices to dense
  matrices (which could sometimes cause memory problems)
* Added extra constraints to some priors - eg the first element of
  random walks is now zero. This often (but not always) helps make raw
  estimates of main effects and interactions more interpretable, and
  can speed up computations slightly.
* In the normal model, we now rescale the weights so that they have a
  mean of 1. This allows us to use the same default prior
  for dispersion (an exponential prior with mean 1), regardless of the
  original weights. The rescaling of the weights affects the estimated
  value for dispersion, but does not affect the estimates for any
  other parameters.
* Generation of posterior sample now using fast methods from package
  **sparseMVN** where possible.
  

# bage 0.7.8

## Datasets

* Added `HFD`, a scaled SVD object holding data from the Human
  Fertiltiy Database
* Changed names of data objects:
  - `deaths` --> `isl_deaths`
  - `expenditure` --> `nld_expenditure`
  - `divorces` --> `nzl_divorces`
  - `injuries` --> `nzl_injuries`
  - `us_acc_deaths` --> `usa_deaths`
* Added new data object `kor_births`, births in South Korea


# bage 0.7.7

## Bug fixes

* `report_sim()` now works on fitted models. Thank you to Ollie Pike
  for pointing out that it previously did not.
* Removed redundant levels from `age` variable in `divorces`.

## Changes to internal calculations

* Removed internal **bage** function `rr3()`. Call **poputils**
  function `rr3()` instead.


# bage 0.7.6

## Changes to interface

* Added `newdata` argument to `forecast()`.
* Added minimum version numbers for **rvec** and **poputils**.


# bage 0.7.5.1

## Bug fixes

* Fixed bug in code for simulating from `Lin()` and `Lin_AR()` priors.


# bage 0.7.5

## Changes to interface

* Added arguments `method` and `vars_inner` to `fit()`. When
  `method` is `"standard"` (the default) `fit()` uses the existing
  calculation methods. When `method` is `"inner-outer"`, `fit()` uses
  a new, somewhat experimental calculation method that involves
  fitting an inner model using a subset of variables, and then an
  outer model using the remaining variables. With big datasets,
  `"inner-outer"` can be faster, and use less memory, but give very
  similar results.
* Added information on numbers of parameters, and standard deviations
  to output for print. Thank you to Duncan Elliot for suggesting
  printing numbers of parameters.
  
## Changes to calculations

* `fit()` now internally aggregates input data before fitting, so that
  cells with the same combinations of predictor variables are
  combined. This increases speed and reduces memory usage.
  
## Changes to documentation

* Added help for `print.bage_mod`

# bage 0.7.4

## Changes to interface

* Function `ssvd()` no longer exported. Will export once package
  **bssvd** matures.
* **bage** released on to CRAN


# bage 0.7.3

## Changes to data and examples

* Modified example for `augment()` so it runs faster
* Reduced size of `divorces` dataset


# bage 0.7.2

## Changes to interface

* Added first data model. New function is `set_datamod_outcome_rr3()`,
  which deals with the case where the outcome variable has been
  randomly rounded to base 3.
* `augment()` now creates a new version of the outcome variable if (i)
  the outcome variable has `NA`s, or (ii) a data model is being
  applied to the outcome variable. The name of the new variable is
  created by added a `.` to the start of the name of the outcome
  variable.
* A help page summarising available data models

# bage 0.7.1

## Changes to interface

* There are now three choices for the `standardization` argument:
  `"terms"`, `"anova"`, and `"none"`. With `"terms"`, all effects,
  plus assoicated SVD coefficients, and trend, cyclical, and
  seasonal terms, are centered independently. With `"anova"`, the type
  of standardization descibed in Section 15.6 of Gelman et al (2014)
  Bayesian Data Analysis, is applied to the effects.


# bage 0.7.0 

## Changes to calculations

* Further simplification of standardization, but likely in future
  to split into two types of standardization: one that gives an 
  ANOVA-style decomposition of effects, and one that helps with
  understanding the dynamics of each term.
  
## Changes to infrastructure

* Added Makevars file.

## Changes to documentation

* Stopped referring to second-order walks as equivalent to random
  walks with drift. (A second-order random walk differs from a random
  walk in that the implied drift term in a second-order random walk
  can vary over time.)


# bage 0.6.3

## Changes to calculations

* Changed standardization of forecasts so that forecasts are
  standardized along the 'along' dimension by choosing the values that
  makes them consistent with time trends in the estimation period, and
  then standardizing within each value of the along dimensions.



# bage 0.6.2

## Changes to interface

* Removed `SVDS()`, `SVDS_AR()`, `SVDS_AR1()`, `SVDS_RW()`, and
  `SVDS_RW2()` priors. Added `indep` argument to corresponding `SVD`
  priors. `SVD` priors now choose between 'total', 'independent' and
  'joint' models based on (1) the value of `indep` argument, (2) the
  value of `var_sexgender` and the name of the term.
  
## Changes to data

* Object `HMD` now contains 5 components, rather than 10.


# bage 0.6.1

## Changes to calculations

* Fixed problems with standardization of forecast
* Added an intercept term to `Lin()` and `LinAR()` priors

# bage 0.6.0

## Issues

* Standardization of forecasts not working correctly.

## Changes to interface

* Added priors `SVD_AR()`, `SVDS_AR()`, `SVD_AR1()`, `SVDS_AR1()`,
  `SVD_RW()`, `SVDS_RW()`, `SVD_RW2()`, `SVDS_RW2()`

## Internal calculations

* Changed values that are stored in object: removed `draws_linpred`, added
 `draws_effectfree`, `draws_spline`, and `draws_svd`. Modified/added
 downstream functions.
* Calculation of 'along_by' and 'agesex' matrices pushed downwards
  into lower-level functions.

# bage 0.5.1

## Changes to interface

* Moved HMD code to package **bssvd**.

# bage 0.5.0

## Changes to interface

* Combined interaction (eg ELin) and main effect (eg Lin) versions of
  priors
* Removed function `compose_time()`
* Added priors RWSeas and RW2Seas
* Improved `report_sim()`


# bage 0.4.2

## Changes to interface

* Tidying of online help (not yet complete).

# bage 0.4.1

## New functions

* Added 'bage_ssvd' method for `components()`.

## Changes to interface

* `augment()` method for `bage_mod` objects now calculated value for
  `.fitted` in cases where the outcome or exposure/size is NA, rather
  than setting the value of `.fitted` to `NA`.
  
## Internal calculations

* Standardization of effects only done if `components()` is
  called. `augment()` uses the linear predictor (which does not need
  standardization.)
* Internally, draws for the linear predictor, the hyper-parameters and
  (if included in model) `disp` are stored, rather than the full
  standardized components.
* Standardization algorithm repeats up to 100 times, or until all
  residuals are less than 0.0001.
* With the new configuration, calculations for large matrices that
  previously failed with error message "Internal error: Final residual
  not 0" are now running.
  
## Simulations

* When drawing from the prior, the intercept is always set to 0. Terms
  with SVD or Known priors are not touched. All other terms are
  centered.


# bage 0.4.0

## Changes to back-end for SVD priors

* Move most functions for creating 'bage_ssvd' objects to package
  'bssvd'.
* Allowed number of components of a 'bage_ssvd' object to differ from
  10.
  
## Bug fixes

* Corrected error in calculation of logit in `ssvd_comp()`.


# bage 0.3.2

## New functions

* `forecast.bage_mod()` Forecasting. Interface not yet finalised.

## Bug fixes

* Corrected error in C++ template for Lin and ELin priors (due to use
  of integer arithmetic.)

# bage 0.2.2

## New functions

* `generate.bage_ssvd()` Generate random age-sex profiles from SVD.

## Bug fixes

* Internal function `draw_vals_effect_mod()` was malfunctioning on models that contained SVD priors.
