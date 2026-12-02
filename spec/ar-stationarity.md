# Stationary AR priors

Done. Developed on branch `ar-stationary`, merged into `dev` (4bd2e31) and
deleted; follow-up commits on `dev` up to 92689fa. `R CMD check` clean
with `NOT_CRAN=true` (5786 tests).

## Problem

Priors with AR components (`AR()`, `AR1()`, `Lin_AR()`, `Lin_AR1()`,
`RW2_AR()`, `RW2_AR1()`, `SVD_AR()`, `SVD_AR1()`) all go through
`logpost_ar_inner()` in `src/bage.cpp`. That function puts independent
shifted Beta priors on the AR coefficients phi_k, then evaluates
`SCALE(ARk(coef), sd)`. TMB's `ARk()` assumes stationarity (it solves
the Yule-Walker equations for the stationary covariance of the first
K values), and `sd` is the marginal sd. But phi is only restricted to
the box [-1, 1]^K, which is not the stationary region when K >= 2.
`AR1()` is safe because `min` and `max` lie inside (-1, 1).

Symptoms:

- Posterior draws of phi can be non-stationary (14 of 1000 draws for
  `time ~ AR()` in the model used by `test-all-priors.R`).
- `year ~ AR()` failed to fit `nzl_injuries`
  (`injuries ~ age * sex + year`): posterior variance for the AR
  coefficients could not be estimated.
- `draw_vals_coef()` rejects non-stationary draws, so simulation uses
  a truncated prior while TMB fits an untruncated one.

## Decisions

1. **Forecast sd (done, commit a923dfe).** `forecast_ar()` used the
   marginal sd as the innovation sd. It now uses
   `sd * sqrt(1 - sum(phi * rho))`, the same formula as TMB.
   Non-stationary draws give NaN, so 12 tests in `test-all-priors.R`
   fail until the reparameterisation below is done.

2. **Parameterise via partial autocorrelations (option A1).**
   Unconstrained theta_k -> r_k = 2 invlogit(theta_k) - 1 in (-1, 1)
   -> phi via the Durbin-Levinson recursion. Prior
   (r_k + 1) / 2 ~ Beta(S1, S2), independently for each lag. AR1 is
   unchanged (r_1 = phi_1, `min`/`max` kept).
   - Rejected A2 (keep the Beta prior on phi, truncated to the
     stationary region, with Jacobian
     prod_k (1 - r_k)^floor(k/2) (1 + r_k)^floor((k-1)/2)):
     the current prior also restricts phi to [-1, 1]^K, which the
     stationary region is not contained in (e.g. phi = (1.5, -0.6) is
     stationary), so A2 would bring back a hard boundary.
   - Useful identity: innovation variance = tau^2 prod_k (1 - r_k^2).

3. **`components()` reports phi only**, under the existing names
   (`coef`, `coef1`, `coef2`, ...). Help for `AR()` and the maths
   vignette explain that `shape1` and `shape2` describe the prior on
   partial autocorrelations. The help does not say how to compute
   partial autocorrelations: `stats::ARMAacf()` does not work with
   rvecs, and few users are expected to want them. The maths vignette
   gives the Durbin-Levinson recursion.

4. **Keep TMB's `ARk()`**, built once before the loop over `by`
   series, not once per series. Write the sequential
   (Durbin-Levinson) density in R, matrix-based, for simulation, and
   test that it matches TMB's `ARk()` value. Switch the C++ to the
   sequential form only if numerical problems appear near the
   boundary.

5. **Keep all C++ in `bage.cpp`** for this work. Splitting it into
   headers is deferred to the wider refactoring of bage (moving
   machinery to a separate package). New AR functions are
   self-contained and grouped under one section heading, so they can
   move into a header later.

6. **Block transform of hyper-parameters (option (a)).** New generic
   `transform_hyper_draws(prior, x)`: takes the matrix of one prior's
   hyper-parameter rows (one column per draw), returns a matrix of
   the same shape. The default method applies the existing
   element-wise `transform_hyper()` list row by row; classes with AR
   coefficients (`ar`, `linar`, `rw2randomar`, `rw2zeroar`, `svd_ar`)
   get methods that map theta -> r -> phi. `make_draws_hyper()` and
   `make_stored_point()` loop over priors (rows identified with
   `make_terms_hyper()`); point estimates go through the same
   function as a one-column matrix.
   - Rejected: (b) a block function inside the element-wise list,
     with `NULL` for the other rows; (c) a second pass that converts
     r to phi after the element-wise transforms.

7. **No version check for saved fitted objects.** `draws_hyper` and
   `point_hyper` are stored already transformed (phi), and are only
   created at fit time (`set_n_draw()` subsets, or unfits if
   `n_draw` increases). Edge case: old fits with non-stationary
   draws give NaN forecasts under the new forecasting code; mention
   in NEWS (refit to fix).

## To come back to later

- **Check the two new references** in `vignettes/articles/references.bib`
  (`barndorff1973parametrization`, `monahan1984note`). They were written
  from memory, not copied from the journals.
- **Helper converting phi to partial autocorrelations.** Users
  comparing posteriors with `shape1`/`shape2` need r rather than phi.
  `stats::ARMAacf(ar = phi, lag.max = K, pacf = TRUE)` does this for a
  plain numeric vector, but does not work with rvecs. If users ask,
  export a thin wrapper around the internal `ar_to_pacf()` that
  accepts an rvec or numeric vector (and errors on non-stationary
  values). Deferred until there is demand.
- **`set_prior()` did not find priors stored in variables (fixed).**
  The right-hand side was evaluated inside `set_prior()`, so local
  variables of the caller were not found, and names matching
  `set_prior()`'s internals (e.g. `i`) silently gave wrong values.
  Now evaluated in `environment(formula)` (option C: standard R rule).
  Rejected: filling in bage functions not visible from the formula
  (would keep unattached use working, but adds machinery for
  behaviour that was never designed or documented); capitalised
  exports or an explicit list of prior constructors (fragile). When
  evaluation fails and the formula uses bage functions not visible
  from its environment, the error suggests `library(bage)` or
  `bage::RW()`.
