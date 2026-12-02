# Stationary AR priors

Work on branch `ar-stationary`.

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
   partial autocorrelations.

## Open questions

- Keep TMB's `ARk()`, or write the stationary density out
  sequentially using the Durbin-Levinson conditionals?
- How should `make_draws_hyper()` apply a transform to a block of
  hyper-parameters (theta -> phi needs all K values of a draw)?
- Saved fitted objects store logit(phi); after the change these
  values would be read as logit(r). Is a version check needed?

## To come back to later

- **Helper converting phi to partial autocorrelations.** Users
  comparing posteriors with `shape1`/`shape2` need r rather than phi.
  `stats::ARMAacf(ar = phi, lag.max = K, pacf = TRUE)` does this for a
  plain numeric vector, but does not work with rvecs, so a helper that
  takes rvecs (applying the conversion draw by draw) could be worth
  exporting. Deferred until there is demand.
