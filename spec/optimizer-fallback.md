# Optimizer fallback when the precision matrix cannot be factorized

Deferred (2026-12-14); to resume, with documenting failures in real applications as the first step. Sweep item #17 of the December 2026 bug sweep.
`fit()` is not changed for now. The `report_sim()` side (one failed fit
stops the whole run) is deferred to issue #72, the replacement of
`report_sim()` by `sim_study()`, which keeps and counts failed fits.

## Problem

With `optimizer = "multi"` (the default), `optimize_adfun()`
(`R/fit.R`) runs `nlminb` and, if it does not converge, restarts with
BFGS from the point where `nlminb` stopped. Occasionally this ends at a
point where the precision matrix from `TMB::sdreport()` cannot be
factorized, even with jitter up to `max_jitter`, and `fit()` stops with
"Cholesky factorization failed".

## Evidence

One failing data set, saved in `dev/optimizer-fallback/fail-x1b-92.rds`,
with `dev/optimizer-fallback/check-fail.R`:

| `optimizer` | Result |
|---|---|
| `"multi"` | error: Cholesky factorization failed |
| `"nlminb"` | error: Cholesky factorization failed |
| `"BFGS"`, from the default start | fits (14 iterations) |
| `"CG"`, from the default start | fits (98 iterations) |

Taking the steps one at a time: `nlminb` does not converge (44
iterations), so the existing restart runs. BFGS, started where `nlminb`
stopped, "converges" after 1 iteration with essentially the same
objective (3676.86736 vs 3676.86739). Its precision matrix also cannot
be factorized, with any jitter up to 1e-4. So the restart is triggered,
but it starts in a bad region and stays there.

Failures are rare. The same model fitted to 650 other data sets drawn
from its prior (150, then 500 with a different seed) gave no failures:
`nlminb` converged on all of them, and no precision matrix needed
jitter. The failing data set came from a `report_sim()` run that
stopped at its first failure, within 100 simulations.

## Failures in practice

Failures are not rare in real work: in covid modelling, the user hits
many fit failures with some combinations of model and country
(2026-12-14). The simulated failure above is the only case collected so
far. The next step, when this work resumes, is to document where
failures occur and work out mitigations:

- Collect failing cases from real applications (e.g. the covid models),
  saved like `fail-x1b-92.rds`, with the model, the data and the error.
- For each, record the stage that fails: `nlminb` not converging, the
  BFGS restart, `sdreport()` (NA variances, caught by
  `check_var_prec()`), or the Cholesky factorization.
- Check which mitigations rescue each case: the fallbacks below,
  different starting values, jitter, or changes to the model or priors.
  Look for patterns (model features, data sizes, sparse or zero counts).
- Test the advice in bage's messages empirically. The Cholesky error
  suggests increasing `max_jitter` ("Increase `max_jitter`, at some
  cost in accuracy?"), but this has never been tested. For each
  failing case, raise `max_jitter` step by step (1e-3 to 1), record
  whether factorization succeeds, and compare posterior means and
  standard deviations with a reference fit (one that needs no jitter,
  or MCMC with `tmbstan`, as in `dev/coverage/check-tmbstan.R`). Do
  the same for cases where small amounts of jitter succeed (the
  warning case). Keep or remove the hint depending on the results.
  Simulated data give too few failures for this (one in about 650
  data sets from the X1b model), so it needs real failing cases.
  The hint "simplify the model or use more informative priors" was
  removed from all messages on 2026-12-14 because in practice it
  often does not help.
- Decide on changes to `fit()`, and on advice for users, e.g. in the
  help or a vignette on what to do when a fit fails.

## Design, if failures turn up in practice

Agreed in discussion (2026-12-14), not implemented:

- The fallback stays under the `optimizer` argument. `"multi"` means
  "`nlminb`, with BFGS as a backup whenever the `nlminb` answer cannot be
  used": either it did not converge, or the precision matrix at its
  optimum cannot be factorized. `"nlminb"`, `"BFGS"` and `"CG"` mean a
  single optimizer with no backup. The error for an explicit `"nlminb"`
  could add the hint "Try `optimizer = "multi"`?".
- A failed factorization at the `nlminb` optimum triggers BFGS before
  jitter is tried (option 2 in discussion). That point is a sign that
  `nlminb` stopped in the wrong place. This changes results only for
  models that now need jitter, which already warn about it. Possible
  refinement: allow the smallest jitter (1e-12, rounding-level problems)
  before switching.
- The one failure seen suggests that restarting from where `nlminb`
  stopped is not always enough. If that restart also fails, run BFGS
  again from the default starting values.

Help text for the `optimizer` section of `fit()`:

> `"multi"` Try `"nlminb"`. If it does not converge, or if it converges
> to a point where the precision matrix cannot be factorized, restart
> from the parameter values where `"nlminb"` stopped, using `"BFGS"`.
> The default.

(Adjust the text to describe the second fallback, if it is added.) The
same help section lists the conjugate gradient option as `"GC"`; it
should be `"CG"`.

## Related

- Sweep item #27: `computations()` shows a blank optimizer name and
  message for fits with `"BFGS"` and `"CG"`.
- popcounts `spec/upstream-sampling.md`, Part A, layer 2: a shared
  `poputils::.optimize()` with the same `"multi"` behaviour; the design
  above would belong there once bage switches to it.
