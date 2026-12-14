# Optimizer fallback when the precision matrix cannot be factorized

Deferred (2026-12-14). Sweep item #17 of the December 2026 bug sweep.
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
