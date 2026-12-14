# Grid correction for one hyper-parameter (prototype)

- `grid-hyper.R`: `fit_grid_hyper()`, which replaces bage's normal
  approximation for one hyper-parameter (an sd, on the log scale)
  with integration over a grid of the Laplace marginal posterior.
- `check-forecast-rw2.R`, `rw2-pois.stan`: forecast coverage with a
  small RW2 sd: standard fit, grid correction, and MCMC.

Results (2026-12-14) are in `spec/coverage-diagnosis.md`, section
"Grid correction for one hyper-parameter".
