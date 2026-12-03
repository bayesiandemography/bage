# Future work packages

Work agreed as needed but not yet started. Each item gets its own
spec when work begins.

## Simulation studies of forecasting

Extend the simulation-study functions (`report_sim()` and helpers) so
that they can assess forecasts: simulate a series beyond the
estimation period, fit to the estimation period, forecast, and
report error, coverage and interval length for the forecast values.

Why: `spec/coverage-diagnosis.md` found that bage's posterior for the
`sd` of a random walk sits too high in a simulation setting, through
approximation error. The effects in the estimation period were still
calibrated, but forecasts use the draws of `sd` directly, so the
error may show up there (forecast intervals too wide). The size of
such effects is likely to depend on the application, so the tool,
not a one-off study, is what is needed. (Recorded 2026-12-03.)
