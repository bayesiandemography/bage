# Subtotals for Poisson models

Status: proposed design for future work. No implementation is requested yet.

Discussed: 10 December 2026.

## Purpose

Allow a Poisson model to use detailed counts where available and observed
subtotals where the detail is missing. The main data keep the full grid for
rates and exposures. Unavailable detailed outcomes are `NA`; their observed
sums are supplied separately.

This is a general facility for changing observational resolution, rather than
an exception for particular countries. One motivating application is mortality
estimation: South Korea has coarse age groups in 2000–2002 and detailed HMD
ages subsequently; Israel has detailed HMD ages through 2016 and coarse STMF
ages thereafter. A 2000–2019 fit would contain only three coarse years in each
country. The facility would avoid both coarsening all years and allocating
counts using external age proportions.

The first implementation should favour a small, clear interface and exact
likelihood over support for every possible combination of features.

## Initial scope

Support:

- Ordinary Poisson models, with dispersion explicitly fixed at zero.
- A full main-data grid, including known exposures and predictors for cells
  whose detailed outcomes are missing.
- Exact, non-negative integer subtotals over non-overlapping sets of missing
  outcomes. Groups need not have the same size or occur in every year.
- Ordinary prior specifications and covariates, provided their inputs exist
  for every mapped cell.
- Standard fitting, posterior rates, forecasting, and subtotal-aware
  imputation of missing outcomes.

Initially exclude:

- Overdispersion, including the gamma–Poisson mixture used by `bage`.
- All data models, including models for exposure uncertainty.
- Confidentialisation, including random rounding.
- Binomial and normal models.
- Overlapping or nested subtotal observations involving the same missing cell.
- The `"inner-outer"` fitting method, until its transformations have been
  assessed for compatibility.

Reject unsupported combinations explicitly; do not silently remove features
or change the model. Users must opt into zero dispersion, for example with
`set_disp(mean = 0)`. A standard negative-binomial likelihood for a subtotal
would not generally be the exact sum distribution under the existing
cell-level overdispersion model.

The supplied subtotals are treated as exact observations. Rounded or otherwise
uncertain totals require a separate future extension, or a documented
preparation decision by the user; this feature does not model rounding error.

## Proposed interface

Use an optional setter, provisionally:

```r
mod <- mod_pois(deaths ~ age * sex + year,
                data = data,
                exposure = exposure) |>
  set_disp(mean = 0) |>
  set_subtotals(subtotals = subtotals, mapping = mapping)
```

The API is illustrative, not an existing exported function. Priors and other
model settings would be supplied in the usual way.

`subtotals` is a data frame containing:

- `subtotal_id`: a unique, non-missing identifier.
- The outcome column, with the same name as in the main data (`deaths` here).
- Optional descriptive columns, such as year, sex and broad age, retained for
  diagnostics but not interpreted as another modelling grid.

`mapping` is a long data frame containing:

- `subtotal_id`: a reference to one subtotal.
- `row`: a one-based row number in the original main data stored in `mod`.

For example, rows 101 and 102 might be the missing female counts for ages
80–84 and 85–89 in one year; both map to a single observed count for 80–89.
The mapping is binary membership, not a collection of allocation weights.

Row numbers refer to the data supplied when constructing the model, before
any internal filtering or aggregation. Resolve and store the mapping at setter
time so that internal row reordering cannot change its meaning. Documentation
must make this row-reference convention explicit.

Initially require an explicit mapping. Users can construct it by joining on
identifying columns and an age-group mapping, using existing data tools.
Automatic construction from classifications, or an alternative interface based
on stable cell identifiers, can be considered later without changing the
likelihood design.

Calling the setter on a fitted model unfits it, following existing setters.
A second call replaces the existing subtotal specification with a message.
Allow `set_subtotals(mod, subtotals = NULL)` to remove the specification.

## Validation

Check at setter time, and recheck relevant compatibility conditions at fitting:

1. The model has the supported distribution and options.
2. Subtotal identifiers are unique; counts are finite, non-negative integers.
3. Every subtotal has at least one mapping row. All references exist, row
   indices are valid integers, and duplicate mapping pairs are rejected.
4. Every mapped main-data outcome is `NA`.
5. No main-data row belongs to more than one subtotal.
6. Every mapped row has usable exposure, model predictors and covariates.
   Do not silently drop a mapped cell because its exposure or predictor is
   missing. The main-data classification must contain the relevant detailed
   cells even when all their outcomes are missing.
7. If all exposures in a group are zero, its subtotal must also be zero.
   A positive subtotal in such a group is impossible and should raise an error.

Missing outcomes need not all be mapped: ordinary wholly unobserved cells
remain permitted. A subtotal mapped to one missing cell is also valid.

For the first version, a subtotal cannot include an individually observed
outcome. If a published subtotal includes known component counts, the user
can subtract those counts and map the residual subtotal to the missing cells.
This is exact under the Poisson model, provided the definitions match and the
residual is non-negative. Automatic residual construction can be added later.

Overlapping subtotal likelihoods cannot simply be multiplied: their counts
are dependent. Reject such inputs rather than treating them as independent.

## Statistical model

Conditional on model parameters, let detailed counts be independent:

\[
Y_i \sim \operatorname{Poisson}(\mu_i),
\qquad \mu_i = E_i\exp(\eta_i).
\]

Let \(O\) be the individually observed cells and \(G_g\) the missing
cells belonging to subtotal \(g\). Its observed count has distribution

\[
S_g \sim \operatorname{Poisson}(M_g),
\qquad M_g = \sum_{i\in G_g}\mu_i.
\]

The log likelihood is

\[
\ell = \sum_{i\in O}\log p(Y_i\mid\mu_i)
       + \sum_g\log p(S_g\mid M_g).
\]

The two sets of terms concern disjoint underlying counts. No individual
likelihood term is added for a mapped missing outcome. No latent discrete
counts, allocation parameters, WPP death proportions or allocation sampling
are required during fitting.

Subtotals identify sums, not the within-group age distribution. The remaining
detailed data and the model's priors determine how strongly individual rates
are identified. Posterior uncertainty should reflect this reduced information.

## R and TMB changes

Store the subtotal observations and validated membership mapping with the
model. Internally represent membership by a sparse matrix \(A\), with one
row per subtotal and columns referring to the detailed predictor rows needed
for their means. Compute \(M=A\mu\). An equivalent compact index-list
implementation could be benchmarked; no dense subtotal-by-cell matrix is
needed.

Current code locations relevant to a future implementation:

- `R/make-inputs.R`: `get_is_in_lik()` and `make_data_df()` currently remove
  rows with missing outcomes; `make_outcome_offset_matrices()` constructs
  predictor matrices from the retained data.
- `R/fit.R`: `make_fit_data()` assembles the TMB inputs.
- `src/bage.cpp`: the objective constructs linear predictors and evaluates a
  cellwise likelihood.
- `R/bage_mod-methods.R`: `can_aggregate()` controls aggregation across rows
  with identical predictors.
- `R/make-outputs.R`: `impute_outcome_true()` currently imputes missing
  Poisson counts independently conditional on parameter draws.

Separate rows needed to evaluate model means from rows contributing an
individual observation. Retain directly observed rows and mapped missing rows
in the TMB predictor inputs; pass explicit indices for individual likelihood
terms. Missing rows that contribute to neither can retain the existing
post-fitting prediction treatment. Never pass missing outcomes to `dpois()`.

Keep the current path unchanged when no subtotals are attached. Initially
disable automatic row aggregation for models with subtotals so that mapping
indices remain simple and reliable. Existing matrix and covariate construction
can otherwise be reused. Correct aggregation could be restored as an
optimisation after the basic implementation is established.

In TMB, calculate detailed means for mapped cells, sum them according to the
mapping and add one Poisson likelihood term per subtotal. The existing prior
structure remains unchanged; no additional model parameters are required.
Guard zero-mean groups, and assess numerical stability of summing exponentiated
predictors using the same standards as the existing Poisson calculations.

## Outputs, imputation and prediction

Rates, effects and forecasts remain on the main data grid. Display the number
of observed subtotals and mapped missing cells when printing the model, and
preserve their provenance so that inferred detail is distinguishable from
observed detail.

When imputing the missing counts underlying an observed subtotal, condition
on that subtotal as well as the posterior parameter draw:

\[
(Y_i:i\in G_g)\mid S_g,\mu
\sim \operatorname{Multinomial}
\left(S_g,\left\{\mu_i/M_g:i\in G_g\right\}\right).
\]

Each imputed draw must sum exactly to the observed subtotal. Zero subtotals
produce all-zero component counts. Unmapped missing outcomes retain ordinary
conditional Poisson imputation. This post-fitting allocation does not add a
Monte Carlo step to the likelihood or parameter estimation.

Distinguish these conditional imputations from posterior predictive
replicates: replicate detailed counts for a new observation are independent
Poisson draws conditional on parameters, and their subtotal is allowed to vary.
Future forecasts are not constrained to historical observed subtotals.
Subtotal-level predictive checks should compare replicated totals with the
observed totals. Review simulation and output methods for this distinction
before declaring the feature complete.

## Computation and warning

Do not impose an arbitrary maximum number or percentage of subtotal cells.
The cost depends on the number and size of groups, the effects they connect,
and the resulting Hessian sparsity and Cholesky fill-in. Even a small number
of very broad totals can be costly. Modest groups within one sex and year are
promising for the mortality application, but feasibility needs measurement.

Issue a warning when fitting a model with subtotals, along these lines:

> Subtotals can substantially increase computation time and memory requirements.
> Some models may become infeasible to fit. Consider testing the specification
> on a smaller dataset first.

Emit this once per fit, not during objective evaluations. Preserve existing
warnings about convergence and numerical approximation. The warning is
information for the user, not an approval prompt or a restriction on fitting.

Reference: TMB documentation on sparsity and the effect of adding observations:
https://kaskr.github.io/adcomp/Sparsity.html

## Verification before release

- Compare objective values and derivatives with a direct R implementation of
  the Poisson subtotal likelihood on small examples.
- Check exact equivalence to the ordinary model when every subtotal covers
  one missing cell, including parameter estimates and posterior calculations.
- Check a small aggregated example against numerical integration or another
  suitable reference, to distinguish implementation errors from approximation
  effects when within-group rates are weakly identified.
- Verify rejection of unsupported options, overlapping mappings, observed
  mapped cells, invalid counts, and missing predictor/exposure inputs.
- Check zero subtotals, impossible positive totals at zero exposure, unmapped
  missing cells, row ordering, covariates, setters, unfitting and saved objects.
- Verify that imputed draws respect totals exactly and that forecasts and
  posterior predictive replicates remain unconstrained by historical totals.
- Demonstrate unchanged results and computation paths for models without
  subtotals.
- Benchmark runtime, peak memory, derivative construction and factorisation
  on realistic country models while varying the proportion and breadth of
  coarse groups. Check both ends of the fitting period, as in Korea and Israel.
- Recreate coarse observations from detailed data and assess recovery of rates
  and forecasting calibration. Keep this distinct from the eventual comparison
  of 20-year and 25-year COVID modelling windows.

## Suggested development order

1. Prototype the exact subtotal likelihood and sparse mapping in a small TMB
   example; establish numerical behaviour and computational cost.
2. Add the model setter, validation, standard fitting and subtotal-aware
   imputation while preserving the existing path for models without subtotals.
3. Exercise the design on the mortality application and document limitations.
4. Reconsider mapping conveniences and performance optimisations after the
   first implementation is reliable. Additional distributions, data models,
   confidentialisation and overlapping margins remain separate future work.

