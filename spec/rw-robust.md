# Robust random walks: t-distributed innovations

Done (2026-12-03). Implemented on branch `rw-robust` (off `dev` at
928919a), merged into `dev` and deleted.

## Problem

Priors built on random walks draw every innovation from a normal
distribution, e.g. in `RW()`

    alpha_j ~ N(alpha_{j-1}, tau^2),   tau ~ N+(0, s^2).

A single large jump (a war, a pandemic, a change in definitions)
forces tau up for the whole series, so the rest of the series is
under-smoothed and forecast intervals widen. Letting
innovations follow a t distribution with fixed, user-chosen degrees
of freedom allows occasional large jumps while keeping most steps
small. The normal stays the default.

## Where the innovations are (current code)

C++ (`src/bage.cpp`): every innovation term is a `dnorm(..., sd_innov)`
inside one of these functions.

| Prior(s)                       | Class(es)                                   | C++ function(s)                      |
|--------------------------------|---------------------------------------------|--------------------------------------|
| `RW()`                         | `rwrandom`, `rwzero`                        | `logpost_rwrandom`, `logpost_rwzero` |
| `RW_Seas()`                    | `rw{random,zero}seas{fix,vary}`             | call `logpost_rwrandom`; seasonal part in `logpost_seasvary` |
| `RW2()`                        | `rw2random`, `rw2zero`                      | `logpost_rw2random`, `logpost_rw2zero` |
| `RW2_Seas()`                   | `rw2{random,zero}seas{fix,vary}`            | call `logpost_rw2random`             |
| `RW2_AR()`, `RW2_AR1()`        | `rw2randomar`, `rw2zeroar`                  | `logpost_rw2random`; inline in `logpost_rw2zeroar` |
| `RW2_Infant()`                 | `rw2infant`                                 | `logpost_rw2infant`                  |
| `DRW()`, `DRW2()`              | `drw{random,zero}`, `drw2{random,zero}`     | `logpost_drw*`                       |
| `SVD_RW()`, `SVD_RW2()`        | `svd_rw{random,zero}`, `svd_rw2{random,zero}` | via the RW functions               |
| `SVD_DRW()`, `SVD_DRW2()`      | `svd_drw*`, `svd_drw2*`                     | via the DRW functions                |
| `Sp()`                         | `spline`                                    | `logpost_spline` = `logpost_rw2random` |

R:

- Simulation: `draw_vals_rw()`, `draw_vals_rw2()`, `draw_vals_drw()`,
  `draw_vals_drw2()`, `draw_vals_seasvary()` (`R/sim.R`), plus
  inline draws in `draw_vals_effect.bage_prior_rw2infant()`.
- Forecasting: `forecast_rw()`, `forecast_rw2()`, `forecast_drw()`,
  `forecast_drw2()`, `forecast_rw2_ar()`, `forecast_seasvary()` and
  the `_svd` variants (`R/forecast.R`).
- Constructors, `new_bage_prior_*()`, `str_call_prior()` methods,
  help pages, `priors` overview, maths vignette, NEWS.

Tools available: TMB `dt(x, df, give_log)` (standard t);
`stats::rt()`; `rvec::rt_rvec()` (rvec 1.0.5).

## Decisions

1. **Scope: every prior with "RW" in its name (option A).** `RW()`,
   `RW2()`, `RW_Seas()`, `RW2_Seas()`, `RW2_AR()`, `RW2_AR1()`,
   `RW2_Infant()`, `DRW()`, `DRW2()`, `SVD_RW()`, `SVD_RW2()`,
   `SVD_DRW()`, `SVD_DRW2()`. Built in stages: `RW()` and `RW2()`
   first, to set the pattern, then the rest.
   - Rejected: (B) only `RW()`, `RW2()` and their SVD versions,
     extending on demand (leaves the package uneven); (C) also `Sp()`
     (a jump in a spline coefficient has no clear meaning, since
     smoothness comes from the basis).
   - Seasonal innovations and `RW2_Infant()`: settled by decision 4.

2. **Interface: one argument, `df` (option A).** Default changed
   from `Inf` to `NULL` in decision 6; `NULL` (and `Inf`) give the
   normal model of current versions, and use the existing `dnorm()`
   code path, not `dt()` with infinite df.
   `df` goes last in each constructor's argument list (after `con`),
   so existing positional calls keep working; the help describes it
   next to `s`.
   - Rejected: (B) `innov = c("norm", "t")` plus `df` (`df` ignored
     under `"norm"`, needing extra checks and messages); (C) separate
     constructors such as `RW_T()` (13 new exports, with help and
     See also entries).
   - Name: `df` chosen over `nu` (standard in `stats::rt()` and
     brms), despite its visual similarity to `sd`.

3. **tau is the scale of the t (option A).**
   alpha_j = alpha_{j-1} + tau eps_j, eps_j ~ t_df. Log density
   `dt(diff / tau, df, true) - log(tau)`. Any `df > 0` is valid.
   Innovation variance is tau^2 df / (df - 2) for df > 2, infinite
   otherwise; typical step sizes stay near tau as `df` changes, with
   extra variance coming from rare large jumps. `s` is the scale of
   a half-normal prior on a scale parameter. Help and the maths
   vignette say so, and give the innovation sd for df > 2.
   - Rejected: (B) tau is the innovation sd, eps_j ~ t_df
     sqrt((df - 2) / df) (requires df > 2, rules out Cauchy; at fixed
     tau, lowering df shrinks typical steps, so `df` changes the
     smoothness of the bulk of the series).

4. **Rule: the innovations in the random walk are t-distributed;
   nothing else is.** Stated in terms of the model as the help
   describes it, not the code.
   - Covers the `sd = 0` versions without special cases: the help
     defines beta_1 ~ N(0, sd^2), so `sd = 0` fixes beta_1 at 0, and
     beta_2 ~ N(beta_1, tau^2) is an ordinary innovation. Likewise
     `RW2(sd = 0)`, `DRW*()`, and the first difference in
     `RW2_Infant()`.
   - Initial values (`sd`, `sd_slope`) stay normal: they are not
     innovations.
   - AR components (`RW2_AR()`, `RW2_AR1()`) stay normal: not part
     of the random walk.
   - Seasonal effects (`RW_Seas()`, `RW2_Seas()`) stay normal, even
     when `s_seas > 0` makes them a random walk: the help calls alpha
     "the random walk" and lambda "the seasonal effect". The help for
     these priors says explicitly that `df` does not affect the
     seasonal effects. A `df_seas` argument can be added later
     without breaking anything (default `NULL`).
   - `RW2_Infant()` is included.
   - Rejected: same `df` for trend and seasonal effects (ties two
     different things together); `df_seas` now (more code paths in
     `logpost_seasvary()`, simulation and forecasting, without
     demand).

5. **`df` is a single number > 0, `Inf` allowed (option A).** No
   lower limit beyond what the maths requires, and no warning for
   small values. Help gives guidance on typical values (e.g. 3-7 for
   occasional jumps; `df = 1` is Cauchy).
   - Rejected: (B) `df >= 1` (arbitrary cutoff, though below 1
     forecasts become extreme and the Laplace approximation can
     struggle); (C) `df > 2` (only needed if tau were the sd,
     rejected in decision 3); warning for `df < 1` (noise on a
     deliberate choice).

6. **`df` is a field of the existing classes (option A); default
   `NULL`.**
   - **Default `df = NULL`** (amends decision 2), meaning normal
     innovations. Many users will not know that a normal is a t with
     infinite df, so `Inf` as a default would be unclear. `Inf`
     remains a valid value (decision 5): same model as `NULL`, but
     labelled as a t (useful in loops such as
     `for (df in c(1, 4, Inf))`).
   - **Naming rule:** `df = NULL` -> tau is called `sd`; any
     non-`NULL` `df` (including `Inf`) -> tau is called `scale`. The
     rule follows what the user asked for. Applies to
     `components()` output and the help's maths.
   - **`specific$df`** holds `NULL` or the number: the source of
     truth for printing, naming and help. Old saved objects have no
     `df` field, so `prior$specific$df` is `NULL`: they read as
     normal priors with `sd`.
   - **TMB constants** are always numeric (a double vector passed to
     TMB, where a `NULL` element would vanish and shift positions).
     `NULL` becomes `Inf`, which gives the same density. `df` goes
     straight after `scale` in the RW block of each class's
     constants; C++ functions that slice `consts` by position (e.g.
     `logpost_rw2randomseasfix()`, `logpost_rw2randomar()`) are
     adjusted to match, and tests check each class's layout. For RW
     classes the constants are computed from `specific`, not stored
     (decision 8).
   - **C++ helper `log_dinnov(diff, sd_innov, df)`:** `dnorm()` if
     `df` is infinite (`isfinite(asDouble(df))`), else
     `dt(diff / sd_innov, df, true) - log(sd_innov)`. Replaces every
     `dnorm(..., sd_innov)` on a random-walk innovation. `df` is
     data, so branching on it is safe for AD. Placed under its own
     section heading in `bage.cpp`.
   - **R helper `draw_innov(n, sd, df)`:** `rnorm()` or `sd * rt()`
     (`NULL` treated as `Inf`), with an rvec counterpart for
     forecasting (question 7).
   - **Accessors** that find tau in `components()` by name (e.g.
     `get_from_comp_sd()`, used in forecasting) look for `sd` or
     `scale` according to `specific$df`.
   - **`str_call_prior()`** shows `df` only when it is not `NULL`,
     so existing priors print as before.
   - Rejected: (B) new classes such as `bage_prior_rwrandom_t`
     (roughly doubles 30 classes and their methods for one number);
     (C) `df` in `specific` only, passed through a separate data
     vector (a new channel every prior must fill).

7. **Simulation and forecasting use t innovations (option A).**
   - Simulation: `draw_vals_rw()`, `draw_vals_rw2()`,
     `draw_vals_drw()`, `draw_vals_drw2()` and the inline draws for
     `RW2_Infant()` get a `df` argument and draw innovations with
     `draw_innov()`. Initial values stay normal (decision 4).
   - Forecasting: innovations are `sd * rvec::rt_rvec(n, df)`, so
     forecasts are draws from the fitted model, consistent with
     `generate()` and `report_sim()`. Help for `df` explains that
     small values give occasional large jumps in forecasts too,
     visible in outer quantiles (and that for `df <= 1` the forecast
     mean does not exist; quantile-based summaries are fine).
   - Rejected: (B) forecast with normal innovations (treats past
     jumps as one-offs, so forecasts are not draws from the fitted
     model); (C) user choice via a `forecast()` argument (new
     interface without demand).
   - Confirmed: `df = Inf` is allowed from users, and `Inf` is the
     internal representation of normal innovations (decision 6).

8. **Printing, `components()` and saved objects; constants computed
   from `specific` (option A).**
   - Printing and naming follow decision 6: `str_call_prior()` shows
     `df` only when not `NULL`; `levels_hyper()` returns `"sd"` or
     `"scale"` (seasonal priors: `c("sd_seas", "sd")` or
     `c("sd_seas", "scale")`) according to `specific$df`; accessors
     that find tau by name (`get_from_comp_sd()`, `level == "sd"` in
     `R/accessor-functions.R`) follow the same rule.
   - RW classes get `const()` methods that build the TMB constants
     from `specific`, with a missing or `NULL` `df` giving `Inf`. The
     `const` field is no longer stored for these classes, so
     `specific` is the single source of truth and the layout lives in
     one place per class. `make_const()` and `make_terms_const()`
     already go through the `const()` generic, and nothing else reads
     `prior$const`. Other prior classes are unchanged.
   - Consequence: objects saved by older versions refit, print,
     forecast and give components correctly (labels `sd`), with no
     version check.
   - Rejected: (B) treat RW priors without `df` as old in
     `check_old_version()` (locks users out of every saved model with
     a random walk, since the check guards `components()`,
     `augment()`, `forecast()`, `fit()` and others); (C) store `df`
     in `const` with no special handling (old objects would refit
     with misread constants, silently).

9. **Documentation, tests and validation.**
   - Help: `@param df` written once in `RW()`, inherited by the other
     constructors (`@inheritParams RW`). Says `NULL` (default) gives
     normal innovations; a number gives t innovations with tau a
     scale; guidance on values (3-7 for occasional jumps, `1` is
     Cauchy).
   - Help maths (option (a)): one shared section,
     "t-distributed innovations", in `RW()`, pulled into the others
     with `@inheritSection RW`: when `df` is supplied, each innovation
     N(., tau^2) becomes a t with `df` degrees of freedom, location
     ., scale tau; nothing else changes. `RW_Seas()` and `RW2_Seas()`
     add that `df` does not affect the seasonal effects.
     - Rejected: t variants of each page's equations (13 sets to keep
       in step).
   - `priors` overview page: unchanged (option (b)). `df` is an option
     of existing priors, not a feature that needs a column or
     paragraph there; it is found through each prior's help and the
     maths vignette.
   - Maths vignette (`vig02_math.Rmd`): subsection under "General
     features" with the t density, scale versus sd
     (sd = tau sqrt(df / (df - 2)) for df > 2) and forecasting; one
     linking line in each of the `RW()`, `RW2()`, `DRW()`, `DRW2()`
     sections.
   - Examples: one `df = 4` example per constructor.
   - NEWS: one entry, including the `sd` -> `scale` labelling rule.
   - Messages: new `check_df()` (existing `check_scale()` rejects
     `Inf`), following the global message conventions.
   - Tests: constructors (valid and invalid `df`: `NULL`, positive,
     `Inf`, zero, negative, length > 1, `NA`); `const()` layout per
     class, and an old-style prior without `df` gives the same
     constants as `df = NULL`; TMB versus R (`dt()`) for each changed
     `logpost_*` path, following `test-ar-stationary.R`, and
     unchanged values for `df = NULL`; `levels_hyper()`,
     `str_call_prior()`, accessors; `draw_vals_*()` and
     `forecast_*()` quantiles against `qt()` (fixed seed), and
     `NULL` reproduces current output; a `df = 4` version of each
     prior in `test-all-priors.R`.
   - Validation (option (c)): `dev/rw-robust/validate.R` (new `dev/`
     folder, excluded in `.Rbuildignore`). Fits a series with a known
     jump under `df = NULL` and `df = 4`, runs `report_sim()`, and
     checks that the t version recovers the jump with a smaller tau.
     Results summarised in this spec.

## Implementation steps

Each step is one commit (or a few) on `rw-robust`, with tests
passing. Each prior step covers the constructor, `specific$df`,
`const()` methods, C++, `levels_hyper()`, `str_call_prior()`,
simulation, forecasting, help, and tests (including a `df = 4`
version in `test-all-priors.R`).

1. **Helpers (done).** R: `check_df()`; `df_innov(prior)`, which
   turns `specific$df` (`NULL`, or absent in old objects) into the
   number used internally (`Inf` for normal); `draw_innov(n, sd, df)`
   and `draw_innov_rvec()`, which take a numeric `df` (so the
   `NULL` -> `Inf` conversion lives only in `df_innov()`) and give
   draws identical to `rnorm()` / `rnorm_rvec()` when `df = Inf`.
   `get_from_comp_sd()` accepts level `sd` or `scale` (internal error
   if neither or both), so it needs no `prior` argument. C++:
   `log_dinnov()` under section "Random-walk innovations".
   - The shared help text moves to step 2: documenting `df` before
     `RW()` has the argument would fail `R CMD check`.
   - `RW2_AR()` names its RW hyper-parameter `sd_rw`: under decision 6
     it would become `scale_rw`, with `get_from_comp_sd_rw()` adjusted
     to match. Confirm at step 5.
2. **`RW()` and `SVD_RW()` (done).** (`rwrandom`, `rwzero`,
   `svd_rwrandom`, `svd_rwzero`.) The SVD classes pass their
   constants straight to `logpost_rwrandom()` / `logpost_rwzero()`,
   so their layout changed in the same step. The four `RW_Seas()`
   classes also call `logpost_rwrandom()`: their C++ passes
   `DF_NORMAL` (infinity) in the RW constants until step 4.
   - Constants: `rwrandom`/`svd_rwrandom` `(scale, df, sd)`;
     `rwzero`/`svd_rwzero` `(scale, df)`. No `const` field stored.
   - New helpers: `nm_sd_innov()` (`"sd"` / `"scale"`, used by
     `levels_hyper()` and `draw_vals_hyper()`, whose list names
     become level labels for unfitted models), `str_call_args_df()`,
     `print_prior_slot_df()` (print shows `df` only when supplied).
   - `draw_vals_rw()` and `forecast_rw()` take a required `df`; all
     callers pass `df_innov(prior)` (or `df_innov(x)` in `generate()`
     methods), including seasonal priors, which give `Inf`.
   - With `df = Inf`, `draw_vals_rw()` matches the old normal draws
     only up to rounding (~1e-16): `rnorm(mean = m, sd = s)` computes
     `m + s * z` differently (likely a fused multiply-add) from
     `m + (s * z)`. `draw_innov()` on its own is identical to
     `rnorm(sd = s)`.
   - Tests: TMB versus R for `RW()` (random, zero, interaction),
     `SVD_RW()`, and `df = Inf` versus `NULL` (new file
     `test-rw-robust.R`; `make_obj_no_data()` moved to `helper.R`);
     a check that the TMB test fails when R uses the wrong density;
     constructors, `const()` (including old-style priors),
     `levels_hyper()`, `draw_vals_hyper()` names, printing,
     `str_call_prior()`, `draw_vals_rw()`, `forecast_rw()`; `df`
     versions in `test-all-priors.R`.
   - Testing note: the parallel `report_sim()` test runs workers that
     load the *installed* bage, so it fails (old C++, new constants)
     unless the branch is installed. Run the suite with `R_LIBS`
     pointing at a scratch install of the branch.
3. **`RW2()` and `SVD_RW2()` (done).** (`rw2random`, `rw2zero`,
   `svd_rw2random`, `svd_rw2zero`.) Constants: random
   `(scale, df, sd, sd_slope)`; zero `(scale, df, sd_slope)`.
   `logpost_rw2random()` is also called by `Sp()`, `RW2_AR()` and the
   `RW2_Seas()` classes: their C++ inserts `DF_NORMAL` after `scale`
   (new C++ helper `insert_df_normal()`, or explicit construction
   for the `rw2zeroseas*` classes). `Sp()` keeps normal innovations
   permanently. The inline RW2 innovations in `logpost_rw2zeroar()`
   are untouched until step 5.
   - `draw_vals_rw2()` and `forecast_rw2()` take a required `df`;
     callers pass `df_innov()` (giving `Inf` for priors without
     `df`).
   - Partial matching: `specific$sd` matches `sd_slope` when a prior
     has no `sd` field (first caught as a bug in the new R reference
     for `rw2zero`). The new helpers read `specific[["df"]]`.
   - Regression check: `dev/rw-robust/regress-objective.R` computes
     TMB's objective at random parameter values for 20 priors that
     share random-walk code (seasonal, AR, `Sp()`, `RW2_Infant()`,
     DRW, plus `RW()` and `RW2()` with `df = NULL`). Identical before
     and after this step.
   - Tests: TMB versus R for `RW2()` (random, zero, interaction,
     normal), `SVD_RW2()`, and `Sp()` (still normal); unit tests as
     in step 2; `df` versions in `test-all-priors.R`.
4. **`RW_Seas()`, `RW2_Seas()` (done).** (`rw{random,zero}seas{fix,vary}`,
   `rw2{random,zero}seas{fix,vary}`.) `df` goes into the constants
   after `scale`, e.g. `rwrandomseasvary`
   `(n_seas, scale_seas, sd_seas, scale, df, sd)`; the C++ reads it
   in place of `DF_NORMAL`. Only `RW2_AR()` (until step 5) and `Sp()`
   still insert `DF_NORMAL`.
   - New helper `make_const_rw(prior, nms)` builds a named constants
     vector from `specific`, with `"df"` from `df_innov()`. The
     `const()` methods for all 16 random-walk classes now use it.
   - Help: inherits the "t-distributed innovations" section and `df`
     from `RW()`; the description says seasonal effects keep normal
     innovations.
   - Tests: TMB versus R for all eight classes, by setting the
     seasonal effects (and, for the zero classes, the first element
     of each series, which they treat as a seasonal effect) to zero,
     so that the change in the objective from `df` equals the
     difference between t and normal densities over the trend's
     innovations; `df = Inf` versus `NULL`; unit tests as in step 2;
     `df` versions in `test-all-priors.R`. Regression check
     identical for the 20 priors.
   - Found while adding print snapshots: a duplicate definition of
     `print.bage_prior_rw2zeroseasfix()` (really the method for
     `rw2zeroseasvary`) overrode the correct one, so `RW2_Seas(s_seas
     = 0, sd = 0)` printed `s_seas: NULL` and `RW2_Seas(s_seas = 1,
     sd = 0)` printed `sd: NULL`. Fixed in a separate commit.
5. **`RW2_AR()`, `RW2_AR1()` (done).** (`rw2randomar`, `rw2zeroar`;
   the latter has its RW2 innovations inline.) Constants: random
   `(scale_rw, df, sd, sd_slope, shape1, shape2, min, max, scale_ar)`;
   zero `(scale_rw, df, sd_slope, shape1, ..., scale_ar)`, built by
   `make_const_rw()`; no `const` field stored. Only `Sp()` still
   inserts `DF_NORMAL`.
   - Confirmed: the RW hyper-parameter is `sd_rw` without `df` and
     `scale_rw` with it (new helper `nm_sd_innov_rw()`), in
     `levels_hyper()`, `draw_vals_hyper()` and `transform_hyper()`
     (whose names now follow `levels_hyper()`).
     `get_from_comp_sd_rw()` accepts either, with internal errors
     if neither or both.
   - The AR part keeps normal innovations; the help says so.
   - Tests: TMB versus R for both classes with `df` (AR part held at
     zero), `df = Inf` versus `NULL`; unit tests as in step 2; `df`
     versions in `test-all-priors.R`. Regression check identical
     for the 20 priors (against the commit with the bug fix below).
   - Bug found and fixed first, in a separate commit (agreed): the
     C++ for `rw2zeroar` gave the trend's second value
     N(0, tau^2) and its first difference N(0, sd_slope^2), with
     second differences starting one step late. The R code
     (simulation, `generate()`, forecasting) gives the second value
     N(0, sd_slope^2) and second differences from the third value,
     as in the other RW2 priors. The C++ now matches R. Fits from
     `RW2_AR(sd = 0)` and `RW2_AR1(sd = 0)` change. Needs a NEWS
     entry (step 8). New TMB-versus-R tests for both classes, which
     fail on the old C++.
6. **`RW2_Infant()` (done).** (`rw2infant`.) Constants
   `(scale, df, sd_slope)`, built by `make_const_rw()`. Both
   innovation terms in `logpost_rw2infant()` use `log_dinnov()`; the
   infant indicator keeps its N(0, 1) prior. Hyper-parameter `sd` /
   `scale`, as in step 2. C++ and R (`draw_vals_effect()`) checked
   to agree before the change.
   - Help fixed first, in a separate commit: a garbled paragraph
     about a non-existent `sd` argument, and the general
     second-difference line started at j = 3 instead of 4.
   - The inherited t-innovations section mentions forecasts, which
     do not apply to an age prior; left as is, since the section is
     shared.
   - Tests: TMB versus R (main effect and interaction; `df` NULL, 3,
     1); unit tests as in step 2; `df` versions in
     `test-all-priors.R`. Regression check identical for the 20
     priors.
7. **`DRW()`, `DRW2()`, `SVD_DRW()`, `SVD_DRW2()` (done).**
   (`drw{random,zero}`, `drw2{random,zero}` and their `svd_`
   versions, which share the C++ functions.) Constants, built by
   `make_const_rw()`: random `(scale, df, sd, shape1, shape2, min,
   max)`; zero `(scale, df, shape1, ...)`; RW2 versions add
   `sd_slope` after `sd`. No `const` field stored. Every innovation
   in the four `logpost_drw*()` functions uses `log_dinnov()`,
   including the first free value of the `sd = 0` versions
   (decision 4). Hyper-parameters `sd`/`scale` and `coef`.
   `draw_vals_drw()`, `draw_vals_drw2()`, `forecast_drw()` and
   `forecast_drw2()` take a required `df`. C++ and R checked to agree
   before the change. With this step, the only innovations still
   drawn or evaluated as normal are the seasonal effects (decision 4)
   and `Sp()` (decision 1).
   - Fixed first, in separate commits: `SVD_DRW2()` named `s` in
     errors about `sd`; help typos in `DRW2()` (general term started
     at j = 2) and on the `SVD_AR` page (`SVD_RW2()` listed for
     `SVD_DRW2()`, beta for alpha in the `SVD_AR()` equation, `n_coef`
     attributed to `SVD_RW()`).
   - Tests: TMB versus R for all eight classes (`df` NULL, 3, 1 for
     DRW/DRW2; NULL, 4 for the SVD versions), which fail if the R
     reference ignores `df`; `df = Inf` versus `NULL`; unit tests as
     in step 2, plus `forecast_term()` and `forecast_drw_svd()`
     passing `df`; `df` versions in `test-all-priors.R`. Regression
     check identical for the 20 priors.
8. **Maths vignette and NEWS (done).** New subsection "t-distributed
   innovations" (`sec:t-innov`) under "General features": the t
   density, which parts of each model stay normal, scale versus sd,
   the `"scale"` / `"scale_rw"` labels, and forecasting. Linking line
   in the `RW()`, `RW2()`, `DRW()` and `DRW2()` model sections; `df`
   added to the code block and argument list of every prior that has
   it, and mentioned for the other dynamic SVD priors. NEWS: a "New
   features" entry, and bug-fix entries for the `rw2zeroar` C++, the
   `RW2_Seas()` print methods, the error messages naming the wrong
   argument, and the help and vignette corrections.
   - Fixed first, in a separate commit: vignette errors (`V_m` for
     `U_m`; `sd` missing from the `RW()` call; `v` missing and wrong
     `n_comp` default in the `SVD_RW()` call; prior for tau missing
     from `DRW()`; the section on other dynamic SVD priors did not
     name `SVD_DRW()`, `SVD_DRW2()` or `SVD_Lin()`).
9. **Validation (done).** `dev/rw-robust/validate.R` (about 2.5
   minutes). Poisson series, 40 periods, log rate = smooth trend plus
   a level jump of 0.5 at period 26; 5 seeds; population 1e4 (noisy,
   about 180 deaths per period) and 1e6 (precise).

   **Part 1: known jump.** Averages over seeds (tau is the posterior
   median of `sd` or `scale`; jump is the estimated change in log
   rate at the jump; RMSE is for log rates more than 2 periods from
   the jump):

   | popn | prior         | tau    | jump (true 0.50) | 95% width of jump | RMSE away | 95% coverage away |
   |------|---------------|--------|------------------|-------------------|-----------|-------------------|
   | 1e4  | `RW()`        | 0.080  | 0.34             | 0.30              | 0.042     | 0.99              |
   | 1e4  | `RW(df = 4)`  | 0.047  | 0.48             | 0.28              | 0.029     | 0.99              |
   | 1e4  | `RW2()`       | 0.030  | 0.30             | 0.30              | 0.040     | 0.99              |
   | 1e4  | `RW2(df = 4)` | 0.029  | 0.28             | 0.30              | 0.038     | 0.99              |
   | 1e6  | `RW()`        | 0.075  | 0.50             | 0.038             | 0.0063    | 0.99              |
   | 1e6  | `RW(df = 4)`  | 0.013  | 0.50             | 0.034             | 0.0048    | 0.99              |
   | 1e6  | `RW2()`       | 0.037  | 0.50             | 0.037             | 0.0062    | 0.97              |
   | 1e6  | `RW2(df = 4)` | 0.0073 | 0.50             | 0.032             | 0.0037    | 0.99              |

   - `RW(df = 4)` does what the design intends: a smaller tau
     (about 40% smaller with noisy data, 80% with precise data), the
     jump recovered rather than smoothed away (0.48 against 0.34
     with noisy data), and smaller errors away from the jump (by
     23-30%).
   - `RW2(df = 4)` gains nothing with noisy data: a level jump in an
     RW2 shows up as two adjacent second differences of opposite
     sign, which noisy data cannot separate from a smooth bend. With
     precise data it gains as much as `RW()`: tau 5 times smaller,
     RMSE away from the jump 41% smaller.

   **Part 2: calibration** (`report_sim()`, 30 periods, intercept
   fixed at 0, `s = 0.1`, about 20 deaths per period, 200 simulated
   datasets per setting, the same datasets for both estimation
   models). Corrected 2026-12-03: the first version of this part
   reused one simulated dataset 200 times, because `report_sim()`
   simulates from seeds stored in the model, and the script set only
   the global seed; it now calls `set_seeds()` for each simulation
   (see `spec/coverage-diagnosis.md`).

   | simulated with | estimated with | failed | time effect 50% / 95% coverage | mean 95% width | tau 95% coverage | `.fitted` 50% / 95% coverage |
   |----------------|----------------|--------|--------------------------------|----------------|------------------|------------------------------|
   | `RW(df = 4)`   | `RW(df = 4)`   | 1      | 0.49 / 0.93                    | 5.40           | 0.71             | 0.50 / 0.95                  |
   | `RW(df = 4)`   | `RW()`         | 0      | 0.49 / 0.93                    | 0.99           | -                | 0.50 / 0.95                  |
   | `RW()`         | `RW()`         | 0      | 0.52 / 0.95                    | 0.95           | 0.81             | 0.50 / 0.95                  |
   | `RW()`         | `RW(df = 4)`   | 0      | 0.51 / 0.95                    | 0.95           | -                | 0.50 / 0.95                  |

   - Coverage of the time effect and of `.fitted` is close to
     nominal in all four settings, slightly lower (0.93) when the data
     come from t innovations.
   - The mean 95% width for t estimated with t (5.40) is dominated by
     a few simulated series with very large jumps, where the t model
     gives wide intervals.
   - Coverage of tau (`sd` or `scale`) is below nominal: 0.81 with
     normal innovations, 0.71 with t. Being studied in
     `spec/coverage-diagnosis.md`.
   - One of 200 fits failed with `df = 4` (data simulated from the
     t prior), with the error described in Part 3.

   **Part 3: fitting failures.** Fits that failed, out of 10 series:

   | prior | df     | popn 1e4 | popn 1e6 |
   |-------|--------|----------|----------|
   | RW    | `NULL` | 0        | 0        |
   | RW    | 4      | 0        | 0        |
   | RW    | 2      | 0        | 0        |
   | RW    | 1      | 4        | 0        |
   | RW2   | `NULL` | 0        | 0        |
   | RW2   | 4      | 0        | 0        |
   | RW2   | 2      | 4        | 0        |
   | RW2   | 1      | 4        | 6        |

   - Each failure is an error from `fit()`: Cholesky factorisation of
     the posterior precision fails, after `TMB::sdreport()` warns of
     NaNs in the standard errors. With t innovations the log
     posterior is not log-concave, so the Hessian at the mode can be
     indefinite.
   - No failures at `df = 4`, the middle of the range the help
     recommends (3-7). Failures at `df = 2` and `df = 1` are common.
     Agreed response (option (a)): one sentence in the shared help
     section and the vignette, "Setting `df` to 2 or less can make
     `fit()` fail." No change to the code; decision 5 stands.
10. **Finish (done).** `R CMD check` with `NOT_CRAN=true`: 0 errors,
    0 warnings, 0 notes; 6,606 tests passed, none skipped. Every
    commit on the branch passed tests, and `dev` had no commits of
    its own, so the merge into `dev` is a fast-forward. Branch
    deleted.

## To come back to later

- **Initial-value sd in seasonal random walks (possible bug, separate
  from this work; issue #129; fixed on `dev`, ad03509).** In `logpost_rwrandomseasfix()`,
  `logpost_rwrandomseasvary()` and the RW2 equivalents
  (`src/bage.cpp`), the random walk's initial-value sd is taken
  from `sd_seas` (comment: "sd_seas, used for sd"), but
  `generate()` / `draw_vals_effect()` for the same classes use
  `sd`. Check whether the C++ is deliberate (e.g. the
  parameterisation of the first seasonal effect) or whether one side
  is wrong.
- **Replace `$` with `[[ ]]` throughout bage (separate piece of work,
  after this one; before the move to dmodel; issue #130).** New global rule
  (CLAUDE.md, "Extracting from lists"). Prompted by partial matching
  found during step 3: `mod$dimnames_term` and two test typos
  (fixed on `dev`, 83217df). Scale: about 1,730 extractions and 150
  assignments in `R/`, 2,450 and 1,490 in `tests/`. Convert from the
  parse tree (`getParseData()`), not regex, file by file with tests
  passing; `R/` before `tests/`. Add a test (skipped on CRAN) that
  fails on any `$` in `R/` or `tests/`, and
  `options(warnPartialMatchDollar = TRUE)` in
  `tests/testthat/setup.R`. Until then, new helpers on this branch
  use `[[ ]]`; edits inside existing functions follow the
  surrounding style.
