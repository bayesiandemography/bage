# Dynamic SVD-Based Priors for Age Profiles or Age-Sex Profiles

Use components from a Singular Value Decomposition (SVD) to model an
interaction involving age and time, or age, sex/gender and time, where
the coefficients evolve over time.

## Usage

``` r
SVD_AR(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  n_coef = 2,
  s = 1,
  shape1 = 5,
  shape2 = 5,
  con = c("none", "by")
)

SVD_AR1(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  min = 0.8,
  max = 0.98,
  s = 1,
  shape1 = 5,
  shape2 = 5,
  con = c("none", "by")
)

SVD_DRW(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  s = 1,
  sd = 1,
  min = 0.8,
  max = 0.98,
  shape1 = 5,
  shape2 = 5,
  con = c("none", "by"),
  df = NULL
)

SVD_DRW2(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  s = 1,
  sd = 1,
  sd_slope = 1,
  min = 0.8,
  max = 0.98,
  shape1 = 5,
  shape2 = 5,
  con = c("none", "by"),
  df = NULL
)

SVD_Lin(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  s = 1,
  mean_slope = 0,
  sd_slope = 1,
  con = c("none", "by")
)

SVD_RW(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  s = 1,
  sd = 1,
  con = c("none", "by"),
  df = NULL
)

SVD_RW2(
  ssvd,
  v = NULL,
  n_comp = 3,
  indep = TRUE,
  s = 1,
  sd = 1,
  sd_slope = 1,
  con = c("none", "by"),
  df = NULL
)
```

## Arguments

- ssvd:

  Object of class `"bage_ssvd"` holding a scaled SVD. See below for
  scaled SVDs of databases currently available in bage.

- v:

  Version of scaled SVD components to use. If no value is supplied, the
  most recent version is used.

- n_comp:

  Number of components from scaled SVD to use in modelling. The default
  is `3`.

- indep:

  Whether to use separate or combined SVDs in terms involving sex or
  gender. Default is `TRUE`. See below for details.

- n_coef:

  Number of AR coefficients in `SVD_AR()`.

- s:

  Scale for the standard deviation in the time series model. Smaller
  values concentrate the coefficients more tightly around the mean of
  that model. See the help for the corresponding time series prior.
  Default is `1`. Must be positive, except in `SVD_Lin()`, where it can
  be `0`.

- shape1, shape2:

  Parameters for prior for partial autocorrelations in `SVD_AR()`, and
  for coefficients in `SVD_AR1()`, `SVD_DRW()`, and `SVD_DRW2()`.
  Defaults are `5` and `5`. Must be positive.

- con:

  Constraints on parameters. Current choices are `"none"` and `"by"`.
  Default is `"none"`. See below for details.

- min, max:

  Minimum and maximum values for autocorrelation coefficient in
  `SVD_AR1()`, `SVD_DRW()`, and `SVD_DRW2()`. Defaults are `0.8` and
  `0.98`. Must lie between `-1` and `1`. The coefficient lies strictly
  between these values.

- sd:

  Standard deviation of initial value for random walks. Default is `1`.
  Can be `0`.

- df:

  Degrees of freedom for innovations in `SVD_RW()`, `SVD_RW2()`,
  `SVD_DRW()`, and `SVD_DRW2()`. If `NULL` (the default), innovations
  are normally distributed. If a positive number, possibly `Inf`,
  innovations have a t distribution with `df` degrees of freedom. See
  below for details.

- sd_slope:

  Standard deviation in prior for initial slope. Default is `1`. Must be
  positive.

- mean_slope:

  Mean in prior for initial slope. Default is `0`.

## Value

An object inheriting from class `"bage_prior"`.

## Details

`SVD_AR()`, `SVD_AR1()`, `SVD_Lin()`, `SVD_RW()`, `SVD_RW2()`,
`SVD_DRW()`, and `SVD_DRW2()` priors assume that, in any given period,
the age profiles or age-sex profiles for the quantity being modelled
looks like they were drawn at random from an external demographic
database. For instance, the `SVD_AR()` prior obtained via

    SVD_AR(HMD)

assumes that profiles look like they were obtained from the [Human
Mortality Database](https://www.mortality.org).

## Mathematical details

An age-profile or age-sex profile in period \\t\\ is a linear function
of the SVD coefficients. The precise relationship depends on whether the
term contains a sex or gender variable, whether it contains any further
variables, and on `indep`:

|  |  |  |
|----|----|----|
|  | `indep = TRUE` | `indep = FALSE` |
| No sex or gender, no other variables | \\\pmb{\beta}\_t = \pmb{F}\pmb{\alpha}\_t + \pmb{g}\\ | \\\pmb{\beta}\_t = \pmb{F}\pmb{\alpha}\_t + \pmb{g}\\ |
| No sex or gender, and other variables | \\\pmb{\beta}\_{u,t} = \pmb{F}\pmb{\alpha}\_{u,t} + \pmb{g}\\ | \\\pmb{\beta}\_{u,t} = \pmb{F}\pmb{\alpha}\_{u,t} + \pmb{g}\\ |
| Sex or gender, no other variables | \\\pmb{\beta}\_{s,t} = \pmb{F}\_s\pmb{\alpha}\_{s,t} + \pmb{g}\_s\\ | \\\pmb{\beta}\_t = \pmb{F}\pmb{\alpha}\_t + \pmb{g}\\ |
| Sex or gender, and other variables | \\\pmb{\beta}\_{u,s,t} = \pmb{F}\_s\pmb{\alpha}\_{u,s,t} + \pmb{g}\_s\\ | \\\pmb{\beta}\_{u,t} = \pmb{F}\pmb{\alpha}\_{u,t} + \pmb{g}\\ |

where

- \\\pmb{\beta}\_t\\ is an age profile or age-sex/gender profile in
  period \\t\\;

- \\\pmb{\beta}\_{s,t}\\ is the age profile for sex/gender \\s\\ in
  period \\t\\;

- \\\pmb{\beta}\_{u,t}\\ is a profile in period \\t\\ for the \\u\\th
  combination of variables other than age, sex/gender, and time;

- \\\pmb{\beta}\_{u,s,t}\\ is a profile for sex/gender \\s\\, and the
  \\u\\th combination of variables other than age, sex/gender, and time.

\\\pmb{F}\\, \\\pmb{F}\_s\\, \\\pmb{g}\\, and \\\pmb{g}\_s\\ are
constructed from a large database of age-specific demographic estimates
by performing an SVD and standardizing. \\\pmb{g}\\ and \\\pmb{g}\_s\\
are the offsets calculated from the \\n\\ components in use. The scaled
SVD stores an offset for every component count, and the prior uses the
one for \\n\\. They have the following form:

|  |  |  |
|----|----|----|
|  | `indep = TRUE` | `indep = FALSE` |
| No sex or gender, no other variables | \\\pmb{F}\\ is \\J \times n\\; \\\pmb{g}\\ has \\J\\ elements | \\\pmb{F}\\ is \\J \times n\\; \\\pmb{g}\\ has \\J\\ elements |
| No sex or gender, and other variables | \\\pmb{F}\\ is \\V \times n\\; \\\pmb{g}\\ has \\V\\ elements | \\\pmb{F}\\ is \\V \times n\\; \\\pmb{g}\\ has \\V\\ elements |
| Sex or gender, no other variables | \\\pmb{F}\_s\\ is \\(J/S) \times n\\; \\\pmb{g}\_s\\ has \\J/S\\ elements | \\\pmb{F}\\ is \\J \times n\\; \\\pmb{g}\\ has \\J\\ elements |
| Sex or gender, and other variables | \\\pmb{F}\_s\\ is \\(V/S) \times n\\; \\\pmb{g}\_s\\ has \\V/S\\ elements | \\\pmb{F}\\ is \\V \times n\\; \\\pmb{g}\\ has \\V\\ elements |

- \\J\\ is the number of elements of \\\pmb{\beta}\_t\\;

- \\V\\ is the number of elements of \\\pmb{\beta}\_{u,t}\\;

- \\S\\ is the number of sexes/genders; and

- \\n\\ is the number of components from the SVD.

Each coefficient vector obeys the recursion below. (Initial values are
omitted.) When `indep` is `TRUE`, the same recursion applies to
\\\pmb{\alpha}\_{s,t}\\ in place of \\\pmb{\alpha}\_t\\, and to
\\\pmb{\alpha}\_{u,s,t}\\ in place of \\\pmb{\alpha}\_{u,t}\\.

|  |  |  |
|----|----|----|
| Prior | No other variables | Other variables |
| `SVD_RW()` | \\\pmb{\alpha}\_t = \pmb{\alpha}\_{t-1} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = \pmb{\alpha}\_{u,t-1} + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_RW2()` | \\\pmb{\alpha}\_t = 2\pmb{\alpha}\_{t-1} - \pmb{\alpha}\_{t-2} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = 2\pmb{\alpha}\_{u,t-1} - \pmb{\alpha}\_{u,t-2} + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_AR()` | \\\pmb{\alpha}\_t = \phi_1\pmb{\alpha}\_{t-1} + \cdots + \phi_n\pmb{\alpha}\_{t-n} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = \phi_1\pmb{\alpha}\_{u,t-1} + \cdots + \phi_n\pmb{\alpha}\_{u,t-n} + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_AR1()` | \\\pmb{\alpha}\_t = \phi\pmb{\alpha}\_{t-1} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = \phi\pmb{\alpha}\_{u,t-1} + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_DRW()` | \\\pmb{\alpha}\_t = \phi\pmb{\alpha}\_{t-1} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = \phi\pmb{\alpha}\_{u,t-1} + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_DRW2()` | \\\pmb{\alpha}\_t = \pmb{\alpha}\_{t-1} + \phi(\pmb{\alpha}\_{t-1} - \pmb{\alpha}\_{t-2}) + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = \pmb{\alpha}\_{u,t-1} + \phi(\pmb{\alpha}\_{u,t-1} - \pmb{\alpha}\_{u,t-2}) + \pmb{\epsilon}\_{u,t}\\ |
| `SVD_Lin()` | \\\pmb{\alpha}\_t = (t - (T+1)/2)\pmb{\eta} + \pmb{\epsilon}\_t\\ | \\\pmb{\alpha}\_{u,t} = (t - (T+1)/2)\pmb{\eta} + \pmb{\epsilon}\_{u,t}\\ |

\\\pmb{\eta}\\ is the \\n\\-vector of slopes, with one element per
component. The time dimension in `SVD_RW()` must have length at least 2.

For details on the time series models, including the initial values, see
[`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md),
[`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md),
[`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md),
[`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md),
[`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md),
[`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md),
and
[`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md).

## Constraints

With some combinations of terms and priors, the values of the intercept,
main effects, and interactions are only weakly identified. This weak
identifiability is typically harmless. However, in some applications,
such as when trying to obtain interpretable values for main effects and
interactions, it can be helpful to increase identifiability through the
use of constraints, specified through the `con` argument.

Current options for `con` are:

- `"none"` No constraints. The default.

- `"by"` Only used in interaction terms that include 'along' and 'by'
  dimensions. Within each value of the 'along' dimension, terms across
  each 'by' dimension are constrained to sum to 0. When the term is the
  sum of two series, such as a random walk and a seasonal effect, or a
  random walk and an AR series, each series sums to zero as well.

## Scaled SVDs of demographic databases in bage

- [`HMD`](https://bayesiandemography.github.io/bage/reference/HMD.md)
  Mortality rates from the [Human Mortality
  Database](https://www.mortality.org).

- [`HFD`](https://bayesiandemography.github.io/bage/reference/HFD.md)
  Fertility rates from the [Human Fertility
  Database](https://www.humanfertility.org).

- [`LFP`](https://bayesiandemography.github.io/bage/reference/LFP.md)
  Labor force participation rates from the
  [OECD](https://data-explorer.oecd.org).

## t-distributed innovations

By default, innovations in the random walk are normally distributed.
Supplying a value for `df` replaces the normal distribution with a t
distribution: each term of the form \\\text{N}(m, \tau^2)\\ in the model
for innovations becomes \\\text{t}\_{\mathtt{df}}(m, \tau^2)\\. Other
parts of the model, such as initial values, are unaffected.

With t-distributed innovations, most steps in the random walk are
similar in size to steps with normal innovations, but occasional steps
are much larger. Setting `df` to small values (especially values of 2 or
less) can cause
[fit()](https://bayesiandemography.github.io/bage/reference/fit.bage_mod.md)
to fail.

When `df` is supplied, \\\tau\\ is a scale parameter, rather than a
standard deviation, and is labelled `"scale"` rather than `"sd"` in the
output of
[components()](https://bayesiandemography.github.io/bage/reference/components.bage_mod.md).
When `df` is greater than 2, the standard deviation of the innovations
is \\\tau \sqrt{\mathtt{df} / (\mathtt{df} - 2)}\\. Otherwise it is
infinite.

## References

- For details of the construction of scaled SVDs see the [Mathematical
  Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
  article

## See also

- [`SVD()`](https://bayesiandemography.github.io/bage/reference/SVD.md)
  SVD prior for non-time-varying terms

- [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  Linear with independent errors

- [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
  Smoothing via random walk

- [`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md)
  Smoothing via second-order random walk

- [`DRW()`](https://bayesiandemography.github.io/bage/reference/DRW.md)
  Smoothing via damped random walk

- [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md)
  Smoothing via damped second-order random walk

- [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md)
  Smoothing via splines

- [Scaled
  SVDs](https://bayesiandemography.github.io/bage/reference/svds.md)
  Overview of scaled SVDs implemented in bage

- [priors](https://bayesiandemography.github.io/bage/reference/priors.md)
  Overview of priors implemented in bage

- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  Specify prior for intercept, main effect, or interaction

- [`set_var_sexgender()`](https://bayesiandemography.github.io/bage/reference/set_var_sexgender.md)
  Identify sex or gender variable in data

## Examples

``` r
SVD_AR1(HMD)
#>   SVD_AR1(HMD) 
#>       ssvd: HMD
#>     n_comp: 3
#>        min: 0.8
#>        max: 0.98
#>          s: 1
#>        con: none
SVD_RW(HMD, n_comp = 2)
#>   SVD_RW(HMD,n_comp=2) 
#>       ssvd: HMD
#>     n_comp: 2
#>          s: 1
#>         sd: 1
#>        con: none
SVD_RW(HMD, df = 4)
#>   SVD_RW(HMD,df=4) 
#>       ssvd: HMD
#>     n_comp: 3
#>          s: 1
#>         sd: 1
#>        con: none
#>         df: 4
SVD_DRW(HMD, df = 4)
#>   SVD_DRW(HMD,df=4) 
#>       ssvd: HMD
#>     n_comp: 3
#>          s: 1
#>         sd: 1
#>     shape1: 5
#>     shape2: 5
#>        min: 0.8
#>        max: 0.98
#>        con: none
#>         df: 4
SVD_RW2(HMD, indep = FALSE)
#>   SVD_RW2(HMD,indep=FALSE) 
#>       ssvd: HMD
#>     n_comp: 3
#>      indep: FALSE
#>          s: 1
#>         sd: 1
#>   sd_slope: 1
#>        con: none
SVD_Lin(HMD, s = 0)
#>   SVD_Lin(HMD,s=0) 
#>       ssvd: HMD
#>     n_comp: 3
#>          s: 0
#> mean_slope: 0
#>   sd_slope: 1
#>        con: none
```
