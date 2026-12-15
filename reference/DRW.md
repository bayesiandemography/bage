# Damped Random Walk Prior

Use a damped random walk as a model for a main effect, or use multiple
damped random walks as a model for an interaction. Typically used with
terms that involve time, particularly in forecasts. Damping often
improves forecast accuracy.

## Usage

``` r
DRW(
  s = 1,
  sd = 1,
  shape1 = 5,
  shape2 = 5,
  min = 0.8,
  max = 0.98,
  along = NULL,
  con = c("none", "by"),
  df = NULL
)
```

## Arguments

- s:

  Scale for the prior for the innovations. Default is `1`. Must be
  positive.

- sd:

  Standard deviation of initial value. Default is `1`. Can be `0`.

- shape1, shape2:

  Parameters for beta-distribution prior for damping coefficient.
  Defaults are `5` and `5`. Must be positive.

- min, max:

  Minimum and maximum values for damping coefficient. Defaults are `0.8`
  and `0.98`. Must lie between `-1` and `1`. The coefficient lies
  strictly between these values.

- along:

  Name of the variable to be used as the 'along' variable. Only used
  with interactions.

- con:

  Constraints on parameters. Current choices are `"none"` and `"by"`.
  Default is `"none"`. See below for details.

- df:

  Degrees of freedom for innovations. If `NULL` (the default),
  innovations are normally distributed. If a positive number, possibly
  `Inf`, innovations have a t distribution with `df` degrees of freedom.
  See below for details.

## Value

An object of class `"bage_prior_drwrandom"` or `"bage_prior_drwzero"`.

## Details

If `DRW()` is used with an interaction, a separate damped random walk is
constructed within each combination of the 'by' variables.

Arguments `min` and `max` can be used to control the amount of damping
that occurs.

Argument `s` controls the size of innovations. Smaller values for `s`
tend to produce smoother series.

Argument `sd` controls variance in initial values. Setting `sd` to `0`
fixes initial values at 0.

## Mathematical details

When `DRW()` is used with a main effect,

\$\$\beta_1 \sim \text{N}(0, \mathtt{sd}^2)\$\$ \$\$\beta_j \sim
\text{N}(\phi \beta\_{j-1}, \tau^2), \quad j \> 1\$\$

and when it is used with an interaction,

\$\$\beta\_{u,1} \sim \text{N}(0, \mathtt{sd}^2)\$\$ \$\$\beta\_{u,v}
\sim \text{N}(\phi \beta\_{u,v-1}, \tau^2), \quad v \> 1\$\$

where

- \\\pmb{\beta}\\ is the main effect or interaction;

- \\\phi\\ is the damping coefficient;

- \\j\\ denotes position within the main effect;

- \\u\\ denotes position within the 'by' variable(s) of the interaction;
  and

- \\v\\ denotes position within the 'along' variable of the interaction.

Coefficient \\\phi\\ is constrained to lie strictly between `min` and
`max`. Its prior distribution is

\$\$\phi = (\mathtt{max} - \mathtt{min}) \phi' + \mathtt{min}\$\$

where

\$\$\phi' \sim \text{Beta}(\mathtt{shape1}, \mathtt{shape2}).\$\$

Standard deviation \\\tau\\ has a half-normal prior \$\$\tau \sim
\text{N}^+(0, \mathtt{s}^2),\$\$ where `s` is provided by the user.

`DRW()` has the same basic structure as
[`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md).
However, in `DRW()`, \\\tau\\ controls the variance of the innovations,
but in
[`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md)
\\\tau\\ controls the marginal variance of each \\\beta_j\\ or
\\\beta\_{u,v}\\.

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

## See also

- [`DRW2()`](https://bayesiandemography.github.io/bage/reference/DRW2.md)
  Damped second-order random walk

- [`RW()`](https://bayesiandemography.github.io/bage/reference/RW.md)
  Random walk, without damping

- [`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md)
  Second-order random walk, without damping

- [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  Random walk with seasonal effect

- [`AR()`](https://bayesiandemography.github.io/bage/reference/AR.md)
  Autoregressive with order k

- [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md)
  Autoregressive with order 1

- [`Sp()`](https://bayesiandemography.github.io/bage/reference/Sp.md)
  Smoothing via splines

- [`SVD()`](https://bayesiandemography.github.io/bage/reference/SVD.md)
  Smoothing over age using singular value decomposition

- [priors](https://bayesiandemography.github.io/bage/reference/priors.md)
  Overview of priors implemented in bage

- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  Specify prior for intercept, main effect, or interaction

- [Mathematical
  Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
  vignette

## Examples

``` r
DRW()
#>   DRW() 
#>          s: 1
#>         sd: 1
#>     shape1: 5
#>     shape2: 5
#>        min: 0.8
#>        max: 0.98
#>      along: NULL
#>        con: none
DRW(min = 0, max = 0.95)
#>   DRW(min=0,max=0.95) 
#>          s: 1
#>         sd: 1
#>     shape1: 5
#>     shape2: 5
#>        min: 0
#>        max: 0.95
#>      along: NULL
#>        con: none
DRW(sd = 0)
#>   DRW(sd=0) 
#>          s: 1
#>         sd: 0
#>     shape1: 5
#>     shape2: 5
#>        min: 0.8
#>        max: 0.98
#>      along: NULL
#>        con: none

## t-distributed innovations
DRW(df = 4)
#>   DRW(df=4) 
#>          s: 1
#>         sd: 1
#>     shape1: 5
#>     shape2: 5
#>        min: 0.8
#>        max: 0.98
#>      along: NULL
#>        con: none
#>         df: 4
```
