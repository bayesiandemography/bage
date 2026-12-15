# Linear Prior with Autoregressive Errors of Order 1

Use a line or lines with AR1 errors to model a main effect or
interaction. Typically used with time.

## Usage

``` r
Lin_AR1(
  s = 1,
  shape1 = 5,
  shape2 = 5,
  min = 0.8,
  max = 0.98,
  mean_slope = 0,
  sd_slope = 1,
  along = NULL,
  con = c("none", "by")
)
```

## Arguments

- s:

  Scale for the prior for the marginal standard deviation of the AR
  process. Default is `1`. Must be positive.

- shape1, shape2:

  Parameters for beta-distribution prior for the AR coefficient.
  Defaults are `5` and `5`. Must be positive.

- min, max:

  Minimum and maximum values for autocorrelation coefficient in the AR
  process. Defaults are `0.8` and `0.98`. Must lie between `-1` and `1`.
  The coefficient lies strictly between these values.

- mean_slope:

  Mean in prior for slope of line. Default is 0.

- sd_slope:

  Standard deviation in the prior for the slope of the line. Larger
  values imply steeper slopes. Default is 1. Must be positive.

- along:

  Name of the variable to be used as the 'along' variable. Only used
  with interactions.

- con:

  Constraints on parameters. Current choices are `"none"` and `"by"`.
  Default is `"none"`. See below for details.

## Value

An object of class `"bage_prior_linar"`.

## Details

If `Lin_AR1()` is used with an interaction, separate lines are
constructed along the 'along' variable, within each combination of the
'by' variables.

The 'along' dimension must have length at least 2.

Arguments `min` and `max` can be used to specify the permissible range
for autocorrelation.

Argument `s` controls the amount of variation. Smaller values for `s`
tend to shrink the series towards zero.

Argument `sd_slope` controls the slopes of the lines. Larger values can
give more steeply sloped lines.

## Mathematical details

When `Lin_AR1()` is being used with a main effect,

\$\$\beta_j = \alpha_j + \epsilon_j\$\$ \$\$\alpha_j = (j - (J+1)/2)
\eta\$\$ \$\$\epsilon_j = \phi \epsilon\_{j-1} + \varepsilon_j\$\$
\$\$\varepsilon_j \sim \text{N}(0, \omega^2),\$\$

and when it is used with an interaction,

\$\$\beta\_{u,v} = \alpha\_{u,v} + \epsilon\_{u,v}\$\$ \$\$\alpha\_{u,v}
= (v - (V + 1)/2) \eta_u\$\$ \$\$\epsilon\_{u,v} = \phi
\epsilon\_{u,v-1} + \varepsilon\_{u,v}\$\$ \$\$\varepsilon\_{u,v} \sim
\text{N}(0, \omega^2),\$\$

where

- \\\pmb{\beta}\\ is the main effect or interaction;

- \\j\\ denotes position within the main effect;

- \\u\\ denotes position within the 'by' variable(s) of the interaction;
  and

- \\v\\ denotes position within the 'along' variable of the interaction.

The slopes have priors \$\$\eta \sim \text{N}(\mathtt{mean\\slope},
\mathtt{sd\\slope}^2)\$\$ and \$\$\eta_u \sim
\text{N}(\mathtt{mean\\slope}, \mathtt{sd\\slope}^2).\$\$

Internally, `Lin_AR1()` derives a value for \\\omega\\ that gives
\\\epsilon_j\\ or \\\epsilon\_{u,v}\\ a marginal variance of \\\tau^2\\.
Parameter \\\tau\\ has a half-normal prior \$\$\tau \sim \text{N}^+(0,
\mathtt{s}^2),\$\$ where a value for `s` is provided by the user.

Coefficient \\\phi\\ is constrained to lie strictly between `min` and
`max`. Its prior distribution is \$\$\phi = (\mathtt{max} -
\mathtt{min}) \phi' + \mathtt{min}\$\$ where \$\$\phi' \sim
\text{Beta}(\mathtt{shape1}, \mathtt{shape2}).\$\$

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

## References

- The defaults for `min` and `max` are based on the defaults for
  `forecast::ets()`.

## See also

- [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md)
  Generalization of `Lin_AR1()`

- [`Lin()`](https://bayesiandemography.github.io/bage/reference/Lin.md)
  Line with independent normal errors

- [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md)
  AR1 process with no line

- [priors](https://bayesiandemography.github.io/bage/reference/priors.md)
  Overview of priors implemented in bage

- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  Specify prior for intercept, main effect, or interaction

- [Mathematical
  Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
  vignette

## Examples

``` r
Lin_AR1()
#>   Lin_AR1() 
#>          s: 1
#>     shape1: 5
#>     shape2: 5
#>        min: 0.8
#>        max: 0.98
#> mean_slope: 0
#>   sd_slope: 1
#>      along: NULL
#>        con: none
Lin_AR1(min = 0, s = 0.5, sd_slope = 2)
#>   Lin_AR1(s=0.5,min=0,sd_slope=2) 
#>          s: 0.5
#>     shape1: 5
#>     shape2: 5
#>        min: 0
#>        max: 0.98
#> mean_slope: 0
#>   sd_slope: 2
#>      along: NULL
#>        con: none
```
