# Second-Order Random Walk Prior with Seasonal Effect

Use a second-order random walk with seasonal effects as a model for a
main effect, or use multiple second-order random walks, each with their
own seasonal effects, as a model for an interaction. Typically used with
terms that involve time.

## Usage

``` r
RW2_Seas(
  n_seas,
  s_seas,
  s = 1,
  sd = 1,
  sd_slope = 1,
  sd_seas = 1,
  along = NULL,
  con = c("none", "by"),
  df = NULL
)
```

## Arguments

- n_seas:

  Number of seasons

- s_seas:

  Scale for innovations in seasonal effects. Can be `0`. When greater
  than 0, seasonal effects vary from year to year.

- s:

  Scale for prior for innovations in random walk. Default is `1`. Must
  be positive.

- sd:

  Standard deviation of initial value. Default is `1`. Can be `0`.

- sd_slope:

  Standard deviation for initial slope of random walk. Default is `1`.
  Must be positive.

- sd_seas:

  Standard deviation for initial values of seasonal effects. Default is
  `1`. Must be positive.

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

Object of class `"bage_prior_rw2randomseasvary"`,
`"bage_prior_rw2randomseasfix"`, `"bage_prior_rw2zeroseasvary"`, or
`"bage_prior_rw2zeroseasfix"`.

## Details

If `RW2_Seas()` is used with an interaction, a separate series is
constructed within each combination of the 'by' variables.

The 'along' dimension must have length at least the larger of `n_seas`
and 3.

Argument `s` controls the size of innovations in the random walk.
Smaller values for `s` tend to produce smoother series.

Argument `n_seas` controls the number of seasons. When using quarterly
data, for instance, `n_seas` should be `4`.

Setting `s_seas` to `0` produces seasonal effects that are the same each
year. Setting `s_seas` to a value greater than `0` produces seasonal
effects that evolve over time.

Supplying a value for `df` gives the random walk t-distributed
innovations. Seasonal effects are not affected: their innovations stay
normal. See the section on t-distributed innovations below.

## Mathematical details

When `RW2_Seas()` is used with a main effect,

\$\$\beta_j = \alpha_j + \lambda_j, \quad j = 1, \cdots, J\$\$
\$\$\alpha_1 \sim \text{N}(0, \mathtt{sd}^2)\$\$ \$\$\alpha_2 \sim
\text{N}(\alpha_1, \mathtt{sd\\slope}^2)\$\$ \$\$\alpha_j \sim
\text{N}(2 \alpha\_{j-1} - \alpha\_{j-2}, \tau^2), \quad j = 3, \cdots,
J\$\$ \$\$\lambda_j \sim \text{N}(0, \mathtt{sd\\seas}^2), \quad j = 1,
\cdots, \mathtt{n\\seas} - 1\$\$ \$\$\lambda_j =
-\sum\_{s=1}^{\mathtt{n\\seas} - 1} \lambda\_{j - s}, \quad j =
\mathtt{n\\seas}, 2 \mathtt{n\\seas}, \cdots\$\$ \$\$\lambda_j \sim
\text{N}(\lambda\_{j-\mathtt{n\\seas}}, \omega^2), \quad
\text{otherwise},\$\$

and when it is used with an interaction,

\$\$\beta\_{u,v} = \alpha\_{u,v} + \lambda\_{u,v}, \quad v = 1, \cdots,
V\$\$ \$\$\alpha\_{u,1} \sim \text{N}(0, \mathtt{sd}^2)\$\$
\$\$\alpha\_{u,2} \sim \text{N}(\alpha\_{u,1}, \mathtt{sd\\slope}^2)\$\$
\$\$\alpha\_{u,v} \sim \text{N}(2 \alpha\_{u,v-1} - \alpha\_{u,v-2},
\tau^2), \quad v = 3, \cdots, V\$\$ \$\$\lambda\_{u,v} \sim \text{N}(0,
\mathtt{sd\\seas}^2), \quad v = 1, \cdots, \mathtt{n\\seas} - 1\$\$
\$\$\lambda\_{u,v} = -\sum\_{s=1}^{\mathtt{n\\seas} - 1} \lambda\_{u,v -
s}, \quad v = \mathtt{n\\seas}, 2 \mathtt{n\\seas}, \cdots\$\$
\$\$\lambda\_{u,v} \sim \text{N}(\lambda\_{u,v-\mathtt{n\\seas}},
\omega^2), \quad \text{otherwise},\$\$

where

- \\\pmb{\beta}\\ is the main effect or interaction;

- \\\alpha_j\\ or \\\alpha\_{u,v}\\ is an element of the random walk;

- \\\lambda_j\\ or \\\lambda\_{u,v}\\ is an element of the seasonal
  effect;

- \\j\\ denotes position within the main effect;

- \\v\\ denotes position within the 'along' variable of the interaction;
  and

- \\u\\ denotes position within the 'by' variable(s) of the interaction.

Parameter \\\omega\\ has a half-normal prior \$\$\omega \sim
\text{N}^+(0, \mathtt{s\\seas}^2).\$\$ If `s_seas` is set to 0, then
\\\omega\\ is 0, and the seasonal effects are fixed over time.

Parameter \\\tau\\ has a half-normal prior \$\$\tau \sim \text{N}^+(0,
\mathtt{s}^2).\$\$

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

- [`RW2()`](https://bayesiandemography.github.io/bage/reference/RW2.md)
  Second-order random walk without seasonal effect

- [`RW_Seas()`](https://bayesiandemography.github.io/bage/reference/RW_Seas.md)
  Random walk with seasonal effect

- [priors](https://bayesiandemography.github.io/bage/reference/priors.md)
  Overview of priors implemented in bage

- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  Specify prior for intercept, main effect, or interaction

- [Mathematical
  Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
  vignette

## Examples

``` r
## seasonal effects fixed
RW2_Seas(n_seas = 4, s_seas = 0)
#>   RW2_Seas(n_seas=4,s_seas=0) 
#>     n_seas: 4
#>     s_seas: 0
#>          s: 1
#>         sd: 1
#>   sd_slope: 1
#>    sd_seas: 1
#>      along: NULL
#>        con: none

## seasonal effects evolve
RW2_Seas(n_seas = 4, s_seas = 1)
#>   RW2_Seas(n_seas=4,s_seas=1) 
#>     n_seas: 4
#>     s_seas: 1
#>          s: 1
#>         sd: 1
#>   sd_slope: 1
#>    sd_seas: 1
#>      along: NULL
#>        con: none

## first term in random walk fixed at 0
RW2_Seas(n_seas = 4, s_seas = 1, sd = 0)
#>   RW2_Seas(n_seas=4,s_seas=1,sd=0) 
#>     n_seas: 4
#>     s_seas: 1
#>          s: 1
#>         sd: 0
#>   sd_slope: 1
#>    sd_seas: 1
#>      along: NULL
#>        con: none

## t-distributed innovations in random walk
RW2_Seas(n_seas = 4, s_seas = 1, df = 4)
#>   RW2_Seas(n_seas=4,s_seas=1,df=4) 
#>     n_seas: 4
#>     s_seas: 1
#>          s: 1
#>         sd: 1
#>   sd_slope: 1
#>    sd_seas: 1
#>      along: NULL
#>        con: none
#>         df: 4
```
