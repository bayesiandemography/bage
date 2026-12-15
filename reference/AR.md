# Autoregressive Prior

Use an autoregressive process to model a main effect, or use multiple
autoregressive processes to model an interaction. Typically used with
time effects or with interactions that involve time.

## Usage

``` r
AR(
  n_coef = 2,
  s = 1,
  shape1 = 5,
  shape2 = 5,
  along = NULL,
  con = c("none", "by")
)
```

## Arguments

- n_coef:

  Number of lagged terms in the model, ie the order of the model.
  Default is `2`.

- s:

  Scale for the prior for the marginal standard deviation of the AR
  process. Default is `1`. Must be positive.

- shape1, shape2:

  Parameters for beta-distribution prior for partial autocorrelations.
  Defaults are `5` and `5`. Must be positive.

- along:

  Name of the variable to be used as the 'along' variable. Only used
  with interactions.

- con:

  Constraints on parameters. Current choices are `"none"` and `"by"`.
  Default is `"none"`. See below for details.

## Value

An object of class `"bage_prior_ar"`.

## Details

If `AR()` is used with an interaction, then separate AR processes are
constructed along the 'along' variable, within each combination of the
'by' variables.

By default, the autoregressive processes have order 2. Alternative
choices can be specified through the `n_coef` argument.

Argument `s` controls the amount of variation. Smaller values for `s`
tend to shrink the series towards zero.

## Mathematical details

When `AR()` is used with a main effect,

\$\$\beta_j = \phi_1 \beta\_{j-1} + \cdots + \phi\_{\mathtt{n\\coef}}
\beta\_{j-\mathtt{n\\coef}} + \epsilon_j\$\$ \$\$\epsilon_j \sim
\text{N}(0, \omega^2),\$\$

and when it is used with an interaction,

\$\$\beta\_{u,v} = \phi_1 \beta\_{u,v-1} + \cdots +
\phi\_{\mathtt{n\\coef}} \beta\_{u,v-\mathtt{n\\coef}} +
\epsilon\_{u,v}\$\$ \$\$\epsilon\_{u,v} \sim \text{N}(0, \omega^2),\$\$

where

- \\\pmb{\beta}\\ is the main effect or interaction;

- \\j\\ denotes position within the main effect;

- \\u\\ denotes position within the 'by' variable(s) of the interaction;
  and

- \\v\\ denotes position within the 'along' variable of the interaction.

Internally, `AR()` derives a value for \\\omega\\ that gives every
element of \\\beta\\ a marginal variance of \\\tau^2\\. Parameter
\\\tau\\ has a half-normal prior

\$\$\tau \sim \text{N}^+(0, \mathtt{s}^2).\$\$

The AR coefficients \\\phi_1, \cdots, \phi\_{\mathtt{n\\coef}}\\ are
derived from partial autocorrelations \\r_1, \cdots,
r\_{\mathtt{n\\coef}}\\ (with \\r_1 = \phi_1\\ when \\\mathtt{n\\coef} =
1\\). Partial autocorrelation \\r_k\\ is the correlation between values
\\k\\ steps apart, after removing the effect of the values in between.
Any set of partial autocorrelations between \\-1\\ and \\1\\ gives a
stationary AR process, and every stationary AR process has exactly one
such set. Each partial autocorrelation has prior

\$\$\frac{r_k + 1}{2} \sim \text{Beta}(\mathtt{shape1},
\mathtt{shape2}).\$\$

Function
[`components()`](https://generics.r-lib.org/reference/components.html)
reports the AR coefficients \\\phi_k\\, not the partial
autocorrelations.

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

- `AR()` is based on the TMB function
  [ARk](http://kaskr.github.io/adcomp/classdensity_1_1ARk__t.html#details)

## See also

- [`AR1()`](https://bayesiandemography.github.io/bage/reference/AR1.md)
  Special case of `AR()`. Can be more numerically stable than
  higher-order models.

- [`Lin_AR()`](https://bayesiandemography.github.io/bage/reference/Lin_AR.md),
  [`Lin_AR1()`](https://bayesiandemography.github.io/bage/reference/Lin_AR1.md)
  Line with AR errors

- [`RW2_AR()`](https://bayesiandemography.github.io/bage/reference/RW2_AR.md),
  [`RW2_AR1()`](https://bayesiandemography.github.io/bage/reference/RW2_AR1.md)
  RW2 with AR errors

- [priors](https://bayesiandemography.github.io/bage/reference/priors.md)
  Overview of priors implemented in bage

- [`set_prior()`](https://bayesiandemography.github.io/bage/reference/set_prior.md)
  Specify prior for intercept, main effect, or interaction

- [Mathematical
  Details](https://bayesiandemography.github.io/bage/articles/vig02_math.html)
  vignette

## Examples

``` r
AR(n_coef = 3)
#>   AR(n_coef=3) 
#>     n_coef: 3
#>          s: 1
#>     shape1: 5
#>     shape2: 5
#>      along: NULL
#>        con: none
AR(n_coef = 3, s = 2.4)
#>   AR(n_coef=3,s=2.4) 
#>     n_coef: 3
#>          s: 2.4
#>     shape1: 5
#>     shape2: 5
#>      along: NULL
#>        con: none
AR(along = "cohort")
#>   AR(along="cohort") 
#>     n_coef: 2
#>          s: 1
#>     shape1: 5
#>     shape2: 5
#>      along: cohort
#>        con: none
```
