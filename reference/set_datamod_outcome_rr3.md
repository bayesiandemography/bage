# Specify RR3 Data Model

**\[defunct\]**

## Usage

``` r
set_datamod_outcome_rr3(mod)
```

## Arguments

- mod:

  An object of class `"bage_mod"`, created with
  [`mod_pois()`](https://bayesiandemography.github.io/bage/reference/mod_pois.md)
  or
  [`mod_binom()`](https://bayesiandemography.github.io/bage/reference/mod_binom.md).

## Value

An error. The function no longer returns a model.

## Details

`set_datamod_outcome_rr3()` was deprecated in version 0.9.4 and is now
defunct. Please use
[`set_confidential_rr3()`](https://bayesiandemography.github.io/bage/reference/set_confidential_rr3.md)
instead.

## Examples

``` r
## 'injuries' variable in 'nzl_injuries' dataset
## has been randomly rounded to base 3
mod <- mod_pois(injuries ~ age:sex + ethnicity + year,
                data = nzl_injuries,
                exposure = popn) |>
  set_confidential_rr3() |> ## rather than set_datamod_outcome_rr3
  fit()
#> Building log-posterior function...
#> Finding maximum...
#> Drawing values for hyper-parameters...
```
