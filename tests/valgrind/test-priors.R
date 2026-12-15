suppressPackageStartupMessages(library(bage))

## Each test exercises a family of priors in the C++ template.
## When a release adds a prior, or a new option for an existing prior,
## add a test here.

testthat::test_that("random walks with t-distributed innovations", {
  set.seed(0)
  mod <- make_mod_priors() |>
    set_prior(time ~ RW(df = 4)) |>
    set_prior(age ~ RW2(df = 4))
  mod <- fit(mod)
  expect_s3_class(mod, "bage_mod_pois")
})

testthat::test_that("damped random walks with t-distributed innovations", {
  set.seed(0)
  mod <- make_mod_priors() |>
    set_prior(time ~ DRW2(df = 4)) |>
    set_prior(age ~ DRW(df = 4))
  mod <- fit(mod)
  expect_s3_class(mod, "bage_mod_pois")
})

testthat::test_that("seasonal and infant priors with t-distributed innovations", {
  set.seed(0)
  mod <- make_mod_priors() |>
    set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 0.1, df = 4)) |>
    set_prior(sex:time ~ RW2_Seas(n_seas = 3, s_seas = 0.1, df = 4)) |>
    set_prior(age ~ RW2_Infant(df = 4))
  mod <- fit(mod)
  expect_s3_class(mod, "bage_mod_pois")
})

testthat::test_that("AR priors with two coefficients", {
  set.seed(0)
  mod <- make_mod_priors() |>
    set_prior(time ~ RW2_AR(n_coef = 2, df = 4)) |>
    set_prior(sex:time ~ AR(n_coef = 2))
  mod <- fit(mod)
  expect_s3_class(mod, "bage_mod_pois")
})

testthat::test_that("SVD priors, including t-distributed innovations", {
  set.seed(0)
  mod <- make_mod_svd() |>
    set_prior(age ~ SVD(HMD)) |>
    set_prior(age:time ~ SVD_DRW2(HMD, df = 4))
  mod <- fit(mod)
  expect_s3_class(mod, "bage_mod_pois")
})
