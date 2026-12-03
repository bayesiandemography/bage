## Checks of t-distributed random-walk innovations in TMB
## against independent calculations in R. See spec/rw-robust.md.


## Helpers --------------------------------------------------------------------

## Log density of innovations: normal if 'df' is infinite,
## otherwise t with scale 'sd'
log_dinnov_r <- function(x, sd, df) {
  if (is.infinite(df))
    stats::dnorm(x, sd = sd, log = TRUE)
  else
    stats::dt(x / sd, df = df, log = TRUE) - log(sd)
}

## Log prior for RW term, as calculated by 'logpost_rwrandom'
## or 'logpost_rwzero' in TMB. 'x' is a matrix of free
## parameters, with one column per series.
logpost_rw_r <- function(x, hyper, prior) {
  specific <- prior$specific
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific$scale, log = TRUE) + log_sd
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + sum(log_dinnov_r(diff(c(0, series)), sd = sd, df = df))
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific$sd, log = TRUE)
      ans <- ans + sum(log_dinnov_r(diff(series), sd = sd, df = df))
    }
  }
  ans
}

## Log prior for RW2 term, as calculated by 'logpost_rw2random'
## or 'logpost_rw2zero' in TMB. 'x' is a matrix of free
## parameters, with one column per series. Also used for
## 'Sp()', which applies 'logpost_rw2random' to spline coefficients.
logpost_rw2_r <- function(x, hyper, prior) {
  specific <- prior$specific
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific$scale, log = TRUE) + log_sd
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific$sd_slope, log = TRUE)
      innov <- diff(c(0, series), differences = 2L)
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific$sd, log = TRUE)
      ans <- ans + stats::dnorm(series[[2L]] - series[[1L]],
                                sd = specific$sd_slope,
                                log = TRUE)
      innov <- diff(series, differences = 2L)
    }
    ans <- ans + sum(log_dinnov_r(innov, sd = sd, df = df))
  }
  ans
}

## Check that TMB's objective plus the R log prior is constant
## as the free parameters for 'term' and the hyper-parameters vary,
## ie that TMB and R agree up to the contribution of other terms.
## 'n_series' is the number of series, with series varying fastest
## in the free parameters.
expect_tmb_matches_r <- function(mod, term, n_series, logpost_r = logpost_rw_r) {
  prior <- mod$priors[[term]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f$par
  terms_effectfree <- make_terms_effectfree(mod)
  is_effect <- names(par) == "effectfree"
  i_term <- which(is_effect)[terms_effectfree == term]
  is_hyper <- names(par) == "hyper"
  totals <- double(5)
  for (i in seq_along(totals)) {
    par[i_term] <- rnorm(length(i_term))
    par[is_hyper] <- rnorm(sum(is_hyper))
    x <- t(matrix(par[i_term], nrow = n_series))
    totals[[i]] <- f$fn(par) + logpost_r(x = x, hyper = par[is_hyper], prior = prior)
  }
  expect_equal(totals, rep(totals[[1]], 5))
}


## RW() -----------------------------------------------------------------------

test_that("RW prior with t innovations in TMB matches R - random, main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW(s = 0.7, sd = 0.5, df = 3))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L)
})

test_that("RW prior with t innovations in TMB matches R - zero, main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW(sd = 0, df = 1))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L)
})

test_that("RW prior with t innovations in TMB matches R - random, interaction", {
  set.seed(0)
  data <- expand.grid(age = 1:3, time = 1:6)
  data$popn <- 100
  data$deaths <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ RW(df = 5))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 3L)
})

test_that("RW prior with normal innovations in TMB matches R", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW())
  expect_tmb_matches_r(mod, term = "time", n_series = 1L)
  mod <- set_prior(mod, time ~ RW(sd = 0))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L)
})

test_that("RW prior with df = Inf gives same TMB objective as default", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod_null <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(time ~ RW())
  mod_inf <- set_prior(mod_null, time ~ RW(df = Inf))
  f_null <- make_obj_no_data(mod_null)
  f_inf <- make_obj_no_data(mod_inf)
  on.exit({TMB::FreeADFun(f_null); TMB::FreeADFun(f_inf)})
  par <- f_null$par
  par[] <- rnorm(length(par))
  expect_equal(f_inf$fn(par), f_null$fn(par))
})


## SVD_RW() -------------------------------------------------------------------

test_that("SVD_RW prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 1:5)
  data$popn <- 100
  data$deaths <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ SVD_RW(HMD, n_comp = 2, df = 4))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 2L)
  mod <- set_prior(mod, age:time ~ SVD_RW(HMD, n_comp = 2, sd = 0, df = 4))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 2L)
})


## RW2() ----------------------------------------------------------------------

test_that("RW2 prior with t innovations in TMB matches R - random, main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW2(s = 0.7, sd = 0.5, sd_slope = 0.3, df = 3))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
})

test_that("RW2 prior with t innovations in TMB matches R - zero, main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW2(sd = 0, sd_slope = 0.4, df = 1))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
})

test_that("RW2 prior with t innovations in TMB matches R - random, interaction", {
  set.seed(0)
  data <- expand.grid(age = 1:3, time = 1:6)
  data$popn <- 100
  data$deaths <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ RW2(df = 5))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 3L, logpost_r = logpost_rw2_r)
})

test_that("RW2 prior with normal innovations in TMB matches R", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW2())
  expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
  mod <- set_prior(mod, time ~ RW2(sd = 0))
  expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
})


## SVD_RW2() ------------------------------------------------------------------

test_that("SVD_RW2 prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 1:5)
  data$popn <- 100
  data$deaths <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ SVD_RW2(HMD, n_comp = 2, df = 4))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_rw2_r)
  mod <- set_prior(mod, age:time ~ SVD_RW2(HMD, n_comp = 2, sd = 0, df = 4))
  expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_rw2_r)
})


## Sp() -----------------------------------------------------------------------

test_that("Sp prior in TMB still has normal innovations", {
  set.seed(0)
  data <- data.frame(age = 0:19, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ age, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age ~ Sp(n_comp = 8, s = 0.5, sd = 0.7, sd_slope = 0.3))
  expect_tmb_matches_r(mod, term = "age", n_series = 1L, logpost_r = logpost_rw2_r)
})
