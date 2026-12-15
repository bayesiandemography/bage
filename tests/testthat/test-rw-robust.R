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
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific[["scale"]], log = TRUE) + log_sd
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + sum(log_dinnov_r(diff(c(0, series)), sd = sd, df = df))
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd"]], log = TRUE)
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
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific[["scale"]], log = TRUE) + log_sd
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd_slope"]], log = TRUE)
      innov <- diff(c(0, series), differences = 2L)
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd"]], log = TRUE)
      ans <- ans + stats::dnorm(series[[2L]] - series[[1L]],
                                sd = specific[["sd_slope"]],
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
  prior <- mod[["priors"]][[term]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f[["par"]]
  terms_effectfree <- make_terms_effectfree(mod)
  is_effect <- names(par) == "effectfree"
  i_term <- which(is_effect)[terms_effectfree == term]
  is_hyper <- names(par) == "hyper"
  totals <- double(5)
  for (i in seq_along(totals)) {
    par[i_term] <- rnorm(length(i_term))
    par[is_hyper] <- rnorm(sum(is_hyper))
    x <- t(matrix(par[i_term], nrow = n_series))
    totals[[i]] <- f[["fn"]](par) + logpost_r(x = x, hyper = par[is_hyper], prior = prior)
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
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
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
  par <- f_null[["par"]]
  par[] <- rnorm(length(par))
  expect_equal(f_inf[["fn"]](par), f_null[["fn"]](par))
})


## SVD_RW() -------------------------------------------------------------------

test_that("SVD_RW prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 1:5)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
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
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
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
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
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


## RW_Seas(), RW2_Seas() ------------------------------------------------------

## With seasonal effects set to zero, and the first element
## of each series set to zero (which zero-initial-value classes
## treat as a seasonal effect), the trend equals the
## free parameters for the term, so switching from normal to
## t innovations changes the log posterior by the difference
## between the two densities summed over the trend's innovations.
## Seasonal parts of the log posterior are unaffected by 'df',
## so they cancel. 'n_diff' is 1 for RW_Seas(), 2 for RW2_Seas().
expect_seas_df_change <- function(mod_normal, mod_t, term, n_series, n_diff) {
  f_normal <- make_obj_no_data(mod_normal)
  f_t <- make_obj_no_data(mod_t)
  on.exit({TMB::FreeADFun(f_normal); TMB::FreeADFun(f_t)})
  prior_t <- mod_t[["priors"]][[term]]
  df <- df_innov(prior_t)
  par <- f_t[["par"]]
  terms_effectfree <- make_terms_effectfree(mod_t)
  is_effect <- names(par) == "effectfree"
  i_term <- which(is_effect)[terms_effectfree == term]
  is_hyper <- names(par) == "hyper"
  i_log_sd <- which(is_hyper)[match(nm_sd_innov(prior_t), levels_hyper(prior_t))]
  is_hyperrand <- names(par) == "hyperrandfree"
  for (i in 1:3) {
    par[i_term] <- c(rep(0, n_series), rnorm(length(i_term) - n_series))
    par[is_hyper] <- rnorm(sum(is_hyper))
    par[is_hyperrand] <- 0
    sd <- exp(par[[i_log_sd]])
    x <- t(matrix(par[i_term], nrow = n_series))
    innov <- apply(x, 2L, diff, differences = n_diff)
    expected <- sum(log_dinnov_r(innov, sd = sd, df = df)) -
      sum(stats::dnorm(innov, sd = sd, log = TRUE))
    expect_equal(f_normal[["fn"]](par) - f_t[["fn"]](par), expected)
  }
}

test_that("RW_Seas prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = 1:2, time = 1:10)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (s_seas in c(0, 1)) {
    for (sd in c(1, 0)) {
      mod_normal <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
        set_prior(`(Intercept)` ~ NFix()) |>
        set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = s_seas, sd = sd))
      mod_t <- set_prior(mod_normal,
                         age:time ~ RW_Seas(n_seas = 3, s_seas = s_seas, sd = sd, df = 3))
      expect_seas_df_change(mod_normal, mod_t, term = "age:time", n_series = 2L, n_diff = 1L)
    }
  }
})

test_that("RW2_Seas prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = 1:2, time = 1:10)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (s_seas in c(0, 1)) {
    for (sd in c(1, 0)) {
      mod_normal <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
        set_prior(`(Intercept)` ~ NFix()) |>
        set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = s_seas, sd = sd))
      mod_t <- set_prior(mod_normal,
                         age:time ~ RW2_Seas(n_seas = 3, s_seas = s_seas, sd = sd, df = 1))
      expect_seas_df_change(mod_normal, mod_t, term = "age:time", n_series = 2L, n_diff = 2L)
    }
  }
})

test_that("RW_Seas and RW2_Seas with df = Inf give same TMB objective as default", {
  set.seed(0)
  data <- data.frame(time = 1:10, popn = 100, deaths = NA_real_)
  for (prior in list(RW_Seas(n_seas = 3, s_seas = 1), RW2_Seas(n_seas = 3, s_seas = 0, sd = 0))) {
    mod_null <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
      set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 1))
    mod_null[["priors"]][["time"]] <- prior
    prior_inf <- prior
    prior_inf[["specific"]][["df"]] <- Inf
    mod_inf <- mod_null
    mod_inf[["priors"]][["time"]] <- prior_inf
    f_null <- make_obj_no_data(mod_null)
    f_inf <- make_obj_no_data(mod_inf)
    par <- f_null[["par"]]
    par[] <- rnorm(length(par))
    expect_equal(f_inf[["fn"]](par), f_null[["fn"]](par))
    TMB::FreeADFun(f_null)
    TMB::FreeADFun(f_inf)
  }
})


## RW2_AR(), RW2_AR1() --------------------------------------------------------

## Log prior for the RW2 part of an RW2_AR term, including the
## half-normal prior on the innovation sd. 'x' is a matrix
## of trend values, with one column per series. With sd = 0,
## the first trend value is 0, so the second value is the
## initial slope.
logpost_rw2ar_r <- function(x, log_sd, prior) {
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific[["scale_rw"]], log = TRUE) + log_sd
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + stats::dnorm(series[[2L]], sd = specific[["sd_slope"]], log = TRUE)
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd"]], log = TRUE)
      ans <- ans + stats::dnorm(series[[2L]] - series[[1L]],
                                sd = specific[["sd_slope"]],
                                log = TRUE)
    }
    innov <- diff(series, differences = 2L)
    ans <- ans + sum(log_dinnov_r(innov, sd = sd, df = df))
  }
  ans
}

## Check TMB against R for the RW2 part of an RW2_AR term.
## The AR part is held fixed at zero (AR hyper-parameters fixed,
## free AR values zero, and, for sd = 0, the first free value of
## each series, which is the AR value there), so that the trend
## equals the free parameters for the term.
expect_tmb_matches_r_rw2ar <- function(mod, term, n_series) {
  prior <- mod[["priors"]][[term]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f[["par"]]
  par[] <- 0
  terms_effectfree <- make_terms_effectfree(mod)
  is_effect <- names(par) == "effectfree"
  i_term <- which(is_effect)[terms_effectfree == term]
  i_log_sd <- which(names(par) == "hyper")[[1L]]
  is_zero <- is.null(prior[["specific"]][["sd"]])
  totals <- double(5)
  for (i in seq_along(totals)) {
    vals <- rnorm(length(i_term))
    if (is_zero)
      vals[seq_len(n_series)] <- 0
    par[i_term] <- vals
    par[[i_log_sd]] <- rnorm(1)
    x <- t(matrix(vals, nrow = n_series))
    totals[[i]] <- f[["fn"]](par) + logpost_rw2ar_r(x = x, log_sd = par[[i_log_sd]], prior = prior)
  }
  expect_equal(totals, rep(totals[[1]], 5))
}

test_that("RW2_AR prior in TMB matches R - random", {
  set.seed(0)
  data <- expand.grid(age = 1:2, time = 1:8)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ RW2_AR(sd = 0.5, sd_slope = 0.3))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
})

test_that("RW2_AR prior in TMB matches R - zero", {
  set.seed(0)
  data <- expand.grid(age = 1:2, time = 1:8)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ RW2_AR(sd = 0, sd_slope = 0.3))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
  mod <- set_prior(mod, age:time ~ RW2_AR1(sd = 0, sd_slope = 0.3))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
})

test_that("RW2_AR prior with t innovations in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = 1:2, time = 1:8)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ RW2_AR(sd = 0.5, sd_slope = 0.3, df = 3))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
  mod <- set_prior(mod, age:time ~ RW2_AR(sd = 0, sd_slope = 0.3, df = 1))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
  mod <- set_prior(mod, age:time ~ RW2_AR1(df = 5))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
  mod <- set_prior(mod, age:time ~ RW2_AR1(sd = 0, df = 5))
  expect_tmb_matches_r_rw2ar(mod, term = "age:time", n_series = 2L)
})

test_that("RW2_AR with df = Inf gives same TMB objective as default", {
  set.seed(0)
  data <- data.frame(time = 1:10, popn = 100, deaths = NA_real_)
  for (sd in c(1, 0)) {
    mod_null <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
      set_prior(time ~ RW2_AR(sd = sd))
    mod_inf <- set_prior(mod_null, time ~ RW2_AR(sd = sd, df = Inf))
    f_null <- make_obj_no_data(mod_null)
    f_inf <- make_obj_no_data(mod_inf)
    par <- f_null[["par"]]
    par[] <- rnorm(length(par))
    expect_equal(f_inf[["fn"]](par), f_null[["fn"]](par))
    TMB::FreeADFun(f_null)
    TMB::FreeADFun(f_inf)
  }
})


## RW2_Infant() ---------------------------------------------------------------

## Log prior for RW2_Infant term, as calculated by 'logpost_rw2infant'
## in TMB. The first element of each series is the infant indicator,
## with a N(0, 1) prior; the random walk starts at 0 at that position.
logpost_rw2infant_r <- function(x, hyper, prior) {
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific[["scale"]], log = TRUE) + log_sd
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    ans <- ans + stats::dnorm(series[[1L]], log = TRUE)
    ans <- ans + stats::dnorm(series[[2L]], sd = specific[["sd_slope"]], log = TRUE)
    rw <- c(0, series[-1L])
    innov <- diff(rw, differences = 2L)
    ans <- ans + sum(log_dinnov_r(innov, sd = sd, df = df))
  }
  ans
}

test_that("RW2_Infant prior in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels(type = "single", max = 10),
                      sex = c("f", "m"))
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (df in list(NULL, 3, 1)) {
    mod <- mod_pois(deaths ~ age, data = data, exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, age ~ RW2_Infant(s = 0.7, sd_slope = 0.3, df = df))
    expect_tmb_matches_r(mod, term = "age", n_series = 1L, logpost_r = logpost_rw2infant_r)
    mod <- mod_pois(deaths ~ sex:age, data = data, exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, sex:age ~ RW2_Infant(df = df))
    expect_tmb_matches_r(mod, term = "sex:age", n_series = 2L, logpost_r = logpost_rw2infant_r)
  }
})


## DRW(), DRW2(), SVD_DRW(), SVD_DRW2() ---------------------------------------

## Log prior for the hyper-parameters of a damped random walk,
## as calculated by 'logpost_drw*' in TMB: half-normal prior
## for the sd or scale, and a beta prior for the (rescaled)
## damping coefficient, with Jacobians for the transformations.
logpost_drw_hyper_r <- function(hyper, prior) {
  specific <- prior[["specific"]]
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  coef_raw <- stats::plogis(hyper[[2L]])
  ans <- stats::dnorm(sd, mean = 0, sd = specific[["scale"]], log = TRUE) + log_sd
  ans <- ans + stats::dbeta(coef_raw,
                            shape1 = specific[["shape1"]],
                            shape2 = specific[["shape2"]],
                            log = TRUE)
  ans + log(coef_raw) + log1p(-coef_raw)
}

## Damping coefficient on its original scale
coef_drw_r <- function(hyper, prior) {
  specific <- prior[["specific"]]
  min <- specific[["min"]]
  max <- specific[["max"]]
  (max - min) * stats::plogis(hyper[[2L]]) + min
}

## Log prior for DRW term, as calculated by 'logpost_drwrandom'
## or 'logpost_drwzero' in TMB. 'x' is a matrix of free
## parameters, with one column per series.
logpost_drw_r <- function(x, hyper, prior) {
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  sd <- exp(hyper[[1L]])
  coef <- coef_drw_r(hyper = hyper, prior = prior)
  ans <- logpost_drw_hyper_r(hyper = hyper, prior = prior)
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero)
      series <- c(0, series)
    else
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd"]], log = TRUE)
    n <- length(series)
    innov <- series[-1L] - coef * series[-n]
    ans <- ans + sum(log_dinnov_r(innov, sd = sd, df = df))
  }
  ans
}

## Log prior for DRW2 term, as calculated by 'logpost_drw2random'
## or 'logpost_drw2zero' in TMB. 'x' is a matrix of free
## parameters, with one column per series.
logpost_drw2_r <- function(x, hyper, prior) {
  specific <- prior[["specific"]]
  df <- df_innov(prior)
  sd <- exp(hyper[[1L]])
  coef <- coef_drw_r(hyper = hyper, prior = prior)
  ans <- logpost_drw_hyper_r(hyper = hyper, prior = prior)
  is_zero <- is.null(specific[["sd"]])
  for (i in seq_len(ncol(x))) {
    series <- x[, i]
    if (is_zero) {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd_slope"]], log = TRUE)
      series <- c(0, series)
    }
    else {
      ans <- ans + stats::dnorm(series[[1L]], sd = specific[["sd"]], log = TRUE)
      ans <- ans + stats::dnorm(series[[2L]] - series[[1L]],
                                sd = specific[["sd_slope"]],
                                log = TRUE)
    }
    slope <- diff(series)
    n <- length(slope)
    innov <- slope[-1L] - coef * slope[-n]
    ans <- ans + sum(log_dinnov_r(innov, sd = sd, df = df))
  }
  ans
}

test_that("DRW prior in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = 1:3, time = 1:7)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (df in list(NULL, 3, 1)) {
    mod <- mod_pois(deaths ~ time, data = data[data[["age"]] == 1L, ], exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, time ~ DRW(s = 0.7, sd = 0.5, df = df))
    expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_drw_r)
    mod <- set_prior(mod, time ~ DRW(sd = 0, min = 0, max = 0.95, df = df))
    expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_drw_r)
    mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, age:time ~ DRW(shape1 = 2, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 3L, logpost_r = logpost_drw_r)
  }
})

test_that("DRW2 prior in TMB matches R", {
  set.seed(0)
  data <- expand.grid(age = 1:3, time = 1:7)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (df in list(NULL, 3, 1)) {
    mod <- mod_pois(deaths ~ time, data = data[data[["age"]] == 1L, ], exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, time ~ DRW2(s = 0.7, sd = 0.5, sd_slope = 0.3, df = df))
    expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_drw2_r)
    mod <- set_prior(mod, time ~ DRW2(sd = 0, sd_slope = 0.4, min = 0, max = 0.95, df = df))
    expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_drw2_r)
    mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, age:time ~ DRW2(shape2 = 2, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 3L, logpost_r = logpost_drw2_r)
  }
})

test_that("SVD_DRW and SVD_DRW2 priors in TMB match R", {
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 1:5)
  data[["popn"]] <- 100
  data[["deaths"]] <- NA_real_
  for (df in list(NULL, 4)) {
    mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
      set_prior(`(Intercept)` ~ NFix())
    mod <- set_prior(mod, age:time ~ SVD_DRW(HMD, n_comp = 2, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_drw_r)
    mod <- set_prior(mod, age:time ~ SVD_DRW(HMD, n_comp = 2, sd = 0, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_drw_r)
    mod <- set_prior(mod, age:time ~ SVD_DRW2(HMD, n_comp = 2, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_drw2_r)
    mod <- set_prior(mod, age:time ~ SVD_DRW2(HMD, n_comp = 2, sd = 0, df = df))
    expect_tmb_matches_r(mod, term = "age:time", n_series = 2L, logpost_r = logpost_drw2_r)
  }
})

test_that("DRW and DRW2 with df = Inf give same TMB objective as default", {
  set.seed(0)
  data <- data.frame(time = 1:10, popn = 100, deaths = NA_real_)
  expect_same_fn <- function(mod_null, mod_inf) {
    f_null <- make_obj_no_data(mod_null)
    f_inf <- make_obj_no_data(mod_inf)
    on.exit({TMB::FreeADFun(f_null); TMB::FreeADFun(f_inf)})
    par <- f_null[["par"]]
    par[] <- rnorm(length(par))
    expect_equal(f_inf[["fn"]](par), f_null[["fn"]](par))
  }
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn)
  for (sd in c(1, 0)) {
    expect_same_fn(set_prior(mod, time ~ DRW(sd = sd)),
                   set_prior(mod, time ~ DRW(sd = sd, df = Inf)))
    expect_same_fn(set_prior(mod, time ~ DRW2(sd = sd)),
                   set_prior(mod, time ~ DRW2(sd = sd, df = Inf)))
  }
})
