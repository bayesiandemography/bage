## Checks of the AR prior in TMB ('logpost_ar_inner') against
## independent calculations in R. See spec/ar-stationarity.md.


## Helpers --------------------------------------------------------------------

## Log density of a stationary AR series with marginal sd 'sd',
## calculated sequentially from Durbin-Levinson conditionals
logdens_ar_seq <- function(x, pacf, sd) {
  n_coef <- length(pacf)
  coef <- pacf_to_ar(matrix(pacf))[, 1]
  var_cond <- sd^2
  ans <- 0
  for (t in seq_along(x)) {
    n_prev <- min(t - 1L, n_coef)
    mean <- 0
    if (n_prev > 0L) {
      coef_t <- if (n_prev < n_coef) pacf_to_ar(matrix(pacf[seq_len(n_prev)]))[, 1] else coef
      mean <- sum(coef_t * x[(t - 1L):(t - n_prev)])
    }
    if (t >= 2L && t - 1L <= n_coef)
      var_cond <- var_cond * (1 - pacf[t - 1L]^2)
    ans <- ans + stats::dnorm(x[t], mean = mean, sd = sqrt(var_cond), log = TRUE)
  }
  ans
}

## Log density of a multivariate normal, with covariance 'V'
logdens_mvn <- function(x, V) {
  R <- chol(V)
  z <- backsolve(R, x, transpose = TRUE)
  -0.5 * length(x) * log(2 * pi) - sum(log(diag(R))) - 0.5 * sum(z^2)
}

## Log prior for AR term, as calculated by 'logpost_ar_inner'
## in TMB, but using 'logdens_ar_seq' in place of 'ARk'
## 'x' is a matrix, with one column per series
logpost_ar_r <- function(x, hyper, prior) {
  specific <- prior$specific
  n_coef <- specific$n_coef
  pacf_raw <- stats::plogis(hyper[seq_len(n_coef)])
  pacf <- specific$min + (specific$max - specific$min) * pacf_raw
  log_sd <- hyper[[n_coef + 1L]]
  sd <- exp(log_sd)
  ans <- sum(stats::dbeta(pacf_raw, specific$shape1, specific$shape2, log = TRUE)) +
    sum(log(pacf_raw) + log1p(-pacf_raw)) +
    stats::dnorm(sd, mean = 0, sd = specific$scale, log = TRUE) + log_sd
  for (i in seq_len(ncol(x)))
    ans <- ans + logdens_ar_seq(x = x[, i], pacf = pacf, sd = sd)
  ans
}

## TMB objective with no Laplace approximation, for model with
## no observed outcomes, so that the objective is
## the negative sum of the log priors
make_obj_no_data <- function(mod) {
  TMB::MakeADFun(data = make_fit_data(mod, aggregate = FALSE),
                 parameters = make_fit_parameters(mod),
                 map = make_fit_map(mod),
                 DLL = "bage",
                 random = NULL,
                 silent = TRUE)
}


## Sequential density ---------------------------------------------------------

test_that("sequential AR density equals multivariate normal with stationary covariance", {
  set.seed(0)
  for (pacf in list(0.7, c(0.5, -0.3), c(0.6, -0.4, 0.8), c(-0.95, 0.2, 0.5, -0.1))) {
    coef <- pacf_to_ar(matrix(pacf))[, 1]
    sd <- 1.7
    x <- rnorm(9)
    rho <- stats::ARMAacf(ar = coef, lag.max = 8)
    V <- sd^2 * stats::toeplitz(unname(rho))
    expect_equal(logdens_ar_seq(x = x, pacf = pacf, sd = sd),
                 logdens_mvn(x = x, V = V))
  }
})


## TMB ------------------------------------------------------------------------

test_that("AR prior in TMB matches R calculation - AR(3), main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ AR(n_coef = 3, s = 0.7, shape1 = 2, shape2 = 3))
  prior <- mod$priors[["time"]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f$par
  is_effect <- names(par) == "effectfree"
  is_hyper <- names(par) == "hyper"
  i_time <- which(is_effect)[-1L]
  totals <- double(5)
  for (i in seq_along(totals)) {
    par[i_time] <- rnorm(8)
    par[is_hyper] <- rnorm(4)
    x <- matrix(par[i_time])
    totals[[i]] <- f$fn(par) + logpost_ar_r(x = x, hyper = par[is_hyper], prior = prior)
  }
  expect_equal(totals, rep(totals[[1]], 5))
})

test_that("AR prior in TMB matches R calculation - AR1, main effect", {
  set.seed(0)
  data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ AR1(min = 0.6, max = 0.95))
  prior <- mod$priors[["time"]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f$par
  is_effect <- names(par) == "effectfree"
  is_hyper <- names(par) == "hyper"
  i_time <- which(is_effect)[-1L]
  totals <- double(5)
  for (i in seq_along(totals)) {
    par[i_time] <- rnorm(8)
    par[is_hyper] <- rnorm(2)
    x <- matrix(par[i_time])
    totals[[i]] <- f$fn(par) + logpost_ar_r(x = x, hyper = par[is_hyper], prior = prior)
  }
  expect_equal(totals, rep(totals[[1]], 5))
})

test_that("AR prior in TMB matches R calculation - AR(2), interaction with two series", {
  set.seed(0)
  data <- expand.grid(age = c("a", "b"), time = 1:7)
  data$popn <- 100
  data$deaths <- NA_real_
  mod <- mod_pois(deaths ~ age:time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(age:time ~ AR(n_coef = 2))
  prior <- mod$priors[["age:time"]]
  f <- make_obj_no_data(mod)
  on.exit(TMB::FreeADFun(f))
  par <- f$par
  is_effect <- names(par) == "effectfree"
  is_hyper <- names(par) == "hyper"
  i_term <- which(is_effect)[-1L]
  expect_identical(length(i_term), 14L)
  totals <- double(5)
  for (i in seq_along(totals)) {
    par[i_term] <- rnorm(14)
    par[is_hyper] <- rnorm(3)
    x <- t(matrix(par[i_term], nrow = 2)) ## age varies fastest; one column per age
    totals[[i]] <- f$fn(par) + logpost_ar_r(x = x, hyper = par[is_hyper], prior = prior)
  }
  expect_equal(totals, rep(totals[[1]], 5))
})
