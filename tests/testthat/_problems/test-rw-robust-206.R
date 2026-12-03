# Extracted from test-rw-robust.R:206

# prequel ----------------------------------------------------------------------
log_dinnov_r <- function(x, sd, df) {
  if (is.infinite(df))
    stats::dnorm(x, sd = sd, log = TRUE)
  else
    stats::dt(x / sd, df = df, log = TRUE) - log(sd)
}
logpost_rw_r <- function(x, hyper, prior) {
  specific <- prior$specific
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific$scale, log = TRUE) + log_sd
  is_zero <- is.null(specific$sd)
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
logpost_rw2_r <- function(x, hyper, prior) {
  specific <- prior$specific
  df <- df_innov(prior)
  log_sd <- hyper[[1L]]
  sd <- exp(log_sd)
  ans <- stats::dnorm(sd, mean = 0, sd = specific$scale, log = TRUE) + log_sd
  is_zero <- is.null(specific$sd)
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

# test -------------------------------------------------------------------------
set.seed(0)
data <- data.frame(time = 1:8, popn = 100, deaths = NA_real_)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix()) |>
    set_prior(time ~ RW2())
expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
mod <- set_prior(mod, time ~ RW2(sd = 0))
expect_tmb_matches_r(mod, term = "time", n_series = 1L, logpost_r = logpost_rw2_r)
