## Tests that the log posterior computed by TMB for RW_Seas() and
## RW2_Seas() matches the model in the help and in the Mathematical
## Details vignette (issue #129).
##
## The documented density is written independently here. Values for
## the random walk (alpha) and seasonal effects (lambda) are chosen
## first, then converted to TMB's parameters. Differences in the log
## posterior between two such sets of values, with hyper-parameters
## held fixed, are compared, so that hyper-parameter priors cancel.
## Exposure is tiny, so the data contribute almost nothing.


## Helper functions -----------------------------------------------------------

## log density of the documented model, for one series
logdens_seas_doc_one <- function(alpha, lambda, n_seas, is_rw2, is_zero, is_vary,
                                 sd, sd_slope, sd_seas, tau, omega) {
  n <- length(alpha)
  ans <- 0
  if (!is_zero)
    ans <- ans + dnorm(alpha[[1L]], sd = sd, log = TRUE)
  if (is_rw2) {
    ans <- ans + dnorm(alpha[[2L]] - alpha[[1L]], sd = sd_slope, log = TRUE)
    ans <- ans + sum(dnorm(diff(alpha, differences = 2L), sd = tau, log = TRUE))
  }
  else
    ans <- ans + sum(dnorm(diff(alpha), sd = tau, log = TRUE))
  s <- seq_len(n)
  is_last <- s %% n_seas == 0L
  is_first_year <- s < n_seas
  ans <- ans + sum(dnorm(lambda[is_first_year], sd = sd_seas, log = TRUE))
  if (is_vary) {
    is_later <- !is_first_year & !is_last
    i <- s[is_later]
    ans <- ans + sum(dnorm(lambda[i] - lambda[i - n_seas], sd = omega, log = TRUE))
  }
  ans
}

## draw alpha and lambda consistent with the documented model
draw_alpha_lambda_one <- function(n, n_seas, is_zero, is_vary) {
  alpha <- cumsum(rnorm(n, sd = 0.3))
  if (is_zero)
    alpha <- alpha - alpha[[1L]]
  lambda <- numeric(n)
  sum_seas <- 0
  for (i in seq_len(n)) {
    is_last <- i %% n_seas == 0L
    if (is_last) {
      lambda[[i]] <- -sum_seas
      sum_seas <- 0
    }
    else {
      if (i < n_seas)
        val <- rnorm(1, sd = 0.5)
      else if (is_vary)
        val <- lambda[[i - n_seas]] + rnorm(1, sd = 0.2)
      else
        val <- lambda[[i - n_seas]]
      lambda[[i]] <- val
      sum_seas <- sum_seas + val
    }
  }
  list(alpha = alpha, lambda = lambda)
}

## convert lambda for one series to TMB's free seasonal parameters
encode_lambda_one <- function(lambda, n_seas, is_zero, is_vary) {
  s <- seq_along(lambda)
  is_last <- s %% n_seas == 0L
  if (is_vary)
    is_free <- !is_last
  else
    is_free <- s < n_seas
  if (is_zero) {
    is_free[[1L]] <- FALSE
    lambda[is_free] - lambda[[1L]]
  }
  else
    lambda[is_free]
}

## TMB log posterior at given values
logpost_tmb <- function(mod, nm_term, effect, hyperrandfree, vals_hyper) {
  prior <- mod[["priors"]][[nm_term]]
  data <- make_fit_data(mod, aggregate = FALSE)
  par <- make_fit_parameters(mod)
  is_term <- names(par[["effectfree"]]) == nm_term
  par[["effectfree"]][is_term] <- effect
  par[["hyper"]][] <- log(unlist(vals_hyper)[levels_hyper(prior)])
  par[["hyperrandfree"]][] <- hyperrandfree
  map <- make_fit_map(mod)
  obj <- TMB::MakeADFun(data = data, parameters = par, map = map,
                        DLL = "bage", random = NULL, silent = TRUE)
  -1 * obj[["fn"]](obj[["par"]])
}

## compare TMB with the documented model for one prior
compare_seas <- function(prior, is_rw2, is_zero, is_vary, n_by) {
  n_seas <- prior[["specific"]][["n_seas"]]
  n_time <- 11L
  if (n_by == 1L) {
    data <- data.frame(time = seq_len(n_time))
    formula <- deaths ~ time
    nm_term <- "time"
  }
  else {
    data <- expand.grid(reg = letters[seq_len(n_by)], time = seq_len(n_time))
    formula <- deaths ~ reg:time
    nm_term <- "reg:time"
  }
  data[["deaths"]] <- 0
  data[["popn"]] <- 1e-8
  mod <- mod_pois(formula, data = data, exposure = popn) |>
    set_disp(mean = 0) |>
    set_prior(`(Intercept)` ~ Known(0))
  mod[["priors"]][[nm_term]] <- prior
  specific <- prior[["specific"]]
  vals_hyper <- list(sd = 0.3, sd_seas = 0.2)
  one_point <- function() {
    effect <- matrix(NA_real_, nrow = n_by, ncol = n_time)
    hyperrandfree <- NULL
    logdens <- 0
    for (i_by in seq_len(n_by)) {
      vals <- draw_alpha_lambda_one(n = n_time, n_seas = n_seas,
                                    is_zero = is_zero, is_vary = is_vary)
      alpha <- vals[["alpha"]]
      lambda <- vals[["lambda"]]
      effect[i_by, ] <- alpha + lambda
      hyperrandfree <- c(hyperrandfree,
                         encode_lambda_one(lambda, n_seas = n_seas,
                                           is_zero = is_zero, is_vary = is_vary))
      logdens <- logdens +
        logdens_seas_doc_one(alpha = alpha, lambda = lambda, n_seas = n_seas,
                             is_rw2 = is_rw2, is_zero = is_zero, is_vary = is_vary,
                             sd = specific[["sd"]], sd_slope = specific[["sd_slope"]],
                             sd_seas = specific[["sd_seas"]],
                             tau = vals_hyper[["sd"]], omega = vals_hyper[["sd_seas"]])
    }
    tmb <- logpost_tmb(mod = mod, nm_term = nm_term, effect = as.vector(effect),
                       hyperrandfree = hyperrandfree, vals_hyper = vals_hyper)
    c(tmb = tmb, doc = logdens)
  }
  p1 <- one_point()
  p2 <- one_point()
  c(tmb = p1[["tmb"]] - p2[["tmb"]], doc = p1[["doc"]] - p2[["doc"]])
}


## Tests ----------------------------------------------------------------------

cases <- expand.grid(is_rw2 = c(FALSE, TRUE),
                     is_zero = c(FALSE, TRUE),
                     is_vary = c(FALSE, TRUE),
                     n_by = c(1L, 2L))

for (i_case in seq_len(nrow(cases))) {
  case <- cases[i_case, ]
  label <- sprintf("%s(sd %s, s_seas %s), %d series",
                   if (case[["is_rw2"]]) "RW2_Seas" else "RW_Seas",
                   if (case[["is_zero"]]) "= 0" else "> 0",
                   if (case[["is_vary"]]) "> 0" else "= 0",
                   case[["n_by"]])
  test_that(paste("log posterior matches documented model:", label), {
    sd <- if (case[["is_zero"]]) 0 else 1.5
    s_seas <- if (case[["is_vary"]]) 1 else 0
    prior <- if (case[["is_rw2"]])
               RW2_Seas(n_seas = 4, s_seas = s_seas, sd = sd, sd_slope = 0.7, sd_seas = 0.4)
             else
               RW_Seas(n_seas = 4, s_seas = s_seas, sd = sd, sd_seas = 0.4)
    set.seed(i_case)
    ans <- compare_seas(prior = prior, is_rw2 = case[["is_rw2"]], is_zero = case[["is_zero"]],
                        is_vary = case[["is_vary"]], n_by = case[["n_by"]])
    expect_equal(ans[["tmb"]], ans[["doc"]], tolerance = 1e-6)
  })
}
