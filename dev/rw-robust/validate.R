## Validation of t-distributed innovations in random-walk priors.
## See spec/rw-robust.md, step 9. Run from the package root:
##   Rscript dev/rw-robust/validate.R
## Results are printed, and summarised in the spec.
##
## Part 1. Known jump. A Poisson series whose log rate follows a
##   smooth trend, plus a single level shift. Fit with normal
##   innovations (df = NULL) and t innovations (df = 4), and compare
##   (a) the estimate of tau (sd or scale), (b) the estimated jump,
##   (c) accuracy and coverage away from the jump.
##   Done with noisy data (population 1e4) and precise data (1e6).
## Part 2. Calibration. report_sim() with data simulated from a
##   prior with t innovations, estimated with t and with normal
##   innovations: coverage of 50% and 95% intervals.
## Part 3. Fitting failures. Count fits that fail, by prior, df and
##   precision of data.

devtools::load_all(quiet = TRUE)
suppressPackageStartupMessages(library(dplyr))
quiet <- function(expr) suppressMessages(expr)


## Part 1: known jump ---------------------------------------------------------

make_truth <- function(n_time, i_jump, size_jump, sd_trend, seed) {
  set.seed(seed)
  slope <- cumsum(rnorm(n_time, sd = sd_trend))     ## smooth: integrated RW
  trend <- cumsum(slope) / 10
  jump <- size_jump * (seq_len(n_time) >= i_jump)
  -4 + trend + jump
}

fit_one <- function(data, prior_time) {
  mod <- mod_pois(deaths ~ time, data = data, exposure = popn)
  mod <- set_prior(mod, time ~ prior_time)
  quiet(fit(mod))
}

summarise_fit <- function(mod, truth, i_jump, label) {
  comp <- quiet(components(mod))
  fitted <- quiet(augment(mod))[[".fitted"]]
  log_rate <- log(fitted)
  hyper <- comp[comp[["term"]] == "time" & comp[["component"]] == "hyper", ]
  hyper <- hyper[hyper[["level"]] %in% c("sd", "scale"), ]
  tau <- hyper[[".fitted"]]
  jump <- log_rate[i_jump] - log_rate[i_jump - 1L]
  true_jump <- truth[i_jump] - truth[i_jump - 1L]
  away <- abs(seq_along(truth) - i_jump) > 2L
  err <- log_rate - truth
  q <- function(x, p) as.double(rvec::draws_quantile(x, probs = p)[[1L]])
  lower <- q(log_rate, 0.025)
  upper <- q(log_rate, 0.975)
  point <- as.double(rvec::draws_median(log_rate))
  tibble(model = label,
         tau_label = hyper[["level"]],
         tau = as.double(rvec::draws_median(tau)),
         jump_true = true_jump,
         jump_est = as.double(rvec::draws_median(jump)),
         jump_lower = q(jump, 0.025),
         jump_upper = q(jump, 0.975),
         rmse_away = sqrt(mean((point[away] - truth[away])^2)),
         cover95_all = mean(truth >= lower & truth <= upper),
         cover95_away = mean((truth >= lower & truth <= upper)[away]))
}

run_part1 <- function(seed, popn) {
  n_time <- 40L
  i_jump <- 26L
  truth <- make_truth(n_time = n_time, i_jump = i_jump, size_jump = 0.5,
                      sd_trend = 0.02, seed = seed)
  data <- data.frame(time = seq_len(n_time), popn = popn)
  data$deaths <- rpois(n_time, lambda = data$popn * exp(truth))
  priors <- list("RW()" = RW(),
                 "RW(df = 4)" = RW(df = 4),
                 "RW2()" = RW2(),
                 "RW2(df = 4)" = RW2(df = 4))
  ans <- lapply(names(priors), function(nm) {
    mod <- fit_one(data, priors[[nm]])
    summarise_fit(mod, truth = truth, i_jump = i_jump, label = nm)
  })
  ans <- bind_rows(ans)
  ans$seed <- seed
  ans$popn <- popn
  ans
}

cat("\n== Part 1: series with a known jump (size 0.5 on log scale) ==\n\n")
part1 <- bind_rows(lapply(1:5, run_part1, popn = 1e4),
                   lapply(1:5, run_part1, popn = 1e6))
options(pillar.sigfig = 3, width = 120)
print(part1, n = Inf)
cat("\nAverages over seeds:\n")
part1 |>
  group_by(popn, model) |>
  summarise(tau = mean(tau),
            jump_est = mean(jump_est),
            jump_width = mean(jump_upper - jump_lower),
            rmse_away = mean(rmse_away),
            cover95_away = mean(cover95_away),
            .groups = "drop") |>
  print()


## Part 2: calibration with report_sim() --------------------------------------

## report_sim() stops at the first simulated dataset whose fit fails,
## so it is called one simulation at a time; failures are counted,
## and coverage is averaged over the fits that succeed. report_sim()
## simulates from seeds stored in 'mod_sim', not from the global
## random number stream, so the stored seeds are reset for each
## simulation with set_seeds(); with the same 'seed', the same data
## are simulated for each estimation model.

run_sim_one <- function(mod_est, mod_sim, seed) {
  set.seed(seed)
  mod_sim <- set_seeds(mod_sim)
  ans <- tryCatch(suppressWarnings(quiet(report_sim(mod_est = mod_est,
                                                    mod_sim = mod_sim,
                                                    n_sim = 1))),
                  error = function(e) NULL)
  if (is.null(ans))
    return(NULL)
  comp <- ans[["components"]]
  is_time <- comp[["term"]] == "time"
  effect <- comp[is_time & comp[["component"]] == "effect", ]
  hyper <- comp[is_time & comp[["component"]] == "hyper", ]
  aug <- ans[["augment"]]
  aug <- aug[aug[[".var"]] == ".fitted", ]
  ## hyper-parameter only comparable when estimation and simulation
  ## models agree on its meaning (sd or scale)
  same <- identical(df_innov(mod_est[["priors"]][["time"]]),
                    df_innov(mod_sim[["priors"]][["time"]]))
  tibble(seed = seed,
         time_cover_50 = effect[[".cover_50"]],
         time_cover_95 = effect[[".cover_95"]],
         time_length_95 = effect[[".length_95"]],
         tau_cover_95 = if (same) hyper[[".cover_95"]] else NA_real_,
         fitted_cover_50 = aug[[".cover_50"]],
         fitted_cover_95 = aug[[".cover_95"]])
}

run_sim <- function(mod_est, mod_sim, n_sim, label) {
  res <- bind_rows(lapply(seq_len(n_sim), function(seed) run_sim_one(mod_est, mod_sim, seed)))
  tibble(setting = label,
         n_failed = n_sim - nrow(res),
         time_cover_50 = mean(res[["time_cover_50"]]),
         time_cover_95 = mean(res[["time_cover_95"]]),
         time_length_95 = mean(res[["time_length_95"]]),
         tau_cover_95 = mean(res[["tau_cover_95"]]),
         fitted_cover_50 = mean(res[["fitted_cover_50"]]),
         fitted_cover_95 = mean(res[["fitted_cover_95"]]))
}

cat("\n== Part 2: report_sim(), coverage of 50% and 95% intervals ==\n\n")
## Intercept fixed at 0, so the time effect is identified;
## s = 0.1 keeps simulated rates within a plausible range; small
## counts (about 20 per period), so the prior matters
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod_t <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1, df = 4))
mod_normal <- set_prior(mod_t, time ~ RW(s = 0.1))
n_sim <- 200
part2 <- bind_rows(
  run_sim(mod_t, mod_t, n_sim, "sim t,      est t"),
  run_sim(mod_normal, mod_t, n_sim, "sim t,      est normal"),
  run_sim(mod_normal, mod_normal, n_sim, "sim normal, est normal"),
  run_sim(mod_t, mod_normal, n_sim, "sim normal, est t"))
cat("n_sim =", n_sim, "per setting\n")
print(part2, width = Inf)


## Part 3: fitting failures -------------------------------------------------

## A failure is an error from fit() (in practice, a failed Cholesky
## factorisation of the posterior precision, accompanied by a
## warning about NaNs in the standard errors of the hyper-parameters).

cat("\n== Part 3: fits that fail, out of 10 series with a jump ==\n\n")
fails_one <- function(seed, popn, nm_prior, df) {
  n_time <- 40L
  truth <- make_truth(n_time = n_time, i_jump = 26L, size_jump = 0.5,
                      sd_trend = 0.02, seed = seed)
  data <- data.frame(time = seq_len(n_time), popn = popn)
  data$deaths <- rpois(n_time, lambda = data$popn * exp(truth))
  prior <- if (nm_prior == "RW") RW(df = df) else RW2(df = df)
  failed <- FALSE
  suppressWarnings(tryCatch(fit_one(data, prior), error = function(e) failed <<- TRUE))
  failed
}
grid <- expand.grid(seed = 1:10, popn = c(1e4, 1e6), prior = c("RW", "RW2"),
                    df = c("NULL", "4", "2", "1"), stringsAsFactors = FALSE)
grid$failed <- mapply(function(seed, popn, prior, df) {
  df <- if (df == "NULL") NULL else as.numeric(df)
  fails_one(seed, popn, prior, df)
}, grid$seed, grid$popn, grid$prior, grid$df)
grid |>
  group_by(prior, df, popn) |>
  summarise(n_failed = sum(failed), .groups = "drop") |>
  tidyr::pivot_wider(names_from = popn, values_from = n_failed,
                     names_prefix = "popn_") |>
  print()
