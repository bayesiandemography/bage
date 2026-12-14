## Forecast coverage with a small RW2 sd: standard bage fit, grid
## correction for the sd (dev/hyper-grid/grid-hyper.R), and MCMC
## (dev/hyper-grid/rw2-pois.stan, written independently of bage).
##
## Simulate 26 periods from the prior; fit to the first 20; forecast
## periods 21-26; check coverage of the true log expected rate
## (intercept + time effect), by horizon. Also coverage of the sd.
##
## Run from package root:
##   N_SIM=100 S=0.01 Rscript dev/hyper-grid/check-forecast-rw2.R
## Saves results to dev/hyper-grid/check-forecast-rw2-<S>.rds (not committed).

devtools::load_all(quiet = TRUE)
source("dev/hyper-grid/grid-hyper.R")
suppressPackageStartupMessages(library(rstan))
stan_model <- rstan::stan_model("dev/hyper-grid/rw2-pois.stan")

n_sim <- as.integer(Sys.getenv("N_SIM", "100"))
s <- as.numeric(Sys.getenv("S", "0.01"))
n_fit <- 20L
n_forecast <- 6L
n_all <- n_fit + n_forecast
sd_init <- 1
sd_slope <- 0.02
sd_intercept <- 0.1
mean_disp <- 0.001
popn <- 2000

make_mod <- function(n) {
  data <- data.frame(time = seq_len(n), popn = popn, deaths = NA)
  mod_pois(deaths ~ time, data = data, exposure = popn) |>
    set_prior(`(Intercept)` ~ NFix(sd = sd_intercept)) |>
    set_prior(time ~ RW2(s = s, sd = sd_init, sd_slope = sd_slope)) |>
    set_disp(mean = mean_disp)
}

## simulation truth, over all periods
set.seed(0)
mod_sim <- set_seeds(make_mod(n_all))
mod_sim[["n_draw"]] <- n_sim
comp_sim <- components(mod_sim, quiet = TRUE)
aug_sim <- augment(mod_sim, quiet = TRUE)
outcome_sim <- as.matrix(aug_sim[["deaths"]])
get_rows <- function(comp, term, component, level = NULL) {
  is_row <- comp[["term"]] == term & comp[["component"]] == component
  if (!is.null(level))
    is_row <- is_row & comp[["level"]] == level
  comp[is_row, ]
}
truth_intercept <- as.matrix(get_rows(comp_sim, "(Intercept)", "effect")[[".fitted"]])[1, ]
truth_effect <- as.matrix(get_rows(comp_sim, "time", "effect")[[".fitted"]])
truth_sd <- as.matrix(get_rows(comp_sim, "time", "hyper", "sd")[[".fitted"]])[1, ]
truth_linpred <- sweep(truth_effect, 2L, truth_intercept, "+")

rank <- function(draws, truth) mean(draws < truth)
i_forecast <- n_fit + seq_len(n_forecast)

bage_summary <- function(mod) {
  comp <- components(mod, quiet = TRUE)
  sd <- as.matrix(get_rows(comp, "time", "hyper", "sd")[[".fitted"]])[1, ]
  fc <- forecast(mod, labels = i_forecast, quiet = TRUE)
  linpred <- log(as.matrix(fc[[".expected"]]))
  list(sd = sd, linpred = linpred)
}

fit_one <- function(i) {
  mod_est <- make_mod(n_fit)
  mod_est[["outcome"]] <- outcome_sim[seq_len(n_fit), i]
  mod_est[["data"]][["deaths"]] <- outcome_sim[seq_len(n_fit), i]
  t0 <- Sys.time()
  mod_std <- suppressMessages(fit(set_seeds(mod_est)))
  t_std <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  grid <- fit_grid_hyper(mod_std, term = "time", level = "sd", lower = log(1e-6))
  std <- bage_summary(mod_std)
  grd <- bage_summary(grid[["mod"]])
  stan_data <- list(n = n_fit, n_forecast = n_forecast,
                    deaths = as.integer(outcome_sim[seq_len(n_fit), i]),
                    popn = rep(popn, n_fit), s = s, sd_init = sd_init,
                    sd_slope = sd_slope, sd_intercept = sd_intercept,
                    mean_disp = mean_disp)
  stan <- suppressWarnings(
    rstan::sampling(stan_model, data = stan_data, chains = 4, cores = 4,
                    iter = 3000, warmup = 1000, seed = i, refresh = 0,
                    control = list(adapt_delta = 0.95)))
  draws <- as.matrix(stan)
  mcmc <- list(sd = draws[, "tau"],
               linpred = t(draws[, grep("^linpred_forecast\\[", colnames(draws))]))
  summ <- rstan::summary(stan)$summary
  truth <- truth_linpred[i_forecast, i]
  ranks_fc <- function(x) sapply(seq_len(n_forecast), function(h) rank(x[["linpred"]][h, ], truth[[h]]))
  list(i = i,
       sd_true = truth_sd[[i]],
       rank_sd = c(std = rank(std[["sd"]], truth_sd[[i]]),
                   grid = rank(grd[["sd"]], truth_sd[[i]]),
                   mcmc = rank(mcmc[["sd"]], truth_sd[[i]])),
       rank_fc = rbind(std = ranks_fc(std), grid = ranks_fc(grd), mcmc = ranks_fc(mcmc)),
       width90_fc = rbind(std = apply(std[["linpred"]], 1, function(x) diff(stats::quantile(x, c(0.05, 0.95)))),
                          grid = apply(grd[["linpred"]], 1, function(x) diff(stats::quantile(x, c(0.05, 0.95)))),
                          mcmc = apply(mcmc[["linpred"]], 1, function(x) diff(stats::quantile(x, c(0.05, 0.95))))),
       grid_weight_ends = grid[["weight_ends"]],
       grid_n_failed = grid[["n_failed"]],
       time = c(std = t_std, grid = grid[["time"]]),
       n_divergent = rstan::get_num_divergent(stan),
       rhat_max = max(summ[, "Rhat"], na.rm = TRUE),
       ess_tau = summ["tau", "n_eff"])
}

file_out <- sprintf("dev/hyper-grid/check-forecast-rw2-%s.rds", s)
res <- vector("list", n_sim)
t0 <- Sys.time()
for (i in seq_len(n_sim)) {
  res[[i]] <- tryCatch(fit_one(i), error = function(e) list(i = i, error = conditionMessage(e)))
  if (i %% 5 == 0) {
    saveRDS(res, file_out)
    cat(i, "done,", format(round(Sys.time() - t0, 1)), "\n")
  }
}
saveRDS(res, file_out)
cat("finished\n")
