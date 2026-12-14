## Coverage of AR1 with small s: compare bage with MCMC (NUTS, rstan)
## for the same model, written independently in
## dev/coverage/ar1-pois.stan (non-centred). Same simulated datasets
## for both methods. Follows dev/coverage/check-tmbstan.R.
##
## Model (from the bug sweep, Dec 2026): mod_pois(deaths ~ time),
## 50 periods, population 2000, NFix(sd = 0.01) intercept,
## AR1(s = S) for time, dispersion with mean 0.01. With s = 0.01,
## report_sim() gave 50% coverage of 0.69 for the time effect, and
## 95% coverage of 0.86 for the hyper-parameters.
##
## Run from package root: N_SIM=100 S=0.01 Rscript dev/coverage/check-tmbstan-ar1.R
## Saves results to dev/coverage/check-tmbstan-ar1-<S>.rds (not committed).

devtools::load_all(quiet = TRUE)
suppressPackageStartupMessages(library(rstan))
stan_model <- rstan::stan_model("dev/coverage/ar1-pois.stan")

n_sim <- as.integer(Sys.getenv("N_SIM", "100"))
s <- as.numeric(Sys.getenv("S", "0.01"))
set.seed(0)
data <- data.frame(time = 1:50, population = 2000, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = population) |>
  set_prior(`(Intercept)` ~ NFix(sd = 0.01)) |>
  set_prior(time ~ AR1(s = s)) |>
  set_disp(mean = 0.01)

## simulation truth
mod_sim <- set_seeds(mod)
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
truth_effect <- as.matrix(get_rows(comp_sim, "time", "effect")[[".fitted"]])
truth_sd <- as.matrix(get_rows(comp_sim, "time", "hyper", "sd")[[".fitted"]])[1, ]
truth_coef <- as.matrix(get_rows(comp_sim, "time", "hyper", "coef")[[".fitted"]])[1, ]

rank <- function(draws, truth) mean(draws < truth)
cover <- function(draws, truth, width) {
  p <- (1 - width) / 2
  q <- stats::quantile(draws, c(p, 1 - p))
  truth >= q[[1L]] && truth <= q[[2L]]
}
periods <- c(1L, 25L, 50L)

fit_one <- function(i) {
  mod_est <- mod
  mod_est[["outcome"]] <- outcome_sim[, i]
  ## bage
  mod_bage <- suppressMessages(fit(set_seeds(mod_est)))
  comp <- components(mod_bage, quiet = TRUE)
  bage_sd <- as.matrix(get_rows(comp, "time", "hyper", "sd")[[".fitted"]])[1, ]
  bage_coef <- as.matrix(get_rows(comp, "time", "hyper", "coef")[[".fitted"]])[1, ]
  bage_effect <- as.matrix(get_rows(comp, "time", "effect")[[".fitted"]])
  ## MCMC
  stan_data <- list(n = nrow(data), deaths = as.integer(outcome_sim[, i]),
                    popn = data[["population"]], s = s,
                    shape1 = 5, shape2 = 5, phi_min = 0.8, phi_max = 0.98,
                    sd_intercept = 0.01, mean_disp = 0.01)
  stan <- suppressWarnings(
    rstan::sampling(stan_model, data = stan_data, chains = 4, cores = 4,
                    iter = 3000, warmup = 1000, seed = i, refresh = 0,
                    control = list(adapt_delta = 0.95)))
  draws <- as.matrix(stan)
  stan_sd <- draws[, "tau"]
  stan_coef <- draws[, "phi"]
  stan_effect <- t(draws[, grep("^effect\\[", colnames(draws))])
  summ <- rstan::summary(stan)$summary
  n_t <- nrow(data)
  cover_effect <- function(eff, width)
    mean(sapply(seq_len(n_t), function(t) cover(eff[t, ], truth_effect[t, i], width)))
  list(i = i,
       sd_true = truth_sd[i],
       coef_true = truth_coef[i],
       rank_sd_bage = rank(bage_sd, truth_sd[i]),
       rank_sd_stan = rank(stan_sd, truth_sd[i]),
       rank_coef_bage = rank(bage_coef, truth_coef[i]),
       rank_coef_stan = rank(stan_coef, truth_coef[i]),
       rank_effect_bage = sapply(periods, function(t) rank(bage_effect[t, ], truth_effect[t, i])),
       rank_effect_stan = sapply(periods, function(t) rank(stan_effect[t, ], truth_effect[t, i])),
       cover50_effect_bage = cover_effect(bage_effect, 0.5),
       cover50_effect_stan = cover_effect(stan_effect, 0.5),
       cover95_effect_bage = cover_effect(bage_effect, 0.95),
       cover95_effect_stan = cover_effect(stan_effect, 0.95),
       sd_effect_bage = mean(apply(bage_effect, 1, stats::sd)),
       sd_effect_stan = mean(apply(stan_effect, 1, stats::sd)),
       q_sd_bage = stats::quantile(bage_sd, c(0.025, 0.5, 0.975)),
       q_sd_stan = stats::quantile(stan_sd, c(0.025, 0.5, 0.975)),
       n_divergent = rstan::get_num_divergent(stan),
       rhat_max = max(summ[, "Rhat"], na.rm = TRUE),
       ess_tau = summ["tau", "n_eff"])
}

file_out <- sprintf("dev/coverage/check-tmbstan-ar1-%s.rds", s)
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
