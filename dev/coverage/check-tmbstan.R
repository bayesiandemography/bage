## Step 3 of spec/coverage-diagnosis.md: compare bage's posterior for
## the sd of the random walk with MCMC (NUTS, rstan) for the same
## model, written independently in dev/coverage/rw-pois.stan with a
## non-centred random walk. (NUTS via tmbstan on bage's own TMB
## objective, which is centred, gave divergent transitions and poor
## mixing for sd.) Same simulated datasets for both methods.
##
## Calibration is measured by the rank of the true value among
## posterior draws (simulation-based calibration): uniform if
## calibrated.
##
## Run from package root: Rscript dev/coverage/check-tmbstan.R
## Saves results to dev/coverage/check-tmbstan.rds (not committed).

devtools::load_all(quiet = TRUE)
suppressPackageStartupMessages(library(rstan))
stan_model <- rstan::stan_model("dev/coverage/rw-pois.stan")

n_sim <- as.integer(Sys.getenv("N_SIM", "100"))
set.seed(0)
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1))

## simulation truth
mod_sim <- set_seeds(mod)
mod_sim[["n_draw"]] <- n_sim
comp_sim <- components(mod_sim, quiet = TRUE)
aug_sim <- augment(mod_sim, quiet = TRUE)
outcome_sim <- as.matrix(aug_sim[["deaths"]])
get_rows <- function(comp, term, component)
  comp[comp[["term"]] == term & comp[["component"]] == component, ]
truth_effect <- as.matrix(get_rows(comp_sim, "time", "effect")[[".fitted"]])
truth_sd <- as.matrix(get_rows(comp_sim, "time", "hyper")[[".fitted"]])[1, ]
truth_disp <- as.matrix(get_rows(comp_sim, "disp", "disp")[[".fitted"]])[1, ]

rank <- function(draws, truth) mean(draws < truth)
periods <- c(1L, 15L, 30L)

fit_one <- function(i) {
  mod_est <- mod
  mod_est[["outcome"]] <- outcome_sim[, i]
  ## bage
  mod_bage <- suppressMessages(fit(set_seeds(mod_est)))
  comp <- components(mod_bage, quiet = TRUE)
  bage_sd <- as.matrix(get_rows(comp, "time", "hyper")[[".fitted"]])[1, ]
  bage_disp <- as.matrix(get_rows(comp, "disp", "disp")[[".fitted"]])[1, ]
  bage_effect <- as.matrix(get_rows(comp, "time", "effect")[[".fitted"]])
  ## MCMC: the same model written in Stan, non-centred (bage's own
  ## objective, centred, gives divergent transitions under NUTS when
  ## sd is small)
  stan_data <- list(n = nrow(data), deaths = as.integer(outcome_sim[, i]),
                    popn = data[["popn"]], s = 0.1, sd_init = 1, mean_disp = 1)
  stan <- suppressWarnings(
    rstan::sampling(stan_model, data = stan_data, chains = 4, cores = 4,
                    iter = 3000, warmup = 1000, seed = i, refresh = 0,
                    control = list(adapt_delta = 0.95)))
  draws <- as.matrix(stan)
  stan_sd <- draws[, "sd_innov"]
  stan_disp <- draws[, "disp"]
  stan_effect <- t(draws[, grep("^effect\\[", colnames(draws))])
  summ <- rstan::summary(stan)$summary
  list(i = i,
       sd_true = truth_sd[i],
       disp_true = truth_disp[i],
       rank_sd_bage = rank(bage_sd, truth_sd[i]),
       rank_sd_stan = rank(stan_sd, truth_sd[i]),
       rank_disp_bage = rank(bage_disp, truth_disp[i]),
       rank_disp_stan = rank(stan_disp, truth_disp[i]),
       rank_effect_bage = sapply(periods, function(t) rank(bage_effect[t, ], truth_effect[t, i])),
       rank_effect_stan = sapply(periods, function(t) rank(stan_effect[t, ], truth_effect[t, i])),
       q_sd_bage = stats::quantile(bage_sd, c(0.025, 0.5, 0.975)),
       q_sd_stan = stats::quantile(stan_sd, c(0.025, 0.5, 0.975)),
       n_divergent = rstan::get_num_divergent(stan),
       rhat_max = max(summ[, "Rhat"], na.rm = TRUE),
       ess_hyper = summ["sd_innov", "n_eff"])
}

res <- vector("list", n_sim)
for (i in seq_len(n_sim)) {
  res[[i]] <- tryCatch(fit_one(i), error = function(e) {
    message("simulation ", i, " failed: ", conditionMessage(e)); NULL
  })
  if (i %% 10 == 0) message("done ", i)
}
saveRDS(res, "dev/coverage/check-tmbstan.rds")

res <- Filter(Negate(is.null), res)
pull <- function(nm) sapply(res, `[[`, nm)
hist_counts <- function(x) table(cut(x, breaks = seq(0, 1, 0.1), include.lowest = TRUE))
cover95 <- function(r) mean(r >= 0.025 & r <= 0.975)
cover50 <- function(r) mean(r >= 0.25 & r <= 0.75)

cat("\nsimulations completed:", length(res), "of", n_sim, "\n")
cat("MCMC: datasets with any divergent transitions:", sum(pull("n_divergent") > 0),
    "; max Rhat > 1.01:", sum(pull("rhat_max") > 1.01),
    "; min ESS for hyper:", round(min(pull("ess_hyper"))), "\n")

cat("\n== Rank histograms, 10 bins (uniform: about", length(res) / 10, "each) ==\n")
show <- function(label, r) {
  cat(sprintf("%-22s %s   cover50 %.2f  cover95 %.2f\n", label,
              paste(sprintf("%3d", hist_counts(r)), collapse = " "),
              cover50(r), cover95(r)))
}
show("sd, bage", pull("rank_sd_bage"))
show("sd, MCMC", pull("rank_sd_stan"))
show("disp, bage", pull("rank_disp_bage"))
show("disp, MCMC", pull("rank_disp_stan"))
re_bage <- t(pull("rank_effect_bage"))
re_stan <- t(pull("rank_effect_stan"))
for (j in seq_along(periods)) {
  show(sprintf("effect t=%d, bage", periods[j]), re_bage[, j])
  show(sprintf("effect t=%d, MCMC", periods[j]), re_stan[, j])
}

cat("\n== sd: posterior medians and 95% intervals, by true sd ==\n")
q_bage <- t(pull("q_sd_bage"))
q_stan <- t(pull("q_sd_stan"))
tab <- data.frame(sd_true = pull("sd_true"),
                  med_bage = q_bage[, 2], med_stan = q_stan[, 2],
                  lo_bage = q_bage[, 1], lo_stan = q_stan[, 1],
                  hi_bage = q_bage[, 3], hi_stan = q_stan[, 3])
tab <- tab[order(tab$sd_true), ]
tab$group <- cut(tab$sd_true, stats::quantile(tab$sd_true, 0:4 / 4),
                 include.lowest = TRUE, labels = c("Q1 (smallest)", "Q2", "Q3", "Q4"))
print(stats::aggregate(tab[setdiff(names(tab), "group")], tab["group"],
                       function(x) round(mean(x), 4)))
