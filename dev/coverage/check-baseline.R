## Steps 1b-1d of spec/coverage-diagnosis.md: bias, coverage of
## '.expected', and rank histograms (simulation-based calibration),
## for the baseline model, where estimation and simulation models
## agree. Mirrors report_sim(): truth from components() and augment()
## on the unfitted model, then one fit per simulated dataset.
## Run from package root: Rscript dev/coverage/check-baseline.R

devtools::load_all(quiet = TRUE)

n_sim <- 200L
set.seed(0)
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1))

## simulation truth, as in report_sim()
mod_sim <- mod
mod_sim[["n_draw"]] <- n_sim
comp_sim <- components(mod_sim, quiet = TRUE)
aug_sim <- augment(mod_sim, quiet = TRUE)
outcome_sim <- as.matrix(aug_sim[["deaths"]])
get_rows <- function(comp, term, component)
  comp[comp[["term"]] == term & comp[["component"]] == component, ]
truth_effect <- as.matrix(get_rows(comp_sim, "time", "effect")[[".fitted"]])
truth_sd <- as.matrix(get_rows(comp_sim, "time", "hyper")[[".fitted"]])
truth_disp <- as.matrix(get_rows(comp_sim, "disp", "disp")[[".fitted"]])
truth_expected <- as.matrix(aug_sim[[".expected"]])

## fit each simulated dataset; keep normalised ranks, errors, coverage
fit_one <- function(i) {
  mod_est <- mod
  mod_est[["outcome"]] <- outcome_sim[, i]
  mod_est <- set_seeds(mod_est)
  mod_est <- suppressMessages(fit(mod_est))
  comp <- components(mod_est, quiet = TRUE)
  aug <- augment(mod_est, quiet = TRUE)
  est_effect <- as.matrix(get_rows(comp, "time", "effect")[[".fitted"]])
  est_sd <- as.matrix(get_rows(comp, "time", "hyper")[[".fitted"]])
  est_disp <- as.matrix(get_rows(comp, "disp", "disp")[[".fitted"]])
  est_expected <- as.matrix(aug[[".expected"]])
  rank <- function(est, truth) rowMeans(est < truth)   ## in [0, 1]
  cover <- function(est, truth, width) {
    a <- (1 - width) / 2
    lo <- apply(est, 1, stats::quantile, probs = a)
    hi <- apply(est, 1, stats::quantile, probs = 1 - a)
    truth >= lo & truth <= hi
  }
  list(rank_effect = rank(est_effect, truth_effect[, i]),
       rank_sd = rank(est_sd, truth_sd[, i]),
       rank_disp = rank(est_disp, truth_disp[, i]),
       rank_expected = rank(est_expected, truth_expected[, i]),
       error_effect = apply(est_effect, 1, stats::median) - truth_effect[, i],
       cover50_effect = cover(est_effect, truth_effect[, i], 0.5),
       cover95_effect = cover(est_effect, truth_effect[, i], 0.95),
       cover50_expected = cover(est_expected, truth_expected[, i], 0.5),
       cover95_expected = cover(est_expected, truth_expected[, i], 0.95),
       sd_true = truth_sd[, i],
       sd_est = stats::median(est_sd),
       disp_true = truth_disp[, i],
       disp_est = stats::median(est_disp))
}
res <- lapply(seq_len(n_sim), fit_one)
pull <- function(nm) do.call(rbind, lapply(res, `[[`, nm))   ## n_sim x n_time

cat("\n== Coverage (mean over simulations and periods) ==\n")
cat(sprintf("time effect: 50%% %.3f   95%% %.3f\n",
            mean(pull("cover50_effect")), mean(pull("cover95_effect"))))
cat(sprintf(".expected:   50%% %.3f   95%% %.3f\n",
            mean(pull("cover50_expected")), mean(pull("cover95_expected"))))

cat("\n== Coverage of time effect by period (95%) ==\n")
print(round(colMeans(pull("cover95_effect")), 2))

cat("\n== Bias: mean error of posterior median of time effect, by period ==\n")
err <- pull("error_effect")
print(round(colMeans(err), 3))
cat("mean error:", round(mean(err), 4),
    "  mean abs error:", round(mean(abs(err)), 4), "\n")

cat("\n== Rank histograms: counts in 10 bins (uniform: about", n_sim / 10, "each) ==\n")
hist_counts <- function(x) table(cut(x, breaks = seq(0, 1, 0.1), include.lowest = TRUE))
for (t in c(1, 10, 20, 30)) {
  cat(sprintf("time effect, period %2d: ", t))
  cat(hist_counts(pull("rank_effect")[, t]), "\n")
}
cat("sd (time):              "); cat(hist_counts(pull("rank_sd")[, 1]), "\n")
cat("disp:                   "); cat(hist_counts(pull("rank_disp")[, 1]), "\n")
cat(".expected, period 15:   "); cat(hist_counts(pull("rank_expected")[, 15]), "\n")

cat("\n== Hyper-parameters: true versus estimated (posterior median) ==\n")
hyper <- data.frame(sd_true = unlist(lapply(res, `[[`, "sd_true")),
                    sd_est = unlist(lapply(res, `[[`, "sd_est")),
                    disp_true = unlist(lapply(res, `[[`, "disp_true")),
                    disp_est = unlist(lapply(res, `[[`, "disp_est")))
print(summary(hyper))
cat("cor(sd_true, sd_est):", round(cor(hyper$sd_true, hyper$sd_est), 3),
    "  cor(disp_true, disp_est):", round(cor(hyper$disp_true, hyper$disp_est), 3), "\n")
