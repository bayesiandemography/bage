## Forecast coverage when the covid model is exactly right.
##
## Fit one covid model (../multi-covid-model), take its posterior
## draws as true worlds, simulate deaths for the fitted years from
## draw j, take true deaths for the forecast years from forecast draw j,
## refit, forecast with the same 'newdata', and check coverage of true
## yearly total deaths, as in the project's held-back test
## (src/deaths_pred.R, src/heldback.R).
##
## Nominal coverage: bage's approximation is fine for this model, and
## real-data over-coverage comes from the model. Over-coverage: the
## approximation is at fault. (Truths are posterior, not prior, draws,
## so calibration is approximate.)
##
## Run from package root:
##   N_SIM=100 COUNTRY=AUS MODEL=strong_strong WINDOW=1 Rscript dev/hyper-grid/check-covid-sim.R
## Saves results to dev/hyper-grid/check-covid-sim-<COUNTRY>-<MODEL>-<WINDOW>.rds (not committed).

devtools::load_all(quiet = TRUE)
suppressPackageStartupMessages(library(dplyr))

n_sim <- as.integer(Sys.getenv("N_SIM", "100"))
country <- Sys.getenv("COUNTRY", "AUS")
model <- Sys.getenv("MODEL", "strong_strong")
window <- as.integer(Sys.getenv("WINDOW", "1"))
dir_covid <- Sys.getenv("DIR_COVID", "../multi-covid-model")

mods <- readRDS(file.path(dir_covid, "out", sprintf("mod_%s.rds", country)))
mods <- mods[mods[["model"]] == model, ]
row <- mods[window, ]
newdata_all <- readRDS(file.path(dir_covid, "out", sprintf("newdata_%s.rds", country)))
newdata <- newdata_all[newdata_all[["n_year_fit"]] == row[["n_year_fit"]] &
                         newdata_all[["year_start"]] == row[["year_start"]], ][["newdata"]][[1L]]
cat(country, model, "n_year_fit", row[["n_year_fit"]], "year_start", row[["year_start"]], "\n")

set.seed(0)
mod <- row[["mod"]][[1L]]
mod_true <- suppressMessages(fit(mod))
## true rates in fitted years and true deaths in forecast years, draw by draw
aug_true <- augment(mod_true, quiet = TRUE)
rates_true <- as.matrix(aug_true[[".fitted"]])
exposure <- mod_true[["data"]][["exposure"]]
fc_true <- forecast(mod_true, newdata = newdata, quiet = TRUE)
years_fc <- sort(unique(fc_true[["year"]]))
deaths_fc_true <- as.matrix(fc_true[["deaths"]])
total_fc_true <- rowsum(deaths_fc_true, group = fc_true[["year"]])[as.character(years_fc), , drop = FALSE]

rank <- function(draws, truth) mean(draws < truth) + 0.5 * mean(draws == truth)

fit_one <- function(j) {
  set.seed(j)
  deaths_sim <- stats::rpois(n = length(exposure), lambda = rates_true[, j] * exposure)
  mod_j <- unfit(mod)
  mod_j[["outcome"]] <- as.double(deaths_sim)
  mod_j[["data"]][["deaths"]] <- deaths_sim
  mod_j <- set_seeds(mod_j)
  t0 <- Sys.time()
  mod_j <- suppressMessages(fit(mod_j))
  time <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  fc <- forecast(mod_j, newdata = newdata, quiet = TRUE)
  total_fc <- rowsum(as.matrix(fc[["deaths"]]), group = fc[["year"]])[as.character(years_fc), , drop = FALSE]
  truth <- total_fc_true[, j]
  list(j = j,
       rank = vapply(seq_along(years_fc), function(h) rank(total_fc[h, ], truth[[h]]), 0),
       width90 = apply(total_fc, 1, function(x) diff(stats::quantile(x, c(0.05, 0.95)))) / truth,
       time = time)
}

file_out <- sprintf("dev/hyper-grid/check-covid-sim-%s-%s-%d.rds", country, model, window)
res <- vector("list", n_sim)
t0 <- Sys.time()
for (j in seq_len(n_sim)) {
  res[[j]] <- tryCatch(fit_one(j), error = function(e) list(j = j, error = conditionMessage(e)))
  if (j %% 5 == 0) {
    saveRDS(res, file_out)
    cat(j, "done,", format(round(Sys.time() - t0, 1)), "\n")
  }
}
saveRDS(res, file_out)
cat("finished\n")
