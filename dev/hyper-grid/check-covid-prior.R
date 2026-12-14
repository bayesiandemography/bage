## Held-back forecasts from covid models under different priors for
## the RW2 sd of the time effect ('sd_rw' in RW2_AR).
##
## For each window, fit the model on a grid of values of sd_rw
## (grid-hyper.R), then reweight the same grid fits for each prior:
##
## - half-normal, scale s_rw (bage's current prior)
## - exponential
## - gamma, shape 3/4
## - gamma, shape 1/2
##
## All four priors have the same median. Forecast each, and compare
## yearly total deaths with the truth, as in the project's held-back
## test (src/heldback.R). Also forecast from the standard fit.
##
## Run from package root:
##   COUNTRY=AUS Rscript dev/hyper-grid/check-covid-prior.R
## Saves results to dev/hyper-grid/check-covid-prior-<COUNTRY>.rds (not committed).

devtools::load_all(quiet = TRUE)
source("dev/hyper-grid/grid-hyper.R")

country <- Sys.getenv("COUNTRY", "AUS")
model <- Sys.getenv("MODEL", "strong_strong")
starts <- as.integer(strsplit(Sys.getenv("STARTS", "1960,1965,1970,1975,1980,1985,1990"), ",")[[1L]])
n_year_fit <- as.integer(Sys.getenv("N_YEAR_FIT", "20"))
dir_covid <- Sys.getenv("DIR_COVID", "../multi-covid-model")

mods <- readRDS(file.path(dir_covid, "out", sprintf("mod_%s.rds", country)))
newdata_all <- readRDS(file.path(dir_covid, "out", sprintf("newdata_%s.rds", country)))
deaths_true <- readRDS(file.path(dir_covid, "out", sprintf("deaths_true_%s.rds", country)))

## priors on sd_rw with the same median as the half-normal
make_log_prior_ratio <- function(s) {
  med <- s * stats::qnorm(0.75)
  log_hn <- function(x) stats::dnorm(x, sd = s, log = TRUE) + log(2)
  log_gamma <- function(shape) {
    rate <- stats::qgamma(0.5, shape = shape) / med
    function(x) stats::dgamma(x, shape = shape, rate = rate, log = TRUE) - log_hn(x)
  }
  list(halfnorm = function(x) 0 * x,
       exp = log_gamma(1),
       gamma0.75 = log_gamma(0.75),
       gamma0.5 = log_gamma(0.5))
}

summarise_forecast <- function(mod, newdata, truth) {
  fc <- forecast(mod, newdata = newdata, quiet = TRUE)
  years <- sort(unique(fc[["year"]]))
  total <- rowsum(as.matrix(fc[["deaths"]]), group = fc[["year"]])[as.character(years), , drop = FALSE]
  y <- truth[["deaths_true"]][match(years, truth[["year"]])]
  q <- t(apply(total, 1, stats::quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)))
  data.frame(year = years,
             h = seq_along(years),
             in50 = q[, 2] < y & y < q[, 4],
             in90 = q[, 1] < y & y < q[, 5],
             pc_error = 100 * (q[, 3] - y) / y,
             width90 = 100 * (q[, 5] - q[, 1]) / y)
}

sd_rw_quantiles <- function(mod) {
  comp <- components(mod, quiet = TRUE)
  x <- comp[comp[["component"]] == "hyper" & comp[["term"]] == "year" &
              comp[["level"]] == "sd_rw", ][[".fitted"]]
  stats::quantile(as.numeric(as.matrix(x)), c(0.025, 0.5, 0.975))
}

file_out <- sprintf("dev/hyper-grid/check-covid-prior-%s.rds", country)
res <- list()
for (start in starts) {
  i <- which(mods[["model"]] == model & mods[["n_year_fit"]] == n_year_fit &
               mods[["year_start"]] == start)
  newdata <- newdata_all[newdata_all[["n_year_fit"]] == n_year_fit &
                           newdata_all[["year_start"]] == start, ][["newdata"]][[1L]]
  t0 <- Sys.time()
  out <- tryCatch({
    set.seed(0)
    mod <- suppressMessages(fit(mods[["mod"]][[i]]))
    s <- mod[["priors"]][["year"]][["specific"]][["scale_rw"]]
    comp <- components(mod, quiet = TRUE)
    x <- log(as.numeric(as.matrix(comp[comp[["component"]] == "hyper" & comp[["term"]] == "year" &
                                       comp[["level"]] == "sd_rw", ][[".fitted"]])))
    grid <- fit_grid_hyper(mod, term = "year", level = "sd_rw",
                           lower = mean(x) - 7 * stats::sd(x),
                           upper = mean(x) + 4 * stats::sd(x),
                           log_prior_ratio = make_log_prior_ratio(s))
    fits <- c(list(standard = mod), lapply(grid[["mods_prior"]], `[[`, "mod"))
    fc <- do.call(rbind, lapply(names(fits), function(nm) {
      ans <- summarise_forecast(fits[[nm]], newdata, deaths_true)
      ans[["fit"]] <- nm
      ans
    }))
    sd_rw <- t(sapply(fits, sd_rw_quantiles))
    weights <- sapply(grid[["mods_prior"]], `[[`, "weight")
    list(start = start, s = s, forecast = fc, sd_rw = sd_rw,
         diag = grid[["diag"]], weights = weights,
         n_failed = grid[["n_failed"]])
  }, error = function(e) list(start = start, error = conditionMessage(e)))
  out[["time"]] <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  res[[as.character(start)]] <- out
  saveRDS(res, file_out)
  cat(country, start, "done,", round(out[["time"]], 1), "mins",
      if (!is.null(out[["error"]])) out[["error"]], "\n")
}
cat("finished\n")
