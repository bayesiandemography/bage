## Held-back forecasts from covid models (../multi-covid-model) with
## two priors for the time main effect:
##
## - RW2_AR(s_rw = 0.01), as in the project's 'strong_strong' model
## - RW2 plus independent noise, approximated by
##   RW2_AR1(s_rw = 0.01, min = 0, max = 0.001)
##
## Yearly total deaths are compared with the truth, as in the
## project's held-back test (src/heldback.R).
##
## Run from package root:
##   COUNTRY=AUS Rscript dev/coverage/check-covid-noise.R
##   COUNTRY=AUS PRIORS=s005 Rscript dev/coverage/check-covid-noise.R
## Saves results to dev/coverage/check-covid-noise[-<PRIORS>]-<COUNTRY>.rds (not committed).

devtools::load_all(quiet = TRUE)

country <- Sys.getenv("COUNTRY", "AUS")
model <- Sys.getenv("MODEL", "strong_strong")
n_year_fit <- as.integer(Sys.getenv("N_YEAR_FIT", "20"))
by <- as.integer(Sys.getenv("BY", "2"))
dir_covid <- Sys.getenv("DIR_COVID", "../multi-covid-model")

mods <- readRDS(file.path(dir_covid, "out", sprintf("mod_%s.rds", country)))
newdata_all <- readRDS(file.path(dir_covid, "out", sprintf("newdata_%s.rds", country)))
deaths_true <- readRDS(file.path(dir_covid, "out", sprintf("deaths_true_%s.rds", country)))

## windows whose six forecast years all precede 2020
is_window <- mods[["model"]] == model & mods[["n_year_fit"]] == n_year_fit &
  mods[["year_start"]] + n_year_fit + 5L <= 2019L
starts <- sort(unique(mods[["year_start"]][is_window]))
starts <- starts[seq(1L, length(starts), by = by)]

## PRIORS=noise (default): the two priors above
## PRIORS=s005: RW2_AR(s_rw = 0.005), half the project's scale
## PRIORS=linar: Lin_AR(), a fixed slope with AR departures
prior_set <- Sys.getenv("PRIORS", "noise")
priors <- switch(prior_set,
                 noise = list(RW2_AR = NULL,
                              RW2_noise = RW2_AR1(s_rw = 0.01, min = 0, max = 0.001)),
                 s005 = list(RW2_AR_s005 = RW2_AR(s_rw = 0.005)),
                 linar = list(Lin_AR = Lin_AR()),
                 stop("unknown PRIORS"))

summarise_forecast <- function(mod, newdata) {
  fc <- forecast(mod, newdata = newdata, quiet = TRUE)
  years <- sort(unique(fc[["year"]]))
  total <- rowsum(as.matrix(fc[["deaths"]]), group = fc[["year"]])[as.character(years), , drop = FALSE]
  y <- deaths_true[["deaths_true"]][match(years, deaths_true[["year"]])]
  q <- t(apply(total, 1, stats::quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)))
  data.frame(year = years,
             h = seq_along(years),
             in50 = q[, 2] < y & y < q[, 4],
             in90 = q[, 1] < y & y < q[, 5],
             pc_error = 100 * (q[, 3] - y) / y,
             width90 = 100 * (q[, 5] - q[, 1]) / y)
}

hyper_medians <- function(mod) {
  comp <- components(mod, quiet = TRUE)
  h <- comp[comp[["component"]] == "hyper" & comp[["term"]] == "year", ]
  stats::setNames(rvec::draws_median(h[[".fitted"]]), h[["level"]])
}

file_out <- if (prior_set == "noise") sprintf("dev/coverage/check-covid-noise-%s.rds", country) else
  sprintf("dev/coverage/check-covid-noise-%s-%s.rds", prior_set, country)
res <- list()
for (start in starts) {
  i <- which(mods[["model"]] == model & mods[["n_year_fit"]] == n_year_fit &
               mods[["year_start"]] == start)
  newdata <- newdata_all[newdata_all[["n_year_fit"]] == n_year_fit &
                           newdata_all[["year_start"]] == start, ][["newdata"]][[1L]]
  for (nm in names(priors)) {
    out <- tryCatch({
      mod <- mods[["mod"]][[i]]
      if (!is.null(priors[[nm]]))
        mod <- set_prior(mod, year ~ priors[[nm]])
      set.seed(0)
      mod <- suppressMessages(fit(mod))
      fc <- summarise_forecast(mod, newdata)
      hyper <- hyper_medians(mod)
      fc[["sd_rw"]] <- if ("sd_rw" %in% names(hyper)) hyper[["sd_rw"]] else NA_real_
      fc[["sd_ar"]] <- if ("sd_ar" %in% names(hyper)) hyper[["sd_ar"]] else hyper[["sd"]]
      fc
    }, error = function(e) data.frame(error = conditionMessage(e)))
    out[["country"]] <- country
    out[["start"]] <- start
    out[["prior"]] <- nm
    res[[length(res) + 1L]] <- out
  }
  saveRDS(res, file_out)
  cat(country, start, "done\n")
}
cat("finished\n")
