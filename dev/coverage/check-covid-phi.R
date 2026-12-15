## Prototype of a mean-reverting slope for the covid time effect.
##
## The project's 'strong_strong' model uses RW2_AR for the year main
## effect: beta_t = tau_t + gamma_t, where the trend tau is an RW2 and
## gamma is AR(2). The proposed prior keeps gamma but replaces the RW2
## slope alpha_t = tau_t - tau_{t-1} with an AR1 around a long-run
## slope D:
##
##   alpha_t - D = phi * (alpha_{t-1} - D) + eps_t,  eps_t ~ N(0, sigma^2)
##
## Without writing the prior, this script approximates its forecasts:
##
## 1. Fit the RW2_AR model, and take posterior draws of the trend tau.
## 2. For each draw and each fixed phi, draw D and sigma from their
##    posterior given that draw of tau (flat priors; for phi = 1,
##    D drops out and the slope is a random walk), and forecast tau.
## 3. The year main effect adds the same amount to the log rate of
##    every cell in a year, so swapping the trend forecast multiplies
##    expected yearly deaths by exp(tau_new - tau_old). Draw deaths
##    as Poisson.
## 4. Compare yearly total deaths with the truth, as in the
##    project's held-back test (src/heldback.R).
##
## Limitations: tau was estimated under the RW2 prior, not the new
## one, and the other terms are not refitted.
##
## Run from package root:
##   COUNTRIES=AUS,ISL Rscript dev/coverage/check-covid-phi.R
## Saves results to dev/coverage/check-covid-phi-<COUNTRY>.rds (not committed).

devtools::load_all(quiet = TRUE)

countries <- strsplit(Sys.getenv("COUNTRIES", "AUS"), ",")[[1L]]
model <- Sys.getenv("MODEL", "strong_strong")
n_year_fit <- as.integer(Sys.getenv("N_YEAR_FIT", "20"))
by <- as.integer(Sys.getenv("BY", "4"))
dir_covid <- Sys.getenv("DIR_COVID", "../multi-covid-model")
phis <- c(0, 0.25, 0.5, 0.75, 0.9, 0.95, 1)

## forecast the trend, given its estimates 'tau' (n_year x n_draw)
forecast_trend <- function(tau, phi, n_ahead) {
  n_year <- nrow(tau)
  n_draw <- ncol(tau)
  ans <- matrix(NA_real_, nrow = n_ahead, ncol = n_draw)
  for (j in seq_len(n_draw)) {
    alpha <- diff(tau[, j])
    z <- alpha[-1L] - phi * alpha[-length(alpha)]
    n <- length(z)
    if (phi < 1) {
      ## z = D * (1 - phi) + eps
      sigma <- sqrt(sum((z - mean(z))^2) / stats::rchisq(1L, df = n - 1L))
      D <- stats::rnorm(1L, mean = mean(z), sd = sigma / sqrt(n)) / (1 - phi)
    }
    else {
      ## RW2: z = eps
      sigma <- sqrt(sum(z^2) / stats::rchisq(1L, df = n))
      D <- 0
    }
    a <- alpha[[length(alpha)]]
    t <- tau[n_year, j]
    for (h in seq_len(n_ahead)) {
      a <- D + phi * (a - D) + stats::rnorm(1L, sd = sigma)
      t <- t + a
      ans[h, j] <- t
    }
  }
  ans
}

summarise_totals <- function(deaths, years, truth) {
  y <- truth[["deaths_true"]][match(years, truth[["year"]])]
  q <- t(apply(deaths, 1, stats::quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95)))
  data.frame(year = years,
             h = seq_along(years),
             in50 = q[, 2] < y & y < q[, 4],
             in90 = q[, 1] < y & y < q[, 5],
             pc_error = 100 * (q[, 3] - y) / y,
             width90 = 100 * (q[, 5] - q[, 1]) / y)
}

for (country in countries) {
  mods <- readRDS(file.path(dir_covid, "out", sprintf("mod_%s.rds", country)))
  newdata_all <- readRDS(file.path(dir_covid, "out", sprintf("newdata_%s.rds", country)))
  deaths_true <- readRDS(file.path(dir_covid, "out", sprintf("deaths_true_%s.rds", country)))
  is_window <- mods[["model"]] == model & mods[["n_year_fit"]] == n_year_fit &
    mods[["year_start"]] + n_year_fit + 5L <= 2019L
  starts <- sort(unique(mods[["year_start"]][is_window]))
  starts <- starts[seq(1L, length(starts), by = by)]
  file_out <- sprintf("dev/coverage/check-covid-phi-%s.rds", country)
  res <- list()
  for (start in starts) {
    out <- tryCatch({
      i <- which(mods[["model"]] == model & mods[["n_year_fit"]] == n_year_fit &
                   mods[["year_start"]] == start)
      newdata <- newdata_all[newdata_all[["n_year_fit"]] == n_year_fit &
                               newdata_all[["year_start"]] == start, ][["newdata"]][[1L]]
      set.seed(0)
      mod <- suppressMessages(fit(mods[["mod"]][[i]]))
      ## trend estimates
      comp <- components(mod, quiet = TRUE)
      tr <- comp[comp[["term"]] == "year" & comp[["component"]] == "trend", ]
      tau <- as.matrix(tr[[".fitted"]])[order(as.integer(tr[["level"]])), , drop = FALSE]
      ## old forecasts: trend, and expected deaths by year
      fc_comp <- forecast(mod, newdata = newdata, output = "components", quiet = TRUE)
      tr_fc <- fc_comp[fc_comp[["term"]] == "year" & fc_comp[["component"]] == "trend", ]
      years <- sort(as.integer(tr_fc[["level"]]))
      tau_old <- as.matrix(tr_fc[[".fitted"]])[match(years, as.integer(tr_fc[["level"]])), , drop = FALSE]
      fc <- forecast(mod, newdata = newdata, quiet = TRUE)
      expected <- rowsum(as.matrix(fc[[".fitted"]]) * fc[["exposure"]],
                         group = fc[["year"]])[as.character(years), , drop = FALSE]
      deaths_std <- rowsum(as.matrix(fc[["deaths"]]), group = fc[["year"]])[as.character(years), , drop = FALSE]
      ans <- summarise_totals(deaths_std, years, deaths_true)
      ans[["phi"]] <- "standard"
      ans <- list(ans)
      for (phi in phis) {
        set.seed(1)
        tau_new <- forecast_trend(tau, phi = phi, n_ahead = length(years))
        mu <- expected * exp(tau_new - tau_old)
        deaths <- matrix(stats::rpois(length(mu), lambda = mu), nrow = nrow(mu))
        s <- summarise_totals(deaths, years, deaths_true)
        s[["phi"]] <- format(phi)
        ans[[length(ans) + 1L]] <- s
      }
      ans <- do.call(rbind, ans)
      ans[["country"]] <- country
      ans[["start"]] <- start
      ans
    }, error = function(e) data.frame(country = country, start = start, error = conditionMessage(e)))
    res[[length(res) + 1L]] <- out
    saveRDS(res, file_out)
    cat(country, start, if (!is.null(out[["error"]])) out[["error"]][[1L]], "\n")
  }
}
cat("finished\n")
