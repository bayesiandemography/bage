## Issue #129: does the C++ log posterior for RW_Seas() and RW2_Seas()
## match the R code that simulates from the same priors?
##
## With normal innovations and hyper-parameters held fixed, both sides
## imply a Gaussian distribution for the effect. TMB: the inverse of
## the Hessian of the negative log posterior (data contribute almost
## nothing: exposure 1e-8). R: covariance of many draws from
## draw_vals_hyperrand(). Each covariance is compared using its Monte
## Carlo standard error: |z| above about 4.5 (for about 200 distinct
## entries) means the two sides disagree.
##
## Run from package root: Rscript dev/rw-seas-check.R

devtools::load_all(quiet = TRUE)

cov_tmb <- function(mod, nm_term, vals_hyper) {
  prior <- mod[["priors"]][[nm_term]]
  data <- make_fit_data(mod, aggregate = FALSE)
  par <- make_fit_parameters(mod)
  par[["hyper"]][] <- log(unlist(vals_hyper)[levels_hyper(prior)])
  map <- make_fit_map(mod)
  if (is.null(map)) map <- list()
  map[["hyper"]] <- factor(rep(NA, length(par[["hyper"]])))
  obj <- TMB::MakeADFun(data = data, parameters = par, map = map,
                        DLL = "bage", random = NULL, silent = TRUE)
  H <- obj$he(obj$par)
  V <- solve(H)
  is_ef <- names(obj$par) == "effectfree"
  M <- as.matrix(make_matrices_effectfree_effect(mod)[[nm_term]])
  ## effectfree for the free terms only; the intercept is mapped out
  V_ef <- V[is_ef, is_ef]
  as.matrix(M %*% V_ef %*% t(M))
}

cov_r <- function(mod, nm_term, vals_hyper, n_sim = 2e5) {
  prior <- mod[["priors"]][[nm_term]]
  vals_hyper <- lapply(vals_hyper, rep, times = n_sim)
  vals <- draw_vals_hyperrand(prior = prior,
                              vals_hyper = vals_hyper,
                              dimnames_term = mod[["dimnames_terms"]][[nm_term]],
                              var_time = mod[["var_time"]],
                              var_age = mod[["var_age"]],
                              var_sexgender = mod[["var_sexgender"]],
                              n_sim = n_sim)
  effect <- vals[["trend"]] + vals[["season"]]
  stats::cov(t(effect))
}

compare <- function(prior, vals_hyper, by = FALSE, n_time = 10L) {
  if (by) {
    data <- expand.grid(time = seq_len(n_time), reg = c("a", "b"))
    formula <- deaths ~ reg:time
    nm_term <- "reg:time"
  } else {
    data <- data.frame(time = seq_len(n_time))
    formula <- deaths ~ time
    nm_term <- "time"
  }
  data$deaths <- 0
  data$popn <- 1e-8
  mod <- mod_pois(formula, data = data, exposure = popn) |>
    set_disp(mean = 0) |>
    set_prior(`(Intercept)` ~ Known(0))
  mod <- set_prior(mod, as.formula(paste0("`", nm_term, "` ~ prior")))
  v_tmb <- cov_tmb(mod, nm_term, vals_hyper)
  n_sim <- 2e5
  v_r <- cov_r(mod, nm_term, vals_hyper, n_sim = n_sim)
  ## Monte Carlo standard error of each covariance (Gaussian draws)
  se <- sqrt((outer(diag(v_r), diag(v_r)) + v_r^2) / n_sim)
  z <- (v_tmb - v_r) / se
  i <- which.max(abs(z))
  c(max_abs_z = max(abs(z)),
    row = (i - 1) %% nrow(z) + 1, col = (i - 1) %/% nrow(z) + 1,
    tmb = v_tmb[i], r = v_r[i],
    var1_tmb = v_tmb[1, 1], var1_r = v_r[1, 1])
}

set.seed(0)
h1 <- list(sd = 0.2)
h2 <- list(sd_seas = 0.15, sd = 0.2)
priors <- list(
  "RW_Seas fix, sd > 0"   = list(RW_Seas(n_seas = 4, s_seas = 0, sd = 1.5, sd_seas = 0.4), h1),
  "RW_Seas vary, sd > 0"  = list(RW_Seas(n_seas = 4, s_seas = 1, sd = 1.5, sd_seas = 0.4), h2),
  "RW_Seas fix, sd = 0"   = list(RW_Seas(n_seas = 4, s_seas = 0, sd = 0, sd_seas = 0.4), h1),
  "RW_Seas vary, sd = 0"  = list(RW_Seas(n_seas = 4, s_seas = 1, sd = 0, sd_seas = 0.4), h2),
  "RW2_Seas fix, sd > 0"  = list(RW2_Seas(n_seas = 4, s_seas = 0, sd = 1.5, sd_seas = 0.4), h1),
  "RW2_Seas vary, sd > 0" = list(RW2_Seas(n_seas = 4, s_seas = 1, sd = 1.5, sd_seas = 0.4), h2),
  "RW2_Seas fix, sd = 0"  = list(RW2_Seas(n_seas = 4, s_seas = 0, sd = 0, sd_seas = 0.4), h1),
  "RW2_Seas vary, sd = 0" = list(RW2_Seas(n_seas = 4, s_seas = 1, sd = 0, sd_seas = 0.4), h2))
for (by in c(FALSE, TRUE)) {
  cat("\n== by variable:", by, "==\n")
  res <- t(sapply(priors, function(p) {
    prior <- p[[1]]
    tryCatch(compare(prior, p[[2]], by = by),
             error = function(e) {message(conditionMessage(e)); rep(NA, 7)})
  }))
  print(round(res, 3))
}
