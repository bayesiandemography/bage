## Prototype: correct the posterior for one hyper-parameter by
## integrating over a grid, as INLA does in one dimension.
##
## bage approximates the posterior of the hyper-parameters with a
## normal distribution on the transformed (eg log) scale. For small,
## weakly identified sds this overstates the sd (spec/coverage-diagnosis.md).
## Here, one hyper-parameter is instead evaluated on a grid:
##
## - At each grid value g of the hyper-parameter (on its transformed
##   scale), the model is fitted with the hyper-parameter held at g
##   (TMB 'map'). The objective at the optimum is minus the log of
##   the Laplace-approximated posterior, with the other
##   hyper-parameters at their conditional mode. Adding
##   0.5 * log det(cov of other fixed parameters) integrates the other
##   hyper-parameters with a Laplace approximation, giving the log
##   marginal posterior of g (up to a constant).
## - The TMB template includes the Jacobian for the transformed
##   scale, so on an equally spaced grid the weights are proportional
##   to exp(log marginal posterior).
## - Draws: for each draw j, pick a grid point k with probability
##   w_k, and take draw j of the fit at grid point k (bage's usual
##   normal approximation, conditional on the hyper-parameter = g_k).
##
## Uses bage internals: run with devtools::load_all().

fit_grid_hyper <- function(mod,
                           term,
                           level,
                           n_grid = 25L,
                           lower = NULL,
                           upper = NULL,
                           optimizer = "multi",
                           max_jitter = 1e-4,
                           log_prior_ratio = NULL) {
  stopifnot(is_fitted(mod))
  t0 <- Sys.time()
  ## locate the hyper-parameter
  comp <- components(mod, quiet = TRUE)
  rows_term <- comp[comp[["component"]] == "hyper" & comp[["term"]] == term, ]
  k <- match(level, rows_term[["level"]])
  if (is.na(k))
    stop("hyper-parameter not found")
  ## normal approximation from the standard fit, on the transformed scale
  ## (prototype: assumes the hyper-parameter is an sd, on the log scale)
  draws_std <- log(as.matrix(rows_term[[".fitted"]])[k, ])
  mean_std <- mean(draws_std)
  sd_std <- stats::sd(draws_std)
  if (is.null(lower))
    lower <- mean_std - 6 * sd_std
  if (is.null(upper))
    upper <- mean_std + 4 * sd_std
  grid <- seq(lower, upper, length.out = n_grid)
  ## TMB inputs, as in fit_default()
  mod0 <- unfit(mod)
  aggregate <- can_aggregate(mod0)
  data <- make_fit_data(mod = mod0, aggregate = aggregate)
  parameters <- make_fit_parameters(mod0)
  i_hyper <- which(make_terms_hyper(mod0) == term)[[k]]
  map <- make_fit_map(mod0)
  if (is.null(map))
    map <- list()
  map_hyper <- seq_along(parameters[["hyper"]])
  map_hyper[i_hyper] <- NA
  map[["hyper"]] <- factor(map_hyper)
  random <- make_fit_random(mod0)
  ## fit at each grid point
  log_post <- rep(NA_real_, times = n_grid)
  mods <- vector("list", length = n_grid)
  for (i in seq_len(n_grid)) {
    par_i <- parameters
    par_i[["hyper"]][i_hyper] <- grid[[i]]
    f <- TMB::MakeADFun(data = data,
                        parameters = par_i,
                        map = map,
                        DLL = "bage",
                        random = random,
                        silent = TRUE)
    res <- tryCatch({
      opt <- optimize_adfun(f = f,
                            quiet = TRUE,
                            optimizer = optimizer,
                            data = data,
                            random = random,
                            map = map,
                            is_test_nonconv = FALSE)
      f <- opt[["f"]]
      par_fixed <- f[["env"]][["last.par.best"]][-f[["env"]][["random"]]]
      val <- f$fn(par_fixed)
      sdr <- TMB::sdreport(f, getJointPrecision = TRUE)
      logdet <- as.numeric(determinant(sdr[["cov.fixed"]], logarithm = TRUE)[["modulus"]])
      est <- as.list(sdr, what = "Est")
      prec <- sdr[["jointPrecision"]]
      mod_i <- suppressWarnings(draw_vals_and_record(mod = mod0,
                                                     est = est,
                                                     prec = prec,
                                                     map = map,
                                                     max_jitter = max_jitter))
      list(log_post = -val + 0.5 * logdet, mod = mod_i)
    }, error = function(e) list(log_post = NA_real_, mod = NULL))
    log_post[[i]] <- res[["log_post"]]
    mods[[i]] <- res[["mod"]]
  }
  ok <- !is.na(log_post)
  w <- weights_grid(log_post)
  ans <- mix_grid(mod = mod, mods = mods, w = w)
  ## the same grid fits, reweighted for other priors on the
  ## hyper-parameter: log_prior_ratio is a named list of functions of
  ## the hyper-parameter's value, each giving log(new prior / bage's prior)
  mods_prior <- lapply(log_prior_ratio, function(fun) {
    w_new <- weights_grid(log_post + fun(exp(grid)))
    list(mod = mix_grid(mod = mod, mods = mods, w = w_new),
         weight = w_new)
  })
  diag <- data.frame(grid = grid,
                     value = exp(grid),
                     log_post = log_post,
                     weight = w,
                     dens_normal = stats::dnorm(grid, mean = mean_std, sd = sd_std))
  diag[["dens_grid"]] <- diag[["weight"]] / (grid[[2L]] - grid[[1L]])
  list(mod = ans,
       diag = diag,
       mods_prior = mods_prior,
       weight_ends = c(w[[1L]], w[[n_grid]]),
       n_failed = sum(!ok),
       time = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}


## normalised weights from log marginal posteriors; failed fits get 0
weights_grid <- function(log_post) {
  ok <- !is.na(log_post)
  w <- rep(0, times = length(log_post))
  w[ok] <- exp(log_post[ok] - max(log_post[ok]))
  w / sum(w)
}

## draw j of the result is draw j of the fit at grid point k_j, k_j ~ w
mix_grid <- function(mod, mods, w) {
  n_draw <- mod[["n_draw"]]
  seed_restore <- make_seed()
  set.seed(mod[["seed_components"]])
  k_draw <- sample(seq_along(w), size = n_draw, replace = TRUE, prob = w)
  set.seed(seed_restore)
  ans <- mod
  nms_draws <- c("draws_effectfree", "draws_hyper", "draws_hyperrandfree",
                 "draws_disp", "draws_coef_covariates", "draws_datamod_param")
  for (nm in nms_draws) {
    x <- mod[[nm]]
    if (is.null(x))
      next
    for (j in seq_len(n_draw)) {
      x_k <- mods[[k_draw[[j]]]][[nm]]
      if (is.matrix(x))
        x[, j] <- x_k[, j]
      else
        x[j] <- x_k[j]
    }
    ans[[nm]] <- x
  }
  ans
}
