
## HAS_TESTS
#' Aggregate Simulation Report for 'augment'
#'
#' Rows with NAs, eg because a covariate is missing,
#' are left out of the averages.
#'
#' @param report_aug A tibble
#'
#' @returns A tibble
#'
#' @noRd
aggregate_report_aug <- function(report_aug) {
  nms_x <- grep("^\\.observed|^\\.error|^\\.cover|^\\.length",
                names(report_aug),
                value = TRUE)
  ans <- stats::aggregate(report_aug[nms_x], report_aug[".var"], mean, na.rm = TRUE)
  ans <- tibble::tibble(ans)
  ord <- order(match(ans[[".var"]], report_aug[[".var"]]))
  ans <- ans[ord, , drop = FALSE]
  ans
}


## HAS_TESTS
#' Aggregate Simulation Report for 'components'
#'
#' @param report_comp A tibble
#'
#' @returns A tibble
#'
#' @noRd
aggregate_report_comp <- function(report_comp) {
  nms_x <- grep("^\\.error|^\\.cover|^\\.length",
                names(report_comp),
                value = TRUE)
  nms_by <- c("term", "component")
  ans <- stats::aggregate(report_comp[nms_x], report_comp[nms_by], mean)
  ans <- tibble::tibble(ans)
  ord <- order(match(ans[["term"]], report_comp[["term"]]),
               match(ans[["component"]], report_comp[["component"]]))
  ans <- ans[ord, , drop = FALSE]
  ans
}


## HAS_TESTS
#' Draw Values for Fitted, Given Values
#' for '.expected' and 'disp'
#'
#' Used only with simulation and unfitted models,
#' since does not use information on outcomes.
#'
#' Used only with Poisson and binomial,
#' in models that include dispersion.
#'
#' @param nm_distn Name of distribution, eg "pois"
#' @param fitted Rates/probs/means. An rvec.
#' @param disp Dispersion. An rvec.
#'
#' @returns An rvec
#'
#' @noRd
draw_fitted <- function(nm_distn,
                        expected,
                        disp) {
  n <- length(expected)
  is_na <- is_na_any_draw(expected)
  has_na <- any(is_na)
  if (has_na)
    expected[is_na] <- 0.5 ## placeholder, valid for Poisson and binomial
  if (nm_distn == "pois") {
    shape <- 1 / disp
    rate <- 1 / (disp * expected)
    ans <- rvec::rgamma_rvec(n = n, shape = shape, rate = rate)
  }
  else if (nm_distn == "binom") {
    shape1 <- expected / disp
    shape2 <- (1 - expected) / disp
    ans <- rvec::rbeta_rvec(n = n, shape1 = shape1, shape2 = shape2)
  }
  else
    cli::cli_abort("Internal error: Invalid value for {.var nm_distn}.")
  if (has_na)
    ans[is_na] <- NA
  ans
}


## HAS_TESTS
#' Draw Values for Outcome, Given Values for '.fitted',
#' and, Where Appropriate, 'disp'
#'
#' Used only with simulation and unfitted models,
#' since does not use information on outcomes.
#'
#' If distribution is normal, assume that 'fitted'
#' and 'disp' are on the original scale.
#'
#' @param nm_distn Name of distribution, eg "pois"
#' @param fitted Rates/probs/means. An rvec.
#' @param offset True values for offset
#' @param disp Dispersion. An rvec. Normal model only
#'
#' @returns An rvec
#'
#' @noRd
draw_outcome_true <- function(nm_distn,
                              fitted,
                              offset,
                              disp) {
  n_draw <- rvec::n_draw(fitted)
  n_val <- length(fitted)
  has_disp <- !is.null(disp)
  fitted <- as.numeric(fitted)
  if (rvec::is_rvec(offset))
    offset <- as.numeric(offset)
  else
    offset <- rep(offset, times = n_draw)
  if (has_disp) {
    disp <- as.numeric(disp)
    disp <- rep(disp, each = n_val)
  }
  is_ok <- !is.na(offset) & !is.na(fitted)
  if (nm_distn == "norm")
    is_ok <- is_ok & (offset > 0) ## weight of 0 means no information
  n_ok <- sum(is_ok)
  ans <- rep.int(NA_real_, times = n_val * n_draw)
  if (nm_distn == "pois") {
    lambda <- fitted[is_ok] * offset[is_ok]
    ans[is_ok] <- rpois_guarded(lambda)
  }
  else if (nm_distn == "binom") {
    size <- offset[is_ok]
    prob <- fitted[is_ok]
    ans[is_ok] <- rbinom_guarded(size = size, prob = prob)
  }
  else if (nm_distn == "norm") {
    mean <- fitted[is_ok]
    sd <- disp[is_ok] / sqrt(offset[is_ok])
    ans[is_ok] <- stats::rnorm(n = n_ok, mean = mean, sd = sd)
  }
  else
    cli::cli_abort("Internal error: Invalid value for {.var nm_distn}.")
  ans <- matrix(ans, nrow = n_val, ncol = n_draw)
  ans <- rvec::rvec_dbl(ans)
  ans
}


## HAS_TESTS
#' Generate AR Values to Use in a Prior with an AR Component
#'
#' @param coef Matrix, each column of which is a vector
#' of autocorrelation coefficients
#' @param sd Vector, each element of which is a
#' marginal standard deviation
#' @param matrix_along_by Matrix mapping position in along and
#' by dimensions to effect
#' @param levels_effect Names of elements of effect
#'
#' @returns A matrix
#'
#' @noRd
draw_vals_ar <- function(coef,
                         sd,
                         matrix_along_by,
                         levels_effect) {
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  n_sim <- ncol(coef)
  s <- rep(seq_len(n_sim), each = n_by)
  coef <- coef[, s, drop = FALSE]
  sd <- sd[s]
  ans <- draw_vals_ar_inner(n = n_along, coef = coef, sd = sd)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate AR Values in the Reduced Space
#'
#' Used when `con` is `"by"`. Draws free stationary
#' autoregressions and maps them to the constrained
#' series with the same basis used in estimation.
#'
#' @param coef Matrix of AR coefficients, one column per draw.
#' @param sd Marginal standard deviations, one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Lengths of the term dimensions.
#' @param levels_effect Names of elements of the full effect.
#'
#' @returns A matrix
#'
#' @noRd
draw_vals_ar_con_by <- function(coef,
                                sd,
                                i_along,
                                dim,
                                levels_effect) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_ar(coef = coef,
                      sd = sd,
                      matrix_along_by = matrix_along_by_free,
                      levels_effect = levels_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Values for Multiple Stationary AR-k Series of Length 'n'
#'
#' Draws exactly from the stationary distribution,
#' using the Durbin-Levinson decomposition into
#' conditional distributions. With partial
#' autocorrelations r_1, ..., r_K, and marginal
#' standard deviation 'sd',
#' - x_1 ~ N(0, sd^2)
#' - for t = 2, ..., K, x_t | x_1, ..., x_(t-1) has mean
#'   sum_j phi^(t-1)_j x_(t-j), where phi^(t-1) are the
#'   coefficients of the AR(t-1) process with partial
#'   autocorrelations r_1, ..., r_(t-1), and variance
#'   sd^2 prod_(i < t) (1 - r_i^2)
#' - for t > K, x_t has mean sum_j phi_j x_(t-j) and
#'   variance sd^2 prod_(i <= K) (1 - r_i^2).
#'
#' @param n Length of series (not order of series)
#' @param coef Matrix, each column of which is a vector
#' of stationary AR coefficients for one series
#' @param sd Vector, each element of which is a
#' marginal standard deviation for one series
#'
#' @returns A matrix with 'n' rows and 'length(sd)' columns
#'
#' @noRd
draw_vals_ar_inner <- function(n, coef, sd) {
  n_coef <- nrow(coef)
  n_series <- length(sd)
  pacf <- ar_to_pacf(coef)
  ans <- matrix(NA_real_, nrow = n, ncol = n_series)
  sd_cond <- sd
  for (t in seq_len(n)) {
    n_prev <- min(t - 1L, n_coef) # number of previous values used
    if (n_prev == 0L) {
      mean <- 0
    }
    else {
      if (n_prev < n_coef)
        coef_t <- pacf_to_ar(pacf[seq_len(n_prev), , drop = FALSE])
      else
        coef_t <- coef
      prev <- ans[(t - 1L):(t - n_prev), , drop = FALSE]
      mean <- colSums(coef_t * prev)
    }
    if (t >= 2L && t - 1L <= n_coef)
      sd_cond <- sd_cond * sqrt(1 - pacf[t - 1L, ]^2)
    ans[t, ] <- stats::rnorm(n = n_series, mean = mean, sd = sd_cond)
  }
  ans
}



## HAS_TESTS
#' Draw Values for AR Coefficients
#'
#' Draws partial autocorrelations from a
#' shifted Beta distribution on ('min', 'max'),
#' and converts them to AR coefficients.
#' Because ('min', 'max') lies within (-1, 1),
#' the coefficients always imply a stationary
#' series. With one coefficient, the partial
#' autocorrelation equals the AR coefficient.
#'
#' @param prior Object of class "bage_prior"
#' @param n_sim Number of draws
#'
#' @returns A matrix with 'n_coef' rows
#' and 'n_sim' columns
#'
#' @noRd
draw_vals_coef <- function(prior, n_sim) {
  specific <- prior[["specific"]]
  n_coef <- specific[["n_coef"]]
  shape1 <- specific[["shape1"]]
  shape2 <- specific[["shape2"]]
  min <- specific[["min"]]
  max <- specific[["max"]]
  pacf_raw <- stats::rbeta(n = n_coef * n_sim,
                           shape1 = shape1,
                           shape2 = shape2)
  pacf <- min + (max - min) * pacf_raw
  pacf <- matrix(pacf, nrow = n_coef, ncol = n_sim)
  ans <- pacf_to_ar(pacf)
  rn <- if (n_coef == 1L) "coef" else paste0("coef", seq_len(n_coef))
  rownames(ans) <- rn
  ans
}


## HAS_TESTS
#' Draw Values for 'coef' for Damped Random Walk
#'
#' Includes DRW and DRW2
#'
#' @param prior Object of class 'bage_prior'
#' @param n_sim Number of draws
#'
#' @returns A numeric vector of length 'n_sim'
#'
#' @noRd
draw_vals_coef_drw <- function(prior, n_sim) {
  shape1 <- prior[["specific"]][["shape1"]]
  shape2 <- prior[["specific"]][["shape2"]]
  min <- prior[["specific"]][["min"]]
  max <- prior[["specific"]][["max"]]
  ans_raw <- stats::rbeta(n = n_sim,
                          shape1 = shape1,
                          shape2 = shape2)
  ans <- (max - min) * ans_raw + min
  ans
}


## HAS_TESTS
#' Draw Values that Would be Produced by a Call to 'components'
#'
#' @param mod Object of class 'bage_mod'
#' @param n_sim Number of draws
#' estimates
#'
#' @returns Named list
#'
#' @noRd
draw_vals_components_unfitted <- function(mod, n_sim) {
  data <- mod[["data"]]
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  has_covariates <- has_covariates(mod)
  has_disp <- has_disp(mod)
  has_datamod_param <- has_datamod_param(mod)
  seed_components <- mod[["seed_components"]]
  seed_restore <- make_seed() ## create randomly-generated seed
  set.seed(seed_components) ## set pre-determined seed
  vals_hyper <- draw_vals_hyper_mod(mod = mod,
                                    n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand_mod(mod = mod,
                                            vals_hyper = vals_hyper,
                                            n_sim = n_sim)
  vals_spline <- draw_vals_spline_mod(mod = mod,
                                      vals_hyper = vals_hyper,
                                      n_sim = n_sim)
  vals_svd <- draw_vals_svd_mod(mod = mod,
                                vals_hyper = vals_hyper,
                                vals_hyperrand = vals_hyperrand,
                                n_sim = n_sim)
  vals_effect <- draw_vals_effect_mod(mod = mod,
                                      vals_hyper = vals_hyper,
                                      vals_hyperrand = vals_hyperrand,
                                      vals_spline = vals_spline,
                                      vals_svd = vals_svd,
                                      n_sim = n_sim)
  vals_hyper <- vals_hyper_to_dataframe(vals_hyper = vals_hyper,
                                        n_sim = n_sim)
  vals_hyperrand <- vals_hyperrand_to_dataframe(mod = mod,
                                                vals_hyperrand = vals_hyperrand,
                                                n_sim = n_sim)
  vals_spline <- vals_spline_to_dataframe(vals_spline = vals_spline,
                                          n_sim = n_sim)
  vals_svd <- vals_svd_to_dataframe(vals_svd = vals_svd,
                                    n_sim = n_sim)
  vals_effect <- vals_effect_to_dataframe(vals_effect)
  ans <- vctrs::vec_rbind(vals_hyper,
                          vals_hyperrand,
                          vals_effect,
                          vals_spline,
                          vals_svd)
  if (has_covariates) {
    vals_covariates <- draw_vals_covariates(mod = mod,
                                            n_sim = n_sim)
    vals_covariates <- vals_covariates_to_dataframe(vals_covariates)
    ans <- vctrs::vec_rbind(ans, vals_covariates)
  }
  if (has_disp) {
    vals_disp <- draw_vals_disp(mod = mod,
                                n_sim = n_sim)
    vals_disp <- vals_disp_to_dataframe(vals_disp)
    ans <- vctrs::vec_rbind(ans, vals_disp)
  }
  if (has_datamod_param) {
    datamod <- mod[["datamod"]]
    vals_datamod <- draw_datamod_param(datamod = datamod,
                                       n_sim = n_sim)
    vals_datamod <- vals_datamod_to_dataframe(vals_datamod = vals_datamod,
                                              datamod = datamod)
    ans <- vctrs::vec_rbind(ans, vals_datamod)
  }    
  set.seed(seed_restore) ## set randomly-generated seed, to restore randomness
  ans    
}


## HAS_TESTS
#' Draw Values for Covariates
#'
#' @param mod Object of class "bage_mod"
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_covariates <- function(mod, n_sim) {
  covariates_nms <- mod[["covariates_nms"]]
  n_covariates <- length(covariates_nms)
  coef <- stats::rnorm(n = n_covariates * n_sim)
  coef <- matrix(coef,
                 nrow = n_covariates,
                 ncol = n_sim,
                 dimnames = list(covariates_nms, NULL))
  ans <- list(coef = coef)
  ans
}


## HAS_TESTS
#' Draw Values for 'disp' from Prior
#'
#' @param mod Obejct of class 'bage_mod'
#' @param n_sim Number of draws
#'
#' @returns An rvec
#'
#' @noRd
draw_vals_disp <- function(mod, n_sim) {
  mean <- mod[["mean_disp"]]
  rate <- 1 / mean
  ans <- stats::rexp(n = n_sim, rate = rate)
  ans <- matrix(ans, nrow = 1L)
  ans <- rvec::rvec_dbl(ans)
  ans
}


## HAS_TESTS
#' Generate Draws from DRW
#'
#' Damped random walk. Each column is one draw.
#'
#' @param sd Vector of values
#' @param sd_init Standard deviation of initial values.
#' @param coef Vector of values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param levels_effect Names of elements
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_drw <- function(sd, sd_init, coef, matrix_along_by, levels_effect, df) {
  n_sim <- length(sd)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  ans <- matrix(NA_real_, nrow = n_along, ncol = n_by * n_sim)
  ans[1L, ] <- stats::rnorm(n = n_by * n_sim, sd = sd_init)
  sd <- rep(sd, each = n_by)
  coef <- rep(coef, each = n_by)
  for (i_along in seq.int(from = 2L, to = n_along))
    ans[i_along, ] <- coef * ans[i_along - 1L, ] + draw_innov(n = n_by * n_sim,
                                                              sd = sd,
                                                              df = df)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained Damped Random Walk
#'
#' Draw the free damped random walks and map them to the
#' constrained series with the same basis used in estimation.
#' Used when `con` is `"by"`.
#'
#' @param sd Vector of innovation scales, one per draw.
#' @param sd_init Standard deviation of initial values.
#' @param coef Vector of damping coefficients, one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_drw_con_by <- function(sd,
                                 sd_init,
                                 coef,
                                 i_along,
                                 dim,
                                 levels_effect,
                                 df) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_drw(sd = sd,
                       sd_init = sd_init,
                       coef = coef,
                       matrix_along_by = matrix_along_by_free,
                       levels_effect = levels_free,
                       df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from DRW2
#'
#' Damped second-order random walk. Each column is one draw.
#'
#' @param sd Vector of values
#' @param sd_init Standard deviation of initial values.
#' @param sd_slope Double
#' @param coef Vector of values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param levels_effect Names of elements
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_drw2 <- function(sd, sd_init, sd_slope, coef, matrix_along_by, levels_effect, df) {
  n_sim <- length(sd)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  ans <- matrix(NA_real_, nrow = n_along, ncol = n_by * n_sim)
  ans[1L, ] <- stats::rnorm(n = n_by * n_sim, sd = sd_init)
  ans[2L, ] <- stats::rnorm(n = n_by * n_sim, mean = ans[1L, ], sd = sd_slope)
  sd <- rep(sd, each = n_by)
  coef <- rep(coef, each = n_by)
  for (i_along in seq.int(from = 3L, to = n_along))
    ans[i_along, ] <- ans[i_along - 1L, ] +
      coef * (ans[i_along - 1L, ] - ans[i_along - 2L, ]) +
      draw_innov(n = n_by * n_sim, sd = sd, df = df)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained Damped Second-Order Random Walk
#'
#' Draw the free damped second-order random walks and map
#' them to the constrained series with the same basis used
#' in estimation. Used when `con` is `"by"`.
#'
#' @param sd Vector of innovation scales, one per draw.
#' @param sd_init Standard deviation of initial values.
#' @param sd_slope Standard deviation of the initial slope.
#' @param coef Vector of damping coefficients, one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_drw2_con_by <- function(sd,
                                  sd_init,
                                  sd_slope,
                                  coef,
                                  i_along,
                                  dim,
                                  levels_effect,
                                  df) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_drw2(sd = sd,
                        sd_init = sd_init,
                        sd_slope = sd_slope,
                        coef = coef,
                        matrix_along_by = matrix_along_by_free,
                        levels_effect = levels_free,
                        df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}

## HAS_TESTS
#' Draw Values for all Effects
#'
#' Draw values for main effects and interactions.
#'
#' @param mod Object of class "bage_mod"
#' @param vals_hyper List of lists.
#' @param vals_hyperrand List of lists.
#' @param vals_spline List of lists.
#' @param vals_svd List of lists.
#' @param n_sim Number of draws
#'
#' @returns A named list of matrices.
#'
#' @noRd
draw_vals_effect_mod <- function(mod,
                                 vals_hyper,
                                 vals_hyperrand,
                                 vals_spline,
                                 vals_svd,
                                 n_sim) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- .mapply(draw_vals_effect,
                 dots = list(prior = priors,
                             vals_hyper = vals_hyper,
                             vals_hyperrand = vals_hyperrand,
                             vals_spline = vals_spline,
                             vals_svd = vals_svd,
                             dimnames_term = dimnames_terms),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender,
                                 n_sim = n_sim))
  names(ans) <- names(priors)
  ans
}



## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_ar <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  matrix <- make_matrix_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_term,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  offset <- make_offset_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_term,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  ans <- matrix %*% vals_svd + offset
  ans <- Matrix::as.matrix(ans)
  rownames(ans) <- dimnames_to_levels(dimnames_term)
  ans
}

#' Draw Values for Main Effect or Interactions
#' for Dynamic SVD Prior
#'
#' @param prior Object of class 'bage_prior'
#' @param vals_svd Named list of values for free parameters
#' for SVD-based priors
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A named list.
#'
#' @noRd
draw_vals_effect_svd_dynamic <- function(prior,
                                         vals_svd,
                                         dimnames_term,
                                         var_time,
                                         var_age,
                                         var_sexgender) {
  con <- prior[["specific"]][["con"]]
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_term,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  ans <- matrix %*% vals_svd + offset
  ans <- Matrix::as.matrix(ans)
  rownames(ans) <- dimnames_to_levels(dimnames_term)
  ans
}


## HAS_TESTS
#' Draw Values for Ordinary Hyper-Parameters
#'
#' @param mod Object of class "bage_mod"
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_hyper_mod <- function(mod, n_sim) {
  priors <- mod[["priors"]]
  lapply(priors, draw_vals_hyper, n_sim = n_sim)
}


## HAS_TESTS
#' Draw Values for Hyper-Parameters that can be
#' Treated as Random Effects - in a Prior with AR Error
#'
#' @param prior Object of class "bage_prior"
#' @param vals_hyper List of numeric vectors
#' @param dimnames_term List of dimension names
#' @param var_name Name of time variable
#' @param var_time Name of age variable
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_hyperrand_ar <- function(prior,
                                   vals_hyper,
                                   dimnames_term,
                                   var_time,
                                   var_age) {
  con <- prior[["specific"]][["con"]]
  coef <- vals_hyper[["coef"]]
  sd_ar <- vals_hyper[["sd_ar"]]
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    ans <- draw_vals_ar_con_by(coef = coef,
                               sd = sd_ar,
                               i_along = i_along,
                               dim = dim,
                               levels_effect = levels_effect)
  }
  else {
    matrix_along_by <- make_matrix_along_by_effect(prior = prior,
                                                   dimnames_term = dimnames_term,
                                                   var_time = var_time,
                                                   var_age = var_age)
    ans <- draw_vals_ar(coef = coef,
                        sd = sd_ar,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect)
  }
  ans
}


## HAS_TESTS
#' Draw Values for Hyper-Parameters that can be
#' Treated as Random Effects
#'
#' @param mod Object of class "bage_mod"
#' @param vals_hyper List of lists.
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_hyperrand_mod <- function(mod, vals_hyper, n_sim) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- .mapply(draw_vals_hyperrand,
                 dots = list(prior = priors,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_terms),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender,
                                 n_sim = n_sim))
  names(ans) <- names(priors)
  ans
}


## HAS_TESTS
#' Generate Draws from Lin
#'
#' Each column is one draw.
#'
#' @param slope Matrix of values
#' @param sd Vector of values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param labels Names of elements
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_lin <- function(slope, sd, matrix_along_by, labels) {
  n_sim <- length(sd)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  slope <- rep(slope, each = n_along)
  intercept <- -0.5 * (n_along + 1) * slope
  sd <- rep(sd, each = n_along * n_by)
  s <- seq_len(n_along)
  ans <- stats::rnorm(n = n_along * n_by * n_sim,
                      mean = intercept + slope * s,
                      sd = sd)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(labels, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from Lin_AR
#'
#' Each column is one draw.
#'
#' @param slope Matrix of values
#' @param sd Vector of values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param labels Names of elements
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_linar <- function(slope, sd, coef, matrix_along_by, labels) {
  n_sim <- ncol(slope)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  n_coef <- nrow(coef)
  slope <- as.numeric(slope)
  intercept <- -0.5 * (n_along + 1) * slope
  s <- seq_len(n_along)
  mean <- outer(s, slope) + rep(intercept, each = n_along)
  coef <- array(coef, dim = c(n_coef, n_sim, n_by))
  coef <- aperm(coef, perm = c(1L, 3L, 2L))
  coef <- matrix(coef, nrow = n_coef, ncol = n_by * n_sim)
  sd <- rep(sd, each = n_by)
  error <- draw_vals_ar_inner(n = n_along, coef = coef, sd = sd)
  ans <- mean + error
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(labels, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Linear Trend
#'
#' Each column is one draw.
#'
#' @param slope Matrix of values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param labels Names of elements
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_lintrend <- function(slope, matrix_along_by, labels) {
  n_sim <- ncol(slope)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  slope <- rep(slope, each = n_along)
  intercept <- -0.5 * (n_along + 1) * slope
  s <- seq_len(n_along)
  ans <- intercept + slope * s
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(labels, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained Line
#'
#' Draw the free lines and their errors, then map them
#' to the constrained series with the same basis used in
#' estimation. Used when `con` is `"by"`.
#'
#' @param mean_slope Prior mean of the slope.
#' @param sd_slope Prior standard deviation of the slope.
#' @param sd Vector of error scales, one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#'
#' @returns A list with the constrained slopes, trend, and errors.
#'
#' @noRd
draw_vals_lin_con_by <- function(mean_slope, sd_slope, sd, i_along, dim, levels_effect) {
  n_along <- dim[[i_along]]
  n_sim <- length(sd)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_free,
                           n_sim = n_sim)
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by_free,
                              labels = levels_free)
  error <- draw_vals_norm(sd = sd,
                          labels = levels_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  trend <- m %*% trend
  error <- m %*% error
  trend <- Matrix::as.matrix(trend)
  error <- Matrix::as.matrix(error)
  dimnames(trend) <- list(levels_effect, NULL)
  dimnames(error) <- list(levels_effect, NULL)
  matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                       dim = dim)
  n_by <- ncol(matrix_along_by_effect)
  slope <- matrix(NA_real_, nrow = n_by, ncol = n_sim)
  for (i_by in seq_len(n_by)) {
    i_1 <- matrix_along_by_effect[1L, i_by] + 1L
    i_2 <- matrix_along_by_effect[2L, i_by] + 1L
    slope[i_by, ] <- trend[i_2, ] - trend[i_1, ]
  }
  list(slope = slope,
       trend = trend,
       error = error)
}


## HAS_TESTS
#' Generate Draws from a Constrained Line with AR Errors
#'
#' Draw the free lines and the free autoregressions, then map
#' each to the constrained series with the same basis used in
#' estimation. Used when `con` is `"by"`.
#'
#' @param mean_slope Prior mean of the slope.
#' @param sd_slope Prior standard deviation of the slope.
#' @param coef Matrix of AR coefficients, one column per draw.
#' @param sd Marginal standard deviations of the AR errors,
#' one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#'
#' @returns A list with the constrained slopes, trend, and errors.
#'
#' @noRd
draw_vals_linar_con_by <- function(mean_slope,
                                   sd_slope,
                                   coef,
                                   sd,
                                   i_along,
                                   dim,
                                   levels_effect) {
  n_along <- dim[[i_along]]
  n_sim <- length(sd)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_free,
                           n_sim = n_sim)
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by_free,
                              labels = levels_free)
  error <- draw_vals_ar(coef = coef,
                        sd = sd,
                        matrix_along_by = matrix_along_by_free,
                        levels_effect = levels_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  trend <- m %*% trend
  error <- m %*% error
  trend <- Matrix::as.matrix(trend)
  error <- Matrix::as.matrix(error)
  dimnames(trend) <- list(levels_effect, NULL)
  dimnames(error) <- list(levels_effect, NULL)
  matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                       dim = dim)
  n_by <- ncol(matrix_along_by_effect)
  slope <- matrix(NA_real_, nrow = n_by, ncol = n_sim)
  for (i_by in seq_len(n_by)) {
    i_1 <- matrix_along_by_effect[1L, i_by] + 1L
    i_2 <- matrix_along_by_effect[2L, i_by] + 1L
    slope[i_by, ] <- trend[i_2, ] - trend[i_1, ]
  }
  list(slope = slope,
       trend = trend,
       error = error)
}


## HAS_TESTS
#' Generate Draws from a Constrained Line with No Errors
#'
#' Draw the free slopes and map the lines to the constrained
#' series with the same basis used in estimation.
#' Used when `con` is `"by"` and `s` is 0.
#'
#' @param mean_slope Prior mean of the slope.
#' @param sd_slope Prior standard deviation of the slope.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param n_sim Number of draws.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_linex_con_by <- function(mean_slope, sd_slope, i_along, dim, levels_effect, n_sim) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_free,
                           n_sim = n_sim)
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by_free,
                              labels = levels_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  trend <- m %*% trend
  trend <- Matrix::as.matrix(trend)
  dimnames(trend) <- list(levels_effect, NULL)
  trend
}


## HAS_TESTS
#' Generate Draws from Normal Distribution
#'
#' @param sd Vector of values
#' @param labels Names of elements
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_norm <- function(sd, labels) {
  n_sim <- length(sd)
  n_effect <- length(labels)
  n <- n_effect * n_sim
  sd <- rep(sd, each = n_effect)
  ans <- stats::rnorm(n = n, sd = sd)
  ans <- matrix(ans, nrow = n_effect, ncol = n_sim)
  dimnames(ans) <- list(labels, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from RW
#'
#' Each column is one draw.
#'
#' @param sd Vector of values
#' @param sd_init Standard deviation of initial values. 
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param levels_effect Names of elements
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_rw <- function(sd, sd_init, matrix_along_by, levels_effect, df) {
  n_sim <- length(sd)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  ans <- matrix(NA_real_, nrow = n_along, ncol = n_by * n_sim)
  ans[1L, ] <- stats::rnorm(n = n_by * n_sim, sd = sd_init)
  sd <- rep(sd, each = n_by)
  for (i_along in seq.int(from = 2L, to = n_along))
    ans[i_along, ] <- ans[i_along - 1L, ] + draw_innov(n = n_by * n_sim,
                                                       sd = sd,
                                                       df = df)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained RW
#'
#' Draw the free random walks and map them to the
#' constrained series with the same basis used in estimation.
#' Used when `con` is `"by"`.
#'
#' @param sd Vector of innovation scales, one per draw.
#' @param sd_init Standard deviation of initial values.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_rw_con_by <- function(sd, sd_init, i_along, dim, levels_effect, df) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_rw(sd = sd,
                      sd_init = sd_init,
                      matrix_along_by = matrix_along_by_free,
                      levels_effect = levels_free,
                      df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from RW2
#'
#' Each column is one draw.
#'
#' @param sd Vector of values
#' @param sd_slope Double
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param levels_effect Names of elements
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_rw2 <- function(sd, sd_init, sd_slope, matrix_along_by, levels_effect, df) {
  n_sim <- length(sd)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  sd <- rep(sd, each = n_by)
  ans <- matrix(NA_real_, nrow = n_along, ncol = n_by * n_sim)
  ans[1L, ] <- stats::rnorm(n = n_by * n_sim, sd = sd_init)
  ans[2L, ] <- stats::rnorm(n = n_by * n_sim, mean = ans[1L, ], sd = sd_slope)
  for (i_along in seq.int(from = 3L, to = n_along))
    ans[i_along, ] <- 2 * ans[i_along - 1L, ] - ans[i_along - 2L, ] +
      draw_innov(n = n_by * n_sim, sd = sd, df = df)
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained Second-Order Random Walk
#'
#' Draw the free second-order random walks and map them
#' to the constrained series with the same basis used in
#' estimation. Used when `con` is `"by"`.
#'
#' @param sd Vector of innovation scales, one per draw.
#' @param sd_init Standard deviation of initial values.
#' @param sd_slope Standard deviation of the initial slope.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_rw2_con_by <- function(sd,
                                 sd_init,
                                 sd_slope,
                                 i_along,
                                 dim,
                                 levels_effect,
                                 df) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_rw2(sd = sd,
                       sd_init = sd_init,
                       sd_slope = sd_slope,
                       matrix_along_by = matrix_along_by_free,
                       levels_effect = levels_free,
                       df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Replace the First Age in Each Series with an Infant Draw
#'
#' The random walk is drawn with an implicit level of 0
#' at the first age. These draws replace that level with
#' independent standard normal values.
#'
#' @param ans Matrix of series, with one column per draw.
#' @param i_infant Row indices of the first age in each series.
#'
#' @returns A matrix.
#'
#' @noRd
insert_rw2infant_vals <- function(ans, i_infant) {
  n_by <- length(i_infant)
  n_sim <- ncol(ans)
  infant <- stats::rnorm(n = n_by * n_sim)
  ans[i_infant, ] <- infant
  ans
}


## HAS_TESTS
#' Generate Draws from a Constrained Second-Order Random Walk
#' with an Infant Indicator
#'
#' Draw the free walks, replace the first age of each free
#' series with an infant draw, and map to the constrained
#' series with the same basis used in estimation.
#' Used when `con` is `"by"`.
#'
#' @param sd Vector of innovation scales, one per draw.
#' @param sd_slope Standard deviation of the initial slope.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_rw2infant_con_by <- function(sd,
                                       sd_slope,
                                       i_along,
                                       dim,
                                       levels_effect,
                                       df) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  ans <- draw_vals_rw2(sd = sd,
                       sd_init = 0,
                       sd_slope = sd_slope,
                       matrix_along_by = matrix_along_by_free,
                       levels_effect = levels_free,
                       df = df)
  i_infant <- matrix_along_by_free[1L, ] + 1L
  ans <- insert_rw2infant_vals(ans = ans,
                               i_infant = i_infant)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}

## HAS_TESTS
#' Generate Innovations for a Random Walk
#'
#' Draws from a normal distribution when `df`
#' is infinite, and from a scaled t distribution
#' otherwise. With `df = Inf`, the draws are
#' identical to `stats::rnorm(n = n, sd = sd)`.
#'
#' @param n Number of draws
#' @param sd Scale of innovations (standard deviation,
#' if `df` is infinite). Recycled to length `n`.
#' @param df Degrees of freedom. A positive number,
#' possibly `Inf`. Typically from `df_innov()`.
#'
#' @returns A numeric vector of length `n`.
#'
#' @noRd
draw_innov <- function(n, sd, df) {
  if (is.infinite(df))
    stats::rnorm(n = n, sd = sd)
  else
    sd * stats::rt(n = n, df = df)
}


## HAS_TESTS
#' Draw the 'sd' parameter for a prior
#'
#' @param prior An object of class 'bage_prior'
#' @param n_sim Number of draws
#'
#' @returns A numeric vector
#'
#' @noRd
draw_vals_sd <- function(prior, n_sim) {
    scale <- prior[["specific"]][["scale"]]
    ans <- stats::rnorm(n = n_sim, sd = scale)
    ans <- abs(ans)
    ans
}

## HAS_TESTS
#' Draw the 'sd_ar' parameter for a prior
#'
#' @param prior An object of class 'bage_prior'
#' @param n_sim Number of draws
#'
#' @returns A numeric vector
#'
#' @noRd
draw_vals_sd_ar <- function(prior, n_sim) {
    scale <- prior[["specific"]][["scale_ar"]]
    ans <- stats::rnorm(n = n_sim, sd = scale)
    ans <- abs(ans)
    ans
}

## HAS_TESTS
#' Draw the 'sd_rw' parameter for a prior
#'
#' @param prior An object of class 'bage_prior'
#' @param n_sim Number of draws
#'
#' @returns A numeric vector
#'
#' @noRd
draw_vals_sd_rw <- function(prior, n_sim) {
    scale <- prior[["specific"]][["scale_rw"]]
    ans <- stats::rnorm(n = n_sim, sd = scale)
    ans <- abs(ans)
    ans
}

## HAS_TESTS
#' Draw the 'sd' parameter for a prior
#'
#' @param prior An object of class 'bage_prior'
#' @param n_sim Number of draws
#'
#' @returns A numeric vector
#'
#' @noRd
draw_vals_sd_seas <- function(prior, n_sim) {
    scale <- prior[["specific"]][["scale_seas"]]
    ans <- stats::rnorm(n = n_sim, sd = scale)
    ans <- abs(ans)
    ans
}

## HAS_TESTS
#' Generate Draws for Fixed Seasonal Effects
#'
#' Each column is one draw. Seasonal effects in the first
#' year are independent N(0, sd_init^2), except the last,
#' which is minus the sum of the others. Later years repeat
#' the first.
#'
#' @param n_seas Number of seasons
#' @param sd_init Scalar. SD of initial values
#' @param matrix_along_by Matrix with map for along and by dimensions
#' @param n_sim Number of draws
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_seasfix <- function(n_seas, sd_init, matrix_along_by, n_sim) {
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  first <- matrix(stats::rnorm(n = (n_seas - 1L) * n_by * n_sim, sd = sd_init),
                  nrow = n_seas - 1L)
  first <- rbind(first, -1 * colSums(first))
  i_seas <- (seq_len(n_along) - 1L) %% n_seas + 1L
  ans <- first[i_seas, , drop = FALSE]
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  ans
}


## HAS_TESTS
#' Generate Draws for Time-Varying Seasonal Effects
#'
#' Each column is one draw. Seasonal effects in the first
#' year are independent N(0, sd_init^2), and in later years
#' follow random walks across years, with standard deviation
#' 'sd_innov', except that the last season of every year is
#' minus the sum of the other seasons in that year.
#'
#' @param n_seas Number of seasons
#' @param sd_init Scalar. SD of initial values.
#' @param sd_innov Vector of values. SD of innovations
#' @param matrix_along_by Matrix with map for along and by dimensions
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_seasvary <- function(n_seas, sd_init, sd_innov, matrix_along_by) {
  n_sim <- length(sd_innov)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  n_val <- n_by * n_sim
  ans <- matrix(NA_real_, nrow = n_along, ncol = n_val)
  sd_innov <- rep(sd_innov, each = n_by)
  sum_seas <- rep(0, times = n_val)
  for (i_along in seq_len(n_along)) {
    index_seas <- (i_along - 1L) %% n_seas
    is_last_seas <- index_seas == n_seas - 1L
    if (is_last_seas) {
      ans[i_along, ] <- -1 * sum_seas
      sum_seas <- rep(0, times = n_val)
    }
    else {
      is_first_year <- i_along < n_seas
      if (is_first_year)
        val <- stats::rnorm(n = n_val, sd = sd_init)
      else
        val <- stats::rnorm(n = n_val, mean = ans[i_along - n_seas, ], sd = sd_innov)
      ans[i_along, ] <- val
      sum_seas <- sum_seas + val
    }
  }
  ans <- matrix(ans, nrow = n_along * n_by, ncol = n_sim)
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans <- ans[i, , drop = FALSE]
  ans
}


## HAS_TESTS
#' Generate Draws for Constrained Fixed Seasonal Effects
#'
#' Draw the free seasonal series and map them to the
#' constrained series with the same basis used in estimation.
#' Used when `con` is `"by"`.
#'
#' @param n_seas Number of seasons.
#' @param sd_init Standard deviation of the initial seasonal effects.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#' @param n_sim Number of draws.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_seasfix_con_by <- function(n_seas, sd_init, i_along, dim, levels_effect, n_sim) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  ans <- draw_vals_seasfix(n_seas = n_seas,
                           sd_init = sd_init,
                           matrix_along_by = matrix_along_by_free,
                           n_sim = n_sim)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Generate Draws for Constrained Time-Varying Seasonal Effects
#'
#' Draw the free seasonal series and map them to the
#' constrained series with the same basis used in estimation.
#' Used when `con` is `"by"`.
#'
#' @param n_seas Number of seasons.
#' @param sd_init Standard deviation of the initial seasonal effects.
#' @param sd_innov Vector of innovation scales, one per draw.
#' @param i_along Index of the along dimension.
#' @param dim Dimensions of the term.
#' @param levels_effect Names of elements of the full term.
#'
#' @returns A matrix, with dimnames.
#'
#' @noRd
draw_vals_seasvary_con_by <- function(n_seas, sd_init, sd_innov, i_along, dim, levels_effect) {
  n_along <- dim[[i_along]]
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_free <- matrix(seq_len(n_along * n_free) - 1L,
                                 nrow = n_along,
                                 ncol = n_free)
  ans <- draw_vals_seasvary(n_seas = n_seas,
                            sd_init = sd_init,
                            sd_innov = sd_innov,
                            matrix_along_by = matrix_along_by_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  ans <- m %*% ans
  ans <- Matrix::as.matrix(ans)
  dimnames(ans) <- list(levels_effect, NULL)
  ans
}


## HAS_TESTS
#' Draw Values for the 'slope' Hyper-Parameters of a Prior
#'
#' @param mean_slope Prior mean of slope. A scalar.
#' @param sd_slope Prior standard deviation of slope. A positive scalar.
#' @param matrix_along_by Matrix with mapping for along and by dimensions
#' @param n_sim Number of draws
#'
#' @returns A matrix
#'
#' @noRd
draw_vals_slope <- function(mean_slope, sd_slope, matrix_along_by, n_sim) {
  n_by <- ncol(matrix_along_by)
  ans <- stats::rnorm(n = n_by * n_sim, mean = mean_slope, sd = sd_slope)
  ans <- matrix(ans, nrow = n_by, ncol = n_sim)
  nms_by <- colnames(matrix_along_by)
  if (!is.null(nms_by)) {
    if (n_by > 1L)
      rownames <- paste("slope", nms_by, sep = ".")
    else
      rownames <- "slope"
    rownames(ans) <- rownames
  }
  ans
}


## HAS_TESTS
#' Draw Values for Spline Coefficients
#'
#' @param mod Object of class "bage_mod"
#' @param vals_hyper List of lists.
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_spline_mod <- function(mod, vals_hyper, n_sim) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  levels_spline <- make_levels_spline(mod, unlist = FALSE)
  ans <- .mapply(draw_vals_spline,
                 dots = list(prior = priors,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_terms,
                             levels_spline = levels_spline),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 n_sim = n_sim))
  names(ans) <- names(priors)
  ans
}


## HAS_TESTS
#' Draw Values for SVD Coefficients
#'
#' @param mod Object of class "bage_mod"
#' @param vals_hyper List of lists.
#' @param vals_hyperrand List of lists.
#' @param n_sim Number of draws
#'
#' @returns A named list
#'
#' @noRd
draw_vals_svd_mod <- function(mod, vals_hyper, vals_hyperrand, n_sim) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  levels_svd <- make_levels_svd(mod, unlist = FALSE)
  ans <- .mapply(draw_vals_svd,
                 dots = list(prior = priors,
                             vals_hyper = vals_hyper,
                             vals_hyperrand = vals_hyperrand,
                             dimnames_term = dimnames_terms,
                             levels_svd = levels_svd),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender,
                                 n_sim = n_sim))
  names(ans) <- names(priors)
  ans
}

## HAS_TESTS
#' Calculate Errors from Using Point Estimates from Posterior Distribution
#'
#' @param var_est An rvec holding a posterior distribution.
#' @param var_sim A numeric vector holding the true valuevalues
#' @param point_est_fun Name of function to calculate point estimate
#'
#' @returns A vector of doubles
#'
#' @noRd
error_point_est <- function(var_est, var_sim, point_est_fun) {
  if (point_est_fun == "mean")
    point_est <- rvec::draws_mean(var_est)
  else if (point_est_fun == "median")
    point_est <- rvec::draws_median(var_est)
  else
    cli::cli_abort("Internal error: Invalid value for 'point_est_fun'.")  ## nocov
  point_est - var_sim
}


## HAS_TESTS
#' Extract 'error_point_est' Results
#' from Performance Statistics
#'
#' @param perform A list, each element of
#' which is the return value of
#' 'perform_aug' or 'preform_comp'
#' for one simulation
#'
#' @returns A tibble
#'
#' @noRd
get_error_point_est <- function(perform) {
  s_sim <- seq_along(perform)
  nms_var <- names(perform[[1L]])
  ans <- lapply(nms_var,
                function(nm_var)
                  lapply(s_sim,
                         function(i_sim) perform[[i_sim]][[nm_var]][["error_point_est"]]))
  ans <- lapply(ans, function(x) rvec::rvec(do.call(cbind, x)))
  names(ans) <- nms_var
  ans <- lapply(ans, tibble::as_tibble)
  ans <- lapply(ans, stats::setNames, ".error")
  ans
}


## HAS_TESTS
#' Extract 'is_in_interval' Results
#' from Performance Statistics
#'
#' @param perform A list, each element of
#' which is the return value of
#' 'perform_aug' or 'preform_comp'
#' for one simulation
#'
#' @returns A tibble
#'
#' @noRd
get_is_in_interval <- function(perform) {
  nms_var <- names(perform[[1L]])
  nms_width <- names(perform[[1L]][[1L]][["is_in_interval"]])
  ans <- lapply(nms_var,
                function(nm_var)
                  lapply(nms_width,
                         function(nm_width)
                           lapply(perform,
                                  function(x)
                                    x[[nm_var]][["is_in_interval"]][[nm_width]])))
  names(ans) <- nms_var
  ans <- lapply(ans,
                function(val_var)
                  lapply(val_var,
                         function(val_width)
                           rvec::rvec(do.call(cbind, val_width))))
  nms_cols <- paste(".cover", nms_width, sep = "_")
  ans <- lapply(ans, function(val_var) stats::setNames(val_var, nms_cols))
  ans <- lapply(ans, tibble::as_tibble)
  ans
}


## HAS_TESTS
#' Extract 'length_interval' Results
#' from Performance Statistics
#'
#' @param perform A list, each element of
#' which is the return value of
#' 'perform_aug' or 'preform_comp'
#' for one simulation
#'
#' @returns A tibble
#'
#' @noRd
get_length_interval <- function(perform) {
  nms_vars <- names(perform[[1L]])
  nms_widths <- names(perform[[1L]][[1L]][["length_interval"]])
  ans <- lapply(nms_vars,
                function(nm_var)
                  lapply(nms_widths,
                         function(nm_width)
                           lapply(perform,
                                  function(x)
                                    x[[nm_var]][["length_interval"]][[nm_width]])))
  names(ans) <- nms_vars
  ans <- lapply(ans,
                function(val_var)
                  lapply(val_var,
                         function(val_width)
                           rvec::rvec(do.call(cbind, val_width))))
  nms_cols <- paste(".length", nms_widths, sep = "_")
  ans <- lapply(ans, function(val_var) stats::setNames(val_var, nms_cols))
  ans <- lapply(ans, tibble::as_tibble)
  ans
}


## HAS_TESTS
#' Test Whether Interval(s) Contain the Truth
#'
#' @param var_est An rvec holding a posterior distribution
#' @param var_sim A numeric vector with the simulation-true values
#' @param widths Widths of intervals (between 0 and 1)
#'
#' @returns A list of logical vectors
#'
#' @noRd
is_in_interval <- function(var_est, var_sim, widths) { 
    n_widths <- length(widths)
    ans <- vector(mode = "list", length = n_widths)
    names(ans) <- 100 * widths
    for (i in seq_len(n_widths)) {
        width <- widths[[i]]
        probs <- c(0.5 - width / 2, 0.5 + width / 2)
        ci <- rvec::draws_quantile(x = var_est, probs = probs)
        lower <- ci[[1L]]
        upper <- ci[[2L]]
        is_in_interval <- (lower <= var_sim) & (var_sim <= upper)
        ans[[i]] <- is_in_interval
    }
    ans
}


## HAS_TESTS
#' Calculates Lengths of Credible Intervals
#'
#' @param var_est An rvec with a posterior distributions.
#' @param widths Widths of intervals (between 0 and 1)
#'
#' @returns A list of logical vectors
#'
#' @noRd
length_interval <- function(var_est, widths) {
  n_widths <- length(widths)
  ans <- vector(mode = "list", length = n_widths)
  names(ans) <- 100 * widths
  for (i in seq_len(n_widths)) {
    width <- widths[[i]]
    probs <- c(0.5 - 0.5 * width, 0.5 + 0.5 * width)
    ci <- rvec::draws_quantile(x = var_est, probs = probs)
    lower <- ci[[1L]]
    upper <- ci[[2L]]
    length <- upper - lower
    ans[[i]] <- length
  }
  ans
}  


## HAS_TESTS
#' Make Simulation Report for 'aug'
#'
#' @param perform A list, each element of
#' which is the return value of 'perform_aug'
#' for one simulation
#' @param comp_sim Tibble created by calling
#' 'components' an an unfitted model.
#'
#' @returns A tibble
#'
#' @noRd
make_report_aug <- function(perform_aug, aug_sim) {
  nms_aug <- names(aug_sim)
  nms_remove <- c(".observed", ".fitted", ".expected")
  nms_keep <- setdiff(nms_aug, nms_remove)
  byvar_aug <- aug_sim[nms_keep]
  error_point_est_aug <- get_error_point_est(perform_aug)
  is_in_interval_aug <- get_is_in_interval(perform_aug)
  length_interval_aug <- get_length_interval(perform_aug)
  nms_var <- names(error_point_est_aug)
  .var <- rep(nms_var, each = nrow(aug_sim))
  byvar_aug <- vctrs::vec_rep(byvar_aug, times = length(nms_var))
  if (".observed" %in% nms_aug)
    .observed <- vctrs::vec_rep(aug_sim[[".observed"]], times = length(nms_var))
  else
    .observed <- NULL
  error_point_est_aug <- vctrs::vec_rbind(!!!error_point_est_aug,
                                          .name_repair = "universal_quiet")
  is_in_interval_aug <- vctrs::vec_rbind(!!!is_in_interval_aug,
                                         .name_repair = "universal_quiet")
  length_interval_aug <- vctrs::vec_rbind(!!!length_interval_aug,
                                          .name_repair = "universal_quiet")
  vctrs::vec_cbind(.var = .var,
                   byvar_aug,
                   .observed = .observed,
                   error_point_est_aug,
                   is_in_interval_aug,
                   length_interval_aug)
}


## HAS_TESTS
#' Make Simulation Report for 'components'
#'
#' Merge two tibbles to allow for possibility
#' that mod_est and mod_sim differ.
#'
#' @param perform_comp A list, each element of
#' which is the return value of
#' 'perform_comp' for one simulation
#' @param comp_est Tibble created by calling
#' 'components' an a fitted model.
#' @param comp_sim Tibble created by calling
#' 'components' an an unfitted model.
#' @param prior_class_est Data frame giving class
#' of each term in priors for 'mod_est'
#' @param prior_class_sim Data frame giving class
#' of each term in prior for 'mod_sim'
#'
#' @returns A tibble
#'
#' @noRd
make_report_comp <- function(perform_comp,
                             comp_est,
                             comp_sim,
                             prior_class_est,
                             prior_class_sim) {
  byvar_comp <- merge(x = comp_est[c("term", "component", "level")],
                      y = comp_sim[c("term", "component", "level")],
                      sort = FALSE)
  prior_class <- merge(prior_class_est, prior_class_sim, by = "term")
  prior_class[["is_class_diff"]] <- prior_class[["class.x"]] != prior_class[["class.y"]]
  is_class_diff <- prior_class[["is_class_diff"]][match(byvar_comp[["term"]], prior_class[["term"]])]
  is_hyper <- byvar_comp[["component"]] == "hyper"
  is_remove <- is_class_diff & is_hyper
  byvar_comp <- byvar_comp[!is_remove, , drop = FALSE]
  error_point_est_comp <- get_error_point_est(perform_comp)
  is_in_interval_comp <- get_is_in_interval(perform_comp)
  length_interval_comp <- get_length_interval(perform_comp)
  vctrs::vec_cbind(byvar_comp,
                   error_point_est_comp[[".fitted"]],
                   is_in_interval_comp[[".fitted"]],
                   length_interval_comp[[".fitted"]])
}


## HAS_TESTS
#' Calculate Performance Measures for a Single 
#' Set of Simulated 'augment' Values
#'
#' 'est' and 'sim' assumed to be aligned
#'
#' @param est Data frame that includes
#' posterior distribution(s)
#' @param sim Data frame that includes
#' simulation-true values
#' @param i_sim Simulation draw to use for performance
#' measures.
#' @param point_est_fun Mean or median. Function used
#' to calculate point estimates
#' @param widths Widths of credible intervals.
#'
#' @returns Named list
#'
#' @noRd
perform_aug <- function(est,
                        sim,
                        i_sim,
                        point_est_fun,
                        widths) {
  nms_vars <- c(".fitted", ".expected")
  nms_vars <- intersect(names(est), nms_vars)
  nms_vars <- intersect(names(sim), nms_vars)
  for (nm in nms_vars) {
    i_nm <- match(nm, names(sim))
    sim[[i_nm]] <- rvec::extract_draw(sim[[i_nm]], i = i_sim)
  }
  ans <- vector(mode = "list", length = length(nms_vars))
  names(ans) <- nms_vars
  for (nm in nms_vars) {
    var_est <- est[[nm]]
    var_sim <- sim[[nm]]
    ans[[nm]] <- list(error_point_est = error_point_est(var_est = var_est,
                                                        var_sim = var_sim,
                                                        point_est_fun = point_est_fun),
                      is_in_interval = is_in_interval(var_est = var_est,
                                                      var_sim = var_sim,
                                                      widths = widths),
                      length_interval = length_interval(var_est = var_est,
                                                        widths = widths))
  }
  ans
}


## HAS_TESTS
#' Calculate Performance Measures for a Single 
#' Set of Simulated 'components' Values
#'
#' Use merging to accomodate possibility that 'mod_est'
#' and 'mod_sim' may be different.
#'
#' @param est Data frame with 'by' variables
#' and posterior distribution(s)
#' @param sim Data frame with 'by' variables
#' and simulation-true values
#' @param prior_class_est Data frame giving class
#' of each term in priors for 'mod_est'
#' @param prior_class_sim Data frame giving class
#' of each term in prior for 'mod_sim'
#' @param i_sim Simulation draw to use for performance
#' measures.
#' @param point_est_fun Mean or median. Function used
#' to calculate point estimates
#' @param widths Widths of credible intervals.
#'
#' @returns Named list
#'
#' @noRd
perform_comp <- function(est,
                         sim,
                         prior_class_est,
                         prior_class_sim,
                         i_sim,
                         point_est_fun,
                         widths) {
  names(est)[match(".fitted", names(est))] <- ".fitted_est"
  names(sim)[match(".fitted", names(sim))] <- ".fitted_sim"
  sim[[".fitted_sim"]] <- rvec::extract_draw(sim[[".fitted_sim"]], i = i_sim)  
  merged <- merge(est, sim, sort = FALSE)
  prior_class <- merge(prior_class_est, prior_class_sim, by = "term")
  prior_class[["is_class_diff"]] <- prior_class[["class.x"]] != prior_class[["class.y"]]
  is_class_diff <- prior_class[["is_class_diff"]][match(merged[["term"]], prior_class[["term"]])]
  is_hyper <- merged[["component"]] == "hyper"
  is_remove <- is_class_diff & is_hyper
  merged <- merged[!is_remove, , drop = FALSE]
  var_est <- merged[[".fitted_est"]]
  var_sim <- merged[[".fitted_sim"]]
  .fitted <- list(error_point_est = error_point_est(var_est = var_est,
                                                    var_sim = var_sim,
                                                    point_est_fun = point_est_fun),
                  is_in_interval = is_in_interval(var_est = var_est,
                                                  var_sim = var_sim,
                                                  widths = widths),
                  length_interval = length_interval(var_est = var_est,
                                                    widths = widths))
  list(.fitted = .fitted)
}


## HAS_TESTS
#' Extract Simulated Observed Offsets for 'report_sim()'
#'
#' When the simulation model has a data model for the offset
#' (eg 'set_datamod_exposure()'), 'augment()' on the unfitted
#' simulation model returns the observed offset as an rvec,
#' with one simulated value per draw. Each estimation model in
#' 'report_sim()' should be fitted to the corresponding draw,
#' in the same way that it is fitted to the corresponding draw
#' of the outcome. Otherwise the offset in 'augment()' is the
#' offset from the data, and NULL is returned.
#'
#' @param mod_sim Unfitted simulation model
#' @param aug_sim Output of 'augment()' on 'mod_sim'
#'
#' @returns A matrix with one row per row of data and one
#' column per draw, or NULL
#'
#' @noRd
make_offset_obs_sim <- function(mod_sim, aug_sim) {
  nm_offset_data <- get_nm_offset_data(mod_sim)
  if (is.null(nm_offset_data))
    return(NULL)
  offset <- aug_sim[[nm_offset_data]]
  if (!inherits(offset, "rvec"))
    return(NULL)
  as.matrix(offset)
}


## HAS_TESTS
#' Give the Estimation Model the Simulation Model's Scale
#'
#' Used by 'report_sim()'. A normal model standardizes its
#' outcome and weights, and its priors apply on the
#' standardized scale. By default, 'fit()' standardizes using
#' the outcome being fitted. In a simulation study, each set of
#' simulated outcomes would then be standardized differently
#' from the scale used to simulate them, so the priors used in
#' estimation would not match the priors used in simulation,
#' and components (reported on the standardized scale) would not
#' be comparable. Storing the simulation model's scale in the
#' estimation model makes the two match. Models other than
#' normal models are returned unchanged.
#'
#' @param mod_est Estimation model. Object of class 'bage_mod'.
#' @param mod_sim Simulation model, of the same class as 'mod_est'.
#'
#' @returns A modified version of 'mod_est'
#'
#' @noRd
set_scale_est_from_sim <- function(mod_est, mod_sim) {
  if (inherits(mod_est, "bage_mod_norm"))
    mod_est[["stored_scale"]] <- make_norm_scale(mod_sim)
  mod_est
}


## HAS_TESTS
#' Simulation Study of a Model
#'
#' Use simulated data to assess the performance of
#' an estimation model.
#'
#' @section Warning:
#'
#' The interface for `report_sim()` is still under development
#' and may change in future.
#'
#' @param mod_est The model whose performance is being
#' assessed. An object of class `bage_mod`.
#' @param mod_sim The model used to generate the simulated
#' data. If no value is supplied, `mod_est` is used.
#' @param method Estimation method used for `mod_est`.
#' See [fit()].
#' @param vars_inner Variables used in inner model
#' with `"inner-outer"`estimation method.
#' See [fit()].
#' @param n_sim Number of sets of simulated data to use.
#' Default is 100.
#' @param point_est_fun Name of the function to use
#' to calculate point estimates. The options are `"mean"`
#' and `"median"`. The default is `"mean"`.
#' @param widths Widths of credible intervals.
#' A vector of values in the interval `(0, 1]`.
#' Default is `c(0.5, 0.95)`.
#' @param report_type Amount of detail in return value.
#' Options are `"short"` and `"long"`. Default is `"short"`.
#' @param n_core Number of cores to use for parallel
#' processing. If `n_core` is `1` (the default),
#' no parallel processing is done.
#'
#' @returns
#'
#' A named list with a tibble called `"components"` and a
#' tibble called `"augment"`.
#'
#' @seealso
#' - [mod_pois()] Specify binomial model
#' - [mod_binom()] Specify binomial model
#' - [mod_norm()] Specify normal model
#' - [set_prior()] Specify non-default prior for term
#' - [set_disp()] Specify non-default prior for dispersion
#' - [fit()] Fit a model
#' - [replicate_data()] Generate replicate
#'   data for a model
#'
#' @examples
#' ## results random, so set seed
#' set.seed(0)
#'
#' ## make data - outcome variable (deaths here)
#' ## needs to be present, but is not used
#' data <- data.frame(region = c("A", "B", "C", "D", "E"),
#'                    population = c(100, 200, 300, 400, 500),
#'                    deaths = NA)
#'
#' ## simulation with estimation model same as
#' ## data-generating model
#' mod_est <- mod_pois(deaths ~ region,
#'                     data = data,
#'                     exposure = population) |>
#'   set_prior(`(Intercept)` ~ Known(0))
#' report_sim(mod_est = mod_est,
#'            n_sim = 10) ## in practice should use larger value
#' 
#' ## simulation with estimation model different
#' ## from data-generating model
#' mod_sim <- mod_est |>
#'   set_prior(region ~ N(s = 2))
#' report_sim(mod_est = mod_est,
#'            mod_sim = mod_sim,
#'            n_sim = 10)
#' @export
report_sim <- function(mod_est,
                       mod_sim = NULL,
                       method = c("standard", "inner-outer"),
                       vars_inner = NULL,
                       n_sim = 100,
                       point_est_fun = c("median", "mean"),
                       widths = c(0.5, 0.95),
                       report_type = c("short", "long", "full"),
                       n_core = 1) {
  ## check inputs
  check_bage_mod(x = mod_est, nm_x = "mod_est")
  if (is_fitted(mod_est)) {
    mod_est <- unfit(mod_est)
    cli::cli_alert("Unfitting {.arg mod_est}.")
  }
  if (is.null(mod_sim))
    mod_sim <- mod_est
  else {
    check_mod_est_sim_compatible(mod_est = mod_est,
                                 mod_sim = mod_sim)
    if (is_fitted(mod_sim)) {
      mod_sim <- unfit(mod_sim)
      cli::cli_alert("Unfitting {.arg mod_sim}.")
    }
  }    
  check_n(n = n_sim, nm_n = "n_sim")
  point_est_fun <- match.arg(point_est_fun)
   check_widths(widths)
  report_type <- match.arg(report_type)
  check_n(n = n_core, nm_n = "n_core")
  ## use 'mod_sim' to generate 'n_sim' sets of simulation-truth
  mod_sim[["n_draw"]] <- n_sim
  comp_sim <- components(mod_sim, quiet = TRUE)
  aug_sim <- augment(mod_sim, quiet = TRUE)
  nm_outcome_obs <- get_nm_outcome_data(mod_sim)
  outcome_obs_sim <- aug_sim[[nm_outcome_obs]]
  outcome_obs_sim <- as.matrix(outcome_obs_sim)
  offset_obs_sim <- make_offset_obs_sim(mod_sim = mod_sim, aug_sim = aug_sim)
  has_offset_obs_sim <- !is.null(offset_obs_sim)
  prior_class_est <- make_prior_class(mod_est)
  prior_class_sim <- make_prior_class(mod_sim)
  mod_est <- set_scale_est_from_sim(mod_est = mod_est, mod_sim = mod_sim)
  ## create closure for evaluating 'mod_est' fitted
  ## to a single simulation-truth, and apply to
  ## the 'n_sim' sets
  report_sim_inner <- function(i_sim) {
    library(bage)
    perform_comp <- utils::getFromNamespace("perform_comp", ns = "bage")
    perform_aug <- utils::getFromNamespace("perform_aug", ns = "bage")
    outcome <- outcome_obs_sim[, i_sim]
    mod_est[["outcome"]] <- outcome
    if (has_offset_obs_sim)
      mod_est[["offset"]] <- offset_obs_sim[, i_sim]
    mod_est <- set_seeds(mod_est)
    mod_est <- fit(mod_est, method = method, vars_inner = vars_inner)
    comp_est <- components(mod_est, quiet = TRUE)
    aug_est <- augment(mod_est, quiet = TRUE)
    results_comp <- perform_comp(est = comp_est,
                                 sim = comp_sim,
                                 prior_class_est = prior_class_est,
                                 prior_class_sim = prior_class_sim,
                                 i_sim = i_sim,
                                 point_est_fun = point_est_fun,
                                 widths = widths)
    results_aug <- perform_aug(est = aug_est,
                               sim = aug_sim,
                               i_sim = i_sim,
                               point_est_fun = point_est_fun,
                               widths = widths)
    list(results_comp, results_aug)
  }
  s_sim <- seq_len(n_sim)
  if (n_core > 1L) {
    iseed <- make_seed()
    cl <- parallel::makeCluster(n_core)
    on.exit(parallel::stopCluster(cl))
    parallel::clusterSetRNGStream(cl, iseed = iseed)
    results <- parallel::parLapply(cl = cl,
                                   X = s_sim,
                                   fun = report_sim_inner)
  }
  else
    results <- lapply(s_sim, report_sim_inner)
  ## extract the results and apply
  perform_comp <- lapply(results, `[[`, 1L)
  perform_aug <- lapply(results, `[[`, 2L)
  comp_est <- components(mod_est, quiet = TRUE)
  report_comp <- make_report_comp(perform_comp = perform_comp,
                                  comp_est = comp_est,
                                  comp_sim = comp_sim,
                                  prior_class_est = prior_class_est,
                                  prior_class_sim = prior_class_sim)
  report_aug <- make_report_aug(perform_aug = perform_aug,
                                aug_sim = aug_sim)
  if (report_type == "full")
    return(list(components = report_comp,
                augment = report_aug))
  report_comp <- rvec_to_mean(report_comp)
  report_aug <- rvec_to_mean(report_aug)
  if (report_type == "long")
    return(list(components = report_comp,
                augment = report_aug))
  report_comp <- aggregate_report_comp(report_comp)
  report_aug <- aggregate_report_aug(report_aug)
  if (report_type == "short")
    return(list(components = report_comp,
                augment = report_aug))
  cli::cli_abort("Internal error: Invalid value for {.val report_type}.") ## nocov
}


## HAS_TESTS
#' Convert a List of Simulated Covariates to a Data Frame
#'
#' @param vals_covariates A named list of matrices
#'
#' @returns A tibble with columns 'component'
#' 'term', 'level', and '.fitted'
#' 
#' @noRd
vals_covariates_to_dataframe <- function(vals_covariates) {
  nms <- names(vals_covariates)
  nrow <- vapply(vals_covariates, nrow, 0L)
  term <- rep("covariates", times = sum(nrow))
  component <- rep("coef", times = sum(nrow))
  level <- lapply(vals_covariates, rownames)
  level <- unlist(level, use.names = FALSE)
  .fitted <- do.call(rbind, vals_covariates)
  .fitted <- unname(.fitted)
  .fitted <- rvec::rvec(.fitted)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}

## HAS_TESTS
#' Convert Simulated Values for 'datamod' to a Data Frame
#'
#' @param vals_data A matrix
#' @param datamod Object of class 'bage_datamod'
#'
#' @returns A tibble with columns 'component'
#' 'term', 'level', and '.fitted'
#' 
#' @noRd
vals_datamod_to_dataframe <- function(vals_datamod, datamod) {
  term <- rep("datamod", times = nrow(vals_datamod))
  component <- make_datamod_comp(datamod)
  level <- make_level_datamod(datamod)
  .fitted <- rvec::rvec_dbl(vals_datamod)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}


## HAS_TESTS
#' Convert Simulated Values for 'disp' to a Data Frame
#'
#' @param vals_disp An rvec
#'
#' @returns A tibble with columns 'component'
#' 'term', 'level', and '.fitted'
#' 
#' @noRd
vals_disp_to_dataframe <- function(vals_disp) {
  tibble::tibble(term = "disp",
                 component = "disp",
                 level = "disp",
                 .fitted = vals_disp)
}


## HAS_TESTS
#' Convert a List of Simulated Effects to a Data Frame
#'
#' @param vals_effect A named list of matrices
#'
#' @returns A tibble with columns 'component'
#' 'term', 'level', and '.fitted'
#' 
#' @noRd
vals_effect_to_dataframe <- function(vals_effect) {
  nrow <- vapply(vals_effect, nrow, 0L)
  term <- rep.int(names(vals_effect), times = nrow)
  component <- rep.int("effect", times = sum(nrow))
  level <- lapply(vals_effect, rownames)
  level <- unlist(level, use.names = FALSE)
  .fitted <- do.call(rbind, vals_effect)
  .fitted <- unname(.fitted)
  .fitted <- rvec::rvec(.fitted)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}


## 'vals_hyper_to_dataframe' --------------------------------------------------

## HAS_TESTS
#' Convert List of 'vals_hyper' into a Data Frame
#'
#' @param mod Object of class 'bage_mod'
#' @param vals_hyper Named list
#' @param n_sim Number of draws
#'
#' @returns A tibble.
#'
#' @noRd
vals_hyper_to_dataframe <- function(mod, vals_hyper, n_sim) {
  nms <- names(vals_hyper)
  ans <- .mapply(vals_hyper_to_dataframe_one,
                 dots = list(nm = nms,
                             vals_hyper = vals_hyper),
                 MoreArgs = list(n_sim = n_sim))
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}


## 'vals_hyper_to_dataframe_one' ----------------------------------------------

## HAS_TESTS
#' Convert One 'vals_hyper' into a Data Frame
#'
#' @param nm String
#' @param vals_hyper Named list
#' @param n_sim Integer
#'
#' @returns A tibble.
#'
#' @noRd
vals_hyper_to_dataframe_one <- function(nm, vals_hyper, n_sim) {
  vals <- vctrs::vec_rbind(!!!vals_hyper, .name_repair = "universal_quiet")
  if (nrow(vals) > 0L) {
    vals <- as.matrix(vals)
    dimnames(vals) <- NULL
  }
  else
    vals <- matrix(NA_real_, nrow = 0L, ncol = n_sim)
  term <- rep(nm, times = nrow(vals))
  component <- rep.int("hyper", times = nrow(vals))
  if (nrow(vals) > 0L) {
    level <- lapply(vals_hyper, rownames)
    no_rownames <- vapply(level, is.null, FALSE)
    level[no_rownames] <- names(vals_hyper[no_rownames])
    level <- unlist(level, use.names = FALSE)
  }
  else
    level <- character()
  .fitted <- rvec::rvec(vals)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}


## 'vals_hyperrand_to_dataframe' ----------------------------------------------

## HAS_TESTS
#' Convert List of 'vals_hyperrand' into a Data Frame
#'
#' @param mod Object of class 'bage_mod'
#' @param vals_hyperrand Named list
#' @param n_sim Number of draws
#'
#' @returns A tibble.
#'
#' @noRd
vals_hyperrand_to_dataframe <- function(mod, vals_hyperrand, n_sim) {
  priors <- mod[["priors"]]
  dimnames_term <- mod[["dimnames_terms"]]
  var_age <- mod[["var_age"]]
  var_time <- mod[["var_time"]]
  var_sexgender <- mod[["var_sexgender"]]
  nms <- names(vals_hyperrand)
  ans <- .mapply(vals_hyperrand_to_dataframe_one,
                 dots = list(prior = priors,
                             vals_hyperrand = vals_hyperrand,
                             dimnames_term = dimnames_term),
                 MoreArgs = list(var_age = var_age,
                                 var_time = var_time,
                                 var_sexgender = var_sexgender,
                                 n_sim = n_sim))
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}


## 'vals_hyperrand_to_dataframe_one' ------------------------------------------

## HAS_TESTS
#' Convert One 'vals_hyperrand' into a Data Frame
#'
#' @param nm String
#' @param vals_hyperrand Named list
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param n_sim Integer
#'
#' @returns A tibble.
#'
#' @noRd
vals_hyperrand_to_dataframe_one <- function(prior,
                                            vals_hyperrand,
                                            dimnames_term,
                                            var_age,
                                            var_time,
                                            var_sexgender,
                                            n_sim) {
  nm <- dimnames_to_nm(dimnames_term)
  vals <- vctrs::vec_rbind(!!!vals_hyperrand, .name_repair = "universal_quiet")
  if (nrow(vals) > 0L) {
    vals <- as.matrix(vals)
    dimnames(vals) <- NULL
  }
  else
    vals <- matrix(NA_real_, nrow = 0L, ncol = n_sim)
  term <- rep(nm, times = nrow(vals))
  component <- comp_hyperrand(prior = prior,
                              dimnames_term = dimnames_term,
                              var_age = var_age,
                              var_time = var_time,
                              var_sexgender = var_sexgender)
  level <- levels_hyperrand(prior = prior,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             var_sexgender = var_sexgender)
  if (length(level) != nrow(vals))
    cli::cli_abort("{.var level} and {.var vals} have different lengths.",
                   .internal = TRUE)
  .fitted <- rvec::rvec(vals)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}


## 'vals_spline_to_dataframe' -------------------------------------------------

## HAS_TESTS
#' Convert List of 'vals_spline' into a Data Frame
#'
#' @param mod Object of class 'bage_mod'
#' @param vals_spline Named list
#' @param n_sim Number of draws
#'
#' @returns A tibble.
#'
#' @noRd
vals_spline_to_dataframe <- function(mod, vals_spline, n_sim) {
  nms <- names(vals_spline)
  ans <- .mapply(vals_spline_to_dataframe_one,
                 dots = list(nm = nms,
                             vals_spline = vals_spline),
                 MoreArgs = list(n_sim = n_sim))
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}


## 'vals_spline_to_dataframe_one' ---------------------------------------------

## HAS_TESTS
#' Convert One 'vals_spline' into a Data Frame
#'
#' @param vals_hyper Matrix
#' @param nm String
#' @param n_sim Integer
#'
#' @returns A tibble.
#'
#' @noRd
vals_spline_to_dataframe_one <- function(vals_spline, nm, n_sim) {
  if (!is.null(vals_spline) && nrow(vals_spline) > 0L) {
    vals <- vals_spline
    dimnames(vals) <- NULL
    level <- rownames(vals_spline)
  }
  else {
    vals <- matrix(NA_real_, nrow = 0L, ncol = n_sim)
    level <- character()
  }
  term <- rep(nm, times = nrow(vals))
  component <- rep.int("spline", times = nrow(vals))
  .fitted <- rvec::rvec(vals)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}


## 'vals_svd_to_dataframe' ----------------------------------------------------

## HAS_TESTS
#' Convert List of 'vals_svd' into a Data Frame
#'
#' @param mod Object of class 'bage_mod'
#' @param vals_svd Named list
#' @param n_sim Number of draws
#'
#' @returns A tibble.
#'
#' @noRd
vals_svd_to_dataframe <- function(mod, vals_svd, n_sim) {
  nms <- names(vals_svd)
  ans <- .mapply(vals_svd_to_dataframe_one,
                 dots = list(nm = nms,
                             vals_svd = vals_svd),
                 MoreArgs = list(n_sim = n_sim))
  ans <- vctrs::vec_rbind(!!!ans)
  ans
}


## 'vals_svd_to_dataframe_one' ------------------------------------------------

## HAS_TESTS
#' Convert One 'vals_svd' into a Data Frame
#'
#' @param vals_hyper Matrix
#' @param nm String
#' @param n_sim Integer
#'
#' @returns A tibble.
#'
#' @noRd
vals_svd_to_dataframe_one <- function(vals_svd, nm, n_sim) {
  if (!is.null(vals_svd) && nrow(vals_svd) > 0L) {
    vals <- vals_svd
    dimnames(vals) <- NULL
    level <- rownames(vals_svd)
  }
  else {
    vals <- matrix(NA_real_, nrow = 0L, ncol = n_sim)
    level <- character()
  }
  term <- rep(nm, times = nrow(vals))
  component <- rep.int("svd", times = nrow(vals))
  .fitted <- rvec::rvec(vals)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}
