
## HAS_TESTS
#' Forecast an AR Process
#'
#' @param ar_est Historical estimates. An rvec.
#' 'sd' is the marginal standard deviation of the AR process
#' (as in TMB's 'ARk' density), so it is converted to
#' the standard deviation of the innovations before
#' drawing values.
#'
#' @param coef AR coefficients. An rvec.
#' @param sd Marginal standard deviation for AR model.
#' An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_ar <- function(ar_est,
                        coef,
                        sd,
                        matrix_along_by_est,
                        matrix_along_by_forecast) {
  n_coef <- length(coef)
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  ratio <- make_ar_ratio_sd_innov(as.matrix(coef))
  sd_innov <- sd * rvec::rvec_dbl(matrix(ratio, nrow = 1L))
  ans <- rep(ar_est[[1L]], times = n_along_forecast * n_by)
  tmp <- rep(ar_est[[1L]], times = n_along_forecast + n_coef)
  s_head <- seq_len(n_coef)
  s_tail <- seq(to = n_along_est, length.out = n_coef)
  coef_rev <- rev(coef)
  for (i_by in seq_len(n_by)) {
    i_tail <- matrix_along_by_est[s_tail, i_by] + 1L ## matrix uses 0-based index
    tmp[s_head] <- ar_est[i_tail]
    for (j in seq_len(n_along_forecast)) {
      s_ar <- seq(from = j, to = j + n_coef - 1L)
      mean <- sum(coef_rev * tmp[s_ar])
      tmp[[j + n_coef]] <- rvec::rnorm_rvec(n = 1L, mean = mean, sd = sd_innov)
    }
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-s_head]
  }
  ans
}


## HAS_TESTS
#' Forecast an AR Process in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored effect is the
#' full constrained series. Forecasting continues the
#' free autoregressions, using the last `n_coef` free
#' states, and maps each future step back with the same
#' basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'
#' @param ar_est Historical estimates. An rvec.
#' @param coef AR coefficients. An rvec.
#' @param sd Marginal standard deviation. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#'
#' @returns An rvec
#'
#' @noRd
forecast_ar_con_by <- function(prior,
                               ar_est,
                               coef,
                               sd,
                               matrix_along_by_est,
                               matrix_along_by_forecast,
                               dimnames_term,
                               var_time,
                               var_age) {
  n_coef <- length(coef)
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  s_tail <- seq(to = n_along_est, length.out = n_coef)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  beta_last <- ar_est[matrix_along_by_est[n_along_est, ] + 1L]
  alpha_last <- t(Z) %*% beta_last
  ar_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
  for (j in seq_len(n_coef)) {
    i_time <- s_tail[[j]]
    beta <- ar_est[matrix_along_by_est[i_time, ] + 1L]
    alpha <- t(Z) %*% beta
    i_free <- matrix_along_by_est_free[i_time, ] + 1L
    ar_est_free[i_free] <- alpha
  }
  alpha_forecast <- forecast_ar(ar_est = ar_est_free,
                                coef = coef,
                                sd = sd,
                                matrix_along_by_est = matrix_along_by_est_free,
                                matrix_along_by_forecast = matrix_along_by_forecast_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Calculate Ratio of Innovation SD to Marginal SD
#' for a Stationary AR Process
#'
#' Uses the same calculation as TMB's 'ARk' density:
#' with autocorrelations rho_1, ..., rho_K,
#' ratio = sqrt(1 - sum_k phi_k rho_k).
#' With K = 1, ratio = sqrt(1 - phi^2).
#'
#' @param coef Matrix of AR coefficients,
#' one row per lag, one column per draw
#'
#' @returns A numeric vector, one element per draw
#'
#' @noRd
make_ar_ratio_sd_innov <- function(coef) {
  n_coef <- nrow(coef)
  ans <- apply(coef, 2L, function(phi) {
    rho <- stats::ARMAacf(ar = phi, lag.max = n_coef)[-1L]
    sqrt(1 - sum(phi * rho))
  })
  as.double(ans)
}


## HAS_TESTS
#' Forecast SVD Coefficients that Follow an AR Process
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns An rvec
#'
#' @noRd
forecast_ar_svd <- function(prior,
                            dimnames_term,
                            dimnames_forecast,
                            var_time,
                            var_age,
                            var_sexgender,
                            components,
                            labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree(prior = prior,
                                                         dimnames_term = dimnames_term,
                                                         var_time = var_time,
                                                         var_age = var_age,
                                                         var_sexgender = var_sexgender)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree(prior = prior,
                                                              dimnames_term = dimnames_forecast,
                                                              var_time = var_time,
                                                              var_age = var_age,
                                                              var_sexgender = var_sexgender)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  forecast_ar(ar_est = svd,
              coef = coef,
              sd = sd,
              matrix_along_by_est = matrix_along_by_est,
              matrix_along_by_forecast = matrix_along_by_forecast)
}


## HAS_TESTS
#' Forecast Time-Varying Effects in 'components'
#'
#' @param mod Object of class 'bage_mod'
#' @param components_est Tibble with results
#' of call to 'components'.
#' @param data_forecast Data for future periods.
#' A data frame.
#' @param labels_forecast Vector
#' with labels for future time periods.
#' @param has_newdata Whether user supplied
#' data for future periods
#' @param is_forecast_obs Whether the forecast
#' includes future observed values for the
#' outcome variable
#'
#' @returns A tibble
#'
#' @noRd
forecast_components <- function(mod,
                                components_est,
                                data_forecast,
                                labels_forecast,
                                has_newdata,
                                is_forecast_obs) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  datamod <- mod[["datamod"]]
  n_draw <- n_draw(mod)
  is_time_varying <- vapply(dimnames_terms,
                            function(x) var_time %in% names(x), TRUE)
  has_datamod_param <- has_datamod_param(mod)
  ans <- .mapply(forecast_term,
                 dots = list(prior = priors[is_time_varying],
                             dimnames_term = dimnames_terms[is_time_varying]),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender,
                                 components = components_est,
                                 labels_forecast = labels_forecast))
  if (has_datamod_param) {
    val <- tryCatch(
      forecast_datamod_param(datamod = datamod,
                             data_forecast = data_forecast,
                             n_draw = n_draw,
                             has_newdata = has_newdata),
      error = function(e) e
    )
    if (inherits(val, "error")) {
      if (is_forecast_obs)
        stop(val)
    }
    else
      ans <- c(ans, list(val))
  }
  ans <- vctrs::vec_rbind(!!!ans)
  ans <- sort_components(ans, mod = mod)
  ans
}

## HAS_TESTS
#' Forecast a Damped Random Walk Process
#'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation (or scale, if `df` is
#' finite). An rvec of length 1.
#' @param coef Damping coefficients. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw <- function(rw_est,
                         sd,
                         coef,
                         matrix_along_by_est,
                         matrix_along_by_forecast,
                         df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  n_draw <- rvec::n_draw(rw_est)
  ans <- rvec::new_rvec_dbl(length = n_along_forecast * n_by, n_draw = n_draw)
  tmp <- rvec::new_rvec_dbl(length = n_along_forecast + 1L, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i_est <- matrix_along_by_est[n_along_est, i_by] + 1L ## matrix uses 0-based index
    tmp[[1L]] <- rw_est[i_est]
    for (j in seq_len(n_along_forecast)) {
      tmp[[j + 1L]] <- coef * tmp[[j]] + draw_innov_rvec(n = 1L, sd = sd, df = df)
    }
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-1L]
  }
  ans
}


## HAS_TESTS
#' Forecast a Damped Random Walk in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored effect is the
#' full constrained series. Forecasting continues the
#' free damped random walks and maps each future step
#' back with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation or scale. An rvec of length 1.
#' @param coef Damping coefficients. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw_con_by <- function(prior,
                                rw_est,
                                sd,
                                coef,
                                matrix_along_by_est,
                                matrix_along_by_forecast,
                                dimnames_term,
                                var_time,
                                var_age,
                                df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_last <- matrix_along_by_est[n_along_est, ] + 1L
  beta_last <- rw_est[i_last]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  alpha_last <- t(Z) %*% beta_last
  n_free <- ncol(Z)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  i_last_free <- matrix_along_by_est_free[n_along_est, ] + 1L
  rw_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
  rw_est_free[i_last_free] <- alpha_last
  alpha_forecast <- forecast_drw(rw_est = rw_est_free,
                                 sd = sd,
                                 coef = coef,
                                 matrix_along_by_est = matrix_along_by_est_free,
                                 matrix_along_by_forecast = matrix_along_by_forecast_free,
                                 df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Forecast SVD Cofficients that Follow a Damped Random Walk
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw_svd <- function(prior,
                             dimnames_term,
                             dimnames_forecast,
                             var_time,
                             var_age,
                             var_sexgender,
                             components,
                             labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  forecast_drw(rw_est = svd,
               sd = sd,
               coef = coef,
               matrix_along_by_est = matrix_along_by_est,
               matrix_along_by_forecast = matrix_along_by_forecast,
               df = df_innov(prior))
}


## HAS_TESTS
#' Forecast a Damped Second-Order Random Walk Process
#'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation (or scale, if `df` is
#' finite). An rvec of length 1.
#' @param coef Damping coefficients. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw2 <- function(rw_est,
                          sd,
                          coef,
                          matrix_along_by_est,
                          matrix_along_by_forecast,
                          df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  n_draw <- rvec::n_draw(rw_est)
  ans <- rvec::new_rvec_dbl(length = n_along_forecast * n_by, n_draw = n_draw)
  tmp <- rvec::new_rvec_dbl(length = n_along_forecast + 2L, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    s_est <- c(n_along_est - 1L, n_along_est)
    i_est <- matrix_along_by_est[s_est, i_by] + 1L ## matrix uses 0-based index
    tmp[1:2] <- rw_est[i_est]
    for (j in seq_len(n_along_forecast)) {
      tmp[[j + 2L]] <- tmp[[j + 1L]] + coef * (tmp[[j + 1L]] - tmp[[j]]) +
        draw_innov_rvec(n = 1L, sd = sd, df = df)
    }
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-(1:2)]
  }
  ans
}


## HAS_TESTS
#' Forecast a Damped Second-Order Random Walk in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored effect is the
#' full constrained series. Forecasting continues the
#' free damped second-order random walks and maps each
#' future step back with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation or scale. An rvec of length 1.
#' @param coef Damping coefficients. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw2_con_by <- function(prior,
                                 rw_est,
                                 sd,
                                 coef,
                                 matrix_along_by_est,
                                 matrix_along_by_forecast,
                                 dimnames_term,
                                 var_time,
                                 var_age,
                                 df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_last <- matrix_along_by_est[n_along_est, ] + 1L
  i_second_last <- matrix_along_by_est[n_along_est - 1L, ] + 1L
  beta_last <- rw_est[i_last]
  beta_second_last <- rw_est[i_second_last]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  alpha_last <- t(Z) %*% beta_last
  alpha_second_last <- t(Z) %*% beta_second_last
  n_free <- ncol(Z)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  i_last_free <- matrix_along_by_est_free[n_along_est, ] + 1L
  i_second_last_free <- matrix_along_by_est_free[n_along_est - 1L, ] + 1L
  rw_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
  rw_est_free[i_second_last_free] <- alpha_second_last
  rw_est_free[i_last_free] <- alpha_last
  alpha_forecast <- forecast_drw2(rw_est = rw_est_free,
                                  sd = sd,
                                  coef = coef,
                                  matrix_along_by_est = matrix_along_by_est_free,
                                  matrix_along_by_forecast = matrix_along_by_forecast_free,
                                  df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Forecast SVD Cofficients that Follow a Damped Second-Order Random Walk
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns An rvec
#'
#' @noRd
forecast_drw2_svd <- function(prior,
                              dimnames_term,
                              dimnames_forecast,
                              var_time,
                              var_age,
                              var_sexgender,
                              components,
                              labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  forecast_drw2(rw_est = svd,
                sd = sd,
                coef = coef,
                matrix_along_by_est = matrix_along_by_est,
                matrix_along_by_forecast = matrix_along_by_forecast,
                df = df_innov(prior))
}


## HAS_TESTS
#' Forecast Line or Lines
#'
#' @param slope Slope of line(s). An rvec.
#' @param sd Standard devation of errors. An rvec.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_lin <- function(slope,
                         sd,
                         matrix_along_by_est,
                         matrix_along_by_forecast) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  s <- seq.int(from = n_along_est + 1L, length.out = n_along_forecast)
  ans <- rvec::new_rvec_dbl(length = n_along_forecast * n_by, n_draw = rvec::n_draw(sd))
  intercept <- -0.5 * (n_along_est + 1) * slope
  for (i_by in seq_len(n_by)) {
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- rvec::rnorm_rvec(n = n_along_forecast,
                                   mean = intercept[i_by] + s * slope[i_by],
                                   sd = sd)
  }
  ans
}


## HAS_TESTS
#' Forecast Line or Lines for SVD-Based Prior
#'
#' @param slope Slope of line(s). An rvec.
#' @param sd Standard devation of errors. An rvec.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_lin_svd <- function(prior,
                             dimnames_term,
                             dimnames_forecast,
                             var_time,
                             var_age,
                             var_sexgender,
                             components,
                             labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  slope <- get_from_comp_slope(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  forecast_lin(slope = slope,
               sd = sd,
               matrix_along_by_est = matrix_along_by_est,
               matrix_along_by_forecast = matrix_along_by_forecast)
}


## HAS_TESTS
#' Forecast Trend Component of Line or Lines
#'
#' @param slope Slope of line(s). An rvec.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_lin_trend <- function(slope,
                               matrix_along_by_est,
                               matrix_along_by_forecast) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  s <- seq.int(from = n_along_est + 1L, length.out = n_along_forecast)
  intercept <- -0.5 * (n_along_est + 1) * slope
  ans <- rep(intercept[[1L]], times = n_along_forecast * n_by)
  for (i_by in seq_len(n_by)) {
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- intercept[i_by] + s * slope[i_by]
  }
  ans
}


## HAS_TESTS
#' Forecast Trend Component of Line or Lines, for SVD-Based Prior
#'
#' @param slope Slope of line(s). An rvec.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_lin_trend_svd <- function(prior,
                                   dimnames_term,
                                   dimnames_forecast,
                                   var_time,
                                   var_age,
                                   var_sexgender,
                                   components,
                                   labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  slope <- get_from_comp_slope(components = components, term = term)
  forecast_lin_trend(slope = slope,
                     matrix_along_by_est = matrix_along_by_est,
                     matrix_along_by_forecast = matrix_along_by_forecast)
}


## HAS_TESTS
#' Generate Innovations for a Random Walk, as an rvec
#'
#' Equivalent of `draw_innov()` for forecasting,
#' where `sd` is an rvec. With `df = Inf`, the draws
#' are identical to `rvec::rnorm_rvec(n = n, sd = sd)`.
#'
#' @param n Number of draws
#' @param sd Scale of innovations. An rvec of length 1.
#' @param df Degrees of freedom. A positive number,
#' possibly `Inf`. Typically from `df_innov()`.
#'
#' @returns An rvec of length `n`.
#'
#' @noRd
draw_innov_rvec <- function(n, sd, df) {
  if (is.infinite(df))
    rvec::rnorm_rvec(n = n, sd = sd)
  else
    sd * rvec::rt_rvec(n = n, df = df, n_draw = rvec::n_draw(sd))
}


## HAS_TESTS
#' Forecast a Random Walk
#'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation (or scale, if `df` is
#' finite) for RW model. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw <- function(rw_est,
                        sd,
                        matrix_along_by_est,
                        matrix_along_by_forecast,
                        df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  ans <- rep(rw_est[[1L]], times = n_along_forecast * n_by)
  tmp <- rep(rw_est[[1L]], times = n_along_forecast + 1L)
  for (i_by in seq_len(n_by)) {
    i_last <- matrix_along_by_est[n_along_est, i_by] + 1L
    tmp[[1L]] <- rw_est[[i_last]]
    for (j in seq_len(n_along_forecast))
      tmp[[j + 1L]] <- tmp[[j]] + draw_innov_rvec(n = 1L, sd = sd, df = df)
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-1L]
  }
  ans
}


## HAS_TESTS
#' Forecast a Random Walk in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored effect is the
#' full constrained series. Forecasting continues the
#' free random walks and maps each future step back
#' with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'
#' @param rw_est Historical estimates. An rvec.
#' @param sd Standard deviation or scale. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw_con_by <- function(prior,
                               rw_est,
                               sd,
                               matrix_along_by_est,
                               matrix_along_by_forecast,
                               dimnames_term,
                               var_time,
                               var_age,
                               df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_last <- matrix_along_by_est[n_along_est, ] + 1L
  beta_last <- rw_est[i_last]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  alpha_last <- t(Z) %*% beta_last
  n_free <- ncol(Z)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  i_last_free <- matrix_along_by_est_free[n_along_est, ] + 1L
  rw_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
  rw_est_free[i_last_free] <- alpha_last
  alpha_forecast <- forecast_rw(rw_est = rw_est_free,
                                sd = sd,
                                matrix_along_by_est = matrix_along_by_est_free,
                                matrix_along_by_forecast = matrix_along_by_forecast_free,
                                df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Forecast SVD Cofficients that Follow a Random Walk
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw_svd <- function(prior,
                            dimnames_term,
                            dimnames_forecast,
                            var_time,
                            var_age,
                            var_sexgender,
                            components,
                            labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  forecast_rw(rw_est = svd,
              sd = sd,
              matrix_along_by_est = matrix_along_by_est,
              matrix_along_by_forecast = matrix_along_by_forecast,
              df = df_innov(prior))
}


## HAS_TESTS
#' Forecast a Second Order Random Walk
#'
#' @param rw2_est Historical estimates. An rvec.
#' @param sd Standard deviation (or scale, if `df` is
#' finite) for RW2 model. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw2 <- function(rw2_est,
                         sd,
                         matrix_along_by_est,
                         matrix_along_by_forecast,
                         df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)  
  ans <- rep(rw2_est[[1L]], times = n_along_forecast * n_by)
  tmp <- rep(rw2_est[[1L]], times = n_along_forecast + 2L)
  for (i_by in seq_len(n_by)) {
    i_last <- matrix_along_by_est[n_along_est, i_by] + 1L
    i_second_last <- matrix_along_by_est[n_along_est - 1L, i_by] + 1L
    tmp[[2L]] <- rw2_est[[i_last]]
    tmp[[1L]] <- rw2_est[[i_second_last]]
    for (j in seq_len(n_along_forecast))
      tmp[[j + 2L]] <- 2 * tmp[[j + 1L]] - tmp[[j]] +
        draw_innov_rvec(n = 1L, sd = sd, df = df)
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-(1:2)]
  }
  ans
}


## HAS_TESTS
#' Forecast a Second-Order Random Walk in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored effect is the
#' full constrained series. Forecasting continues the
#' free second-order random walks and maps each future
#' step back with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'
#' @param rw2_est Historical estimates. An rvec.
#' @param sd Standard deviation or scale. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#' @param df Degrees of freedom for innovations.
#' `Inf` for normal innovations.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw2_con_by <- function(prior,
                                rw2_est,
                                sd,
                                matrix_along_by_est,
                                matrix_along_by_forecast,
                                dimnames_term,
                                var_time,
                                var_age,
                                df) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_last <- matrix_along_by_est[n_along_est, ] + 1L
  i_second_last <- matrix_along_by_est[n_along_est - 1L, ] + 1L
  beta_last <- rw2_est[i_last]
  beta_second_last <- rw2_est[i_second_last]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  alpha_last <- t(Z) %*% beta_last
  alpha_second_last <- t(Z) %*% beta_second_last
  n_free <- ncol(Z)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  i_last_free <- matrix_along_by_est_free[n_along_est, ] + 1L
  i_second_last_free <- matrix_along_by_est_free[n_along_est - 1L, ] + 1L
  rw2_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
  rw2_est_free[i_second_last_free] <- alpha_second_last
  rw2_est_free[i_last_free] <- alpha_last
  alpha_forecast <- forecast_rw2(rw2_est = rw2_est_free,
                                 sd = sd,
                                 matrix_along_by_est = matrix_along_by_est_free,
                                 matrix_along_by_forecast = matrix_along_by_forecast_free,
                                 df = df)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
forecast_rw2_ar <- function(prior,
                            dimnames_term,
                            var_time,
                            var_age,
                            components,
                            labels_forecast) {
  con <- prior[["specific"]][["con"]]
  term <- dimnames_to_nm(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  levels_forecast <- dimnames_to_levels(dimnames_forecast)
  matrix_est <- make_matrix_along_by_effect(prior = prior,
                                            dimnames_term = dimnames_term,
                                            var_time = var_time,
                                            var_age = var_age)
  matrix_forecast <- make_matrix_along_by_effect(prior = prior,
                                                 dimnames_term = dimnames_forecast,
                                                 var_time = var_time,
                                                 var_age = var_age)
  rw2_est <- get_from_comp_trend(components = components, term = term)
  ar_est <- get_from_comp_error(components = components, term = term)
  sd_rw <- get_from_comp_sd_rw(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd_ar <- get_from_comp_sd_ar(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    .fitted_rw <- forecast_rw2_con_by(prior = prior,
                                      rw2_est = rw2_est,
                                      sd = sd_rw,
                                      matrix_along_by_est = matrix_est,
                                      matrix_along_by_forecast = matrix_forecast,
                                      dimnames_term = dimnames_forecast,
                                      var_time = var_time,
                                      var_age = var_age,
                                      df = df)
    .fitted_ar <- forecast_ar_con_by(prior = prior,
                                     ar_est = ar_est,
                                     coef = coef,
                                     sd = sd_ar,
                                     matrix_along_by_est = matrix_est,
                                     matrix_along_by_forecast = matrix_forecast,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age)
  }
  else {
    .fitted_rw <- forecast_rw2(rw2_est = rw2_est,
                               sd = sd_rw,
                               matrix_along_by_est = matrix_est,
                               matrix_along_by_forecast = matrix_forecast,
                               df = df)
    .fitted_ar <- forecast_ar(ar_est = ar_est,
                              coef = coef,
                              sd = sd_ar,
                              matrix_along_by_est = matrix_est,
                              matrix_along_by_forecast = matrix_forecast)
  }
  .fitted_effect <- .fitted_rw + .fitted_ar
  n_level <- length(.fitted_effect)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "error"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = vctrs::vec_c(.fitted_effect, .fitted_rw, .fitted_ar))
}


## HAS_TESTS
#' Forecast SVD Cofficients that Follow a Random Walk
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns An rvec
#'
#' @noRd
forecast_rw2_svd <- function(prior,
                             dimnames_term,
                             dimnames_forecast,
                             var_time,
                             var_age,
                             var_sexgender,
                             components,
                             labels_forecast) {
  matrix_along_by_est <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                               dimnames_term = dimnames_term,
                                                               var_time = var_time,
                                                               var_age = var_age,
                                                               var_sexgender = var_sexgender,
                                                               append_zero = FALSE)
  matrix_along_by_forecast <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                                    dimnames_term = dimnames_forecast,
                                                                    var_time = var_time,
                                                                    var_age = var_age,
                                                                    var_sexgender = var_sexgender,
                                                                    append_zero = FALSE)
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  forecast_rw2(rw2_est = svd,
               sd = sd,
               matrix_along_by_est = matrix_along_by_est,
               matrix_along_by_forecast = matrix_along_by_forecast,
               df = df_innov(prior))
}


## HAS_TESTS
#' Forecast Fixed Seasonal Effects
#'
#' Use first 'n_seas' entries from historical
#' estimates, within each combination of 'by' variables
#'
#' @param n_seas Number of seasons.
#' @param seas_est Historical estimates. An rvec.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_seasfix <- function(n_seas,
                             seas_est,
                             matrix_along_by_est,
                             matrix_along_by_forecast) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  ans <- rep(seas_est[[1L]], times = n_along_forecast * n_by)
  tmp <- rep(seas_est[[1L]], times = n_along_forecast + n_seas)
  s_head <- seq_len(n_seas)
  s_tail <- seq.int(to = n_along_est, length.out = n_seas)
  for (i_by in seq_len(n_by)) {
    i_tail <- matrix_along_by_est[s_tail, i_by] + 1L
    tmp[s_head] <- seas_est[i_tail]
    for (j in seq_len(n_along_forecast))
      tmp[[j + n_seas]] <- tmp[[j]]
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-s_head]
  }
  ans
}


## HAS_TESTS
#' Forecast Time-Varying Seasonal Effects
#'
#' Each season follows a random walk across years, except
#' that the last season of each year is minus the sum of the
#' other seasons in that year. Years are counted from the
#' start of the estimation period.
#'
#' @param n_seas Number of seasons.
#' @param seas_est Historical estimates. An rvec.
#' @param sd Standard deviation for seasonal effects. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping
#' along and by dimensions to position in estimates
#' @param matrix_along_by_forecast Matrix mapping
#' along and by dimensions to position in forecasts
#'
#' @returns An rvec
#'
#' @noRd
forecast_seasvary <- function(n_seas,
                              seas_est,
                              sd,
                              matrix_along_by_est,
                              matrix_along_by_forecast) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  n_by <- ncol(matrix_along_by_est)
  ans <- rep(seas_est[[1L]], times = n_along_forecast * n_by)
  tmp <- rep(seas_est[[1L]], times = n_along_forecast + n_seas)
  s_head <- seq_len(n_seas)
  s_tail <- seq.int(to = n_along_est, length.out = n_seas)
  for (i_by in seq_len(n_by)) {
    i_tail <- matrix_along_by_est[s_tail, i_by] + 1L
    tmp[s_head] <- seas_est[i_tail]
    for (j in seq_len(n_along_forecast)) {
      is_last_seas <- (n_along_est + j) %% n_seas == 0L
      if (is_last_seas)
        tmp[[j + n_seas]] <- -1 * sum(tmp[seq.int(from = j + 1L, length.out = n_seas - 1L)])
      else
        tmp[[j + n_seas]] <- rvec::rnorm_rvec(n = 1L, mean = tmp[[j]], sd = sd)
    }
    i_ans <- matrix_along_by_forecast[, i_by] + 1L
    ans[i_ans] <- tmp[-s_head]
  }
  ans
}


## HAS_TESTS
#' Forecast Fixed Seasonal Effects in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored season is the
#' full constrained series. Forecasting continues the
#' free seasonal series and maps each future step back
#' with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'.
#' @param n_seas Number of seasons.
#' @param seas_est Historical estimates. An rvec.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#'
#' @returns An rvec
#'
#' @noRd
forecast_seasfix_con_by <- function(prior,
                                    n_seas,
                                    seas_est,
                                    matrix_along_by_est,
                                    matrix_along_by_forecast,
                                    dimnames_term,
                                    var_time,
                                    var_age) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  s_tail <- seq.int(to = n_along_est, length.out = n_seas)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  seas_est_free <- rep(seas_est[[1L]], times = n_along_est * n_free)
  for (i_tail in s_tail) {
    i_beta <- matrix_along_by_est[i_tail, ] + 1L
    beta <- seas_est[i_beta]
    alpha <- t(Z) %*% beta
    i_alpha <- matrix_along_by_est_free[i_tail, ] + 1L
    seas_est_free[i_alpha] <- alpha
  }
  alpha_forecast <- forecast_seasfix(n_seas = n_seas,
                                     seas_est = seas_est_free,
                                     matrix_along_by_est = matrix_along_by_est_free,
                                     matrix_along_by_forecast = matrix_along_by_forecast_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Forecast Time-Varying Seasonal Effects in the Reduced Space
#'
#' Used when `con` is `"by"`. The stored season is the
#' full constrained series. Forecasting continues the
#' free seasonal series and maps each future step back
#' with the same basis used in estimation.
#'
#' @param prior Object of class 'bage_prior'.
#' @param n_seas Number of seasons.
#' @param seas_est Historical estimates. An rvec.
#' @param sd Standard deviation for seasonal effects. An rvec of length 1.
#' @param matrix_along_by_est Matrix mapping along and by
#' dimensions to position in estimates.
#' @param matrix_along_by_forecast Matrix mapping along and by
#' dimensions to position in forecasts.
#' @param dimnames_term Dimnames for the forecast term.
#' @param var_time Name of time variable, or NULL.
#' @param var_age Name of age variable, or NULL.
#'
#' @returns An rvec
#'
#' @noRd
forecast_seasvary_con_by <- function(prior,
                                     n_seas,
                                     seas_est,
                                     sd,
                                     matrix_along_by_est,
                                     matrix_along_by_forecast,
                                     dimnames_term,
                                     var_time,
                                     var_age) {
  n_along_est <- nrow(matrix_along_by_est)
  n_along_forecast <- nrow(matrix_along_by_forecast)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  dim_by <- dim[-i_along]
  Z <- make_matrix_unconstr_constr(dim_by)
  n_free <- ncol(Z)
  s_tail <- seq.int(to = n_along_est, length.out = n_seas)
  matrix_along_by_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                                     nrow = n_along_est,
                                     ncol = n_free)
  matrix_along_by_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                          nrow = n_along_forecast,
                                          ncol = n_free)
  seas_est_free <- rep(seas_est[[1L]], times = n_along_est * n_free)
  for (i_tail in s_tail) {
    i_beta <- matrix_along_by_est[i_tail, ] + 1L
    beta <- seas_est[i_beta]
    alpha <- t(Z) %*% beta
    i_alpha <- matrix_along_by_est_free[i_tail, ] + 1L
    seas_est_free[i_alpha] <- alpha
  }
  alpha_forecast <- forecast_seasvary(n_seas = n_seas,
                                      seas_est = seas_est_free,
                                      sd = sd,
                                      matrix_along_by_est = matrix_along_by_est_free,
                                      matrix_along_by_forecast = matrix_along_by_forecast_free)
  s <- seq_along(dim)
  dim_along_first <- dim[c(i_along, s[-i_along])]
  m_z <- make_matrix_unconstr_constr_along(dim_along_first)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                              dim_after = dim)
  m <- m_from %*% m_z
  m %*% alpha_forecast
}


## HAS_TESTS
#' Helper Function for 'forecast_term' Methods for
#' Damped Random Walk Priors
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns A tibble
#'
#' @noRd
forecast_term_drw <- function(prior,
                              dimnames_term,
                              var_time,
                              var_age,
                              var_sexgender,
                              components,
                              labels_forecast) {
  con <- prior[["specific"]][["con"]]
  term <- dimnames_to_nm(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  levels_forecast <- dimnames_to_levels(dimnames_forecast)
  matrix_along_by_est <- make_matrix_along_by_effect(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age)
  matrix_along_by_forecast <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_forecast,
                                                          var_time = var_time,
                                                          var_age = var_age)
  rw_est <- get_from_comp_effect(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_drw_con_by(prior = prior,
                                   rw_est = rw_est,
                                   sd = sd,
                                   coef = coef,
                                   matrix_along_by_est = matrix_along_by_est,
                                   matrix_along_by_forecast = matrix_along_by_forecast,
                                   dimnames_term = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   df = df)
  else
    .fitted <- forecast_drw(rw_est = rw_est,
                            coef = coef,
                            sd = sd,
                            matrix_along_by_est = matrix_along_by_est,
                            matrix_along_by_forecast = matrix_along_by_forecast,
                            df = df)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}

## HAS_TESTS
#' Helper Function for 'forecast_term' Methods for
#' Damped Second-Ordewr Random Walk Priors
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param components Tibble with with output
#' from function 'components'
#' @param labels_forecast Vector
#' with labels for future time periods.
#'
#' @returns A tibble
#'
#' @noRd
forecast_term_drw2 <- function(prior,
                               dimnames_term,
                               var_time,
                               var_age,
                               var_sexgender,
                               components,
                               labels_forecast) {
  con <- prior[["specific"]][["con"]]
  term <- dimnames_to_nm(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  levels_forecast <- dimnames_to_levels(dimnames_forecast)
  matrix_along_by_est <- make_matrix_along_by_effect(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age)
  matrix_along_by_forecast <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_forecast,
                                                          var_time = var_time,
                                                          var_age = var_age)
  rw_est <- get_from_comp_effect(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_drw2_con_by(prior = prior,
                                    rw_est = rw_est,
                                    sd = sd,
                                    coef = coef,
                                    matrix_along_by_est = matrix_along_by_est,
                                    matrix_along_by_forecast = matrix_along_by_forecast,
                                    dimnames_term = dimnames_forecast,
                                    var_time = var_time,
                                    var_age = var_age,
                                    df = df)
  else
    .fitted <- forecast_drw2(rw_est = rw_est,
                             coef = coef,
                             sd = sd,
                             matrix_along_by_est = matrix_along_by_est,
                             matrix_along_by_forecast = matrix_along_by_forecast,
                             df = df)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}


## HAS_TESTS
#' Create Extra Rows for 'data' that Hold Values for
#' Predictor Variables Used in Forecast
#'
#' Where possible preserve existing class
#' of time variable in combined data.
#'
#' @param mod Object of class 'bage_mod'
#' @param labels_forecast Vector
#' with labels for future time periods
#'
#' @returns A tibble.
#'
#' @noRd
make_data_forecast_labels <- function(mod, labels_forecast) {
  formula <- mod[["formula"]]
  data <- mod[["data"]]
  var_time <- mod[["var_time"]]
  vars <- all.vars(formula[-2L])
  time_est <- data[[var_time]]
  if (!(is.numeric(labels_forecast) || is.character(labels_forecast)
        || is.factor(labels_forecast)
        || inherits(labels_forecast, c("Date", "POSIXt")))
      || !is.null(dim(labels_forecast)))
    abort_msg("{.arg labels} must be a numeric, character, factor, Date, or date-time vector.",
              call = user_frame())
  if (length(labels_forecast) == 0L)
    abort_msg("{.arg labels} must contain at least one value.",
              call = user_frame())
  if (anyNA(labels_forecast))
    abort_msg("{.arg labels} must not contain missing values.",
              call = user_frame())
  if ((is.numeric(labels_forecast) || inherits(labels_forecast, c("Date", "POSIXt")))
      && any(!is.finite(as.numeric(labels_forecast))))
    abort_msg("{.arg labels} must not contain infinite values.",
              call = user_frame())
  if (is.factor(time_est)) {
    labels_forecast <- factor(labels_forecast)
  }
  else if (is.numeric(time_est) && is.character(labels_forecast)) {
    is_na_old <- is.na(labels_forecast)
    labels_forecast_tmp <- suppressWarnings(as.numeric(labels_forecast))
    is_na_new <- is.na(labels_forecast_tmp) & !is_na_old
    can_convert <- !any(is_na_new)
    if (can_convert) {
      if (any(!is.finite(labels_forecast_tmp)))
        abort_msg("{.arg labels} must not contain infinite values.",
                  call = user_frame())
      labels_forecast <- labels_forecast_tmp
      is_est_inc <- is.integer(time_est)
      can_lab_be_inc <- all(labels_forecast >= -.Machine[["integer.max"]]
                            & labels_forecast <= .Machine[["integer.max"]]
                            & labels_forecast == trunc(labels_forecast))
      convert_to_int <- is_est_inc && can_lab_be_inc
      if (convert_to_int) {
        labels_forecast <- as.integer(labels_forecast)
      }
    }
    else {
      time_est <- as.character(time_est)
    }
  }
  else if (is.numeric(labels_forecast) && is.character(time_est)) {
    labels_forecast <- as.character(labels_forecast)
  }
  if (vctrs::vec_duplicate_any(labels_forecast))
    abort_msg("{.arg labels} must not contain duplicated values.",
              call = user_frame())
  is_dup <- labels_forecast %in% time_est
  i_dup <- match(TRUE, is_dup, nomatch = 0L)
  if (i_dup > 0L)
    abort_msg(c("{.arg labels} has value already present in {.var {var_time}}.",
                i = "Value: {.val {labels_forecast[[i_dup]]}}."),
              call = user_frame())
  data[[var_time]] <- time_est
  if (length(vars) > 1L) {
    ans <- data[vars]
    ans <- ans[-match(var_time, names(ans))]
    ans <- unique(ans)
    n_forecast <- length(labels_forecast)
    n_data <- nrow(ans)
    ## Repeat the whole cell table once per label, matching the year blocks.
    ans <- vctrs::vec_rep(ans, times = n_forecast)
    ans[[var_time]] <- rep(labels_forecast, each = n_data)
  }
  else {
    ans <- tibble::tibble(labels_forecast)
    names(ans) <- var_time
  }
  ans <- vctrs::vec_rbind(data, ans)
  i_original <- seq_len(nrow(data))
  ans <- ans[-i_original, , drop = FALSE]
  if (has_covariates(mod))
    ans <- make_data_forecast_labels_covariates(mod = mod,
                                                data_forecast = ans)
  ans
}


## HAS_TESTS
#' Warn If Forecast Labels Are Not the Periods that Follow the Data
#'
#' 'forecast()' treats the first label as one period after the
#' last period in the data, the second as two periods, and so on,
#' whatever the values of the labels. This function warns, without
#' changing anything, when the labels look inconsistent with that:
#'
#' - numeric time, where the data have equally spaced periods:
#'   labels are not 'last + step * (1:n)';
#' - Date or date-time time: labels are not increasing.
#'
#' Character and factor labels are not checked.
#' Temporary, until 'bage' depends on 'agetime' (issue #134), which
#' will generate and check future labels.
#'
#' @param labels Labels for future periods, in the order
#' used by the forecast
#' @param time_est Time variable from the data
#' @param var_time Name of the time variable
#' @param nm_arg Name of the argument that supplied the
#' labels: "labels" or "newdata"
#'
#' @returns TRUE, invisibly
#'
#' @noRd
warn_forecast_labels_not_next <- function(labels, time_est, var_time, nm_arg) {
  bullet_steps <- paste("{.fun forecast} treats the first label as one step after",
                        "the last period, the second label as two steps, and so on.")
  if (nm_arg == "labels") {
    str_labels <- "{.arg labels}"
    header_numeric <- "{.arg labels} are not the periods that follow the data."
    header_date <- "{.arg labels} are not in increasing order."
  }
  else {
    str_labels <- "Times in {.arg newdata}"
    header_numeric <- "Times in {.arg newdata} are not the periods that follow the data."
    header_date <- "Times in {.arg newdata} are not in increasing order."
  }
  if (is.numeric(time_est) && is.numeric(labels)) {
    periods <- sort(unique(time_est[!is.na(time_est)]))
    if (length(periods) < 2L)
      return(invisible(TRUE))
    steps <- diff(periods)
    step <- steps[[1L]]
    if (!isTRUE(all.equal(steps, rep(step, times = length(steps)))))
      return(invisible(TRUE))
    last <- periods[[length(periods)]]
    expected <- last + step * seq_along(labels)
    if (!isTRUE(all.equal(as.numeric(labels), as.numeric(expected)))) {
      msg <- c(header_numeric,
               "*" = "Periods in {.var {var_time}} end at {.val {last}}, with steps of {.val {step}}.",
               "*" = paste(str_labels, "are {.val {labels}}."),
               "*" = bullet_steps)
      if (nm_arg == "labels")
        msg <- c(msg, i = "Supply {.arg labels} {.val {expected}}?")
      warn_msg(msg,
               call = user_frame())
    }
  }
  else if (inherits(labels, c("Date", "POSIXt"))) {
    if (is.unsorted(labels, strictly = TRUE))
      warn_msg(c(header_date,
                 "*" = paste(str_labels, "are {.val {as.character(labels)}}."),
                 "*" = bullet_steps),
               call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Column-Bind Covariate Values to 'data_forecast' Made From Labels
#'
#' Used with 'make_data_forecast_labels()'
#'
#' @param mod Object of class 'bage_mod'
#' @param data_forecast Data for forecast, without covariates
#' (ie classifying variables only)
#'
#' @returns A tibble.
#'
#' @noRd
make_data_forecast_labels_covariates <- function(mod, data_forecast) {
  data <- mod[["data"]]
  formula <- mod[["formula"]]
  formula_covariates <- mod[["formula_covariates"]]
  var_time <- mod[["var_time"]]
  vars <- all.vars(formula[-2L])
  vars_covariates <- all.vars(formula_covariates)
  if (identical(length(vars), 1L))
    abort_msg(c("Unable to derive covariate values for forecasted periods.",
                i = paste("Can't predict values for covariates when only",
                          "variable is time variable ({.var {var_time}}).")),
              call = user_frame())
  vars_no_time <- setdiff(vars, var_time)
  map_vars_cov <- vctrs::vec_split(data[vars_covariates], data[vars_no_time])
  map_vars_cov[["val"]] <- lapply(map_vars_cov[["val"]], unique)
  nrow <- vapply(map_vars_cov[["val"]], nrow, 1L)
  i_gt_1 <- match(TRUE, nrow > 1L, nomatch = 0L)
  if (i_gt_1 > 0L) {
    abort_msg(c("Unable to derive covariate values for forecasted periods.",
                i = paste("Can't predict values for covariates",
                          "based only on {.var {vars_no_time}}.")),
              call = user_frame())
  }
  key_data <- paste_key(data_forecast[vars_no_time])
  key_covariates <- paste_key(map_vars_cov[["key"]])
  i_data <- match(key_data, key_covariates)
  covariates <- map_vars_cov[["val"]][i_data]
  covariates <- vctrs::vec_rbind(!!!covariates)
  ans <- tibble::tibble(data_forecast)
  for (nm in names(covariates))
    ans[[nm]] <- covariates[[nm]]
  ans
}
  

## HAS_TESTS
#' Check that a Categorical Covariate in 'newdata'
#' Only Uses Categories Found in 'data'
#'
#' Numeric covariates can take any value, and
#' missing values are allowed (they give NA forecasts).
#'
#' @param var_data Covariate from 'data'
#' @param var_newdata Covariate from 'newdata'
#' @param nm Name of covariate
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_newdata_covariate_categories <- function(var_data, var_newdata, nm) {
  if (is.numeric(var_data))
    return(invisible(TRUE))
  vals_newdata <- unique(var_newdata[!is.na(var_newdata)])
  is_in_data <- as.character(vals_newdata) %in% as.character(unique(var_data))
  i_not_in_data <- match(FALSE, is_in_data, nomatch = 0L)
  if (i_not_in_data > 0L) {
    val <- as.character(vals_newdata[[i_not_in_data]])
    abort_msg(c("Covariate {.var {nm}} in {.arg newdata} has a category not found in {.arg data}.",
                "*" = "Category: {.val {val}}.",
                "*" = "Forecasts can only use categories that appear in {.arg data}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Construct 'data_forecast' from 'newdata' Argument to 'forecast'
#'
#' Checks for overlap with historical data.
#'
#' @param mod Object of class 'bage_mod'
#' @param newdata Data frame with data for the forecast period
#'
#' @returns A character vector
#'
#' @noRd
make_data_forecast_newdata <- function(mod, newdata) {
  check_is_dataframe(x = newdata, nm_x = "newdata")
  formula <- mod[["formula"]]
  data <- mod[["data"]]
  var_time <- mod[["var_time"]]
  nms_model <- all.vars(formula[-2L])
  nms_covariates <- character()
  if (has_covariates(mod)) {
    formula_covariates <- mod[["formula_covariates"]]
    nms_covariates <- setdiff(all.vars(formula_covariates), nms_model)
    nms_model <- c(nms_model, nms_covariates)
  }
  nms_newdata <- names(newdata)
  not_in_newdata <- !(nms_model %in% nms_newdata)
  n_not_in_newdata <- sum(not_in_newdata)
  if (n_not_in_newdata > 0L)
    abort_msg(paste("Variable{?s} in model but not in {.arg newdata}:",
                    "{.val {nms_model[not_in_newdata]}}."),
              call = user_frame())
  nms_model_nontime <- setdiff(nms_model, c(var_time, nms_covariates))
  for (nm in nms_covariates)
    check_newdata_covariate_categories(var_data = data[[nm]],
                                       var_newdata = newdata[[nm]],
                                       nm = nm)
  for (nm in nms_model_nontime) {
    var_data <- data[[nm]]
    var_newdata <- newdata[[nm]]
    levels_data <- unique(var_data)
    levels_newdata <- unique(var_newdata)
    is_in_data <- levels_newdata %in% levels_data
    i_not_in_data <- match(FALSE, is_in_data, nomatch = 0L)
    if (i_not_in_data > 0L) {
      val_not_in_data <- levels_newdata[[i_not_in_data]]
      abort_msg(c("{.arg newdata} contains value not found in {.arg data}.",
                  i = paste("Value not found: {.val {val_not_in_data}}",
                            "in variable {.var {nm}}.")),
                call = user_frame())                          
    }
  }
  labels_new <- unique(newdata[[var_time]])
  labels_est <- unique(data[[var_time]])
  i_dup <- match(labels_new, labels_est, nomatch = 0L)
  n_dup <- sum(i_dup > 0L)
  if (n_dup > 0L) {
    duplicates <- labels_est[i_dup]
    if (inherits(duplicates, "Date"))
      duplicates <- format(duplicates, "%Y-%m-%d")
    abort_msg(c("Times in {.arg newdata} and {.arg data} overlap.",
                i = "Times in {.arg newdata}: {.val {labels_new}}.",
                i = "Times in {.arg data}: {.val {labels_est}}.",
                i = "Overlap: {.val {duplicates}}."),
              call = user_frame())
  }
  ans <- vctrs::vec_rbind(data, newdata)
  i_original <- seq_len(nrow(data))
  ans <- ans[-i_original, , drop = FALSE]
  ans
}


## HAS_TESTS
#' Convert Dimnames for Estimates into Dimnames for Forecasts
#'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param labels_forecast Vector
#' with labels for future time periods.
#' @param time_only If TRUE, only keep terms
#' that involve time
#'
#' @returns Modified version of 'dimnames_terms'
#'
#' @noRd
make_dimnames_terms_forecast <- function(dimnames_terms,
                                         var_time,
                                         labels_forecast,
                                         time_only) {
  labels_forecast <- as.character(labels_forecast)
  for (i in seq_along(dimnames_terms)) {
    dimnames_term <- dimnames_terms[[i]]
    nm_split <- dimnames_to_nm_split(dimnames_term)
    has_time <- var_time %in% nm_split
    if (has_time)
      dimnames_terms[[i]][[var_time]] <- labels_forecast
    else {
      if (time_only)
        dimnames_terms[i] <- list(NULL)
    }
  }
  is_null <- vapply(dimnames_terms, is.null, FALSE)
  dimnames_terms <- dimnames_terms[!is_null]
  dimnames_terms
}
    

## HAS_TESTS
#' Make Mapping Between 'level' Value from Final Year of Estimates
#' and 'level' Value from Forecasts - On Original Scale
#'
#' Helper function for 'align_forecast'
#'
#' @param mod Objec of class 'bage_mod'
#' @param labels_forecast Vector
#'
#' @returns Tibble
#'
#' @noRd
make_mapping_final_time_effect <- function(mod, labels_forecast) {
  var_time <- mod[["var_time"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  ans <- vector(mode = "list", length = length(dimnames_terms))
  final_time <- utils::tail(dimnames_terms[[var_time]][[var_time]], n = 1L)
  final_time <- as.character(final_time)
  for (i_term in seq_along(dimnames_terms)) {
    dimnames_term <- dimnames_terms[[i_term]]
    nm_split <- dimnames_to_nm_split(dimnames_term)
    has_time <- var_time %in% nm_split
    if (has_time) {
      dimnames_term[[var_time]] <- as.character(labels_forecast)
      level <- vctrs::vec_expand_grid(!!!dimnames_term)
      level_final <- replace(level, var_time, final_time)
      level <- paste_key(level)
      level_final <- paste_key(level_final)
      val <- tibble::tibble(level = level,
                            level_final = level_final)
      ans[[i_term]] <- val
    }
  }
  vctrs::vec_rbind(!!!ans)
}


## HAS_TESTS
#' Make Mapping Between 'level' Value from Final Year of Estimates
#' and 'level' Value from Forecasts - On SVD Scale
#'
#' Helper function for 'align_forecast'
#'
#' @param mod Objec of class 'bage_mod'
#' @param labels_forecast Vector
#'
#' @returns Tibble
#'
#' @noRd
make_mapping_final_time_svd <- function(mod, labels_forecast) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- vector(mode = "list", length = length(dimnames_terms))
  final_time <- utils::tail(dimnames_terms[[var_time]][[var_time]], n = 1L)
  final_time <- as.character(final_time)
  for (i_term in seq_along(dimnames_terms)) {
    dimnames_term <- dimnames_terms[[i_term]]
    prior <- priors[[i_term]]
    nm_split <- dimnames_to_nm_split(dimnames_term)
    has_time <- var_time %in% nm_split
    is_svd <- is_svd(prior)
    if (has_time && is_svd) {
      dimnames_term[[var_time]] <- as.character(labels_forecast)
      labels_svd <- get_labels_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_sexgender = var_sexgender)
      non_agesex <- setdiff(nm_split, c(var_age, var_sexgender))
      dimnames_nonagesex <- dimnames_term[non_agesex]
      dimnames_svd <- c(list(.svd = labels_svd), dimnames_nonagesex)
      level <- vctrs::vec_expand_grid(!!!dimnames_svd)
      level_final <- replace(level, var_time, final_time)
      level <- paste_key(level)
      level_final <- paste_key(level_final)
      val <- tibble::tibble(level = level,
                            level_final = level_final)
      ans[[i_term]] <- val
    }
  }
  vctrs::vec_rbind(!!!ans)
}



## HAS_TESTS
#' Extract the 'term' and 'level' Values for the Last Period
#' of 'components' - on Original Scale
#'
#' Helper function for 'align_forecast'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A tibble
#'
#' @noRd
make_term_level_final_time_effect <- function(mod) {
  var_time <- mod[["var_time"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  ans <- vector(mode = "list", length = length(dimnames_terms))
  for (i_term in seq_along(ans)) {
    dimnames_term <- dimnames_terms[[i_term]]
    nm_split <- dimnames_to_nm_split(dimnames_term)
    nm <- dimnames_to_nm(dimnames_term)
    has_time <- var_time %in% nm_split
    if (has_time) {
      dimnames_term[[var_time]] <- utils::tail(dimnames_term[[var_time]], 1L)
      level <- vctrs::vec_expand_grid(!!!dimnames_term)
      level <- paste_key(level)
      val <- tibble::tibble(term = nm,
                            level = level)
      ans[[i_term]] <- val
    }
  }
  vctrs::vec_rbind(!!!ans)
}

## HAS_TESTS
#' Extract the 'term' and 'level' Values for the Last Period
#' of 'components' - On SVD Scale
#'
#' Helper function for 'align_forecast'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A tibble
#'
#' @noRd
make_term_level_final_time_svd <- function(mod) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- vector(mode = "list", length = length(dimnames_terms))
  for (i_term in seq_along(ans)) {
    prior <- priors[[i_term]]
    dimnames_term <- dimnames_terms[[i_term]]
    nm_split <- dimnames_to_nm_split(dimnames_term)
    nm <- dimnames_to_nm(dimnames_term)
    has_time <- var_time %in% nm_split
    is_svd <- is_svd(prior)
    if (has_time && is_svd) {
      dimnames_term[[var_time]] <- utils::tail(dimnames_term[[var_time]], 1L)
      labels_svd <- get_labels_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_sexgender = var_sexgender)
      non_agesex <- setdiff(nm_split, c(var_age, var_sexgender))
      dimnames_nonagesex <- dimnames_term[non_agesex]
      dimnames_svd <- c(list(.svd = labels_svd), dimnames_nonagesex)
      level <- vctrs::vec_expand_grid(!!!dimnames_svd)
      level <- paste_key(level)
      val <- tibble::tibble(term = nm,
                            level = level)
      ans[[i_term]] <- val
    }
  }
  vctrs::vec_rbind(!!!ans)
}

