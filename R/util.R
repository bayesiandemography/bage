
## HAS_TESTS
#' Convert AR Coefficients to Partial Autocorrelations
#'
#' Inverse of 'pacf_to_ar()'. Uses the reverse
#' Durbin-Levinson ("step-down") recursion:
#' r_K = phi^(K)_K, and for k = K, ..., 2,
#' phi^(k-1)_j = (phi^(k)_j + r_k phi^(k)_(k-j)) / (1 - r_k^2),
#' r_(k-1) = phi^(k-1)_(k-1).
#' Assumes the coefficients are stationary,
#' so that every |r_k| < 1.
#'
#' @param coef Matrix of AR coefficients,
#' one row per lag, one column per draw
#'
#' @returns A matrix with the same dimensions
#' and dimnames as 'coef'
#'
#' @noRd
ar_to_pacf <- function(coef) {
  n_coef <- nrow(coef)
  ans <- coef
  phi <- coef
  for (k in rev(seq_len(n_coef))) {
    r_k <- phi[k, ]
    ans[k, ] <- r_k
    if (k > 1L) {
      prev <- phi[seq_len(k - 1L), , drop = FALSE]
      prev_rev <- phi[(k - 1L):1L, , drop = FALSE]
      phi <- (prev + rep(r_k, each = k - 1L) * prev_rev) /
        rep(1 - r_k^2, each = k - 1L)
    }
  }
  ans
}


#' Coerce Symmetric Matrix to Class Suitable for Cholesky
#'
#' Prefers sparse symmetric (`dsCMatrix`) so
#' Matrix::Cholesky() returns a CHMfactor
#' accepted by sparseMVN.
#'
#' Otherwise, fall back to sparse general.
#'
#' Otherwise, fall  back to dense symmetric.
#'
#' Assume Q is already symmetric
#'
#' @param Q A symmetric matrix
#'
#' @returns A Matrix
#'
#' @noRd
as_cholmod_preferred <- function(Q) {
  if (methods::is(Q, "dsCMatrix"))
    return(Q)
  Q_try <- try(methods::as(Q, "CsparseMatrix"),
               silent = TRUE)
  if (!inherits(Q_try, "try-error"))
    return(Q_try)
  Q_try <- try(methods::as(Q, "generalMatrix"), # nocov
               silent = TRUE)                   # nocov
  if (!inherits(Q_try, "try-error"))            # nocov
    return(Q_try)                               # nocov
  methods::as(Q, "dsyMatrix")                   # nocov
}


## HAS_TESTS
#' Density for Beta-Binomial Distribution
#'
#' @param x Vector of quantiles
#' @param size Vector of numbers of trials
#' @param shape1,shape2 Beta parameters. Vectors
#' @param log Whether to return log of density
#'
#' @returns A numeric vector
#'
#' @noRd
dbetabinom <- function(x, size, shape1, shape2, log = FALSE) {
  args <- list(x, size, shape1, shape2)
  n <- max(lengths(args))
  x <- rep_len(x, n)
  size <- rep_len(size, n)
  shape1 <- rep_len(shape1, n)
  shape2 <- rep_len(shape2, n)
  is_ok <- ((x >= 0) &
              (x <= size) &
              (x == floor(x)) & 
              is.finite(x) &
              is.finite(size) &
              is.finite(shape1) &
              is.finite(shape2) &
              (shape1 > 0) &
              (shape2 > 0) &
              (size == floor(size)) &
              (size >= 0))
  log_dens <- rep.int(NA_real_, times = n)
  log_dens[is_ok] <- (lchoose(n = size[is_ok], k = x[is_ok])
    + lbeta(a = x[is_ok] + shape1[is_ok],
            b = size[is_ok] - x[is_ok] + shape2[is_ok])
    - lbeta(a = shape1[is_ok],
            b = shape2[is_ok]))
  if (log) log_dens else exp(log_dens)
}


## HAS_TESTS
#' Draw from Posterior Distribution of True Values
#' Given Observed Values, for Poisson plus Symmetric Skellam
#'
#' @param y_obs Observed value
#' @param lambda Expected value
#' @param m Mu for symmetric Skellam
#'
#' @returns A single draw
#'
#' @noRd
draw_true_given_obs_pois_skellam <- function(y_obs, lambda, m) {
  threshold <- 50
  window_sd <- 8L
  p0_thresh <- 0.01
  if ((lambda < threshold) && (m < threshold))
    draw_true_given_obs_pois_skellam_exact(y_obs = y_obs,
                                           lambda = lambda,
                                           m = m,
                                           window_sd = window_sd)
  else
    draw_true_given_obs_pois_skellam_approx(y_obs = y_obs,
                                            lambda = lambda,
                                            m = m,
                                            window_sd = window_sd,
                                            p0_thresh = p0_thresh)
}


## HAS_TESTS
#' Draw from Posterior Distribution of True Values
#' Given Observed Values, for Poisson plus Symmetric Skellam -
#' approx version
#
# Gaussian posterior from linear-Gaussian approximation:
#' X ~ N(lambda, lambda), U ~ N(0, 2m), Y = X + U
#' 
#' @param y_obs Observed value
#' @param lambda Expected value
#' @param m Mu for symmetric Skellam
#' @param window_sd Width of window, in SDs
#' @param p0_thresh If approx Pr(y_true=0) > p0_threshold, use windowing
#'
#' @returns A single draw
#'
#' @noRd
draw_true_given_obs_pois_skellam_approx <- function(y_obs,
                                                    lambda,
                                                    m,
                                                    window_sd,
                                                    p0_thresh) {
  mu_post  <- lambda + (lambda / (lambda + 2 * m)) * (y_obs - lambda)
  var_post <- (lambda * 2 * m) / (lambda + 2 * m)
  var_post <- max(var_post, .Machine$double.eps)
  sd_post  <- sqrt(var_post)
  ## heuristics for choosing discrete window vs truncnorm + rounding
  near_boundary <- (mu_post < 3 * sd_post)
  p0_approx <- stats::pnorm(0.5, mean = mu_post, sd = sd_post) -
    stats::pnorm(-0.5, mean = mu_post, sd = sd_post)
  p0_above_threshold <- p0_approx > p0_thresh
  need_window <- near_boundary || p0_above_threshold
  if (!need_window) {
    # truncnorm + rounding
    u <- stats::runif(n = 1L)
    alpha <- (0 - mu_post) / sd_post
    p0_trunc <- stats::pnorm(alpha)
    eps <- 1e-15
    p0_trunc <- min(max(p0_trunc, eps), 1 - eps)
    z <- stats::qnorm(p0_trunc + (1 - p0_trunc) * u)
    ans <- floor(mu_post + sd_post * z + 0.5)
    ans <- max(ans, 0L)
  }
  else {
    ## window around mean
    L <- floor(mu_post - window_sd * sd_post)
    L <- max(0L, L)
    R <- ceiling(mu_post + window_sd * sd_post)
    R <- max(L + 1L, R)
    y_trues <- seq.int(from = L, to = R)
    ## draw from within window
    log_wt <- stats::dnorm(y_trues, mean = mu_post, sd = sd_post, log = TRUE)
    M <- max(log_wt)
    prob <- exp(log_wt - M)
    is_degenerate <- !any(is.finite(prob)) || (sum(prob) == 0) 
    if (is_degenerate)                                         
      ans <- as.integer(round(max(0, mu_post)))                # nocov
    else
      ans <- sample(y_trues, size = 1L, prob = prob)
  }
  ans
}


## HAS_TESTS
#' Draw from Posterior Distribution of True Values
#' Given Observed Values, for Poisson plus Symmetric Skellam
#' - Exact, Small Sample
#'
#' @param y_obs Observed value
#' @param lambda Expected value
#' @param m Mu for symmetric Skellam
#' @param window_sd Width of window, in SDs
#'
#' @returns A single draw
#'
#' @noRd
draw_true_given_obs_pois_skellam_exact <- function(y_obs,
                                                   lambda,
                                                   m,
                                                   window_sd) {
  ## window boundaries
  sd_y_obs <- sqrt(lambda + 2 * m)
  L <- floor(y_obs - window_sd * sd_y_obs)
  L <- max(0L, L)
  R <- max(y_obs + window_sd * sd_y_obs,
           lambda + window_sd * sqrt(lambda + 1))
  R <- ceiling(R)
  R <- max(L + 1L, R)
  y_trues <- L:R
  ## log skellam (symmetric)
  nu <- abs(y_obs - y_trues)
  log_skellam <- log_skellam_safe(x = nu,
                                  m = m,
                                  threshold = 200L)
  is_inf <- is.infinite(log_skellam)
  if (any(is_inf))
    log_skellam[is_inf] <- log_skellam_safe(x = nu[is_inf],  # nocov
                                            m = m,           # nocov
                                            threshold = 50L) # nocov
  ## log pois
  log_pois <- stats::dpois(y_trues, lambda = lambda, log = TRUE)
  ## unnormalized log posterior weights
  log_wt <- log_skellam + log_pois
  ## subtract max before exponentiating
  M <- max(log_wt)
  prob <- exp(log_wt - M)
  # draw single value of y_true
  sample(y_trues, size = 1L, prob = prob)
}


## HAS_TESTS
#' Make Constants for a Prior with a Random Walk
#'
#' Builds the vector of constants passed to TMB from
#' the prior's `specific` field, rather than storing it,
#' so that priors created by versions of bage without
#' a `df` field still work. The degrees of freedom
#' come from `df_innov()`, so `NULL` gives `Inf`.
#'
#' @param prior An object of class `"bage_prior"`.
#' @param nms Names of constants, in the order
#' expected by the C++ code. `"df"` is the degrees
#' of freedom; all other names are fields of
#' `prior[["specific"]]`.
#'
#' @returns A named numeric vector.
#'
#' @noRd
make_const_rw <- function(prior, nms) {
  specific <- prior[["specific"]]
  ans <- vapply(nms,
                function(nm) {
                  if (nm == "df")
                    df_innov(prior)
                  else
                    as.double(specific[[nm]])
                },
                0)
  names(ans) <- nms
  ans
}

## HAS_TESTS
#' Name of the Innovation Scale Hyper-Parameter in RW2_AR Priors
#'
#' `"sd_rw"` when innovations are normal (`df` is `NULL`),
#' `"scale_rw"` when `df` is supplied. Used by `RW2_AR()`
#' and `RW2_AR1()`, whose AR part has its own `"sd_ar"`.
#'
#' @param prior An object of class `"bage_prior"`.
#'
#' @returns `"sd_rw"` or `"scale_rw"`.
#'
#' @noRd
nm_sd_innov_rw <- function(prior)
  paste0(nm_sd_innov(prior), "_rw")

## HAS_TESTS
#' Degrees of Freedom for Random-Walk Innovations
#'
#' Returns the degrees of freedom used internally:
#' `Inf` (normal innovations) when `df` is `NULL`,
#' including priors created by versions of bage
#' without a `df` field, and otherwise the value
#' of `df`.
#'
#' @param prior An object of class `"bage_prior"`.
#'
#' @returns A positive number, possibly `Inf`.
#'
#' @noRd
df_innov <- function(prior) {
  df <- prior$specific[["df"]]
  if (is.null(df))
    Inf
  else
    df
}


## HAS_TESTS
#' Name of Scale Hyper-Parameter for Random-Walk Innovations
#'
#' `"sd"` when `df` is `NULL` (normal innovations,
#' as requested by the user), and `"scale"` when
#' `df` is supplied, including `df = Inf`.
#'
#' @param prior An object of class `"bage_prior"`.
#'
#' @returns `"sd"` or `"scale"`.
#'
#' @noRd
nm_sd_innov <- function(prior) {
  if (is.null(prior$specific[["df"]]))
    "sd"
  else
    "scale"
}


## HAS_TESTS
#' Skellam Density
#'
#' Uses approximation when numbers large.
#'
#' @param x Counts. Interish vector.
#' @param mu1, mu2 Skellam parameters.
#' Positive numeric vectors the same length as x.
#'
#' @returns A numeric vector
#'
#' @noRd
dskellam <- function(x, mu1, mu2) {
  thresh_small_mu <- 5.0
  thresh_small_x  <- 30.0
  n <- length(x)
  ans <- rep(NA_real_, times = n)
  is_na <- is.na(x)
  is_mu1_zero <- mu1 == 0
  is_mu2_zero <- mu2 == 0
  both <- !is_na & is_mu1_zero & is_mu2_zero
  first <- !is_na & is_mu1_zero & !is_mu2_zero
  second <- !is_na & !is_mu1_zero & is_mu2_zero
  neither <- !is_na & !is_mu1_zero & !is_mu2_zero
  ans[both] <- 1
  ans[first] <- stats::dpois(-x[first], mu2[first])
  ans[second] <- stats::dpois(x[second], mu1[second])
  mu_small <- (mu1 + mu2) < thresh_small_mu
  x_small  <- abs(x) < thresh_small_x
  use_exact <- neither & mu_small & x_small
  use_approx <- neither & !use_exact
  ans[use_exact] <- dskellam_exact(x = x[use_exact],
                                   mu1 = mu1[use_exact],
                                   mu2 = mu2[use_exact])
  ans[use_approx] <- dskellam_approx(x = x[use_approx],
                                     mu1 = mu1[use_approx],
                                     mu2 = mu2[use_approx])
  ans
}


## HAS_TESTS
#' Skellam Density Calculated Via Saddle Point Approximation
#'
#' @param x Counts. Interish vector.
#' @param mu1, mu2 Skellam parameters.
#' Positive numeric vectors the same length as x.
#'
#' @returns A numeric vector
#'
#' @noRd
dskellam_approx <- function(x, mu1, mu2) {
  s <- (x + sqrt(x * x + 4 * mu1 * mu2)) / (2 * mu1)
  t <- log(s)
  s_inv <- 1 / s
  K <- mu1 * (s - 1) + mu2 * (s_inv - 1)
  K2 <- mu1 * s + mu2 * s_inv
  logp <- -0.5 * log(2 * pi) - 0.5 * log(K2) + K - t * x
  exp(logp)
}


## HAS_TESTS
#' Skellam Density Calculated Via Bessel I
#'
#' This gives the exact density,
#' but is slow, and has numerical
#' problems with large numbers.
#'
#' @param x Counts. Interish vector.
#' @param mu1, mu2 Skellam parameters.
#' Positive numeric vectors the same length as x.
#'
#' @returns A numeric vector
#'
#' @noRd
dskellam_exact <- function(x, mu1, mu2) {
  v  <- 2 * sqrt(mu1 * mu2)
  nu <- abs(x)
  logp <- -(mu1 + mu2) +
          0.5 * x * (log(mu1) - log(mu2)) +
          log(besselI(v, nu, expon.scaled = TRUE)) + v
  exp(logp)
}


## HAS_TESTS
#' Evaluate the Right-Hand Side of a Prior Formula
#'
#' Evaluates the expression in 'env', which is
#' normally the environment of the formula, ie
#' the environment where the user wrote the formula.
#' This is the standard rule for formulas in R.
#' Objects inside 'set_prior()' are not visible.
#'
#' @param rhs An expression, eg `formula[[3L]]`
#' @param env An environment
#'
#' @returns The value of the expression,
#' typically an object of class 'bage_prior'
#'
#' @noRd
eval_prior_rhs <- function(rhs, env) {
  eval(rhs, envir = env)
}


## HAS_TESTS
#' Find bage Functions Used in an Expression
#' that are Not Visible from an Environment
#'
#' Used to give a hint when evaluating a prior
#' formula fails because bage is not attached.
#'
#' @param rhs An expression, eg `formula[[3L]]`
#' @param env An environment
#'
#' @returns A character vector, possibly empty
#'
#' @noRd
find_hidden_bage_fns <- function(rhs, env) {
  nms <- intersect(all.names(rhs), getNamespaceExports("bage"))
  is_visible <- vapply(nms,
                       exists,
                       TRUE,
                       envir = env,
                       mode = "function",
                       USE.NAMES = FALSE)
  nms[!is_visible]
}


## HAS_TESTS
#' Insert a Variable Into a Data Frame,
#' After Another Variable
#'
#' @param df A data frame (including a tibble)
#' @param nm_after Name of the variable that the
#' 'x' should come after
#' @param x New variable
#' @param nm_x Name of new variable
#'
#' @returns A modified version of 'df'
#'
#' @noRd
insert_after <- function(df, nm_after, x, nm_x) {
  nms_df <- names(df)
  n_df <- length(nms_df)
  i_after <- match(nm_after, names(df), nomatch = n_df)
  if (i_after < n_df) {
    s_before <- seq_len(i_after)
    s_after <- seq.int(from = i_after + 1L, to = n_df)
    ans <- vctrs::vec_cbind(df[s_before],
                            x,
                            df[s_after],
                            .name_repair = "universal_quiet")
  }
  else {
    ans <- vctrs::vec_cbind(df,
                            x,
                            .name_repair = "universal_quiet")
  }
  names(ans)[[i_after + 1L]] <- nm_x
  ans
}


## HAS_TESTS
#' Insert a Variable Into a Data Frame,
#' Before Another Variable
#'
#' @param df A data frame (including a tibble)
#' @param nm_before Name of the variable that the
#' 'x' should come before
#' @param x New variable
#' @param nm_x Name of new variable
#'
#' @returns A modified version of 'df'
#'
#' @noRd
insert_before <- function(df, nm_before, x, nm_x) {
  nms_df <- names(df)
  n_df <- length(nms_df)
  i_before <- match(nm_before, names(df))
  if (i_before > 1L) {
    s_before <- seq_len(i_before - 1L)
    s_after <- seq.int(from = i_before, to = n_df)
    ans <- vctrs::vec_cbind(df[s_before],
                            x,
                            df[s_after],
                            .name_repair = "universal_quiet")
  }
  else {
    ans <- vctrs::vec_cbind(x,
                            df,
                            .name_repair = "universal_quiet")
  }
  names(ans)[[i_before]] <- nm_x
  ans
}


## HAS_TESTS
#' Check Whether Currently in Test or Snapshot
#'
#' Based on testthat::is_testing() and testthat::is_snapshot()
#' 
#' @returns TRUE or FALSE
#'
#' @noRd
is_not_testing_or_snapshot <- function() {
  is_testing <- identical(Sys.getenv("TESTTHAT"), "true")
  is_snapshot <- identical(Sys.getenv("TESTTHAT_IS_SNAPSHOT"), "true")
  !is_testing && !is_snapshot
}


## HAS_TESTS
#' Test Whether Two Objects Have the Same Class
#'
#' @param x,y Objects
#'
#' @returns TRUE or FALSE
#'
#' @noRd
is_same_class <- function(x, y)
  identical(class(x)[[1L]], class(y)[[1L]])


#' Safe Calculation of Log Density of Symmetric Skellam
#'
#' @param x Values where density required
#' @param m 'mu' parameter for symmetric skellam
#' @param threshold Threshold for switching to
#' approximation of besselI
#'
#' @returns A numeric vector
#'
#' @noRd
log_skellam_safe <- function(x, m, threshold) {
  use_bessel <- x <= threshold
  n <- length(x)
  if (m > 0) {
    ans <- rep(-Inf, times = n)
    if (any(use_bessel)) {
      x_bessel <- x[use_bessel]
      ans[use_bessel] <- suppressWarnings(
        log(besselI(2 * m, nu = x_bessel, expon.scaled = TRUE))
      )
    }
    if (any(!use_bessel)) {
      x_approx <- x[!use_bessel]
      ans[!use_bessel] <- -2 * m + x_approx * log(m) - lgamma(x_approx + 1)
    }
    ans[!is.finite(ans)] <- -Inf
  }
  else
    ans <- ifelse(x == 0, 0, -Inf)
  ans
}


## HAS_TESTS
#' Use a precision matrix to construct scaled eigen vectors
#'
#' The scaled eigen vectors can be used to draw from a
#' multivariate normal distribution with the given
#' pecision matrix.
#'
#' @param prec A symmetric positive definite matrix.
#'
#' @returns A matrix with the same dimensions as 'prec'
#'
#' @noRd
make_scaled_eigen <- function(prec) {
    tolerance <- 1e-6
    eigen <- eigen(prec, symmetric = TRUE)
    vals <- eigen$values
    vecs <- eigen$vectors
    min_valid_val <- -tolerance * abs(vals[[1L]]) ## based on MASS::mvrnorm
    if (any(vals < min_valid_val))
        cli::cli_abort("Estimated precision matrix not positive definite.")  ## nocov
    vals <- pmax(vals, abs(min_valid_val))
    sqrt_inv_vals <- sqrt(1 / vals)
    vecs %*% diag(sqrt_inv_vals)
}


## HAS_TESTS
#' Convert Partial Autocorrelations to AR Coefficients
#'
#' Uses the Durbin-Levinson recursion:
#' phi^(1) = r_1, and for k = 2, ..., K,
#' phi^(k)_j = phi^(k-1)_j - r_k phi^(k-1)_(k-j), j < k,
#' phi^(k)_k = r_k.
#' If every r_k lies in (-1, 1), the resulting
#' AR process is stationary, and every stationary
#' AR process has exactly one such set of r_k.
#' Mirrors function 'pacf_to_ar' in 'src/bage.cpp'.
#'
#' @param r Matrix of partial autocorrelations,
#' one row per lag, one column per draw
#'
#' @returns A matrix with the same dimensions
#' and dimnames as 'r'
#'
#' @noRd
pacf_to_ar <- function(r) {
  n_coef <- nrow(r)
  ans <- r[1L, , drop = FALSE]
  for (k in seq_len(n_coef)[-1L]) {
    r_k <- rep(r[k, ], each = k - 1L)
    ans <- rbind(ans - r_k * ans[(k - 1L):1L, , drop = FALSE],
                 r[k, ])
  }
  dimnames(ans) <- dimnames(r)
  ans
}


#' Paste Two Vectors Separated by a Dot
#'
#' @param x A vector
#' @param y A vector
#'
#' @returns A character vector
#'
#' @noRd
paste_dot <- function(x, y) paste(x, y, sep = ".")


## HAS_TESTS
#' Paste Variables Into a Single Key
#'
#' Pastes the elements of a list or data frame
#' together, separated by dots, giving a character
#' vector. Unlike 'Reduce(paste_dot, x)', always converts
#' to character, including when 'x' has a single element,
#' so that keys built from, eg, POSIXct or numeric variables
#' can be matched against character levels.
#'
#' @param x A list or data frame
#'
#' @returns A character vector, or NULL if 'x' has length 0
#'
#' @noRd
paste_key <- function(x) {
  if (length(x) == 0L)
    return(NULL)
  do.call(paste, c(unname(as.list(x)), sep = "."))
}


## HAS_TESTS
#' Version of 'rpois' With Upper Limit on size * prob
#'
#' Binomial can have numerical problems
#' and valgrind errors with very large size * prob, so switch
#' to just setting random variate to size * prob, above a
#' given threshold. Warn the user that this is happening.
#'
#' Assume that length(size) == length(prob)
#' (Which may mean length(as.numeric(size))
#'   != length(as.numeric(prob)))
#'
#' @param size Trials. A numeric vector
#' or an rvec.
#' @param prob Probability of success. A
#' numeric vector or an rvec.
#'
#' @returns A numeric vector or an rvec
#'
#' @noRd
rbinom_guarded <- function(size, prob) {
  threshold <- 1e8
  if (!identical(length(size), length(prob)))
    cli::cli_abort("Internal error: size and prob have different lengths.")
  is_rvec_size <- rvec::is_rvec(size)
  is_rvec_prob <- rvec::is_rvec(prob)
  has_rvec <- is_rvec_size || is_rvec_prob
  if (has_rvec) {
    if (is_rvec_size) {
      n_val <- length(size) 
      n_draw <- rvec::n_draw(size)
    }
    else {
      n_val <- length(prob)
      n_draw <- rvec::n_draw(prob)
    }
    if (is_rvec_size)
      size <- as.numeric(size)
    else
      size <- rep(size, times = n_draw)
    if (is_rvec_prob)
      prob <- as.numeric(prob)
    else
      prob <- rep(prob, times = n_draw)
  }
  mean <- size * prob
  is_gt <- !is.na(mean) & (mean > threshold)
  n_gt <- sum(is_gt)
  if (n_gt > 0L) {
    pc <- 100 * mean(is_gt)
    pc <- signif(pc, digits = 2)
    cli::cli_warn(c("Large values for {.arg size} * {.arg prob} used to generate binomial variates.",
                    i = "{.val {pc}} percent of values exceed {.val {threshold}}.",
                    i = "Using deterministic approximation to generate variates for these values."))
  }
  ans <- round(mean)
  is_lt <- !is_gt & !is.na(mean)
  ans[is_lt] <- stats::rbinom(n = sum(is_lt),
                              size = size[is_lt],
                              prob = prob[is_lt])
  
  if (has_rvec) {
    ans <- matrix(ans, nrow = n_val, ncol = n_draw)
    ans <- rvec::rvec_dbl(ans)
  }
  ans
}


## HAS_TESTS
#' Identify Elements With Missing Values in Any Draw
#'
#' @param x An rvec or a numeric vector
#'
#' @returns A logical vector, the same length as 'x'
#'
#' @noRd
is_na_any_draw <- function(x) {
  if (rvec::is_rvec(x))
    rvec::draws_any(is.na(x))
  else
    is.na(x)
}


## HAS_TESTS
#' Draw from multivariate normal, using results
#' from a Cholesky decomposition
#'
#' @param n Number of draws
#' @param mean Mean of distribution
#' @param CH Cholesky decomposition of precision matrix
#'
#' @returns A matrix, with each columns being one draw
#'
#' @noRd
rmvnorm_chol <- function(n, mean, CH) {
  n_val <- length(mean)
  Z <- matrix(stats::rnorm(n = n_val * n),
              nrow = n_val,
              ncol = n)
  L <- Matrix::expand(CH)$L           # lower triangular, sparseMatrix
  E <- Matrix::solve(Matrix::t(L), Z) # solve L^T E = Z  => E = L^{-T} Z
  mean + E
}


## HAS_TESTS
#' Version of 'rpois' With Upper Limit on Lambda
#'
#' Poisson can have numerical problems
#' and valgrind errors with very large lambda, so switch
#' to just setting random variate to lambda, above a
#' given threshold. Warn the user that this is happening.
#' The approximation is rounded, so that all values are integers.
#' Where 'lambda' is NA, the variate is NA, with no warning.
#'
#' @param lambda Expected values. A numeric vector
#' or an rvec.
#'
#' @returns A numeric vector or an rvec
#'
#' @noRd
rpois_guarded <- function(lambda) {
  threshold <- 1e8
  is_rvec <- rvec::is_rvec(lambda)
  if (is_rvec) {
    n_val <- length(lambda)
    n_draw <- rvec::n_draw(lambda)
    lambda <- as.numeric(lambda)
  }
  is_gt <- !is.na(lambda) & (lambda > threshold)
  n_gt <- sum(is_gt)
  if (n_gt > 0L) {
    pc <- 100 * mean(is_gt)
    pc <- signif(pc, digits = 2)
    cli::cli_warn(c("Large values for {.arg lambda} used to generate Poisson variates.",
                    i = "{.val {pc}} percent of values for {.arg lambda} are above {.val {threshold}}.",
                    i = "Using deterministic approximation to generate variates for these values."))
  }
  ans <- round(lambda)
  is_lt <- !is_gt & !is.na(lambda)
  ans[is_lt] <- stats::rpois(n = sum(is_lt), lambda = lambda[is_lt])
  if (is_rvec) {
    ans <- matrix(ans, nrow = n_val, ncol = n_draw)
    ans <- rvec::rvec_dbl(ans)
  }
  ans
}

#' Draw MVN Using Sparse Cholesky (With Fallbacks)
#'
#' @param CH Object of class CHMfactor
#' @param mu Vector of means
#' @param n_draw Number of draws
#' @param prec Precision matrix
#'
#' @returns A matrix, each column of which is a draw
#' 
#' @noRd
rmvn_from_sparse_CH <- function(CH, mu, n_draw, prec) {
  if (!inherits(CH, "CHMfactor"))
    cli::cli_abort("Internal error: {.arg CH} has class {.cls {class(CH)}}.")
  ## try LL-tr with original CH
  t_ans <- try(
    sparseMVN::rmvn.sparse(n = n_draw, mu = mu, CH = CH, prec = TRUE),
    silent = TRUE
  )
  is_ok <- !inherits(t_ans, "try-error")
  if (is_ok) {
    ans <- t(t_ans)
    return(ans)
  }
  # fallback: use LDL-tr version of CH
  CH_ldl <- try(
    Matrix::Cholesky(Matrix::forceSymmetric(prec, uplo = "L"),
                     LDL = TRUE, perm = TRUE, super = NA),
    silent = TRUE
  )
  is_ok <- !inherits(CH_ldl, "try-error")
  if (is_ok) {
    t_ans <- try(
      sparseMVN::rmvn.sparse(n = n_draw, mu = mu, CH = CH_ldl, prec = TRUE),
      silent = TRUE
    )
    if (!inherits(t_ans, "try-error")) {
      ans <- t(t_ans)
      return(ans)
    }
  }
  ## final fallback: use dense calculations with original CH
  ans <- rmvnorm_chol(n = n_draw,
                      mean = mu,
                      CH = CH)
  ans
}

#' Multiple Matrix by rvec
#'
#' Temporary hack to accommodate pre 4.3.0 versions of R.
#' Will remove eventually.
#'
#' @param A Matrix
#' @param x Rvec
#' @param use_new_matrixops Whether to use post-4.3.0 operator
#'
#' @returns An rvec
#'
#' @noRd
rvec_matmult <- function(A, x, use_new_matrixops = getRversion() >= "4.3.0") {
  if (use_new_matrixops)
    A %*% x
  else
    rvec::rvec_dbl(A %*% as.matrix(x))
}


## HAS_TESTS
#' Convert Rvec Columns to Numeric Columns by Taking Means
#'
#' @param data A data frame
#'
#' @return A data frame
#'
#' @noRd
rvec_to_mean <- function(data) {
  is_rvec <- vapply(data, rvec::is_rvec, TRUE)
  data[is_rvec] <- lapply(data[is_rvec], rvec::draws_mean)
  data
}

#' Robust LLᵀ Cholesky for precision matrices with adaptive ridge
#'
#' Uses `symmetry_grade()` with defaults.
#' Warns if asymmetry is "moderate"; errors if "severe".
#' Always warns (with iteration count) if a ridge is required.
#'
#' @param Q A matrix. Dense or sparse. Assumed to
#' be square with at least one row/col.
#' @param max_jitter Maximum jitter to be added to
#' diagonal (set to 1e-4 at user-visible level).
#'
#' @noRd
safe_chol_prec <- function(Q, max_jitter) {
  jitter0 <- 1e-12
  symmetry_grade <- symmetry_grade(Q)
  if (symmetry_grade == "severe") {
    cli::cli_abort("Internal error: precision matrix estimated by TMB is severely asymmetric.")
  }
  if (symmetry_grade == "moderate") {
    cli::cli_warn(c("Precision matrix returned by TMB is moderately asymmetric.",
                    "*" = "The matrix was made symmetric before drawing from the posterior."))
  }
  ## drop upper triangle and force symmetry
  Q <- Matrix::forceSymmetric(Q, uplo = "L")
  ## coerce to sparse if possible, so that Cholesky returns CHMfactor
  Q <- as_cholmod_preferred(Q)
  ## attempt Cholesky, with increasing levels of jitter added to diagonal
  n <- nrow(Q)
  jitter <- 0
  iter <- 0L
  repeat {
    if (jitter > 0) {
      jitter_matrix <- Matrix::Diagonal(n = n, x = jitter)
      Qj <- Q + jitter_matrix
    }
    else
      Qj <- Q
    ans <- suppressWarnings(
      try(Matrix::Cholesky(Qj, LDL = FALSE, perm = TRUE, super = NA),
          silent = TRUE)
    )
    succeeded <- !inherits(ans, "try-error")
    if (succeeded) {
      if (jitter > 0) {
        jitter_str <- sprintf("%.1e", jitter)
        cli::cli_warn(c(paste("Cholesky factorization of the precision matrix needed",
                              "a quantity added to the diagonal."),
                        "*" = "Quantity added: {jitter_str}.",
                        "*" = paste("Adding to the diagonal reduces the accuracy",
                                    "of draws from the posterior.")))
      }
      return(ans)
    }
    jitter <- if (jitter == 0) jitter0 else jitter * 10
    iter <- iter + 1L
    if (jitter > max_jitter)
      abort_chol_failed(max_jitter = max_jitter, call = NULL)
  }
}


## HAS_TESTS
#' Signal That Cholesky Factorization Failed
#'
#' Called by 'safe_chol_prec()', with 'call = NULL', and
#' by 'fit()', which catches the error (class 'bage_error_chol')
#' and signals it again with 'fit()' as the call.
#'
#' @param max_jitter Largest quantity added to the diagonal
#' @param call Call to report in the error
#'
#' @returns Does not return
#'
#' @noRd
abort_chol_failed <- function(max_jitter, call) {
  cli::cli_abort(c("Can't do Cholesky factorization of the precision matrix.",
                   "*" = paste("Factorization failed even after adding {.val {max_jitter}}",
                               "(the value of {.arg max_jitter}) to the diagonal."),
                   i = "Increase {.arg max_jitter}, at some cost in accuracy?"),
                 class = "bage_error_chol",
                 max_jitter = max_jitter,
                 call = call)
}


## HAS_TESTS
#' Obtain a Draws from the Posterior
#' of a Beta-Binomial Model with Binomial
#' Measurement Error
#'
#' Obtain draws of \eqn{x | n, \mu, \xi, \pi}
#' from the model
#'
#' \deqn{x \sim \text{BetaBinom}(n, \mu/\xi (1-\mu)/\xi)}
#' \deqn{y \sim \text{Binomial}(x, \pi)}.
#'
#' That is, draw \eqn{x}, where
#' deqn{p(x | n, y, mu, xi, pi) \propto \frac{(1-pi)^x B(x+mu/xi, n-x+(1-mu)/xi)}{(x-y)!(n-x)!}}
#' for \eqn{x = y, \cdots, n}.
#'
#' @param n The total number of trials. Numeric vector.
#' @param y The observed number of successes. 
#' Vector with same length as 'n'
#' @param mu The probability of a success.
#' Vector with same length as 'n'
#' @param xi Dispersion.
#' Vector of positive reals with same length as 'n'
#' @param pi The probability of detection.
#' Vector of reals between 0 and 1 with same length as 'n'
#'
#' @returns An integer
#'
#' @noRd
sample_post_binom_betabinom <- function(n, y, mu, xi, pi) {
  stopifnot(is.numeric(n),
            all(n >= 0, na.rm = TRUE),
            !any(is.infinite(n), na.rm = TRUE),
            all(round(n) == n, na.rm = TRUE))
  stopifnot(identical(length(y), length(n)),
            is.numeric(y),
            all(y >= 0, na.rm = TRUE),
            all(round(y) == y, na.rm = TRUE),
            all(y <= n, na.rm = TRUE))
  stopifnot(identical(length(mu), length(n)),
            is.numeric(mu),
            all(mu >= 0, na.rm = TRUE),
            all(mu <= 1, na.rm = TRUE))
  stopifnot(identical(length(xi), length(n)),
            is.numeric(xi),
            all(xi > 0, na.rm = TRUE))
  stopifnot(identical(length(pi), length(n)),
            is.numeric(pi),
            all(pi >= 0, na.rm = TRUE),
            all(pi <= 1, na.rm = TRUE))
  ans <- numeric(length = length(n))
  for (i in seq_along(ans)) {
    ans[[i]] <- sample_post_binom_betabinom_inner(n = n[[i]],
                                                  y = y[[i]],
                                                  mu = mu[[i]],
                                                  xi = xi[[i]],
                                                  pi = pi[[i]])
  }
  ans
}


## HAS_TESTS
#' Obtain a Single Draw from the Posterior
#' of a Beta-Binomial Model with Binomial
#' Measurement Error
#'
#' Obtain a single draw of \eqn{x | n, \mu, \xi, \pi}
#' from the model
#'
#' \deqn{x \sim \text{BetaBinom}(n, \mu/\xi (1-\mu)/\xi)}
#' \deqn{y \sim \text{Binomial}(x, \pi)}.
#'
#' That is, draw \eqn{x}, where
#' deqn{p(x | n, y, mu, xi, pi) \propto \frac{(1-pi)^x B(x+mu/xi, n-x+(1-mu)/xi)}{(x-y)!(n-x)!}}
#' for \eqn{x = y, \cdots, n}.
#'
#' @param n The total number of trials. An integer.
#' @param y The observed number of successes. An integer.
#' @param mu The probability of a success. A real between 0 and 1.
#' @param xi Dispersion. A positive real.
#' @param pi The probability of detection. A real between 0 and 1.
#'
#' @returns An integer
#'
#' @noRd
sample_post_binom_betabinom_inner <- function(n, y, mu, xi, pi) {
  if (is.na(n) || is.na(y) || is.na(mu) || is.na(xi) || is.na(pi))
    return(NA_real_)
  if (y == n)
    return(y)
  x <- seq.int(from = y, to = n)
  num1 <- x * log(1 - pi)
  num2 <- lbeta(x + mu / xi, n - x + (1 - mu) / xi)
  den1 <- lfactorial(x - y)
  den2 <- lfactorial(n - x)
  log_wt <- num1 + num2 - den1 - den2
  log_wt <- log_wt - max(log_wt)
  wt <- exp(log_wt)
  sample(x, size = 1L, prob = wt)
}


## HAS_TESTS
#' Turn a Matrix into a List of Submatrices Formed
#' from Horizontal Slices
#'
#' @param m A matrix
#' @param nrows Number of rows of in each slice
#'
#' @returns A list of matrices
#'
#' @noRd
split_matrix_rows <- function(m, nrows) {
  if (sum(nrows) != nrow(m))
    cli::cli_abort("Internal error: sum(nrows) != nrow(m)")
  ends <- cumsum(nrows)
  n <- length(ends)
  starts <- c(1L, ends[-n] + 1L)
  extract_rows <- function(start, end) m[start:end, , drop = FALSE]
  .mapply(extract_rows,
          dots = list(start = starts, end = ends),
          MoreArgs = list())
}

## HAS_TESTS
#' Turn a Vector into a List of Subvectors
#'
#' @param v A vector
#' @param lengths Lengths of subvectors
#'
#' @returns A list of vectors
#'
#' @noRd
split_vector_lengths <- function(v, lengths) {
  if (sum(lengths) != length(v))
    cli::cli_abort("Internal error: sum(lengths) != length(v)")
  ends <- cumsum(lengths)
  n <- length(ends)
  starts <- c(1L, ends[-n] + 1L)
  extract_subvectors <- function(start, end) v[start:end]
  .mapply(extract_subvectors,
          dots = list(start = starts, end = ends),
          MoreArgs = list())
}


## HAS_TESTS
#' Assess Extent to Which a Matrix is Symmetric
#'
#' Gives grade "near", "moderate", or "severe"
#'
#' Assumes Q is square and non-empty. 
#'
#' @param Q A matrix. Dense or sparse.
#' @param thresh_abs_near Absolute threshold for "near" grade
#' @param thresh_rel_near Relative threshold for "near" grade
#' @param thresh_abs_moderate Absolute threshold for "moderate" grade
#' @param thresh_rel_moderate Relative threshold for "moderate" grade
#'
#' @returns "near", "moderate", or "severe"
#'
#' @noRd
symmetry_grade <- function(Q,
                           thresh_abs_near = 1e-11,  
                           thresh_rel_near = 1e-9,   
                           thresh_abs_moderate = 1e-8,   
                           thresh_rel_moderate = 1e-7) { 
  if (!inherits(Q, "Matrix"))
    Q <- Matrix::Matrix(Q, sparse = FALSE)
  if (inherits(Q, "sparseMatrix"))
    Q <- methods::as(Q, "generalMatrix")
  if (Matrix::isSymmetric(Q, tol = 0))
    return("near")
  U <- Matrix::triu(Q, k = 1L)
  L <- Matrix::tril(Q, k = -1L)
  diff_U_L <- U - Matrix::t(L)
  if (length(diff_U_L@x) > 0L) ## can be length 0 if all elements zero
    max_abs_diff <-  max(abs(diff_U_L@x))
  else
    max_abs_diff <- 0 # nocov
  if (length(Q@x) > 0L) ## can be length 0 if all elements 0
    max_element_Q <- max(abs(Q@x))
  else
    max_element_Q <- 0 # nocov
  max_element_Q <- max(max_element_Q, 1) ## avoid division by 0
  max_rel_diff <- max_abs_diff / max_element_Q
  le_abs_near <- max_abs_diff <= thresh_abs_near
  le_rel_near <- max_rel_diff <= thresh_rel_near
  le_abs_moderate <- max_abs_diff <= thresh_abs_moderate
  le_rel_moderate <- max_rel_diff <= thresh_rel_moderate
  if (le_abs_near && le_rel_near)
    "near"
  else if (le_abs_moderate && le_rel_moderate)
    "moderate"
  else
    "severe"
}



## HAS_TESTS
#' Function Used to Convert Variables in Data to Factors
#'
#' If a variable is already a factor, leave it unchanged.
#' If a variable is numeric, a date, or a date-time,
#' order levels by value. Otherwise, order levels by
#' first appearance.
#'
#' @param x A vector
#'
#' @returns A factor
#'
#' @noRd
to_factor <- function(x) {
  if (is.factor(x))
    x
  else if (is.numeric(x) || inherits(x, c("Date", "POSIXt")))
    factor(x)
  else
    factor(x, levels = unique(x))
}


## HAS_TESTS
#' Put Age Labels in Age Order
#'
#' Temporary helper, until 'bage' depends on 'agetime' (issue #133),
#' which will supply the parsing and ordering of age labels.
#'
#' @param labels A character vector of distinct age labels
#'
#' @returns 'labels', in age order, or NULL if the labels
#' cannot be parsed as a set of age groups
#'
#' @noRd
order_age_labels <- function(labels) {
  age <- tryCatch(poputils::reformat_age(labels, factor = TRUE),
                  error = function(e) NULL)
  if (is.null(age))
    return(NULL)
  labels[order(as.integer(age))]
}


## HAS_TESTS
#' Apply a List of Functions to the Rows of a Matrix
#'
#' Applies the i'th function to the i'th row.
#' Rows with a NULL function are left unchanged.
#'
#' @param x A matrix
#' @param transforms A list of functions (or NULLs),
#' with one element per row of 'x'
#'
#' @returns A matrix with the same dimensions as 'x'
#'
#' @noRd
transform_rows <- function(x, transforms) {
  for (i in seq_along(transforms)) {
    transform <- transforms[[i]]
    if (!is.null(transform))
      x[i, ] <- transform(x[i, ])
  }
  x
}
