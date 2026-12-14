
## 'ar_to_pacf' ---------------------------------------------------------------

test_that("'ar_to_pacf' returns AR coefficient unchanged with one lag", {
  coef <- matrix(c(-0.9, 0, 0.5), nrow = 1)
  expect_identical(ar_to_pacf(coef), coef)
})

test_that("'ar_to_pacf' inverts 'pacf_to_ar'", {
  set.seed(0)
  for (n_coef in 2:6) {
    r <- matrix(runif(n_coef * 20, min = -0.99, max = 0.99), nrow = n_coef,
                dimnames = list(paste0("coef", seq_len(n_coef)), NULL))
    expect_equal(ar_to_pacf(pacf_to_ar(r)), r)
  }
})

test_that("'ar_to_pacf' agrees with 'stats::ARMAacf'", {
  coef <- cbind(c(0.6, -0.2, 0.3), c(1.2, -0.5, 0.1))
  ans <- ar_to_pacf(coef)
  for (i in 1:2)
    expect_equal(ans[, i], stats::ARMAacf(ar = coef[, i], lag.max = 3, pacf = TRUE))
})


## 'as_cholmod_preferred' -----------------------------------------------------

test_that("as_cholmod_preferred keeps dsCMatrix as-is", {
  library(Matrix)
  Q <- rsparsematrix(50, 50, density = 0.03)
  Q <- forceSymmetric(Q) + Diagonal(50) # make SPD-ish
  Q <- methods::as(Q, "dsCMatrix")
  Q2 <- as_cholmod_preferred(Q)
  expect_s4_class(Q2, "dsCMatrix")
})

test_that("as_cholmod_preferred makes general sparse when dsCMatrix not possible", {
  # Start dense, then forceSymmetric; dsCMatrix coercion may fail on some patterns
  Qd <- matrix(0, 5, 5); diag(Qd) <- 1
  Q  <- Matrix::forceSymmetric(Matrix(Qd, sparse = TRUE))
  # Intentionally break symmetry class annotation:
  Qg <- methods::as(Q, "generalMatrix")
  Q2 <- as_cholmod_preferred(Qg)
  # If dsCMatrix works, good; otherwise generalMatrix is acceptable
  expect_true(methods::is(Q2, "dsCMatrix") || methods::is(Q2, "generalMatrix"))
})

test_that("as_cholmod_preferred falls back to dense symmetric when needed", {
  Qd <- matrix(0.1, 6, 6); diag(Qd) <- 1
  Q  <- Matrix::forceSymmetric(Matrix(Qd, sparse = FALSE))
  Q2 <- as_cholmod_preferred(Q)
  expect_true(Matrix::isSymmetric(Q2))
  CH <- Matrix::Cholesky(Q2, LDL = FALSE, perm = TRUE, super = NA)
  if (methods::is(Q2, "sparseMatrix")) {
    expect_true(methods::is(CH, "CHMfactor"))
  } else {
    expect_s4_class(CH, "Cholesky")
  }
})


## 'dbetabinom' ---------------------------------------------------------------

test_that("basic correctness for known value", {
  # P(X = 1 | n = 2, alpha = 1, shape2 = 1) = choose(2,1) * B(2,2)/B(1,1) = 2 * 1/6 = 1/3
  expect_equal(dbetabinom(1, 2, 1, 1), 1/3, tolerance = 1e-10)
})

test_that("vectorization over x", {
  probs <- dbetabinom(0:2, 2, 1, 1)
  expect_equal(length(probs), 3)
  expect_equal(sum(probs), 1, tolerance = 1e-10)
})

test_that("vectorization over size", {
  x <- 0:2
  size <- 2:4
  probs <- dbetabinom(x, size, shape1 = 1, shape2 = 1)
  expect_equal(length(probs), 3)
  expect_true(all(probs >= 0 & probs <= 1))
})

test_that("vectorization over shape1 and shape2", {
  x <- c(1, 1, 1)
  size <- c(2, 2, 2)
  shape1 <- c(1, 2, 3)
  shape2 <- c(1, 2, 3)
  probs <- dbetabinom(x, size, shape1, shape2)
  expect_equal(length(probs), 3)
  expect_true(all(probs >= 0 & probs <= 1))
})

test_that("log = TRUE is consistent with log(prob)", {
  log_p <- dbetabinom(3, 10, 2, 5, log = TRUE)
  p <- dbetabinom(3, 10, 2, 5, log = FALSE)
  expect_equal(log_p, log(p), tolerance = 1e-10)
})

test_that("invalid values return NA", {
  res <- dbetabinom(c(-1, 11, 1.5, NA), size = 10, shape1 = 2, shape2 = 2)
  expect_true(all(is.na(res)))
})

test_that("accepts vector inputs of mixed length (recycling)", {
  x <- c(0, 1, 2, 3)
  size <- 3
  shape1 <- c(1, 2)
  shape2 <- 2
  result <- dbetabinom(x, size, shape1, shape2)
  expect_equal(length(result), 4)
})

test_that("works for x = 0 and x = size", {
  p0 <- dbetabinom(0, 10, 2, 5)
  pN <- dbetabinom(10, 10, 2, 5)
  expect_gt(p0, 0)
  expect_gt(pN, 0)
})


## 'make_const_rw' ------------------------------------------------------------

test_that("'make_const_rw' builds constants in the order given", {
  prior <- RW_Seas(n_seas = 4, s_seas = 0.1, s = 0.5, sd = 0.3, df = 3)
  ans <- make_const_rw(prior, nms = c("n_seas", "scale_seas", "sd_seas", "scale", "df", "sd"))
  expect_identical(ans, c(n_seas = 4, scale_seas = 0.1, sd_seas = 1,
                          scale = 0.5, df = 3, sd = 0.3))
})

test_that("'make_const_rw' uses Inf for df when df is NULL", {
  prior <- RW(sd = 0)
  expect_identical(make_const_rw(prior, nms = c("scale", "df")),
                   c(scale = 1, df = Inf))
})

## 'df_innov' ----------------------------------------------------------------

test_that("'df_innov' returns Inf when df is NULL or absent", {
  prior <- RW()
  prior$specific$df <- NULL
  expect_identical(df_innov(prior), Inf)
  prior$specific["df"] <- list(NULL)
  expect_identical(df_innov(prior), Inf)
})

test_that("'df_innov' returns df when supplied", {
  prior <- RW()
  prior$specific$df <- 4
  expect_identical(df_innov(prior), 4)
  prior$specific$df <- Inf
  expect_identical(df_innov(prior), Inf)
})


## 'nm_sd_innov' --------------------------------------------------------------

test_that("'nm_sd_innov' works", {
  expect_identical(nm_sd_innov(RW()), "sd")
  expect_identical(nm_sd_innov(RW(df = 4)), "scale")
  expect_identical(nm_sd_innov(RW(df = Inf)), "scale")
  prior <- RW()
  prior$specific$df <- NULL
  expect_identical(nm_sd_innov(prior), "sd")
})

test_that("'nm_sd_innov_rw' works", {
  expect_identical(nm_sd_innov_rw(RW2_AR()), "sd_rw")
  expect_identical(nm_sd_innov_rw(RW2_AR(df = 4)), "scale_rw")
  expect_identical(nm_sd_innov_rw(RW2_AR1(sd = 0, df = Inf)), "scale_rw")
})


## 'dskellam' -----------------------------------------------------------------

test_that("'dskellam' degenerate cases: both mus are zero -> point mass at 0", {
  ans_obtained <- dskellam(0, mu1 = 0, mu2 = 0)
  ans_expected <- 1
  expect_equal(ans_obtained, ans_expected)
})

test_that("'dskellam' degenerate cases: one-sided Poisson when one mu is zero", {
  mu1 <- rep(0, 5)
  mu2 <- rep(3, 5)
  x <- -5:(-1)
  ans_obtained <- dskellam(x, mu1, mu2)
  ans_expected <- dpois(5:1, 3)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'dskellam' degenerate cases: one-sided Poisson when one mu is zero", {
  mu1 <- rep(3, 5)
  mu2 <- rep(0, 5)
  x <- 1:5
  ans_obtained <- dskellam(x, mu1, mu2)
  ans_expected <- dpois(1:5, 3)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'dskellam' basic properties: non-negativity and finite probabilities", {
  set.seed(1)
  x   <- sample(-50:50, size = 101, replace = TRUE)
  mu1 <- runif(101, min = 0, max = 20)
  mu2 <- runif(101, min = 0, max = 20)
  p <- dskellam(x, mu1, mu2)
  expect_true(all(is.finite(p)))
  expect_true(all(p >= 0))
  expect_true(all(p <= 1))
})

test_that("'dskellam' symmetry when mu1 == mu2", {
  mu <- 2.5
  x  <- -30:30
  p1 <- dskellam(x,  mu, mu)
  p2 <- dskellam(-x, mu, mu)
  expect_equal(p1, p2, tolerance = 1e-12)
})

test_that("'dskellam' matches closed-form for small (exact) regime", {
  # For small mu and moderate |x|, compare to Bessel-based formula
  mu1 <- c(0.8, 1.2, 2.0)
  mu2 <- c(0.7, 0.5, 2.5)
  x   <- c(-3L, 0L, 4L)
  # elementwise
  v  <- 2 * sqrt(mu1 * mu2)
  nu <- abs(x)
  # Use scaled Bessel: I_nu(v) = besselI(v, nu, TRUE) * exp(v)
  logp_ref <- -(mu1 + mu2) + 0.5 * x * (log(mu1) - log(mu2)) +
              log(besselI(v, nu, expon.scaled = TRUE)) + v
  pref <- exp(logp_ref)
  p <- dskellam(x, mu1, mu2)
  expect_equal(p, pref, tolerance = 1e-10)
})

test_that("'dskellam' vectorization: elementwise equals scalar calls", {
  x   <- -5:5
  mu1 <- rep(3, length(x))
  mu2 <- rep(2, length(x))
  p_vec <- dskellam(x, mu1, mu2)
  p_sca <- vapply(seq_along(x),
                  function(i) dskellam(x[i], mu1[i], mu2[i]),
                  numeric(1))
  expect_equal(p_vec, p_sca, tolerance = 0)  # exact identity expected
})

test_that("'dskellam' no NA/NaN around method-switch thresholds", {
  # Around internal thresholds: mu1+mu2 ~ 5, |x| ~ 30
  mu1 <- c(2.4, 2.6, 4.9, 5.1)
  mu2 <- c(2.6, 2.4, 0.1, -0)  # non-negative, last zero
  x   <- c(-31L, -29L, 30L, 31L)
  p <- dskellam(x, mu1, mu2)
  expect_true(all(is.finite(p)))
  expect_true(all(p >= 0))
})


## 'dskellam_approx' -----------------------------------------------------------

test_that("'dskellam_approx' works with large values", {
  set.seed(0)
  mu1 <- rep(30, 100)
  mu2 <- rep(10, 100)
  x <- rpois(n = 100, lambda = mu1) -
    rpois(n = 100, lambda = mu2)
  ans_obtained <- dskellam_approx(x = x, mu1 = mu1, mu2 = mu2)
  ans_expected <- exp(-mu1 - mu2) * (mu1/mu2)^(x/2) * besselI(2*sqrt(mu1*mu2),
                                                              abs(x))
  expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})


## 'dskellam_exact' -----------------------------------------------------------

test_that("'dskellam_exact' works with small values", {
  set.seed(0)
  mu1 <- rep(3, 100)
  mu2 <- rep(0.5, 100)
  x <- rpois(n = 100, lambda = mu1) -
    rpois(n = 100, lambda = mu2)
  ans_obtained <- dskellam_exact(x = x, mu1 = mu1, mu2 = mu2)
  ans_expected <- exp(-mu1 - mu2) * (mu1/mu2)^(x/2) * besselI(2*sqrt(mu1*mu2),
                                                              abs(x))
  expect_equal(ans_obtained, ans_expected)
})


## 'draw_true_given_obs_pois_skellam ------------------------------------------

test_that("'draw_true_given_obs_pois_skellam' returns single nonnegative integer", {
  set.seed(1)
  ans <- draw_true_given_obs_pois_skellam(y_obs = 10, lambda = 12, m = 15)
  expect_length(ans, 1L)
  expect_true(is.finite(ans))
  expect_true(is.integer(ans) || (is.numeric(ans) && ans == as.integer(ans)))
  expect_gte(ans, 0L)
})

test_that("'draw_true_given_obs_pois_skellam' chooses exact method when both lambda and m below threshold", {
  set.seed(2)
  lambda <- 10
  m <- 20
  y_obs <- 8L
  set.seed(0)
  ans_dispatch <- draw_true_given_obs_pois_skellam(y_obs, lambda, m)
  set.seed(0)
  ans_exact <- draw_true_given_obs_pois_skellam_exact(y_obs, lambda, m, window_sd = 8L)
  expect_identical(ans_dispatch, ans_exact)
})

test_that("'draw_true_given_obs_pois_skellam' chooses approx method when either lambda or m above threshold", {
  set.seed(3)
  # Make lambda large so approx branch is used
  lambda <- 100
  m <- 20
  y_obs <- 60L
  set.seed(0)
  ans_dispatch <- draw_true_given_obs_pois_skellam(y_obs, lambda, m)
  set.seed(0)
  ans_approx <- draw_true_given_obs_pois_skellam_approx(y_obs, lambda, m,
                                                        window_sd = 8L, p0_thresh = 0.01)
  expect_identical(ans_dispatch, ans_approx)
})

test_that("draw_true_given_obs_pois_skellam - negative y_obs handled correctly by truncation", {
  set.seed(4)
  # Negative observed value: final draw should always be >= 0
  ans <- draw_true_given_obs_pois_skellam(y_obs = -5, lambda = 10, m = 20)
  expect_gte(ans, 0L)
})


## 'draw_true_given_obs_pois_skellam_approx' ----------------------------------

test_that("'draw_true_given_obs_pois_skellam_approx' returns one nonnegative integer", {
  set.seed(1)
  ans <- draw_true_given_obs_pois_skellam_approx(
    y_obs = 37, lambda = 40, m = 20, window_sd = 6L, p0_thresh = 0.01
  )
  expect_length(ans, 1L)
  expect_true(is.finite(ans))
  expect_true(is.integer(ans) || (is.numeric(ans) && ans == as.integer(ans)))
  expect_gte(ans, 0L)
})

test_that("'draw_true_given_obs_pois_skellam_approx' works when far from boundary", {
  set.seed(0)
  y_obs <- 1000
  lambda <- 1000
  m <- 800
  mu_post <- lambda + (lambda / (lambda + 2*m)) * (y_obs - lambda)
  sd_post <- sqrt((lambda * 2*m) / (lambda + 2*m))
  draws <- replicate(200,
    draw_true_given_obs_pois_skellam_approx(y_obs, lambda, m, window_sd = 6L, p0_thresh = 0.01)
  )
  expect_true(all(draws >= 0))
  expect_lt(mean(draws == 0L), 0.01)
  expect_lt(abs(mean(draws) - mu_post), 0.2 * sd_post)
})

test_that("'draw_true_given_obs_pois_skellam_approx' works near boundary (mu_post small) or high p0", {
  set.seed(4)
  # Make mu_post small: lambda small, y not too large
  y_obs <- 2
  lambda <- 4
  m <- 20
  # Here mu_post ~ lambda + lambda/(lambda+2m)*(y-lambda) is small, near boundary
  draws <- replicate(400,
    draw_true_given_obs_pois_skellam_approx(y_obs, lambda, m, window_sd = 8L, p0_thresh = 0.05)
  )
  expect_true(all(draws >= 0))
  # Substantial mass near 0 expected
  expect_gt(mean(draws <= 1L), 0.1)
})

test_that("'draw_true_given_obs_pois_skellam_approx' empirical mean tracks Gaussian posterior mean (moderate case)", {
  testthat::skip_on_cran()  # Monte Carlo
  set.seed(5)
  y_obs <- 120
  lambda <- 100
  m <- 60
  mu_post <- lambda + (lambda / (lambda + 2*m)) * (y_obs - lambda)
  sd_post <- sqrt((lambda * 2*m) / (lambda + 2*m))
  n <- 5000
  draws <- replicate(n,
    draw_true_given_obs_pois_skellam_approx(y_obs, lambda, m, window_sd = 6L, p0_thresh = 0.01)
  )
  # Sampling error ~ sd / sqrt(n); allow a modest multiple
  tol <- 3 * sd_post / sqrt(n)
  expect_lt(abs(mean(draws) - mu_post), max(tol, 0.15))  # floor tolerance a bit for discreteness
})

test_that("draw_true_given_obs_pois_skellam_approx does not return NA/NaN/Inf in a few edge-y settings", {
  set.seed(6)
  params <- list(
    list(y = 0,   lam = 0.1, m = 0.1),
    list(y = 20,  lam = 5,   m = 40),
    list(y = 200, lam = 150, m = 10),
    list(y = 10,  lam = 300, m = 200)
  )
  for (p in params) {
    ans <- draw_true_given_obs_pois_skellam_approx(
      y_obs = p$y, lambda = p$lam, m = p$m, window_sd = 6L, p0_thresh = 0.02
    )
    expect_true(is.finite(ans))
    expect_gte(ans, 0L)
  }
})

test_that("'draw_true_given_obs_pois_skellam_approx' degenerate branch triggers with tiny sd and integer mean", {
  set.seed(1)
  y_obs <- 10L
  lambda <- 9.9                 # makes mu_post approx y_obs when m is tiny
  m <- 1e-30                    # makes var_post approx 0 (after epsilon floor)
  window_sd <- 8L
  p0_thresh <- 0.01
  # Run several times; if the window branch were non-degenerate it might sample
  # different integers, but in the degenerate case it always returns round(mu_post).
  out <- replicate(20, draw_true_given_obs_pois_skellam_approx(
    y_obs = y_obs, lambda = lambda, m = m,
    window_sd = window_sd, p0_thresh = p0_thresh
  ))
  # Compute the implied mu_post for the same inputs (mirrors the function)
  denom <- lambda + 2 * m
  mu_post  <- lambda + (lambda / denom) * (y_obs - lambda)
  expect_true(all(out == as.integer(round(max(0, mu_post)))),
              info = "Should always fall back to rounded mu_post in degenerate case")
})

test_that("'draw_true_given_obs_pois_skellam_approx' non-degenerate typical case samples around mu_post", {
  set.seed(2)
  y_obs <- 50L
  lambda <- 60
  m <- 40                        # gives a reasonable sd_post
  window_sd <- 8L
  p0_thresh <- 0.01
  out <- replicate(200, draw_true_given_obs_pois_skellam_approx(
    y_obs = y_obs, lambda = lambda, m = m,
    window_sd = window_sd, p0_thresh = p0_thresh
  ))
  expect_true(length(unique(out)) > 1,
              info = "Should not be degenerate; expect variability in draws")
  # sanity: outputs are non-negative integers and near mu_post
  denom <- lambda + 2 * m
  mu_post  <- lambda + (lambda / denom) * (y_obs - lambda)
  var_post <- (lambda * 2 * m) / denom
  sd_post  <- sqrt(max(var_post, .Machine$double.eps))
  expect_true(all(out >= 0))
  expect_true(median(out) >= mu_post - 2 * sd_post &&
              median(out) <= mu_post + 2 * sd_post)
})

test_that("'draw_true_given_obs_pois_skellam_approx' extreme tiny sd but non-integer mean still degenerates", {
  set.seed(3)
  # Make sd_post approx eps by taking lambda tiny and m tiny relative to lambda,
  # but keep mu_post extremely close to an integer + small offset.
  y_obs <- 10L
  lambda <- 10 - 1e-8            
  m <- 1e-30
  window_sd <- 8L
  p0_thresh <- 0.01
  out <- draw_true_given_obs_pois_skellam_approx(
    y_obs = y_obs, lambda = lambda, m = m,
    window_sd = window_sd, p0_thresh = p0_thresh
  )
  denom <- lambda + 2 * m
  mu_post  <- lambda + (lambda / denom) * (y_obs - lambda)
  expect_identical(out, round(max(0, mu_post)),
                   info = "Degenerate guard returns rounded mu_post")
})

test_that("'draw_true_given_obs_pois_skellam_approx' edge guards produce valid integer for m==0 or lambda<=0", {
  set.seed(4)
  y_obs <- 7L
  window_sd <- 8L
  p0_thresh <- 0.01
  out1 <- draw_true_given_obs_pois_skellam_approx(
    y_obs, lambda = 5, m = 0, window_sd, p0_thresh)
  out2 <- draw_true_given_obs_pois_skellam_approx(
    y_obs, lambda = 0, m = 3, window_sd, p0_thresh)
  expect_true(out1 %in% c(0L, y_obs))
  expect_true(out2 %in% c(0L, y_obs))
})


## 'draw_true_given_obs_pois_skellam_exact' -----------------------------------

test_that("'draw_true_given_obs_pois_skellam_exact' returns one nonnegative integer", {
  set.seed(1)
  ans <- draw_true_given_obs_pois_skellam_exact(
    y_obs = 7, lambda = 12, m = 6, window_sd = 8L
  )
  expect_length(ans, 1L)
  expect_true(is.finite(ans))
  expect_true(is.integer(ans) || (is.numeric(ans) && ans == as.integer(ans)))
  expect_gte(ans, 0L)
})

test_that("'draw_true_given_obs_pois_skellam_exact' - empirical posterior mean matches exact posterior mean (small/moderate case)", {
  set.seed(4)
  y_obs  <- 8L
  lambda <- 10
  m      <- 6
  # Build an exact posterior pmf over a generous finite window
  sdY <- sqrt(lambda + 2*m)
  L   <- max(0L, floor(y_obs - 8 * sdY))
  R   <- max(L + 1L, ceiling(max(y_obs + 8 * sdY, lambda + 8 * sqrt(lambda + 1))))
  xs  <- L:R
  # Unnormalized log weights:
  #   log w(x) = x log λ - log(x!) + log I_{|y-x|}(2m)
  nu   <- abs(y_obs - xs)
  logI <- log(besselI(2 * m, nu = nu, expon.scaled = TRUE)) + 2 * m
  logw <- xs * log(lambda) - lgamma(xs + 1) + logI
  M    <- max(logw)
  w    <- exp(logw - M)
  p    <- w / sum(w)
  exact_mean <- sum(xs * p)
  # Draw a bunch and compare means
  n <- 8000
  draws <- replicate(n, draw_true_given_obs_pois_skellam_exact(y_obs, lambda, m, window_sd = 8L))
  # MC standard error ~ sd/sqrt(n); set a practical tolerance with floor for discreteness
  tol <- max(sd(draws) / sqrt(n) * 4, 0.1)
  expect_lt(abs(mean(draws) - exact_mean), tol)
})

test_that("'draw_true_given_obs_pois_skellam_exact' - probability mass function is respected for a tiny case (enumeration check)", {
  set.seed(5)
  y_obs  <- 3L
  lambda <- 2
  m      <- 1
  # Build exact posterior over 0..K where K is modest (manual enumeration feasible)
  K  <- 20L
  xs <- 0:K
  nu <- abs(y_obs - xs)
  logI <- log(besselI(2 * m, nu = nu, expon.scaled = TRUE)) + 2 * m
  logw <- xs * log(lambda) - lgamma(xs + 1) + logI
  p <- exp(logw - max(logw)); p <- p / sum(p)
  # Empirical frequencies
  n <- 20000
  draws <- replicate(n, draw_true_given_obs_pois_skellam_exact(y_obs, lambda, m, window_sd = 8L))
  tab <- table(factor(draws, levels = xs)) / n
  # Compare over the bulk support (exclude far tail where p is tiny)
  keep <- p > 1e-4
  expect_lt(max(abs(tab[keep] - p[keep])), 0.02)  # 2% sup error over bulk is reasonable
})

test_that("'draw_true_given_obs_pois_skellam_exact' - no NA/NaN/Inf returned for a handful of edge-ish inputs", {
  set.seed(6)
  params <- list(
    list(y = 0L,  lam = 0.1, m = 0.1),
    list(y = 15L, lam = 4,   m = 10),
    list(y = 25L, lam = 12,  m = 6),
    list(y = 5L,  lam = 40,  m = 35)
  )
  for (p in params) {
    ans <- draw_true_given_obs_pois_skellam_exact(
      y_obs = p$y, lambda = p$lam, m = p$m, window_sd = 8L
    )
    expect_true(is.finite(ans))
    expect_gte(ans, 0L)
  }
})


## 'draw_true_given_obs_pois_skellam_exact' vs 'draw_true_given_obs_pois_skellam_approx' -----

# Helper: draw n samples from a 1-draw function
.draw_n <- function(fun, n, ...) {
  v <- integer(n)
  for (i in seq_len(n)) v[i] <- fun(...)
  v
}

# Helper: empirical CDF at integer grid
.emp_cdf <- function(x, grid = sort(unique(x))) {
  fx <- ecdf(x)
  fx(grid)
}

test_that("approx vs exact agree: moderate counts, near mean", {
  testthat::skip_on_cran()
  set.seed(101)
  y_obs  <- 28L
  lambda <- 30
  m      <- 20
  n      <- 4000
  approx_draws <- .draw_n(draw_true_given_obs_pois_skellam_approx, n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 6L, p0_thresh = 0.01)
  exact_draws  <- .draw_n(draw_true_given_obs_pois_skellam_exact,  n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 8L)
  # Validity
  expect_true(all(is.finite(approx_draws) & approx_draws >= 0))
  expect_true(all(is.finite(exact_draws)  & exact_draws  >= 0))
  # Means close (allow for MC noise + discreteness)
  tol_mean <- 0.15 + 3 * sd(exact_draws) / sqrt(n)
  expect_lt(abs(mean(approx_draws) - mean(exact_draws)), tol_mean)
  # Empirical CDF sup distance (on shared grid)
  grid <- sort(unique(c(approx_draws, exact_draws)))
  d_sup <- max(abs(.emp_cdf(approx_draws, grid) - .emp_cdf(exact_draws, grid)))
  expect_lt(d_sup, 0.06)   # 6% KS-like distance is tight for n=4000
})

test_that("approx vs exact agree: large counts", {
  testthat::skip_on_cran()
  set.seed(202)
  y_obs  <- 110L
  lambda <- 100
  m      <- 80
  n      <- 4000
  approx_draws <- .draw_n(draw_true_given_obs_pois_skellam_approx, n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 6L, p0_thresh = 0.01)
  exact_draws  <- .draw_n(draw_true_given_obs_pois_skellam_exact,  n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 8L)
  expect_true(all(approx_draws >= 0L & exact_draws >= 0L))
  tol_mean <- 0.2 + 3 * sd(exact_draws) / sqrt(n)
  expect_lt(abs(mean(approx_draws) - mean(exact_draws)), tol_mean)
  grid <- sort(unique(c(approx_draws, exact_draws)))
  d_sup <- max(abs(.emp_cdf(approx_draws, grid) - .emp_cdf(exact_draws, grid)))
  expect_lt(d_sup, 0.04)   # tighter with large counts
})

test_that("approx vs exact agree: boundary-ish (small mu_post, nontrivial mass at 0)", {
  testthat::skip_on_cran()
  set.seed(303)
  y_obs  <- 2L
  lambda <- 8
  m      <- 20
  n      <- 6000
  approx_draws <- .draw_n(draw_true_given_obs_pois_skellam_approx, n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 8L, p0_thresh = 0.05)
  exact_draws  <- .draw_n(draw_true_given_obs_pois_skellam_exact,  n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 8L)
  expect_true(all(approx_draws >= 0L & exact_draws >= 0L))
  # Compare mass at a few small points explicitly (0,1,2)
  for (k in 0:2) {
    p_a <- mean(approx_draws == k)
    p_e <- mean(exact_draws  == k)
    expect_lt(abs(p_a - p_e), 0.03)  # 3% absolute difference
  }
  # Mean tolerance a bit looser near boundary due to truncation/rounding
  tol_mean <- 0.25 + 4 * sd(exact_draws) / sqrt(n)
  expect_lt(abs(mean(approx_draws) - mean(exact_draws)), tol_mean)
  # Distribution closeness
  grid <- sort(unique(c(approx_draws, exact_draws)))
  d_sup <- max(abs(.emp_cdf(approx_draws, grid) - .emp_cdf(exact_draws, grid)))
  expect_lt(d_sup, 0.07)
})

test_that("approx vs exact agree: symmetric case around zero (uses windowing path)", {
  testthat::skip_on_cran()
  set.seed(404)
  # Symmetric Skellam with y near lambda gives mu_post near lambda
  y_obs  <- 15L
  lambda <- 15
  m      <- 15
  n      <- 5000
  approx_draws <- .draw_n(draw_true_given_obs_pois_skellam_approx, n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 7L, p0_thresh = 0.02)
  exact_draws  <- .draw_n(draw_true_given_obs_pois_skellam_exact,  n,
                          y_obs = y_obs, lambda = lambda, m = m,
                          window_sd = 8L)
  expect_true(all(approx_draws >= 0L & exact_draws >= 0L))
  tol_mean <- 0.2 + 3 * sd(exact_draws) / sqrt(n)
  expect_lt(abs(mean(approx_draws) - mean(exact_draws)), tol_mean)
  grid <- sort(unique(c(approx_draws, exact_draws)))
  d_sup <- max(abs(.emp_cdf(approx_draws, grid) - .emp_cdf(exact_draws, grid)))
  expect_lt(d_sup, 0.05)
})




## 'eval_prior_rhs' -----------------------------------------------------------

test_that("'eval_prior_rhs' evaluates in supplied environment", {
  env <- new.env()
  assign("my_s", 0.3, envir = env)
  ans <- eval_prior_rhs(rhs = quote(RW(s = my_s)), env = env)
  expect_s3_class(ans, "bage_prior_rwrandom")
  expect_identical(ans$specific$scale, 0.3)
})


## 'find_hidden_bage_fns' -----------------------------------------------------

test_that("'find_hidden_bage_fns' finds bage functions not visible from environment", {
  env <- new.env(parent = baseenv())
  expect_identical(find_hidden_bage_fns(rhs = quote(SVD_AR(HMD, s = sqrt(2))), env = env),
                   "SVD_AR")
})

test_that("'find_hidden_bage_fns' returns empty vector when bage functions visible", {
  env <- new.env(parent = asNamespace("bage"))
  expect_identical(find_hidden_bage_fns(rhs = quote(RW(s = 1)), env = env),
                   character())
  expect_identical(find_hidden_bage_fns(rhs = quote(no_such_fn(1)),
                                        env = new.env(parent = baseenv())),
                   character())
})


## 'insert_after' -------------------------------------------------------

test_that("'insert_after' works with data frames", {
  df <- data.frame(x = 1:3, y = 3:1)
  x <- 11:13
  nm_x = "new"
  ans_obtained <- insert_after(df = df,
                               nm_after = "x",
                               x = x,
                               nm_x = nm_x)
  ans_expected <- data.frame(x = 1:3, new = 11:13, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
  ans_obtained <- insert_after(df = df,
                               nm_after = "y",
                               x = x,
                               nm_x = nm_x)
  ans_expected <- data.frame(x = 1:3, y = 3:1, new = 11:13)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'insert_after' works with tibbles", {
  df <- tibble::tibble(x = 1:3, y = 3:1)
  x <- 11:13
  nm_x = "new"
  ans_obtained <- insert_after(df = df,
                               nm_after = "x",
                               x = x,
                               nm_x = nm_x)
  ans_expected <- tibble(x = 1:3, new = 11:13, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
  ans_obtained <- insert_after(df = df,
                               nm_after = "y",
                               x = x,
                               nm_x = nm_x)
  ans_expected <- tibble(x = 1:3, y = 3:1, new = 11:13)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'insert_after' puts variable last if nm_after not found", {
  df <- tibble::tibble(x = 1:3, y = 3:1)
  x <- 11:13
  nm_x = "new"
  ans_obtained <- insert_after(df = df,
                               nm_after = "not-included",
                               x = x,
                               nm_x = nm_x)
  ans_expected <- tibble(x = 1:3, y = 3:1, new = 11:13)
  expect_identical(ans_obtained, ans_expected)
})



## 'insert_before' -------------------------------------------------------

test_that("'insert_before' works with data frames", {
  df <- data.frame(x = 1:3, y = 3:1)
  x <- 11:13
  nm_x = "new"
  ans_obtained <- insert_before(df = df,
                                nm_before = "x",
                                x = x,
                                nm_x = nm_x)
  ans_expected <- data.frame(new = 11:13, x = 1:3, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
  ans_obtained <- insert_before(df = df,
                                nm_before = "y",
                                x = x,
                                nm_x = nm_x)
  ans_expected <- data.frame(x = 1:3, new = 11:13, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'insert_before' works with tibbles", {
  df <- tibble::tibble(x = 1:3, y = 3:1)
  x <- 11:13
  nm_x = "new"
  ans_obtained <- insert_before(df = df,
                                nm_before = "x",
                                x = x,
                                nm_x = nm_x)
  ans_expected <- tibble(new = 11:13, x = 1:3, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
  ans_obtained <- insert_before(df = df,
                                nm_before = "y",
                                x = x,
                                nm_x = nm_x)
  ans_expected <- tibble(x = 1:3, new = 11:13, y = 3:1)
  expect_identical(ans_obtained, ans_expected)
})


## 'is_not_testing_or_snapshot' -----------------------------------------------

test_that("'is_not_testing_or_snapshot' is FALSE in a test", {
  expect_false(is_not_testing_or_snapshot())
})


## 'is_same_class' ------------------------------------------------------------

test_that("'is_same_class' returns TRUE when classes same", {
    expect_true(is_same_class(AR1(), AR1()))
    expect_true(is_same_class(1L, 2L))
})

test_that("'is_same_class' returns FALSE when classes different", {
    expect_false(is_same_class(AR1(), N()))
    expect_false(is_same_class(1L, FALSE))
})


## 'log_skellam_safe' ---------------------------------------------------------

test_that("'log_skellam_safe' gives correct answer with valid inputs", {
  ref_log_skellam <- function(k, m) {
    # Symmetric Skellam: P(U=k) = exp(-2m) I_|k|(2m)
    # Using scaled Bessel: log P = log( I_nu(2m) * exp(-2m) )
    if (m == 0) {
      return(ifelse(k == 0, 0, -Inf))
    }
    nu <- abs(as.integer(k))
    val <- log(besselI(2 * m, nu = nu, expon.scaled = TRUE))
    # Replace non-finite with -Inf (true probability zero)
    val[!is.finite(val)] <- -Inf
    val
  }
  m <- 3
  k <- 0:30
  thr <- 1000L # ensure bessel branch is used entirely
  ans_obtained <- log_skellam_safe(x = k, m = m, threshold = thr)
  ans_expected <- vapply(k, ref_log_skellam, numeric(1), m = m)
  expect_length(ans_obtained, length(k))
  expect_true(all(is.finite(ans_obtained)))  # all finite for m>0 on scaled-bessel
  expect_equal(ans_obtained, ans_expected, tolerance = 1e-12)
})

test_that("log_skellam_safe is symmetric in k", {
  m <- 2.5
  k <- -30:30
  thr <- 1000L
  ans_expected <- log_skellam_safe(x = abs(k), m = m, threshold = thr)
  ans_obtained <- log_skellam_safe(x = k, m = m, threshold = thr)
  expect_equal(ans_obtained, ans_expected, tolerance = 1e-12)
})

test_that("no NaN produced; only -Inf for true zero-prob cases", {
  m <- 0.7
  k <- c(0:10, 100, 500, 1000)
  thr <- 50L
  got <- log_skellam_safe(x = k, m = m, threshold = thr)
  expect_false(any(is.nan(got)))
  # For m>0, scaled-bessel/approx should be finite (not -Inf),
  # though extreme cases may return very negative but finite values.
  expect_true(all(is.finite(got)))
})

test_that("handles m = 0 edge case as point mass at k = 0", {
  m <- 0
  k <- -5:5
  thr <- 10L
  # Expect log pmf is 0 at k=0, -Inf otherwise
  got <- log_skellam_safe(x = k, m = m, threshold = thr)
  expect_equal(got[k == 0], 0)
  expect_true(all(is.infinite(got[k != 0]) & got[k != 0] < 0))
})

test_that("vectorization and length are correct", {
  m <- 4
  k <- sample(-100:100, size = 37)
  thr <- 25L
  got <- log_skellam_safe(x = k, m = m, threshold = thr)
  expect_length(got, length(k))
  # symmetry per-element
  got_sym <- log_skellam_safe(x = -k, m = m, threshold = thr)
  expect_equal(got, got_sym, tolerance = 0.01)
})

test_that("monotonic decrease away from 0 (unimodality check)", {
  m <- 3
  k <- 0:50
  thr <- 1000L
  g0 <- log_skellam_safe(x = k, m = m, threshold = thr)
  # non-increasing as k grows from 0
  expect_true(all(diff(g0) <= 1e-6))
})


## 'make_scaled_eigen' --------------------------------------------------------

## See also tests for rvnorm_eigen

test_that("'make_scaled_eigen' works with positive definite matrix", {
    set.seed(0)
    prec <- solve(crossprod(matrix(rnorm(25), 5)))
    ans <- make_scaled_eigen(prec)
    expect_identical(dim(ans), dim(prec))
})

test_that("'make_scaled_eigen' works with non-negative definite matrix", {
    set.seed(0)
    prec <- solve(crossprod(matrix(rnorm(25), 5)))
    prec[5,] <- 0
    prec[,5] <- 0
    ans <- make_scaled_eigen(prec)
    expect_identical(dim(ans), dim(prec))
})


## 'pacf_to_ar' ---------------------------------------------------------------

test_that("'pacf_to_ar' returns partial autocorrelation unchanged with one lag", {
  r <- matrix(c(-0.9, 0, 0.5, 0.98), nrow = 1)
  expect_identical(pacf_to_ar(r), r)
})

test_that("'pacf_to_ar' gives hand-calculated values with two and three lags", {
  r1 <- c(0.5, -0.3)
  r2 <- c(-0.4, 0.8)
  r3 <- c(0.2, -0.6)
  ans_obtained <- pacf_to_ar(rbind(r1, r2))
  ans_expected <- rbind(r1 * (1 - r2), r2)
  expect_equal(unname(ans_obtained), unname(ans_expected))
  ans_obtained <- pacf_to_ar(rbind(r1, r2, r3))
  ans_expected <- rbind(r1 * (1 - r2) - r3 * r2,
                        r2 - r3 * r1 * (1 - r2),
                        r3)
  expect_equal(unname(ans_obtained), unname(ans_expected))
})

test_that("'pacf_to_ar' is inverted by 'stats::ARMAacf'", {
  set.seed(0)
  n_coef <- 5L
  r <- matrix(runif(n_coef * 20, min = -0.95, max = 0.95), nrow = n_coef)
  phi <- pacf_to_ar(r)
  for (i in seq_len(ncol(r))) {
    r_back <- stats::ARMAacf(ar = phi[, i], lag.max = n_coef, pacf = TRUE)
    expect_equal(r_back, r[, i])
  }
})

test_that("'pacf_to_ar' gives stationary coefficients, including near boundary", {
  set.seed(0)
  for (n_coef in 2:6) {
    r <- matrix(runif(n_coef * 50, min = -0.99, max = 0.99), nrow = n_coef)
    r[, 1] <- 0.99
    r[, 2] <- -0.99
    phi <- pacf_to_ar(r)
    min_root <- apply(phi, 2, function(x) min(Mod(polyroot(c(1, -x)))))
    expect_true(all(min_root > 1))
  }
})

test_that("'pacf_to_ar' keeps dimnames and works with one draw", {
  r <- matrix(c(0.5, -0.4), nrow = 2, dimnames = list(c("coef1", "coef2"), NULL))
  ans <- pacf_to_ar(r)
  expect_identical(dimnames(ans), dimnames(r))
  expect_equal(ans[, 1], c(coef1 = 0.7, coef2 = -0.4))
})


## 'paste_dot' ----------------------------------------------------------------

test_that("'paste_dot' works with valid inputs", {
  expect_identical(paste_dot(1:3, 3:1), c("1.3", "2.2", "3.1"))
})


## 'rbinom_guarded' ------------------------------------------------------------

test_that("'rbinom_guarded' works when values below threshold - size, prob both rvec", {
  set.seed(0)
  prob <- rvec::rvec_dbl(matrix(runif(n = 200), nrow = 10))
  size <- rvec::rvec_int(matrix(rpois(n = 200, lambda = 10), nrow = 10))
  set.seed(1)
  ans_obtained <- rbinom_guarded(size = size, prob = prob)
  set.seed(1)
  ans_expected <- rvec::rbinom_rvec(n = 10, size = size, prob = prob)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rbinom_guarded' works when values below threshold - size rvec, prob numeric", {
  set.seed(0)
  prob <- runif(n = 10)
  size <- rvec::rvec_int(matrix(rpois(n = 200, lambda = 10), nrow = 10))
  set.seed(1)
  ans_obtained <- rbinom_guarded(size = size, prob = prob)
  set.seed(1)
  ans_expected <- rvec::rbinom_rvec(n = 10, size = size, prob = prob)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rbinom_guarded' works when values below threshold - size numeric, prob rvec", {
  set.seed(0)
  prob <- rvec::rvec_dbl(matrix(runif(n = 200), nrow = 10))
  size <- rpois(n = 10, lambda = 10)
  set.seed(1)
  ans_obtained <- rbinom_guarded(size = size, prob = prob)
  set.seed(1)
  ans_expected <- rvec::rbinom_rvec(n = 10, size = size, prob = prob)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rbinom_guarded' works when values below threshold - size, prob both numeric", {
  set.seed(0)
  prob <- runif(n = 200)
  size <- rpois(n = 200, lambda = 10) 
  set.seed(1)
  ans_obtained <- rbinom_guarded(size = size, prob = prob)
  set.seed(1)
  ans_expected <- as.double(rbinom(n = 200, size = size, prob = prob))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rbinom_guarded' works when values above threshold - size, prob both rvec", {
  set.seed(0)
  size <- rvec::rvec_dbl(matrix(rpois(n = 200, lambda = 100), nrow = 10))
  size[10] <- 1e10
  prob <- c(rvec::rvec_dbl(matrix(runif(n = 180), nrow = 9)), 0.9)
  set.seed(1)
  expect_warning(
    ans_obtained <- rbinom_guarded(size = size, prob = prob),
    "Large values for `size` \\* `prob` used to generate binomial variates."
  )
  set.seed(1)
  ans_expected <- c(rvec::rbinom_rvec(n = 9,
                                      size = size[1:9],
                                      prob = prob[1:9]),
                    0.9 * 1e10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rbinom_guarded' throws error when size, prob different lengths", {
  set.seed(0)
  prob <- rvec::rvec_dbl(matrix(runif(n = 200), nrow = 10))
  size <- rpois(n = 9, lambda = 10)
  expect_error(rbinom_guarded(size = size, prob = prob),
               "Internal error")
})


## 'rmvn_from_sparse_Ch' ------------------------------------------------------

test_that("rmvn_from_sparse_CH: basic LL path works and shapes are correct", {
  set.seed(1)
  # Small sparse precision: tri-diagonal SPD
  n  <- 5L
  D  <- Matrix::Diagonal(n, 2)
  E  <- Matrix::bandSparse(n, n, k = c(-1, 1), diagonals = list(rep(-1, n-1), rep(-1, n-1)))
  Q  <- Matrix::forceSymmetric(D - 0.4 * E, uplo = "L")  # strictly PD
  CH <- Matrix::Cholesky(Q, LDL = FALSE, perm = TRUE, super = NA)
  mu     <- seq_len(n) * 0.1
  n_draw <- 200L
  draws <- rmvn_from_sparse_CH(CH = CH, mu = mu, n_draw = n_draw, prec = Q)
  # Columns are draws (matches rmvnorm_chol contract in your code)
  expect_type(draws, "double")
  expect_equal(dim(draws), c(n, n_draw))
  # Quick sanity: sample mean close-ish to mu
  sm <- rowMeans(draws)
  expect_lt(max(abs(sm - mu)), 0.2)
})

test_that("rmvn_from_sparse_CH: empirical mean/cov roughly match target", {
  set.seed(2)
  n  <- 6L
  D  <- Matrix::Diagonal(n, 2)
  E  <- Matrix::bandSparse(n, n, k = c(-1, 1), diagonals = list(rep(-0.6, n-1), rep(-0.6, n-1)))
  Q  <- Matrix::forceSymmetric(D - E, uplo = "L")  # PD (diagonally dominant)
  CH <- Matrix::Cholesky(Q, LDL = FALSE, perm = TRUE, super = NA)
  mu     <- rep(0, n)
  n_draw <- 1500L  # keep light for CRAN
  draws <- rmvn_from_sparse_CH(CH = CH, mu = mu, n_draw = n_draw, prec = Q)
  # Mean ~ mu
  sm <- rowMeans(draws)
  expect_lt(max(abs(sm - mu)), 0.08)
  # Covariance ~ solve(Q) on diagonal (coarse check to avoid dense solve cost)
  # If you can afford it, use as.matrix(solve(Q)); here we check a few entries.
  Sig_diag_target <- 1 / Matrix::diag(Q)  # rough lower bound; diagonal of inverse is <= 1/diag(Q) generally
  Sig_hat_diag    <- apply(draws, 1, var)
  expect_true(all(Sig_hat_diag > 0))
  expect_lt(max(abs(Sig_hat_diag - Sig_diag_target)), 0.2)  # loose tolerance
})

test_that("rmvn_from_sparse_CH: LDL fallback triggers when LL path fails (mocked)", {
  set.seed(3)
  n  <- 5L
  Q  <- Matrix::Diagonal(n, 1)
  CH <- Matrix::Cholesky(Q, LDL = FALSE, perm = TRUE, super = NA)
  mu <- rep(0, n)
  # Stateful stub: first call (LL) errors; second call (LDL) succeeds
  calls <- 0L
  stub_fun <- function(n, mu, CH, prec) {
    calls <<- calls + 1L
    if (calls == 1L) stop("boom: LL failed")
    # Return n rows (draws) x length(mu) cols, as rmvn.sparse does
    matrix(0, nrow = n, ncol = length(mu))
  }
  mockery::stub(rmvn_from_sparse_CH, "sparseMVN::rmvn.sparse", stub_fun)
  draws <- rmvn_from_sparse_CH(CH = CH, mu = mu, n_draw = n, prec = Q)
  expect_equal(dim(draws), c(n, n))
})

test_that("rmvn_from_sparse_CH: dense fallback triggers when LL and LDL both fail (mocked)", {
  skip_if(utils::packageVersion("Matrix") < "1.6.0")
  set.seed(4)
  n  <- 4L
  Q  <- Matrix::Diagonal(n, 2)
  CH <- Matrix::Cholesky(Q, LDL = FALSE, perm = TRUE, super = NA)
  mu <- rep(0, n)
  # Force BOTH rmvn.sparse calls to fail
  mockery::stub(
    rmvn_from_sparse_CH,
    "sparseMVN::rmvn.sparse",
    function(...) stop("boom: both fail")
  )
  draws <- rmvn_from_sparse_CH(CH = CH, mu = mu, n_draw = 10L, prec = Q)
  expect_equal(dim(draws), c(n, 10L))
  # Basic sanity: not all NAs
  expect_false(any(!is.finite(draws)))
})

test_that("rmvn_from_sparse_CH throws error with invalid CH", {
  set.seed(1)
  # Small sparse precision: tri-diagonal SPD
  n  <- 5L
  D  <- Matrix::Diagonal(n, 2)
  E  <- Matrix::bandSparse(n, n, k = c(-1, 1), diagonals = list(rep(-1, n-1), rep(-1, n-1)))
  Q  <- Matrix::forceSymmetric(D - 0.4 * E, uplo = "L")  # strictly PD
  CH <- Matrix::Cholesky(Q, LDL = FALSE, perm = TRUE, super = NA)
  mu     <- seq_len(n) * 0.1
  n_draw <- 200L
  expect_error(rmvn_from_sparse_CH(CH = "wrong", mu = mu, n_draw = n_draw, prec = Q),
               "Internal error")
})


## 'rmvnorm_chol' -------------------------------------------------------------

test_that("rmvnorm_chol returns correct dimensions and preserves mean recycling", {
  n <- 7L
  mean <- c(1.2, -0.3, 4.0)
  n_val <- length(mean)
  Q <- diag(n_val)  # precision
  CH <- Matrix::Cholesky(Matrix::Matrix(Q, sparse = TRUE))
  X <- rmvnorm_chol(n = n, mean = mean, CH = CH)
  expect_identical(dim(X), c(n_val, n))
})

test_that("rmvnorm_chol gives identity covariance when precision is identity", {
  set.seed(1)
  n <- 40000L
  mean <- c(0, 0, 0)
  n_val <- length(mean)
  Q <- diag(n_val)  # Sigma = I
  CH <- Matrix::Cholesky(Matrix::Matrix(Q, sparse = TRUE))
  X <- rmvnorm_chol(n = n, mean = mean, CH = CH)
  # sample mean close to mean
  expect_equal(rowMeans(as.matrix(X)), mean, tolerance = 0.02)
  # sample covariance close to I
  S <- stats::cov(t(as.matrix(X)))
  expect_equal(diag(S), rep(1, n_val), tolerance = 0.03)
  expect_equal(S[lower.tri(S)], rep(0, n_val * (n_val - 1) / 2), tolerance = 0.03)
})

test_that("rmvnorm_chol matches target covariance for a nontrivial precision matrix", {
  set.seed(2)
  n <- 80000L
  mean <- c(0.5, -1.0, 2.0)
  n_val <- length(mean)
  # Construct SPD precision Q
  A <- matrix(c(2, 0.3, -0.2,
                0.3, 1.5, 0.4,
                -0.2, 0.4, 1.8), n_val, n_val, byrow = TRUE)
  Q <- crossprod(A)  # SPD
  Sigma <- solve(Q)
  CH <- Matrix::Cholesky(Matrix::Matrix(Q, sparse = TRUE), perm = FALSE)
  X <- rmvnorm_chol(n = n, mean = mean, CH = CH)
  expect_equal(rowMeans(as.matrix(X)), mean, tolerance = 0.02)
  S <- stats::cov(t(as.matrix(X)))
  expect_equal(S, Sigma, tolerance = 0.03)
})

test_that("rmvnorm_chol is reproducible under set.seed()", {
  n <- 5L
  mean <- c(1, 2)
  Q <- diag(2)
  CH <- Matrix::Cholesky(Matrix::Matrix(Q, sparse = TRUE))
  set.seed(123)
  X1 <- rmvnorm_chol(n = n, mean = mean, CH = CH)
  set.seed(123)
  X2 <- rmvnorm_chol(n = n, mean = mean, CH = CH)
  expect_identical(X1, X2)
})

test_that("rmvnorm_chol errors on nonconformable mean/precision", {
  skip_if_not_installed("Matrix")
  n <- 3L
  mean <- c(0, 0, 0)
  Q_bad <- diag(2)  # wrong dimension
  CH_bad <- Matrix::Cholesky(Matrix::Matrix(Q_bad, sparse = TRUE))
  expect_error(rmvnorm_chol(n = n, mean = mean, CH = CH_bad))
})


## 'rpois_guarded' ------------------------------------------------------------

test_that("'rpois_guarded' works when values below threshold - rvec", {
  set.seed(0)
  lambda <- rvec::rvec_dbl(matrix(runif(n = 200, max = 100), nrow = 10))
  set.seed(1)
  ans_obtained <- rpois_guarded(lambda = lambda)
  set.seed(1)
  ans_expected <- rvec::rpois_rvec(n = 10, lambda = lambda)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rpois_guarded' works when values below threshold - numeric", {
  set.seed(0)
  lambda <- runif(n = 200, max = 100)
  set.seed(1)
  ans_obtained <- rpois_guarded(lambda = lambda)
  set.seed(1)
  ans_expected <- as.double(rpois(n = 200, lambda = lambda))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rpois_guarded' works when values above threshold - rvec", {
  set.seed(0)
  lambda <- rvec::rvec_dbl(matrix(runif(n = 200, max = 100), nrow = 10))
  lambda[10] <- 1e9
  set.seed(1)
  expect_warning(
    ans_obtained <- rpois_guarded(lambda = lambda),
    "Large values for `lambda` used to generate Poisson variates."
  )
  set.seed(1)
  ans_expected <- c(rvec::rpois_rvec(n = 9, lambda = lambda[1:9]), 1e9)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'rpois_guarded' works when values above threshold - numeric", {
  set.seed(0)
  lambda <- runif(n = 200, max = 100)
  lambda[10] <- 1e9
  set.seed(1)
  expect_warning(
    ans_obtained <- rpois_guarded(lambda = lambda),
    "Large values for `lambda` used to generate Poisson variates."
  )
  set.seed(1)
  ans_expected <- rep(1e9, times = 200)
  ans_expected[-10] <- rpois(n = 199, lambda = lambda[-10])
  expect_identical(ans_obtained, ans_expected)
})


## 'rvec_to_mean' -------------------------------------------------------------

test_that("'rvec_to_mean' works with valid inputs", {
  data <- tibble::tibble(a = 1:3,
                         b = rvec::rvec(matrix(1:12, nr = 3)),
                         c = rvec::rvec(matrix(FALSE, nr = 3, nc = 2)),
                         d = c("a", "b", "c"))
  ans_obtained <- rvec_to_mean(data)
  ans_expected <- tibble::tibble(a = 1:3,
                         b = rowMeans(matrix(1:12, nr = 3)),
                         c = rowMeans(matrix(FALSE, nr = 3, nc = 2)),
                         d = c("a", "b", "c"))
  expect_identical(ans_obtained, ans_expected)
})


# 'safe_chol_prec' ------------------------------------------------------------

test_that("'safe_chol_prec' - exact symmetric SPD factors without warnings", {
  library(Matrix)
  Q <- forceSymmetric(Matrix(matrix(c(4,1,0,
                                      1,3,0,
                                      0,0,2), 3, 3, byrow = TRUE)))
  expect_no_warning({
    CH <- safe_chol_prec(Q, max_jitter = 1e-6)
    expect_s4_class(CH, "CHMfactor")
  })
})

test_that("'safe_chol_prec' - moderate asymmetry emits a warning then succeeds", {
  library(Matrix)
  # Start symmetric SPD
  S <- forceSymmetric(Matrix(matrix(c(4, 1, 0,
                                      1, 3, 0,
                                      0, 0, 2), 3, 3, byrow = TRUE)))
  # Introduce small antisymmetric mismatch (moderate by default thresholds)
  S_mod <- S
  S_mod[1, 2] <- S_mod[1, 2] + 5e-9  # break symmetry slightly
  expect_warning(
    {
      CH <- safe_chol_prec(S_mod, max_jitter = 1e-6)
      expect_s4_class(CH, "CHMfactor")
    },
    "Precision matrix returned by TMB is moderately asymmetric."
  )
})

test_that("'safe_chol_prec' - severe asymmetry aborts with cli error", {
  library(Matrix)
  S <- forceSymmetric(Matrix(matrix(c(4, 1, 0,
                                      1, 3, 0,
                                      0, 0, 2), 3, 3, byrow = TRUE)))
  S_sev <- S
  S_sev[1, 2] <- S_sev[1, 2] + 1e-3  # large antisymmetric mismatch
  expect_error(
    safe_chol_prec(S_sev, max_jitter = 1e-6),
    "Internal error: precision matrix estimated by TMB is severely asymmetric",
  )
})

test_that("'safe_chol_prec' - singular but symmetric matrices trigger ridge warning and then succeed", {
  library(Matrix)
  # Graph Laplacian for a path graph with n nodes (singular, rank n-1)
  n <- 20L
  d <- c(1, rep(2, n - 2), 1)
  Q <- bandSparse(n, k = 0,  diag = list(d)) +
       bandSparse(n, k = 1,  diag = list(rep(-1, n - 1))) +
       bandSparse(n, k = -1, diag = list(rep(-1, n - 1)))
  Q <- forceSymmetric(Q)
  # Expect a warning, then success
  expect_warning(
    {
      CH <- safe_chol_prec(Q, max_jitter = 1e-4)
      expect_s4_class(CH, "CHMsimpl")
    },
    "Cholesky factorization"
  )
})

test_that("safe_chol_prec aborts when jitter exceeds max_jitter", {
  # Symmetric, singular matrix -> Cholesky fails at jitter == 0
  Q0 <- Matrix(matrix(c(1, 1,
                        1, 1), 2, 2), sparse = FALSE)
  Q0 <- forceSymmetric(Q0, uplo = "L")
  # Pick max_jitter below the first increment (1e-12)
  max_jitter <- 1e-13
  expect_error(
    safe_chol_prec(Q0, max_jitter = max_jitter),
    regexp = "Can't do Cholesky factorization of the precision matrix.",
    class = "bage_error_chol"
  )
})


## 'rvec_matmult' -------------------------------------------------------------

test_that("two branches of 'rvec_matmult' give same answer", {
  testthat::skip_if(getRversion() < "4.3.0")
  A <- matrix(1:9, nr = 3)
  x <- rvec::rvec(matrix(1:30, nr = 3))
  expect_equal(rvec_matmult(A, x, use_new_matrixops = TRUE),
               rvec_matmult(A, x, use_new_matrixops = FALSE))
})

test_that("old branch of 'rvec_matmult' works", {
  A <- matrix(1:9, nrow = 3)
  x <- rvec::rvec(matrix(1:30, nrow = 3))
  ans <- rvec_matmult(A, x, use_new_matrixops = FALSE)
  expect_s3_class(ans, "rvec")
})       


## 'sample_post_binom_betabinom' ----------------------------------------------

test_that("basic valid inputs work and return integers", {
  set.seed(123)
  n <- c(5, 10)
  y <- c(2, 4)
  mu <- c(0.5, 0.3)
  xi <- c(1, 2)
  pi <- c(0.7, 0.8)
  draws <- sample_post_binom_betabinom(n, y, mu, xi, pi)
  # correct length
  expect_length(draws, length(n))
  # numeric and integer-valued
  expect_true(is.numeric(draws))
  expect_true(all(draws == as.integer(draws)))
  # within allowed range
  expect_true(all(draws >= y & draws <= n))
})

test_that("returns NA when any input element is NA", {
  set.seed(123)
  out <- sample_post_binom_betabinom(n = c(5, NA),
                                     y = c(2, 1),
                                     mu = c(0.5, 0.4),
                                     xi = c(1, 1),
                                     pi = c(0.7, 0.7))
  expect_true(is.na(out[2]))
})

test_that("errors for non-integer n or y", {
  expect_error(sample_post_binom_betabinom(n = c(5.5, 10),
                                           y = c(2, 4),
                                           mu = c(0.5, 0.3),
                                           xi = c(1, 2),
                                           pi = c(0.7, 0.8)))
  expect_error(sample_post_binom_betabinom(n = c(5, 10),
                                           y = c(2.2, 4),
                                           mu = c(0.5, 0.3),
                                           xi = c(1, 2),
                                           pi = c(0.7, 0.8)))
})

test_that("errors for mu, xi, pi out of range", {
  expect_error(sample_post_binom_betabinom(n = 5,
                                           y = 2,
                                           mu = 1.5,
                                           xi = 1,
                                           pi = 0.5))
  expect_error(sample_post_binom_betabinom(n = 5,
                                           y = 2,
                                           mu = 0.5,
                                           xi = -1,
                                           pi = 0.5))
  expect_error(sample_post_binom_betabinom(n = 5,
                                           y = 2,
                                           mu = 0.5,
                                           xi = 1,
                                           pi = 1.5))
})

test_that("works with vectorised inputs", {
  set.seed(42)
  n <- 4:6
  y <- 1:3
  mu <- rep(0.4, 3)
  xi <- rep(1, 3)
  pi <- rep(0.8, 3)
  draws <- sample_post_binom_betabinom(n, y, mu, xi, pi)
  expect_length(draws, 3)
  expect_true(all(draws >= y & draws <= n))
})


## 'sample_post_binom_betabinom_inner' ----------------------------------------

test_that("returns NA when any argument is NA", {
  expect_true(is.na(sample_post_binom_betabinom_inner(NA, 1, 0.5, 1, 0.8)))
  expect_true(is.na(sample_post_binom_betabinom_inner(10, NA, 0.5, 1, 0.8)))
  expect_true(is.na(sample_post_binom_betabinom_inner(10, 1, NA, 1, 0.8)))
  expect_true(is.na(sample_post_binom_betabinom_inner(10, 1, 0.5, NA, 0.8)))
  expect_true(is.na(sample_post_binom_betabinom_inner(10, 1, 0.5, 1, NA)))
})

test_that("returns y when y == n", {
  expect_equal(sample_post_binom_betabinom_inner(5, 5, 0.5, 1, 0.8), 5)
  expect_equal(sample_post_binom_betabinom_inner(10, 10, 0.2, 0.5, 0.1), 10)
})

test_that("output is always between y and n inclusive", {
  set.seed(123)
  draws <- replicate(100,
                     sample_post_binom_betabinom_inner(10, 3, 0.5, 1, 0.8))
  expect_true(all(draws >= 3 & draws <= 10))
})

test_that("function returns an integer", {
  set.seed(123)
  out <- sample_post_binom_betabinom_inner(10, 2, 0.3, 1, 0.7)
  expect_true(is.integer(out))
})

test_that("weights are non-degenerate", {
  # should not always return the same value unless forced (like y==n)
  set.seed(123)
  draws <- replicate(200,
                     sample_post_binom_betabinom_inner(15, 5, 0.5, 1, 0.5))
  expect_gt(length(unique(draws)), 1)
})

test_that("extreme pi values behave sensibly", {
  set.seed(123)
  draws1 <- replicate(100, sample_post_binom_betabinom_inner(10, 3, 0.5, 1, pi = 0.0001))
  draws2 <- replicate(100, sample_post_binom_betabinom_inner(10, 3, 0.5, 1, pi = 0.9999))
  expect_true(all(draws1 >= 3 & draws1 <= 10))
  expect_true(all(draws2 >= 3 & draws2 <= 10))
})

test_that("recovers distribution", {
  testthat::skip_on_cran()
  set.seed(0)
  n <- 1000
  mu <- 0.4
  xi <- 3
  pi <- 0.9
  n_iter <- 10000
  x_true <- numeric(n_iter)
  x_post <- numeric(n_iter)
  for (i in seq_len(n_iter)) {
    p <- rbeta(n = 1, shape1 = mu/xi, shape2 = (1-mu)/xi)
    x <- rbinom(n = 1, size = n, prob = p)
    y <- rbinom(n = 1, size = x, prob = pi)
    xx <- sample_post_binom_betabinom_inner(n = n,
                                            y = y,
                                            mu = mu,
                                            xi = xi,
                                            pi = pi)
    x_true[i] <- x
    x_post[i] <- xx
  }
  expect_equal(mean(x_true), mean(x_post), tolerance = 0.01)
  expect_equal(sd(x_true), sd(x_post), tolerance = 0.01)
})


## 'split_matrix_rows' --------------------------------------------------------

test_that("'split_matrix_rows' works with valid inputs", {
  m <- matrix(1:12, nrow = 4)
  nrows <- c(1L, 2L, 1L)
  ans_obtained <- split_matrix_rows(m = m, nrows = nrows)
  ans_expected <- list(matrix(c(1L, 5L, 9L), nr = 1L),
                       matrix(c(2L, 6L, 10L, 3L, 7L, 11L),
                              nr = 2L,
                              byrow = TRUE),
                       matrix(c(4L, 8L, 12L), nr = 1L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'split_matrix_rows' works with single column", {
  m <- matrix(1:12, nrow = 12)
  nrows <- c(2, 4, 6)
  ans_obtained <- split_matrix_rows(m = m, nrows = nrows)
  ans_expected <- list(matrix(1:2, nr = 2),
                       matrix(3:6, nr = 4),
                       matrix(7:12, nr = 6))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'split_matrix_rows' works with single row", {
  m <- matrix(1:12, nrow = 1)
  nrows <- 1L
  ans_obtained <- split_matrix_rows(m = m, nrows = nrows)
  ans_expected <- list(matrix(1:12, nr = 1))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'split_matrix_rows' throws expected error", {
  m <- matrix(1:12, nrow = 1)
  nrows <- 2L
  expect_error(split_matrix_rows(m = m, nrows = nrows),
               "Internal error")
})


## 'split_vector_lengths' -----------------------------------------------------

test_that("'split_vector_lengths' works with valid inputs", {
  v <- 2:13
  lengths <- c(3, 1, 8)
  ans_obtained <- split_vector_lengths(v = v, lengths = lengths)
  ans_expected <- list(2:4, 5L, 6:13)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'split_vector_lengths' throws expected error", {
  v <- 2:13
  lengths <- c(3, 1, 9)
  expect_error(split_vector_lengths(v = v, lengths = lengths),
               "Internal error")
})


## 'symmetry_grade' -----------------------------------------------------------

test_that("'symmetry_grade' exactly symmetric matrices grade as 'near' (dense and sparse)", {
  library(Matrix)
  # Dense base matrix (not a Matrix object)
  A_dense <- matrix(c(2, 1, 1,
                      1, 3, 0,
                      1, 0, 4), 3, 3, byrow = TRUE)
  expect_identical(symmetry_grade(A_dense), "near")
  # Sparse symmetric (identity)
  I5 <- Diagonal(5)
  expect_identical(symmetry_grade(I5), "near")
  # Sparse symmetric (non-identity)
  S <- forceSymmetric(Matrix(c(2, 0, 1,
                               0, 3, 0,
                               1, 0, 4), 3, 3))
  expect_identical(symmetry_grade(S), "near")
})

test_that("'symmetry_grade' all-zero off-diagonal (sparse identity) does not error and is 'near'", {
  library(Matrix)
  I10 <- Diagonal(10)
  expect_no_error(symmetry_grade(I10))
  expect_identical(symmetry_grade(I10), "near")
})

test_that("'symmetry_grade' 'severe' asymmetry is detected", {
  library(Matrix)
  # Upper-triangular off-diagonals only (clearly asymmetric)
  A <- Matrix(matrix(c(1, 2, 0,
                       0, 3, 4,
                       0, 0, 5), 3, 3, byrow = TRUE))
  expect_identical(symmetry_grade(A), "severe")
})

test_that("'symmetry_grade' 'near' vs 'moderate' classification with controlled perturbations", {
  library(Matrix)
  # Start with symmetric S having entries ~ O(1)
  S <- forceSymmetric(Matrix(c(2, 0, 1,
                               0, 3, 0,
                               1, 0, 4), 3, 3))
  ## Case 1: very small antisymmetric noise => "near" (default thresholds)
  eps_near <- 1e-12
  # put eps in (1,2) but not mirrored in (2,1)
  S_near <- S
  S_near[1, 2] <- S_near[1, 2] + eps_near
  # NB: S_near is no longer symmetric; grade should still be "near"
  expect_identical(symmetry_grade(S_near),
                   "near")
  ## Case 2: moderate antisymmetric noise => "moderate"
  eps_mod <- 5e-9  # > abs_near(1e-11) and < abs_moderate(1e-8)
  S_mod <- S
  S_mod[1, 3] <- S_mod[1, 3] + eps_mod
  expect_identical(symmetry_grade(S_mod),
                   "moderate")
})

test_that("'symmetry_grade' function handles non-Matrix inputs by coercing", {
  # purely base R matrix, exactly symmetric
  B <- matrix(c(5, 2, 2,
                2, 6, 1,
                2, 1, 7), 3, 3, byrow = TRUE)
  expect_identical(symmetry_grade(B), "near")
  # base R matrix with a small asymmetry -> still 'near'
  B2 <- B
  B2[1, 2] <- B2[1, 2] + 1e-12
  expect_identical(symmetry_grade(B2), "near")
})


## 'to_factor' ----------------------------------------------------------------

test_that("'to_factor' leaves existing factor unchanged", {
  x <- factor(letters)
  expect_identical(to_factor(x), x)
})

test_that("'to_factor' orders numeric x by values", {
  x <- c(3, 1, 0.2, 1)
  expect_identical(to_factor(x), factor(x, levels = c(0.2, 1, 3)))
})


test_that("'to_factor' orders non-numeric non-factor by order of appearance", {
  x <- c("b", "a", 1, "a")
  expect_identical(to_factor(x), factor(x, levels = c("b", "a", 1)))
})


test_that("'to_factor' orders dates and date-times by value", {
  x <- as.Date(c("2003-01-01", "2001-01-01", "2002-01-01", "2001-01-01"))
  ans <- to_factor(x)
  expect_identical(levels(ans), c("2001-01-01", "2002-01-01", "2003-01-01"))
  expect_identical(as.character(ans), as.character(x))
  x_ct <- as.POSIXct(x, tz = "UTC")
  expect_identical(levels(to_factor(x_ct)), levels(factor(sort(unique(x_ct)))))
  expect_identical(levels(to_factor(as.POSIXlt(x_ct))), levels(factor(sort(unique(x_ct)))))
})


## 'order_age_labels' ---------------------------------------------------------

test_that("'order_age_labels' puts parseable labels in age order", {
  labels <- c("0-4", "10-14", "15+", "5-9")
  expect_identical(order_age_labels(labels), c("0-4", "5-9", "10-14", "15+"))
  expect_identical(order_age_labels(c("5-9", "0", "1-4")), c("0", "1-4", "5-9"))
})

test_that("'order_age_labels' returns NULL when labels cannot be parsed", {
  expect_null(order_age_labels(c("young", "old")))
  expect_null(order_age_labels(c("10+", "10-14")))
})

## 'transform_rows' -----------------------------------------------------------

test_that("'transform_rows' applies functions to rows, skipping NULL", {
  x <- matrix(1:6 / 10, nrow = 3)
  ans <- transform_rows(x = x, transforms = list(exp, NULL, function(y) -y))
  expect_equal(ans, rbind(exp(x[1, ]), x[2, ], -x[3, ]))
})


## 'is_na_any_draw' -----------------------------------------------------------

test_that("'is_na_any_draw' works with rvecs and numeric vectors", {
  x <- rvec::rvec(matrix(c(1, NA, 3, 4, 5, 6), nr = 3))
  expect_identical(is_na_any_draw(x), c(FALSE, TRUE, FALSE))
  expect_identical(is_na_any_draw(c(1, NA)), c(FALSE, TRUE))
})


## NAs in guarded draws -------------------------------------------------------

test_that("'rpois_guarded' and 'rbinom_guarded' return NA, without warnings, for NA inputs", {
  set.seed(0)
  expect_no_warning(ans <- rpois_guarded(c(1, NA, 3)))
  expect_identical(is.na(ans), c(FALSE, TRUE, FALSE))
  expect_no_warning(ans <- rbinom_guarded(size = c(10, 10, 10), prob = c(0.5, NA, 0.5)))
  expect_identical(is.na(ans), c(FALSE, TRUE, FALSE))
})


## 'paste_key' ----------------------------------------------------------------

test_that("'paste_key' works with one or more variables, and converts to character", {
  x <- as.POSIXct(c("2001-01-01", "2002-01-01"), tz = "UTC")
  expect_identical(paste_key(list(x)), as.character(x))
  expect_identical(paste_key(list(1:2)), c("1", "2"))
  expect_identical(paste_key(data.frame(a = 1:2, b = c("x", "y"))), c("1.x", "2.y"))
  expect_identical(paste_key(list(a = factor(c("p", "q")))), c("p", "q"))
  expect_null(paste_key(list()))
})


test_that("'rpois_guarded' and 'rbinom_guarded' return integers above the threshold", {
  set.seed(0)
  expect_warning(ans <- rpois_guarded(c(2.5e8 + 0.5, 3)), "Large values")
  expect_identical(ans, round(ans))
  expect_warning(ans <- rbinom_guarded(size = c(2.5e9 + 1, 10), prob = c(0.1, 0.5)), "Large values")
  expect_identical(ans, round(ans))
  expect_no_error(suppressWarnings(rbinom_guarded(size = rpois_guarded(2.5e8 + 0.5), prob = 0.5)))
})


test_that("'abort_chol_failed' gives error with class and max_jitter", {
  err <- tryCatch(abort_chol_failed(max_jitter = 1e-4, call = NULL),
                  error = function(e) e)
  expect_s3_class(err, "bage_error_chol")
  expect_identical(err[["max_jitter"]], 1e-4)
  expect_match(conditionMessage(err), "Increase `max_jitter`", fixed = TRUE)
})
