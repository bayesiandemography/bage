
## comp_hyperrand -------------------------------------------------------------

test_that("'comp_hyperrand' works with 'bage_prior_ar'", {
  dimnames_term <- list(time = 2001:2010)
  ans_obtained <- comp_hyperrand(prior = AR(n_coef = 2),
                                 dimnames_term = dimnames_term)
  ans_expected <- character()
  expect_identical(ans_obtained, ans_expected)
})

test_that("'comp_hyperrand' works with 'bage_prior_lin'", {
  dimnames_term <- list(x = letters[1:13], y = c("a", "b"))
  ans_obtained <- comp_hyperrand(prior = Lin(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("hyper", "trend", "error"), times = c(2, 26, 26))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_linar'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  ans_obtained <- comp_hyperrand(prior = Lin_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("hyper", "trend", "error"), times = c(2, 26, 26))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_linar' - n_by = 1", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = Lin_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("hyper", "trend", "error"), times = c(1, 13, 13))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwrandomseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwrandomseasfix' - interaction", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 20)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwrandomseasvary' - interaction", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 1),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 26)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwzeroseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwzeroseasfix' - interaction", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 20)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rwzeroseasvary' - interaction", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  ans_obtained <- comp_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 1, sd = 0),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 26)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2randomar'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  ans_obtained <- comp_hyperrand(prior = RW2_AR(along = "x"),
                                 dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "error"), times = c(26, 26))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2randomseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2randomseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 1, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2zeroar'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  ans_obtained <- comp_hyperrand(prior = RW2_AR(sd = 0, along = "x"),
                                 dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "error"), times = c(26, 26))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2zeroseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_rw2zeroseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- comp_hyperrand(prior = RW2_Seas(n_seas = 3, sd = 0, s_seas = 1, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(c("trend", "season"), each = 13)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_svd_lin' - no sex", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(age = c(0:60, "60+"),
                        reg = 1:2,
                        time = 2001:2010)
  ans_obtained <- comp_hyperrand(prior = prior,
                                 dimnames_term = dimnames_term,
                                 var_age = "age",
                                 var_time = "time",
                                 var_sexgender = NULL)
  ans_expected <- rep(c("hyper", "trend", "error"),
                      times = c(6, 60, 60))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'comp_hyperrand' works with 'bage_prior_svd_lin' - has sex", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(sex = c("f", "m"),
                        age = c(0:60, "60+"),
                        reg = 1:2,
                        time = 2001:2010)
  ans_obtained <- comp_hyperrand(prior = prior,
                                 dimnames_term = dimnames_term,
                                 var_age = "age",
                                 var_time = "time",
                                 var_sexgender = "sex")
  ans_expected <- rep(c("hyper", "trend", "error"),
                      times = c(12, 120, 120))
  expect_identical(ans_obtained, ans_expected)                   
})



## const ----------------------------------------------------------------------

test_that("'const' works with bage_prior_ar", {
  prior <- AR(n_coef = 3)
  ans_obtained <- const(prior)
  ans_expected <- prior[["const"]]
  expect_identical(ans_obtained, ans_expected)
})


test_that("'const' works with RW priors", {
  expect_identical(const(RW(s = 0.5, sd = 0.3)),
                   c(scale = 0.5, df = Inf, sd = 0.3))
  expect_identical(const(RW(df = 4)),
                   c(scale = 1, df = 4, sd = 1))
  expect_identical(const(RW(sd = 0)),
                   c(scale = 1, df = Inf))
  expect_identical(const(RW(sd = 0, df = 2)),
                   c(scale = 1, df = 2))
  expect_identical(const(SVD_RW(HMD, df = 4)),
                   c(scale = 1, df = 4, sd = 1))
  expect_identical(const(SVD_RW(HMD, sd = 0)),
                   c(scale = 1, df = Inf))
})

test_that("'const' works with RW2 priors", {
  expect_identical(const(RW2(s = 0.5, sd = 0.3, sd_slope = 0.2)),
                   c(scale = 0.5, df = Inf, sd = 0.3, sd_slope = 0.2))
  expect_identical(const(RW2(df = 4)),
                   c(scale = 1, df = 4, sd = 1, sd_slope = 1))
  expect_identical(const(RW2(sd = 0, sd_slope = 0.2)),
                   c(scale = 1, df = Inf, sd_slope = 0.2))
  expect_identical(const(SVD_RW2(HMD, df = 4)),
                   c(scale = 1, df = 4, sd = 1, sd_slope = 1))
  expect_identical(const(SVD_RW2(HMD, sd = 0)),
                   c(scale = 1, df = Inf, sd_slope = 1))
})

test_that("'const' works with RW_Seas and RW2_Seas priors", {
  expect_identical(const(RW_Seas(n_seas = 4, s_seas = 0, s = 0.5, sd = 0.3, sd_seas = 0.2)),
                   c(n_seas = 4, sd_seas = 0.2, scale = 0.5, df = Inf, sd = 0.3))
  expect_identical(const(RW_Seas(n_seas = 4, s_seas = 0.1, df = 4)),
                   c(n_seas = 4, scale_seas = 0.1, sd_seas = 1, scale = 1, df = 4, sd = 1))
  expect_identical(const(RW_Seas(n_seas = 4, s_seas = 0, sd = 0, df = 2)),
                   c(n_seas = 4, sd_seas = 1, scale = 1, df = 2))
  expect_identical(const(RW_Seas(n_seas = 4, s_seas = 0.1, sd = 0)),
                   c(n_seas = 4, scale_seas = 0.1, sd_seas = 1, scale = 1, df = Inf))
  expect_identical(const(RW2_Seas(n_seas = 4, s_seas = 0, sd_slope = 0.2, df = 4)),
                   c(n_seas = 4, sd_seas = 1, scale = 1, df = 4, sd = 1, sd_slope = 0.2))
  expect_identical(const(RW2_Seas(n_seas = 4, s_seas = 0.1)),
                   c(n_seas = 4, scale_seas = 0.1, sd_seas = 1, scale = 1, df = Inf,
                     sd = 1, sd_slope = 1))
  expect_identical(const(RW2_Seas(n_seas = 4, s_seas = 0, sd = 0)),
                   c(n_seas = 4, sd_seas = 1, scale = 1, df = Inf, sd_slope = 1))
  expect_identical(const(RW2_Seas(n_seas = 4, s_seas = 0.1, sd = 0, df = 3)),
                   c(n_seas = 4, scale_seas = 0.1, sd_seas = 1, scale = 1, df = 3, sd_slope = 1))
})

test_that("'const' works with RW2_AR and RW2_AR1 priors", {
  expect_identical(const(RW2_AR(s_rw = 0.5, sd = 0.3, sd_slope = 0.2, s_ar = 0.4)),
                   c(scale_rw = 0.5, df = Inf, sd = 0.3, sd_slope = 0.2,
                     shape1 = 5, shape2 = 5, min = -1, max = 1, scale_ar = 0.4))
  expect_identical(const(RW2_AR(df = 4)),
                   c(scale_rw = 1, df = 4, sd = 1, sd_slope = 1,
                     shape1 = 5, shape2 = 5, min = -1, max = 1, scale_ar = 1))
  expect_identical(const(RW2_AR1(sd = 0)),
                   c(scale_rw = 1, df = Inf, sd_slope = 1,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98, scale_ar = 1))
  expect_identical(const(RW2_AR1(sd = 0, df = 2)),
                   c(scale_rw = 1, df = 2, sd_slope = 1,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98, scale_ar = 1))
})

test_that("'const' works with RW2_Infant priors", {
  expect_identical(const(RW2_Infant(s = 0.5, sd_slope = 0.2)),
                   c(scale = 0.5, df = Inf, sd_slope = 0.2))
  expect_identical(const(RW2_Infant(df = 4)),
                   c(scale = 1, df = 4, sd_slope = 1))
})

test_that("'const' works with DRW and DRW2 priors", {
  expect_identical(const(DRW(s = 0.5, sd = 0.3, min = 0)),
                   c(scale = 0.5, df = Inf, sd = 0.3,
                     shape1 = 5, shape2 = 5, min = 0, max = 0.98))
  expect_identical(const(DRW(sd = 0, df = 4)),
                   c(scale = 1, df = 4,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98))
  expect_identical(const(DRW2(sd_slope = 0.2, df = 3)),
                   c(scale = 1, df = 3, sd = 1, sd_slope = 0.2,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98))
  expect_identical(const(DRW2(sd = 0, shape1 = 2)),
                   c(scale = 1, df = Inf, sd_slope = 1,
                     shape1 = 2, shape2 = 5, min = 0.8, max = 0.98))
})

test_that("'const' works with SVD_DRW and SVD_DRW2 priors", {
  expect_identical(const(SVD_DRW(HMD, df = 4)),
                   c(scale = 1, df = 4, sd = 1,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98))
  expect_identical(const(SVD_DRW(HMD, sd = 0)),
                   c(scale = 1, df = Inf,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98))
  expect_identical(const(SVD_DRW2(HMD, sd = 0.5, df = 2)),
                   c(scale = 1, df = 2, sd = 0.5, sd_slope = 1,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.98))
  expect_identical(const(SVD_DRW2(HMD, sd = 0, max = 0.99)),
                   c(scale = 1, df = Inf, sd_slope = 1,
                     shape1 = 5, shape2 = 5, min = 0.8, max = 0.99))
})

test_that("'const' works with RW priors created by old versions of bage", {
  for (prior in list(RW(), RW(sd = 0), SVD_RW(HMD), SVD_RW(HMD, sd = 0),
                    RW2(), RW2(sd = 0), SVD_RW2(HMD), SVD_RW2(HMD, sd = 0),
                    RW_Seas(n_seas = 2, s_seas = 0), RW_Seas(n_seas = 2, s_seas = 1),
                    RW_Seas(n_seas = 2, s_seas = 0, sd = 0),
                    RW_Seas(n_seas = 2, s_seas = 1, sd = 0),
                    RW2_Seas(n_seas = 2, s_seas = 0), RW2_Seas(n_seas = 2, s_seas = 1),
                    RW2_Seas(n_seas = 2, s_seas = 0, sd = 0),
                    RW2_Seas(n_seas = 2, s_seas = 1, sd = 0),
                    RW2_AR(), RW2_AR(sd = 0), RW2_AR1(), RW2_AR1(sd = 0),
                    RW2_Infant(),
                    DRW(), DRW(sd = 0), DRW2(), DRW2(sd = 0),
                    SVD_DRW(HMD), SVD_DRW(HMD, sd = 0),
                    SVD_DRW2(HMD), SVD_DRW2(HMD, sd = 0))) {
    old <- prior
    old[["specific"]][["df"]] <- NULL
    old[["const"]] <- c(scale = 1)
    expect_false("df" %in% names(old[["specific"]]))
    expect_identical(const(old), const(prior))
  }
})


## draw_vals_effect -----------------------------------------------------------

test_that("'draw_vals_effect' works with bage_prior_ar - n_by = 1", {
  prior <- AR(n_coef = 3, along = "x")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(x = letters)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(letters, NULL))
})

test_that("'draw_vals_effect' works with bage_prior_ar - n_by = 2, con is 'none'", {
  prior <- AR(n_coef = 3, along = "x")
  dimnames_term <- list(x = letters[1:13], reg = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  levels_effect <- letters
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_ar - n_by = 2, con is 'by'", {
  prior <- AR(n_coef = 3, along = "x", con = "by")
  dimnames_term <- list(x = letters[1:13], reg = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  levels_effect <- letters
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
  a <- array(ans, dim = c(13, 2, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 130))
})

test_that("'draw_vals_effect' with AR con by maps one reduced series", {
  prior <- AR(n_coef = 2, along = "time", con = "by")
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  coef <- vals_hyper[["coef"]]
  sd <- vals_hyper[["sd"]]
  n_along <- 6
  set.seed(1)
  value <- draw_vals_ar(coef = coef,
                        sd = sd,
                        matrix_along_by = matrix(seq_len(n_along) - 1L,
                                                 nrow = n_along,
                                                 ncol = 1),
                        levels_effect = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'draw_vals_effect' works with bage_prior_drwrandom", {
  prior <- DRW(along = "x")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(x = letters)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(letters, NULL))
})

test_that("'draw_vals_effect' works with bage_prior_drwrandom - n_by = 4, con is 'by'", {
  prior <- DRW(s = 0.01, con = "by")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with DRW con by and finite df maps the reduced walks", {
  prior <- DRW(con = "by", df = 3)
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  n_along <- 6
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nrow = n_along, ncol = 1)
  set.seed(1)
  value <- draw_vals_drw(sd = sd,
                         sd_init = prior[["specific"]][["sd"]],
                         coef = coef,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along),
                         df = 3)
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'draw_vals_effect' works with bage_prior_drwzero", {
  prior <- DRW(sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(age = letters)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(letters, NULL))
})

test_that("'draw_vals_effect' works with bage_prior_drwrandom - n_by = 4, con is 'by'", {
  prior <- DRW(s = 0.01, con = "by", sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})


test_that("'draw_vals_effect' works with bage_prior_drw2random", {
  prior <- DRW2(along = "x")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(x = letters)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(letters, NULL))
})


test_that("'draw_vals_effect' works with bage_prior_drwrandom - n_by = 4, con is 'by'", {
  prior <- DRW2(s = 0.01, con = "by")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with DRW2 con by and finite df maps the reduced walks", {
  prior <- DRW2(con = "by", df = 3)
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  n_along <- 6
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nrow = n_along, ncol = 1)
  set.seed(1)
  value <- draw_vals_drw2(sd = sd,
                          sd_init = prior[["specific"]][["sd"]],
                          sd_slope = prior[["specific"]][["sd_slope"]],
                          coef = coef,
                          matrix_along_by = matrix_along_by,
                          levels_effect = seq_len(n_along),
                          df = 3)
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})


test_that("'draw_vals_effect' works with bage_prior_drw2zero", {
  prior <- DRW2(sd = 0, along = "x")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(x = letters)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(letters, NULL))
})

test_that("'draw_vals_effect' works with bage_prior_drwrandom - n_by = 4, con is 'by'", {
  prior <- DRW2(s = 0.01, con = "by", sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_known", {
  prior <- Known(c(-0.1, 0, 0.1))
  n_sim <- 10
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(x = c("a", "b", "c"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = NULL,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(c("a", "b", "c"), NULL))
})

test_that("'draw_vals_effect' works with bage_prior_lin - n_by = 2, con is 'none'", {
  prior <- Lin(along = "x")
  dimnames_term <- list(x = 1:13, y = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_lin - n_by = 2, con is 'by'", {
  prior <- Lin(along = "x", con = "by")
  dimnames_term <- list(x = 1:13, y = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
  a <- array(ans, dim = c(13, 2, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 130))
})

test_that("'draw_vals_effect' works with bage_prior_lin - n_by = 4", {
  prior <- Lin(s = 0.01)
  dimnames_term <- list(time = 1:10, y = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_linar", {
  prior <- Lin_AR()
  dimnames_term <- list(time = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(10L, 10L))
})


test_that("'draw_vals_effect' works with bage_prior_linar, con is 'by'", {
  prior <- Lin_AR(con = "by")
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_linex - n_by = 2, con is 'none'", {
  prior <- Lin(along = "x", s = 0)
  dimnames_term <- list(x = 1:13, y = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- NULL
  vals_hyperrand <- NULL
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_linex - n_by = 2, con is 'by'", {
  prior <- Lin(along = "x", con = "by", s = 0)
  dimnames_term <- list(x = 1:13, y = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 10
  vals_hyper <- NULL
  vals_hyperrand <- NULL
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(26L, 10L))
  a <- array(ans, dim = c(13, 2, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 130))
})

test_that("'draw_vals_effect' with Lin s = 0 con by maps one reduced series", {
  prior <- Lin(s = 0, mean_slope = 0.4, along = "x", con = "by")
  dimnames_term <- list(x = 1:6, y = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  n_sim <- 4
  n_along <- 6
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = NULL,
                          vals_hyperrand = NULL,
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  matrix_along_by <- matrix(seq_len(n_along) - 1L,
                            nrow = n_along,
                            ncol = 1)
  set.seed(1)
  slope <- draw_vals_slope(mean_slope = prior[["specific"]][["mean_slope"]],
                           sd_slope = prior[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by,
                           n_sim = n_sim)
  value <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'draw_vals_effect' works with bage_prior_norm", {
  prior <- N()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(region = 1:1000)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyperrand = vals_hyperrand,
                          vals_hyper = vals_hyper,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(as.character(1:1000), NULL))
  expect_equal(unname(apply(ans, 2, sd)), vals_hyper[["sd"]], tolerance = 0.05)
})

test_that("'draw_vals_effect' works with bage_prior_normfixed", {
  prior <- NFix(sd = 0.3)
  n_sim <- 10
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(region = 1:1000)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = NULL,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dimnames(ans), list(as.character(1:1000), NULL))
  expect_equal(unname(apply(ans, 2, sd)), rep(0.3, 10), tolerance = 0.05)
})

test_that("'draw_vals_effect' works with bage_prior_rwrandom - n_by = 1", {
  prior <- RW()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(10L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwrandom - n_by = 4, con is 'none'", {
  prior <- RW(s = 0.01)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwrandom - n_by = 4, con is 'by'", {
  prior <- RW(s = 0.01, con = "by")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with RW con by and finite df maps the reduced walks", {
  prior <- RW(con = "by", df = 3)
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  n_along <- 6
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nrow = n_along, ncol = 1)
  set.seed(1)
  value <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = 3)
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'draw_vals_effect' works with bage_prior_rwrandomseasfix - con is 'none'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwrandomseasfix - con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01, con = "by")
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rwrandomseasvary, con is 'none'", {
  prior <- RW_Seas(n_seas = 2, s = 0.01, s_seas = 0.5)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwrandomseasvary, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s = 0.01, s_seas = 0.5, con = "by")
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rwzero - n_by = 1", {
  prior <- RW(sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(10L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwzero - n_by = 4, con is 'none'", {
  prior <- RW(s = 0.01, sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwzero - n_by = 4, con is 'by'", {
  prior <- RW(s = 0.01, sd = 0, con = "by")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  vals_svd <- NULL
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with RW(sd = 0) con by starts reduced walks at zero", {
  prior <- RW(sd = 0, con = "by", df = 3)
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  n_along <- 6
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nrow = n_along, ncol = 1)
  set.seed(1)
  value <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = 3)
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'draw_vals_effect' works with bage_prior_rwzeroseasfix - con is 'none'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, sd = 0, s = 0.01)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwzeroseasfix - con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0, con = "by")
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rwzeroseasvary, con is 'none'", {
  prior <- RW_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.5)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rwzeroseasvary, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s = 0.01, s_seas = 0.5, sd = 0, con = "by")
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2infant - n_by = 4, con is 'none'", {
  prior <- RW2_Infant()
  n_sim <- 10
  dimnames_term <- list(age = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  set.seed(0)
  ans_obtained <- draw_vals_effect(prior = prior,
                                   vals_hyper = vals_hyper,
                                   vals_hyperrand = vals_hyperrand,
                                   vals_spline = vals_spline,
                                   vals_svd = vals_svd,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   n_sim = n_sim)
  set.seed(0)
  ans_expected <- draw_vals_effect(prior = RW2(along = "age", sd = 0),
                                   vals_hyper = vals_hyper,
                                   vals_hyperrand = vals_hyperrand,
                                   vals_spline = vals_spline,
                                   vals_svd = vals_svd,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   n_sim = n_sim)
  ans_expected[c(1, 11, 21, 31), ] <- rnorm(4 * n_sim)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_effect' works with bage_prior_rw2infant - n_by = 4, con = 'by'", {
  prior <- RW2_Infant(con = "by")
  n_sim <- 10
  dimnames_term <- list(age = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with RW2_Infant con by maps one reduced series", {
  prior <- RW2_Infant(con = "by", df = 3)
  n_sim <- 4
  dimnames_term <- list(age = 1:5, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
  sd <- vals_hyper[["scale"]]
  n_along <- 5
  n_free <- 2
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  matrix_along_by <- matrix(seq_len(n_along * n_free) - 1L,
                            nrow = n_along,
                            ncol = n_free)
  set.seed(1)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = prior[["specific"]][["sd_slope"]],
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_free),
                         df = 3)
  i_infant <- matrix_along_by[1L, ] + 1L
  n_draw <- ncol(value)
  infant <- rnorm(n = length(i_infant) * n_draw)
  value[i_infant, ] <- infant
  m <- make_matrix_unconstr_constr_along(c(n_along, 3))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})

test_that("'generate' works with bage_prior_rw2infant", {
  x <- RW2_Infant()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                         levels_effect = seq_len(n_along),
                         df = Inf)
  value[1L, ] <- rnorm(n_draw)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2infant, n_by = 2", {
  x <- RW2_Infant()
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L,
                            nrow = n_along,
                            ncol = n_by)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_by),
                         df = Inf)
  i_infant <- matrix_along_by[1L, ] + 1L
  infant <- rnorm(n = length(i_infant) * n_draw)
  value[i_infant, ] <- infant
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2infant, n_by = 2, con = 'by'", {
  x <- RW2_Infant(con = "by", df = 3)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                         levels_effect = seq_len(n_along),
                         df = 3)
  value[1L, ] <- rnorm(n_draw)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_vals_effect' works with bage_prior_rw2random - n_by = 4, con is 'none'", {
  prior <- RW2()
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2random - n_by = 4, con = 'by'", {
  prior <- RW2(con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' with RW2 con by and finite df maps the reduced walks", {
  prior <- RW2(con = "by", df = 3)
  n_sim <- 4
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:6, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  set.seed(1)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  n_along <- 6
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nrow = n_along, ncol = 1)
  set.seed(1)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = prior[["specific"]][["sd"]],
                         sd_slope = prior[["specific"]][["sd_slope"]],
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along),
                         df = 3)
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  expected <- Matrix::as.matrix(m %*% value)
  dimnames(expected) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans, expected)
})


test_that("'draw_vals_effect' works with bage_prior_rw2randomar - n_by = 4, con is 'none'", {
  prior <- RW2_AR()
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2random - n_by = 4, con = 'by'", {
  prior <- RW2_AR1(con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2randomseasfix - con is 'none'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2randomseasfix - con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2randomseasvary, con is 'none'", {
  prior <- RW2_Seas(n_seas = 2, s = 0.01, s_seas = 0.5)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2randomseasvary, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s = 0.01, s_seas = 0.5, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zero - n_by = 4, con is 'none'", {
  prior <- RW2(sd = 0)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zero - n_by = 4, con = 'by'", {
  prior <- RW2(sd = 0, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroar - n_by = 4, con is 'none'", {
  prior <- RW2_AR1(sd = 0)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroar - n_by = 4, con = 'by'", {
  prior <- RW2_AR(sd = 0, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroseasfix - con is 'none'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroseasfix - con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroseasvary, con is 'none'", {
  prior <- RW2_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.5)
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_rw2zeroseasvary, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s = 0.01, s_seas = 0.5, sd = 0, con = 'by')
  n_sim <- 10
  dimnames_term <- list(time = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        n_sim = n_sim)
  vals_spline <- NULL
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_spline - n_by = 1", {
  prior <- Sp(n_comp = 5)
  n_sim <- 10
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- NULL
  levels_spline <- paste0("comp", 1:5)
  vals_spline <- draw_vals_spline(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  levels_spline = levels_spline)
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(10L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_spline - n_by = 4, con is 'none'", {
  prior <- Sp(n_comp = 5)
  n_sim <- 10
  dimnames_term <- list(age = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- NULL
  levels_spline <- paste(paste0("comp", 1:5), rep(1:4, each = 5), sep = ".")
  vals_spline <- draw_vals_spline(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  levels_spline = levels_spline)
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_spline - n_by = 4, con = 'by'", {
  prior <- Sp(n_comp = 5, con = 'by')
  n_sim <- 10
  dimnames_term <- list(age = 1:10, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- NULL
  levels_spline <- paste(paste0("comp", 1:5), rep(1:3, each = 5), sep = ".")
  vals_spline <- draw_vals_spline(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  levels_spline = levels_spline)
  vals_svd <- NULL
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(40L, 10L))
  a <- array(ans, dim = c(10, 4, 10))
  expect_equal(as.numeric(apply(a, c(1, 3), mean)), rep(0, 100))
})

test_that("'draw_vals_effect' works with bage_prior_svd - age main effect", {
  prior <- SVD(HMD)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  vals_spline <- NULL
  dimnames_term <- list(age = c(0:59, "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = paste0("comp", 1:3),
                            n_sim = n_sim)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(61L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd, with region", {
  prior <- SVD(HMD)
  n_sim <- 10
  dimnames_term <- list(region = c("A", "B"),
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(paste0("comp", 1:3), rep(c("A", "B"), each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(81L * 2L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd - age:sex interaction - indep", {
  prior <- SVD(HMD)
  n_sim <- 10
  dimnames_term <- list(sex = c("F", "M"),
                        age = c(0:79, "80+"),
                        region = c("A", "B"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(rep(c("F", "M"), each = 3),
                             paste0("comp", 1:3),
                             rep(c("A", "B"), each = 6), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(324L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd - age:sex interaction - joint", {
  prior <- SVD(HMD, indep = FALSE)
  n_sim <- 10
  dimnames_term <- list(sex = c("F", "M"),
                        age = c(0:79, "80+"),
                        region = c("A", "B"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(paste0("comp", 1:3),
                             rep(c("A", "B"), each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(324L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_ar - age x time", {
  prior <- SVD_AR1(HMD, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_lin", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        n_sim = n_sim)
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            vals_hyperrand = vals_hyperrand,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_linex", {
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_drwrandom - age x time", {
  prior <- SVD_DRW(HMD, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_drwzero - age x time", {
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_drw2random - age and sex", {
  prior <- SVD_DRW2(HMD, con = 'by', n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(age = c(0:79, "80+"),
                        sex = c("F", "M"),
                        time = 2000:2004)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(rep(c("F", "M"), each = 3),
                             paste0("comp", 1:3),
                             rep(2000:2004, each = 6),
                             sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(81L * 2L * 5L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_drw2zero - age and sex", {
  prior <- SVD_DRW2(HMD, sd = 0, con = 'by', n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(age = c(0:79, "80+"),
                        sex = c("F", "M"),
                        time = 2000:2004)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(rep(c("F", "M"), each = 3),
                             paste0("comp", 1:3),
                             rep(2000:2004, each = 6),
                             sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(81L * 2L * 5L, 10L))
})



test_that("'draw_vals_effect' works with bage_prior_svd_rwrandom - age x time", {
  prior <- SVD_RW(HMD, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_rwzero - age x time", {
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(time = 2000:2004,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  matrix_along_by_free <- matrix(0:29, nr = 5)
  levels_svd <- paste(paste0("comp", 1:3), rep(2000:2004, each = 3), sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(5L * 81L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_rw2random - age and sex", {
  prior <- SVD_RW2(HMD, con = 'by', n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(age = c(0:79, "80+"),
                        sex = c("F", "M"),
                        time = 2000:2004)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(rep(c("F", "M"), each = 3),
                             paste0("comp", 1:3),
                             rep(2000:2004, each = 6),
                             sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(81L * 2L * 5L, 10L))
})

test_that("'draw_vals_effect' works with bage_prior_svd_rw2zero - age and sex", {
  prior <- SVD_RW2(HMD, sd = 0, con = 'by', n_comp = 3)
  n_sim <- 10
  dimnames_term <- list(age = c(0:79, "80+"),
                        sex = c("F", "M"),
                        time = 2000:2004)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  vals_hyperrand <- list()
  levels_svd <- paste(rep(c("F", "M"), each = 3),
                             paste0("comp", 1:3),
                             rep(2000:2004, each = 6),
                             sep = ".")
  vals_spline <- NULL
  vals_svd <- draw_vals_svd(prior = prior,
                            vals_hyper = vals_hyper,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            levels_svd = levels_svd,
                            n_sim = 10)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = vals_hyperrand,
                          vals_spline = vals_spline,
                          vals_svd = vals_svd,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender = var_sexgender,
                          n_sim = n_sim)
  expect_identical(dim(ans), c(81L * 2L * 5L, 10L))
})



## draw_vals_hyper ------------------------------------------------------------

test_that("'draw_vals_hyper' works with bage_prior_ar", {
  prior <- AR(n_coef = 3)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("coef", "sd"))
  expect_identical(dim(ans[["coef"]]), c(3L, 10L))
})

test_that("'draw_vals_hyper' works with bage_prior_drwrandom", {
  prior <- DRW()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd", "coef"))
  expect_identical(length(ans[["coef"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_drwzero", {
  prior <- DRW(sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd", "coef"))
  expect_identical(length(ans[["coef"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_drw2random", {
  prior <- DRW2()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd", "coef"))
  expect_identical(length(ans[["coef"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_drw2zero", {
  prior <- DRW2(sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd", "coef"))
  expect_identical(length(ans[["coef"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_known", {
  prior <- Known(c(0.1, 0.3))
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(ans, list())
})

test_that("'draw_vals_hyper' works with bage_prior_lin", {
  prior <- Lin()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_linar", {
  prior <- Lin_AR()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("coef", "sd"))
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_linex", {
  prior <- Lin(s = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(ans, list())
})

test_that("'draw_vals_hyper' works with bage_prior_norm", {
  prior <- N()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_normfixed", {
  prior <- NFix()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(ans, list())
})

test_that("'draw_vals_hyper' works with bage_prior_rwrandom", {
  prior <- RW()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rwrandomseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rwrandomseasvary", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0.1)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_seas", "sd"))
  expect_identical(length(ans[["sd_seas"]]), 10L)
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rwzero", {
  prior <- RW(sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rwzeroseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rwzeroseasvary", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0.1, sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_seas", "sd"))
  expect_identical(length(ans[["sd_seas"]]), 10L)
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2infant", {
  prior <- RW2_Infant()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2random", {
  prior <- RW2()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2randomar", {
  prior <- RW2_AR1()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_rw", "coef", "sd_ar"))
  expect_identical(length(ans[["sd_ar"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2randomseasfix", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2randomseasvary", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0.1)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_seas", "sd"))
  expect_identical(length(ans[["sd_seas"]]), 10L)
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2zero", {
  prior <- RW2(sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2zeroar", {
  prior <- RW2_AR()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_rw", "coef", "sd_ar"))
  expect_identical(length(ans[["sd_ar"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2zeroseasfix", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_rw2zeroseasvary", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0.1, sd = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), c("sd_seas", "sd"))
  expect_identical(length(ans[["sd_seas"]]), 10L)
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_spline", {
  prior <- Sp()
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_svd", {
  prior <- SVD(HMD)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(ans, list())
})

test_that("'draw_vals_hyper' works with bage_prior_svd_ar", {
  prior <- SVD_AR1(HMD)
  prior_ar <- AR1()
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_ar,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_drwrandom", {
  prior <- SVD_DRW(HMD, s = 0.5)
  prior_rw <- DRW(s = 0.5)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_drwzero", {
  prior <- SVD_DRW(HMD, s = 0.5, sd = 0)
  prior_rw <- DRW(s = 0.5, sd = 0)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_drw2random", {
  prior <- SVD_DRW2(HMD, s = 0.5)
  prior_rw <- DRW2(s = 0.5)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_drw2zero", {
  prior <- SVD_DRW2(HMD, s = 0.5, sd = 0)
  prior_rw <- DRW2(s = 0.5, sd = 0)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_lin", {
  prior <- SVD_Lin(LFP)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(names(ans), "sd")
  expect_identical(length(ans[["sd"]]), 10L)
})

test_that("'draw_vals_hyper' works with bage_prior_linex", {
  prior <- SVD_Lin(LFP, s = 0)
  ans <- draw_vals_hyper(prior = prior,
                         n_sim = 10)
  expect_identical(ans, list())
})

test_that("'draw_vals_hyper' works with bage_prior_svd_rwrandom", {
  prior <- SVD_RW(HMD, s = 0.5)
  prior_rw <- RW(s = 0.5)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_rwzero", {
  prior <- SVD_RW(HMD, s = 0.5, sd = 0)
  prior_rw <- RW(s = 0.5, sd = 0)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_rw2random", {
  prior <- SVD_RW2(HMD, s = 0.5)
  prior_rw <- RW2(s = 0.5)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_hyper' works with bage_prior_svd_rw2zero", {
  prior <- SVD_RW2(HMD, s = 0.5, sd = 0)
  prior_rw <- RW2(s = 0.5, sd = 0)
  set.seed(0)
  ans_obtained <- draw_vals_hyper(prior = prior,
                                  n_sim = 10)
  set.seed(0)
  ans_expected <- draw_vals_hyper(prior = prior_rw,
                                  n_sim = 10)
  expect_identical(ans_obtained, ans_expected)
})


test_that("'draw_vals_hyper' names scale hyper-parameter according to df", {
  set.seed(0)
  expect_identical(names(draw_vals_hyper(RW(), n_sim = 2)), "sd")
  expect_identical(names(draw_vals_hyper(RW(df = 4), n_sim = 2)), "scale")
  expect_identical(names(draw_vals_hyper(RW(sd = 0, df = Inf), n_sim = 2)), "scale")
  expect_identical(names(draw_vals_hyper(SVD_RW(HMD, df = 4), n_sim = 2)), "scale")
  expect_identical(names(draw_vals_hyper(SVD_RW(HMD, sd = 0), n_sim = 2)), "sd")
  expect_identical(names(draw_vals_hyper(RW2(), n_sim = 2)), "sd")
  expect_identical(names(draw_vals_hyper(RW2(sd = 0, df = 4), n_sim = 2)), "scale")
  expect_identical(names(draw_vals_hyper(SVD_RW2(HMD, df = 4), n_sim = 2)), "scale")
  expect_identical(names(draw_vals_hyper(SVD_RW2(HMD, sd = 0), n_sim = 2)), "sd")
})

test_that("'draw_vals_hyper' names scale hyper-parameter according to df - seasonal", {
  set.seed(0)
  expect_identical(names(draw_vals_hyper(RW_Seas(n_seas = 2, s_seas = 0), n_sim = 2)), "sd")
  expect_identical(names(draw_vals_hyper(RW_Seas(n_seas = 2, s_seas = 0, df = 4), n_sim = 2)),
                   "scale")
  expect_identical(names(draw_vals_hyper(RW_Seas(n_seas = 2, s_seas = 1, sd = 0, df = 4),
                                         n_sim = 2)),
                   c("sd_seas", "scale"))
  expect_identical(names(draw_vals_hyper(RW2_Seas(n_seas = 2, s_seas = 1), n_sim = 2)),
                   c("sd_seas", "sd"))
  expect_identical(names(draw_vals_hyper(RW2_Seas(n_seas = 2, s_seas = 0, sd = 0, df = Inf),
                                         n_sim = 2)),
                   "scale")
  expect_identical(names(draw_vals_hyper(RW2_Seas(n_seas = 2, s_seas = 1, df = 4), n_sim = 2)),
                   c("sd_seas", "scale"))
})

test_that("'draw_vals_hyper' returns hyper-parameters in the order given by 'levels_hyper'", {
  priors <- list(N(), NFix(), RW(), RW(sd = 0), RW(df = 4), RW2(), RW2(sd = 0),
                 DRW(), DRW2(), AR(), AR(n_coef = 2), AR1(), Lin(), Lin(s = 0),
                 Lin_AR(), Lin_AR1(), RW_Seas(n_seas = 2, s_seas = 1), RW_Seas(n_seas = 2, s_seas = 0),
                 RW2_Seas(n_seas = 2, s_seas = 1), RW2_Seas(n_seas = 2, s_seas = 0),
                 RW2_AR(), RW2_AR(sd = 0), RW2_AR1(), RW2_AR1(sd = 0, df = 4),
                 RW2_AR(n_coef = 2), Sp())
  for (prior in priors) {
    levels <- levels_hyper(prior)
    if (length(levels) == 0L)
      next
    nms_levels <- unique(sub("[0-9]+$", "", levels))
    nms_draws <- names(draw_vals_hyper(prior = prior, n_sim = 2))
    expect_identical(nms_draws, nms_levels, label = str_call_prior(prior))
  }
})

test_that("'draw_vals_hyper' names scale hyper-parameter according to df - RW2_AR", {
  set.seed(0)
  expect_identical(names(draw_vals_hyper(RW2_AR(), n_sim = 2)),
                   c("sd_rw", "coef", "sd_ar"))
  expect_identical(names(draw_vals_hyper(RW2_AR(df = 4), n_sim = 2)),
                   c("scale_rw", "coef", "sd_ar"))
  expect_identical(names(draw_vals_hyper(RW2_AR1(sd = 0, df = 4), n_sim = 2)),
                   c("scale_rw", "coef", "sd_ar"))
})

test_that("'draw_vals_hyper' names scale hyper-parameter according to df - RW2_Infant", {
  set.seed(0)
  expect_identical(names(draw_vals_hyper(RW2_Infant(), n_sim = 2)), "sd")
  expect_identical(names(draw_vals_hyper(RW2_Infant(df = 4), n_sim = 2)), "scale")
})

test_that("'draw_vals_hyper' names scale hyper-parameter according to df - DRW", {
  set.seed(0)
  for (prior in list(DRW(), DRW(sd = 0), DRW2(), DRW2(sd = 0),
                     SVD_DRW(HMD), SVD_DRW(HMD, sd = 0),
                     SVD_DRW2(HMD), SVD_DRW2(HMD, sd = 0)))
    expect_identical(names(draw_vals_hyper(prior, n_sim = 2)), c("sd", "coef"))
  for (prior in list(DRW(df = 4), DRW(sd = 0, df = 4), DRW2(df = 4), DRW2(sd = 0, df = Inf),
                     SVD_DRW(HMD, df = 4), SVD_DRW(HMD, sd = 0, df = 4),
                     SVD_DRW2(HMD, df = 4), SVD_DRW2(HMD, sd = 0, df = 4)))
    expect_identical(names(draw_vals_hyper(prior, n_sim = 2)), c("scale", "coef"))
})

test_that("'draw_vals_effect' uses t innovations with DRW and DRW2 priors with df", {
  dimnames_term <- list(time = 2001:2010)
  for (prior in list(DRW(df = 3), DRW(sd = 0, df = 3),
                     DRW2(df = 3), DRW2(sd = 0, df = 3))) {
    set.seed(0)
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = 5)
    set.seed(1)
    ans_obtained <- draw_vals_effect(prior = prior,
                                     vals_hyper = vals_hyper,
                                     vals_hyperrand = list(),
                                     vals_spline = NULL,
                                     vals_svd = NULL,
                                     dimnames_term = dimnames_term,
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex",
                                     n_sim = 5)
    sd_init <- prior[["specific"]][["sd"]]
    if (is.null(sd_init))
      sd_init <- 0
    matrix_along_by <- matrix(0:9, ncol = 1L)
    set.seed(1)
    if (inherits(prior, c("bage_prior_drwrandom", "bage_prior_drwzero")))
      ans_expected <- draw_vals_drw(sd = vals_hyper[["scale"]],
                                    sd_init = sd_init,
                                    coef = vals_hyper[["coef"]],
                                    matrix_along_by = matrix_along_by,
                                    levels_effect = as.character(2001:2010),
                                    df = 3)
    else
      ans_expected <- draw_vals_drw2(sd = vals_hyper[["scale"]],
                                     sd_init = sd_init,
                                     sd_slope = prior[["specific"]][["sd_slope"]],
                                     coef = vals_hyper[["coef"]],
                                     matrix_along_by = matrix_along_by,
                                     levels_effect = as.character(2001:2010),
                                     df = 3)
    expect_identical(ans_obtained, ans_expected)
  }
})

test_that("'draw_vals_effect' works with RW2_Infant prior with df", {
  set.seed(0)
  prior <- RW2_Infant(df = 4)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60))
  vals_hyper <- draw_vals_hyper(prior = prior, n_sim = 5)
  ans <- draw_vals_effect(prior = prior,
                          vals_hyper = vals_hyper,
                          vals_hyperrand = list(),
                          vals_spline = NULL,
                          vals_svd = NULL,
                          dimnames_term = dimnames_term,
                          var_time = "time",
                          var_age = "age",
                          var_sexgender = "sex",
                          n_sim = 5)
  expect_identical(dim(ans), c(14L, 5L))
  expect_true(all(is.finite(ans)))
})

test_that("'draw_vals_hyperrand' works with RW2_AR priors with df", {
  set.seed(0)
  dimnames_term <- list(time = 2001:2010)
  for (prior in list(RW2_AR(df = 4), RW2_AR1(sd = 0, df = 4))) {
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = 5)
    ans <- draw_vals_hyperrand(prior = prior,
                               vals_hyper = vals_hyper,
                               dimnames_term = dimnames_term,
                               var_time = "time",
                               var_age = "age",
                               var_sexgender = "sex",
                               n_sim = 5)
    expect_identical(names(ans), c("trend", "error"))
    expect_true(all(is.finite(ans[["trend"]])))
  }
})

test_that("'draw_vals_hyperrand' works with seasonal priors with df", {
  set.seed(0)
  dimnames_term <- list(time = 2001:2010)
  for (prior in list(RW_Seas(n_seas = 2, s_seas = 0, df = 4),
                     RW_Seas(n_seas = 2, s_seas = 1, sd = 0, df = 4),
                     RW2_Seas(n_seas = 2, s_seas = 1, df = 4),
                     RW2_Seas(n_seas = 2, s_seas = 0, sd = 0, df = 4))) {
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = 5)
    ans <- draw_vals_hyperrand(prior = prior,
                               vals_hyper = vals_hyper,
                               dimnames_term = dimnames_term,
                               var_time = "time",
                               var_age = "age",
                               var_sexgender = "sex",
                               n_sim = 5)
    expect_identical(names(ans), c("trend", "season"))
    expect_true(all(is.finite(ans[["trend"]])))
  }
})

## 'draw_vals_hyperrand' ------------------------------------------------------

test_that("'draw_vals_hyperrand' works with bage_prior_lin - con is 'none'", {
  set.seed(0)
  prior <- Lin()
  matrix_along_by <- matrix(0:11, nr = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("slope", "trend", "error"))
  expect_equal(ans[["slope"]][1,], ans[["trend"]][2,] - ans[["trend"]][1,])
})

test_that("'draw_vals_hyperrand' works with bage_prior_lin - con is 'by'", {
  set.seed(0)
  prior <- Lin(con = 'by')
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("slope", "trend", "error"))
  expect_equal(ans[["slope"]][1,], ans[["trend"]][2,] - ans[["trend"]][1,])
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["error"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' with Lin con by maps one reduced series", {
  prior <- Lin(mean_slope = 0.4, con = "by", along = "age")
  n_sim <- 5
  vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
  dimnames_term <- list(age = 1:4, region = 1:2)
  var_time <- "time"
  var_age <- "age"
  n_along <- 4
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  sd <- vals_hyper[["sd"]]
  matrix_along_by <- matrix(seq_len(n_along) - 1L,
                            nrow = n_along,
                            ncol = 1)
  set.seed(1)
  slope <- draw_vals_slope(mean_slope = prior[["specific"]][["mean_slope"]],
                           sd_slope = prior[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by,
                           n_sim = n_sim)
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = seq_len(n_along))
  error <- draw_vals_norm(sd = sd, labels = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(c(n_along, 2))
  trend <- Matrix::as.matrix(m %*% trend)
  error <- Matrix::as.matrix(m %*% error)
  dimnames(trend) <- list(dimnames_to_levels(dimnames_term), NULL)
  dimnames(error) <- list(dimnames_to_levels(dimnames_term), NULL)
  expect_equal(ans[["trend"]], trend)
  expect_equal(ans[["error"]], error)
  expect_equal(ans[["slope"]][1, ], trend[2, ] - trend[1, ])
})

test_that("'draw_vals_hyperrand' works with bage_prior_linar - con is 'none'", {
  set.seed(0)
  prior <- Lin_AR()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("slope", "trend", "error"))
  expect_equal(ans[["slope"]][1,], ans[["trend"]][2,] - ans[["trend"]][1,])
})

test_that("'draw_vals_hyperrand' works with bage_prior_linar - con = 'by'", {
  set.seed(0)
  prior <- Lin_AR(con = 'by')
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("slope", "trend", "error"))
  expect_equal(ans[["slope"]][1,], ans[["trend"]][2,] - ans[["trend"]][1,])
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["error"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' with Lin_AR con by maps the reduced series", {
  priors <- list(Lin_AR(con = "by", mean_slope = 1),
                 Lin_AR1(con = "by", mean_slope = 1))
  dimnames_term <- list(region = 1:3, time = 1:6)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  n_along <- 6
  dim <- c(3L, 6L)
  i_along <- 2L
  for (prior in priors) {
    set.seed(0)
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
    set.seed(1)
    ans <- draw_vals_hyperrand(prior = prior,
                               vals_hyper = vals_hyper,
                               dimnames_term = dimnames_term,
                               var_age = var_age,
                               var_time = var_time,
                               n_sim = n_sim)
    set.seed(1)
    dim_by <- dim[-i_along]
    Z <- make_matrix_unconstr_constr(dim_by)
    n_free <- ncol(Z)
    matrix_free <- matrix(seq_len(n_along * n_free) - 1L,
                          nrow = n_along,
                          ncol = n_free)
    levels_free <- seq_len(n_along * n_free)
    mean_slope <- prior[["specific"]][["mean_slope"]]
    sd_slope <- prior[["specific"]][["sd_slope"]]
    slope <- draw_vals_slope(mean_slope = mean_slope,
                             sd_slope = sd_slope,
                             matrix_along_by = matrix_free,
                             n_sim = n_sim)
    trend <- draw_vals_lintrend(slope = slope,
                                matrix_along_by = matrix_free,
                                labels = levels_free)
    error <- draw_vals_ar(coef = vals_hyper[["coef"]],
                          sd = vals_hyper[["sd"]],
                          matrix_along_by = matrix_free,
                          levels_effect = levels_free)
    s <- seq_along(dim)
    dim_along_first <- dim[c(i_along, s[-i_along])]
    m_z <- make_matrix_unconstr_constr_along(dim_along_first)
    m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                                dim_after = dim)
    m <- m_from %*% m_z
    trend <- Matrix::as.matrix(m %*% trend)
    error <- Matrix::as.matrix(m %*% error)
    levels_effect <- dimnames_to_levels(dimnames_term)
    dimnames(trend) <- list(levels_effect, NULL)
    dimnames(error) <- list(levels_effect, NULL)
    expect_equal(ans[["trend"]], trend, info = prior[["specific"]][["nm"]])
    expect_equal(ans[["error"]], error, info = prior[["specific"]][["nm"]])
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    i_1 <- matrix_along_by_effect[1L, 1L] + 1L
    i_2 <- matrix_along_by_effect[2L, 1L] + 1L
    expect_equal(ans[["slope"]][1, ], ans[["trend"]][i_2, ] - ans[["trend"]][i_1, ],
                 info = prior[["specific"]][["nm"]])
  }
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwrandomseasfix - con is 'none'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwrandomseasfix - con = 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwrandomseasvary - con is 'none'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s = 0.01, s_seas = 0.4)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwrandomseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s = 0.01, s_seas = 0.4, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwzeroseasfix - con is 'none'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwzeroseasfix - con = 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwzeroseasvary - con is 'none'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.4)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rwzeroseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.4, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' with RW_Seas con by and finite df maps the reduced series", {
  priors <- list(RW_Seas(n_seas = 4, s_seas = 0, sd_seas = 0.4, con = "by", df = 3),
                 RW_Seas(n_seas = 4, s_seas = 0.3, sd_seas = 0.4, con = "by", df = 3),
                 RW_Seas(n_seas = 4, s_seas = 0, sd_seas = 0.4, sd = 0, con = "by", df = 3),
                 RW_Seas(n_seas = 4, s_seas = 0.3, sd_seas = 0.4, sd = 0, con = "by", df = 3))
  dimnames_term <- list(time = 1:8, region = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  n_sim <- 5
  n_along <- 8
  n_by <- 2
  matrix_along_by <- matrix(seq_len(n_along) - 1L, ncol = 1)
  levels_free <- seq_len(n_along)
  m <- make_matrix_unconstr_constr_along(c(n_along, n_by))
  labels <- dimnames_to_levels(dimnames_term)
  for (prior in priors) {
    vary <- inherits(prior, "bage_prior_rwrandomseasvary") ||
      inherits(prior, "bage_prior_rwzeroseasvary")
    zero <- inherits(prior, "bage_prior_rwzeroseasfix") ||
      inherits(prior, "bage_prior_rwzeroseasvary")
    sd_init <- if (zero) 0 else prior[["specific"]][["sd"]]
    set.seed(0)
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
    set.seed(1)
    ans <- draw_vals_hyperrand(prior = prior,
                               vals_hyper = vals_hyper,
                               dimnames_term = dimnames_term,
                               var_age = var_age,
                               var_time = var_time,
                               n_sim = n_sim)
    sd <- vals_hyper[[nm_sd_innov(prior)]]
    set.seed(1)
    trend <- draw_vals_rw(sd = sd,
                          sd_init = sd_init,
                          matrix_along_by = matrix_along_by,
                          levels_effect = levels_free,
                          df = 3)
    if (vary)
      season <- draw_vals_seasvary(n_seas = 4,
                                   sd_init = prior[["specific"]][["sd_seas"]],
                                   sd_innov = vals_hyper[["sd_seas"]],
                                   matrix_along_by = matrix_along_by)
    else
      season <- draw_vals_seasfix(n_seas = 4,
                                  sd_init = prior[["specific"]][["sd_seas"]],
                                  matrix_along_by = matrix_along_by,
                                  n_sim = n_sim)
    trend <- Matrix::as.matrix(m %*% trend)
    season <- Matrix::as.matrix(m %*% season)
    dimnames(trend) <- list(labels, NULL)
    dimnames(season) <- list(labels, NULL)
    expect_equal(ans[["trend"]], trend, info = class(prior)[[1L]])
    expect_equal(ans[["season"]], season, info = class(prior)[[1L]])
  }
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomar - con is 'none'", {
  set.seed(0)
  prior <- RW2_AR()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("trend", "error"))
  expect_identical(nrow(ans[["error"]]), 40L)
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomar - con = 'by'", {
  set.seed(0)
  prior <- RW2_AR(con = "by")
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("trend", "error"))
  expect_identical(nrow(ans[["error"]]), 40L)
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 10)), rep(0, 10))
})

test_that("'draw_vals_hyperrand' with RW2_AR con by and finite df maps the reduced series", {
  prior <- RW2_AR(con = "by", df = 3)
  n_sim <- 10
  set.seed(0)
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  set.seed(1)
  n_along <- 10
  n_by <- 4
  n_free <- n_by - 1L
  matrix_free <- matrix(seq_len(n_along * n_free) - 1L,
                        nrow = n_along,
                        ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  sd_rw <- vals_hyper[["scale_rw"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  trend <- draw_vals_rw2(sd = sd_rw,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_free,
                         levels_effect = levels_free,
                         df = 3)
  coef <- vals_hyper[["coef"]]
  sd_ar <- vals_hyper[["sd_ar"]]
  error <- draw_vals_ar(coef = coef,
                        sd = sd_ar,
                        matrix_along_by = matrix_free,
                        levels_effect = levels_free)
  m <- make_matrix_unconstr_constr_along(c(n_along, n_by))
  trend <- Matrix::as.matrix(m %*% trend)
  error <- Matrix::as.matrix(m %*% error)
  levels_effect <- dimnames_to_levels(dimnames_term)
  dimnames(trend) <- list(levels_effect, NULL)
  dimnames(error) <- list(levels_effect, NULL)
  expect_equal(ans[["trend"]], trend)
  expect_equal(ans[["error"]], error)
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomseasfix - con is 'none'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomseasfix - con = 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomseasvary - con is 'none'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s = 0.01, s_seas = 0.4)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2randomseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s = 0.01, s_seas = 0.4, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroar - con is 'none'", {
  set.seed(0)
  prior <- RW2_AR(sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("trend", "error"))
  expect_identical(nrow(ans[["error"]]), 40L)
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroar - con = 'by'", {
  set.seed(0)
  prior <- RW2_AR(con = "by", sd = 0)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  expect_identical(names(ans), c("trend", "error"))
  expect_identical(nrow(ans[["error"]]), 40L)
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 10)), rep(0, 10))
})

test_that("'draw_vals_hyperrand' with RW2_AR sd 0 con by and finite df maps the reduced series", {
  prior <- RW2_AR(con = "by", sd = 0, df = 3)
  n_sim <- 10
  set.seed(0)
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 1:10, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = n_sim)
  set.seed(1)
  n_along <- 10
  n_by <- 4
  n_free <- n_by - 1L
  matrix_free <- matrix(seq_len(n_along * n_free) - 1L,
                        nrow = n_along,
                        ncol = n_free)
  levels_free <- seq_len(n_along * n_free)
  sd_rw <- vals_hyper[["scale_rw"]]
  sd_init <- 0
  sd_slope <- prior[["specific"]][["sd_slope"]]
  trend <- draw_vals_rw2(sd = sd_rw,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_free,
                         levels_effect = levels_free,
                         df = 3)
  coef <- vals_hyper[["coef"]]
  sd_ar <- vals_hyper[["sd_ar"]]
  error <- draw_vals_ar(coef = coef,
                        sd = sd_ar,
                        matrix_along_by = matrix_free,
                        levels_effect = levels_free)
  m <- make_matrix_unconstr_constr_along(c(n_along, n_by))
  trend <- Matrix::as.matrix(m %*% trend)
  error <- Matrix::as.matrix(m %*% error)
  levels_effect <- dimnames_to_levels(dimnames_term)
  dimnames(trend) <- list(levels_effect, NULL)
  dimnames(error) <- list(levels_effect, NULL)
  expect_equal(ans[["trend"]], trend)
  expect_equal(ans[["error"]], error)
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroseasfix - con is 'none'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroseasfix - con = 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, s = 0.01, sd = 0, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                             vals_hyper = vals_hyper,
                             dimnames_term = dimnames_term,
                             var_age = var_age,
                             var_time = var_time,
                             n_sim = 10)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroseasvary - con is 'none'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.4)
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
})

test_that("'draw_vals_hyperrand' works with bage_prior_rw2zeroseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s = 0.01, sd = 0, s_seas = 0.4, con = 'by')
  dimnames_term <- list(time = 1:3, region = 1:4)
  var_time <- "time"
  var_age <- "age"
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  set.seed(1)
  ans <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      n_sim = n_sim)
  expect_identical(names(ans), c("trend", "season"))
  expect_equal(rowSums(matrix(ans[["trend"]][,1], nr = 3)), rep(0, 3))
  expect_equal(rowSums(matrix(ans[["season"]][,10], nr = 3)), rep(0, 3))
})

test_that("'draw_vals_hyperrand' with RW2_Seas con by and finite df maps the reduced series", {
  priors <- list(RW2_Seas(n_seas = 4, s_seas = 0, sd_seas = 0.4, con = "by", df = 3),
                 RW2_Seas(n_seas = 4, s_seas = 0.3, sd_seas = 0.4, con = "by", df = 3),
                 RW2_Seas(n_seas = 4, s_seas = 0, sd_seas = 0.4, sd = 0, con = "by", df = 3),
                 RW2_Seas(n_seas = 4, s_seas = 0.3, sd_seas = 0.4, sd = 0, con = "by", df = 3))
  dimnames_term <- list(time = 1:8, region = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  n_sim <- 5
  n_along <- 8
  n_by <- 2
  matrix_along_by <- matrix(seq_len(n_along) - 1L, ncol = 1)
  levels_free <- seq_len(n_along)
  m <- make_matrix_unconstr_constr_along(c(n_along, n_by))
  labels <- dimnames_to_levels(dimnames_term)
  for (prior in priors) {
    vary <- inherits(prior, "bage_prior_rw2randomseasvary") ||
      inherits(prior, "bage_prior_rw2zeroseasvary")
    zero <- inherits(prior, "bage_prior_rw2zeroseasfix") ||
      inherits(prior, "bage_prior_rw2zeroseasvary")
    sd_init <- if (zero) 0 else prior[["specific"]][["sd"]]
    sd_slope <- prior[["specific"]][["sd_slope"]]
    set.seed(0)
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = n_sim)
    set.seed(1)
    ans <- draw_vals_hyperrand(prior = prior,
                               vals_hyper = vals_hyper,
                               dimnames_term = dimnames_term,
                               var_age = var_age,
                               var_time = var_time,
                               n_sim = n_sim)
    sd <- vals_hyper[[nm_sd_innov(prior)]]
    set.seed(1)
    trend <- draw_vals_rw2(sd = sd,
                           sd_init = sd_init,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           levels_effect = levels_free,
                           df = 3)
    if (vary)
      season <- draw_vals_seasvary(n_seas = 4,
                                   sd_init = prior[["specific"]][["sd_seas"]],
                                   sd_innov = vals_hyper[["sd_seas"]],
                                   matrix_along_by = matrix_along_by)
    else
      season <- draw_vals_seasfix(n_seas = 4,
                                  sd_init = prior[["specific"]][["sd_seas"]],
                                  matrix_along_by = matrix_along_by,
                                  n_sim = n_sim)
    trend <- Matrix::as.matrix(m %*% trend)
    season <- Matrix::as.matrix(m %*% season)
    dimnames(trend) <- list(labels, NULL)
    dimnames(season) <- list(labels, NULL)
    expect_equal(ans[["trend"]], trend, info = class(prior)[[1L]])
    expect_equal(ans[["season"]], season, info = class(prior)[[1L]])
  }
})

test_that("'draw_vals_hyperrand' works with bage_prior_svd_lin", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(reg = 1:3,
                        time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(1:3, each = 3),
                      rep(2001:2005, each = 9),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_hyperrand(prior = prior,
                                      vals_hyper = vals_hyper,
                                      dimnames_term = dimnames_term,
                                      var_age = var_age,
                                      var_time = var_time,
                                      var_sexgender = var_sexgender,
                                      n_sim = n_sim)
  set.seed(0)
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  slope <- draw_vals_slope(mean_slope = prior[["specific"]][["mean_slope"]],
                           sd_slope = prior[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by,
                           n_sim = n_sim)
  rownames(slope) <- paste0("slope.comp", 1:3, ".", rep(1:3, each = 3))
  labels <- paste0("comp", 1:3, ".", rep(1:3, each = 3), ".", rep(2001:2005, each = 9))
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = labels)
  error <- draw_vals_norm(sd = vals_hyper[["sd"]],
                          labels = labels)
  ans_expected <- list(slope = slope, trend = trend, error = error)
  expect_identical(ans_obtained, ans_expected)
})



## 'draw_vals_spline' ---------------------------------------------------------

test_that("'draw_vals_spline' returns NULL with non-spline prior main effect", {
  prior <- AR()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 0:80)
  var_time <- "time"
  var_age <- "age"
  levels_spline <- 1:81
  ans <- draw_vals_spline(prior = prior,
                          vals_hyper = vals_hyper,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          levels_spline = levels_spline,
                          n_sim = n_sim)
  expect_identical(ans, NULL)
})

test_that("'draw_vals_spline' works with 'bage_prior_spline' - con is 'none'", {
  set.seed(0)
  prior <- Sp(n_comp = 7)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 0:80, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  levels_spline <- paste(paste0("comp", 1:7), rep(1:4, each = 7), sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_spline(prior = prior,
                                   vals_hyper = vals_hyper,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   levels_spline = levels_spline,
                                   n_sim = n_sim)
  set.seed(0)
  matrix_along_by <- matrix(0:27, nr = 7)
  ans_expected <- draw_vals_rw2(sd = vals_hyper[["sd"]],
                                sd_init <- prior[["specific"]][["sd"]],
                                sd_slope = prior[["specific"]][["sd_slope"]],
                                matrix_along_by = matrix_along_by,
                                levels_effect = levels_spline,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_spline' works with 'bage_prior_spline' - con is 'by'", {
  set.seed(0)
  prior <- Sp(n_comp = 7, con = 'by')
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 0:80, reg = 1:4)
  var_time <- "time"
  var_age <- "age"
  levels_spline <- paste(paste0("comp", 1:7), rep(paste0("reg", 1:3), each = 7), sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_spline(prior = prior,
                                   vals_hyper = vals_hyper,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   levels_spline = levels_spline,
                                   n_sim = n_sim)
  set.seed(0)
  matrix_along_by <- matrix(0:20, nr = 7)
  ans_expected <- draw_vals_rw2(sd = vals_hyper[["sd"]],
                                sd_init <- prior[["specific"]][["sd"]],
                                sd_slope = prior[["specific"]][["sd_slope"]],
                                matrix_along_by = matrix_along_by,
                                levels_effect = levels_spline,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})


## 'draw_vals_svd' ------------------------------------------------------------

test_that("'draw_vals_svd' returns NULL with non-SVD prior main effect", {
  prior <- AR()
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = 0:80)
  var_time <- "time"
  var_age <- "age"
  levels_svd <- 1:81
  ans <- draw_vals_svd(prior = prior,
                       vals_hyper = vals_hyper,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       levels_svd = levels_svd,
                       n_sim = n_sim)
  expect_identical(ans, NULL)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd'", {
  set.seed(0)
  prior <- SVD(HMD)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  levels_svd <- paste0("comp", 1:3)
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  ans_expected <- matrix(rnorm(30), nr = 3, nc = 10,
                         dimnames = list(levels_svd, NULL))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_ar' - con is 'none'", {
  set.seed(0)
  prior <- SVD_AR1(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2003,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                             rep(2001:2003, each = 3),
                             sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:8, nr = 3))
  ans_expected <- draw_vals_ar(coef = vals_hyper[["coef"]],
                               sd = vals_hyper[["sd"]],
                               matrix_along_by = matrix_along_by_free,
                               levels_effect = levels_svd)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_ar' - con is 'by'", {
  set.seed(0)
  prior <- SVD_AR1(HMD, con = 'by', n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2003,
                        region = 1:3,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2003, each = 3),
                      rep(c("region1", "region2"), each = 9),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- matrix(aperm(array(0:17, dim = c(3, 3, 2)), perm = c(2, 1, 3)), nr = 3)
  ans_expected <- draw_vals_ar(coef = vals_hyper[["coef"]],
                               sd = vals_hyper[["sd"]],
                               matrix_along_by = matrix_along_by_free,
                               levels_effect = levels_svd)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' uses t innovations with SVD_DRW and SVD_DRW2 priors with df", {
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2005, each = 3),
                      sep = ".")
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  for (prior in list(SVD_DRW(HMD, df = 3), SVD_DRW(HMD, sd = 0, df = 3),
                     SVD_DRW2(HMD, df = 3), SVD_DRW2(HMD, sd = 0, df = 3))) {
    set.seed(0)
    vals_hyper <- draw_vals_hyper(prior = prior, n_sim = 4)
    set.seed(1)
    ans_obtained <- draw_vals_svd(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_time = "time",
                                  var_age = "age",
                                  var_sexgender = "sex",
                                  levels_svd = levels_svd,
                                  n_sim = 4)
    sd_init <- prior[["specific"]][["sd"]]
    if (is.null(sd_init))
      sd_init <- 0
    set.seed(1)
    if (inherits(prior, c("bage_prior_svd_drwrandom", "bage_prior_svd_drwzero")))
      ans_expected <- draw_vals_drw(sd = vals_hyper[["scale"]],
                                    sd_init = sd_init,
                                    coef = vals_hyper[["coef"]],
                                    matrix_along_by = matrix_along_by_free,
                                    levels_effect = levels_svd,
                                    df = 3)
    else
      ans_expected <- draw_vals_drw2(sd = vals_hyper[["scale"]],
                                     sd_init = sd_init,
                                     sd_slope = prior[["specific"]][["sd_slope"]],
                                     coef = vals_hyper[["coef"]],
                                     matrix_along_by = matrix_along_by_free,
                                     levels_effect = levels_svd,
                                     df = 3)
    expect_identical(ans_obtained, ans_expected)
  }
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_drwrandom'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2005, each = 3),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_drw(sd = vals_hyper[["sd"]],
                                sd_init = prior[["specific"]][["sd"]],
                                coef = vals_hyper[["coef"]],
                                matrix_along_by = matrix_along_by_free,
                                levels_effect = levels_svd,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_drwzero'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2005, each = 3),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_drw(sd = vals_hyper[["sd"]],
                                sd_init = 0,
                                coef = vals_hyper[["coef"]],
                                matrix_along_by = matrix_along_by_free,
                                levels_effect = levels_svd,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_drw2random'", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2005, each = 3),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_drw2(sd = vals_hyper[["sd"]],
                                 sd_init = prior[["specific"]][["sd"]],
                                 sd_slope = prior[["specific"]][["sd_slope"]],
                                 coef = vals_hyper[["coef"]],
                                 matrix_along_by = matrix_along_by_free,
                                 levels_effect = levels_svd,
                                 df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_drw2zero'", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(2001:2005, each = 3),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_drw2(sd = vals_hyper[["sd"]],
                                 sd_init = 0,
                                 sd_slope = prior[["specific"]][["sd_slope"]],
                                 coef = vals_hyper[["coef"]],
                                 matrix_along_by = matrix_along_by_free,
                                 levels_effect = levels_svd,
                                 df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_lin'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(reg = 1:3,
                        time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  vals_hyperrand <- draw_vals_hyperrand(prior = prior,
                                        vals_hyper = vals_hyper,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        n_sim = n_sim)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                vals_hyperrand = vals_hyperrand,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  ans_expected <- vals_hyperrand[["trend"]] + vals_hyperrand[["error"]]
  dimnames(ans_expected) <- list(levels_svd, NULL)
  expect_equal(ans_obtained, ans_expected)
  expect_identical(rownames(vals_hyperrand[["trend"]]), levels_svd)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_linex'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(reg = 1:3,
                        time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(1:3, each = 3),
                      rep(2001:2005, each = 9),
                      sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- matrix(aperm(array(0:44, c(3, 3, 5)), c(3, 1, 2)), nr = 5)
  slope <- draw_vals_slope(mean_slope = prior[["specific"]][["mean_slope"]],
                           sd_slope = prior[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by_free,
                           n_sim = n_sim)
  ans <- draw_vals_lintrend(slope = slope,
                            matrix_along_by = matrix_along_by_free,
                            labels = levels_svd)
  ans_expected <- draw_vals_lintrend(slope = slope,
                                     matrix_along_by = matrix_along_by_free,
                                     labels = levels_svd)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_rwrandom'", {
  set.seed(0)
  prior <- SVD_RW(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(reg = 1:3,
                        time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                      rep(1:3, each = 3),
                      rep(2001:2005, each = 9),
                             sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- matrix(aperm(array(0:44, c(3, 3, 5)), c(3, 1, 2)), nr = 5)
  ans_expected <- draw_vals_rw(sd = vals_hyper[["sd"]],
                               sd_init = prior[["specific"]][["sd"]],
                               matrix_along_by = matrix_along_by_free,
                               levels_effect = levels_svd,
                               df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_rwzero'", {
  set.seed(0)
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                             rep(2001:2005, each = 3),
                             sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_rw(sd = vals_hyper[["sd"]],
                               sd_init = 0,
                               matrix_along_by = matrix_along_by_free,
                               levels_effect = levels_svd,
                               df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_rw2random'", {
  set.seed(0)
  prior <- SVD_RW2(HMD, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                             rep(2001:2005, each = 3),
                             sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_rw2(sd = vals_hyper[["sd"]],
                                sd_init = prior[["specific"]][["sd"]],
                                sd_slope = prior[["specific"]][["sd_slope"]],
                                matrix_along_by = matrix_along_by_free,
                                levels_effect = levels_svd,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_vals_svd' works with 'bage_prior_svd_rw2zero'", {
  set.seed(0)
  prior <- SVD_RW2(HMD, sd = 0, n_comp = 3)
  n_sim <- 10
  vals_hyper <- draw_vals_hyper(prior = prior,
                                n_sim = n_sim)
  dimnames_term <- list(time = 2001:2005,
                        age = c(0:79, "80+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  levels_svd <- paste(paste0("comp", 1:3),
                             rep(2001:2005, each = 3),
                             sep = ".")
  set.seed(0)
  ans_obtained <- draw_vals_svd(prior = prior,
                                vals_hyper = vals_hyper,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                levels_svd = levels_svd,
                                n_sim = n_sim)
  set.seed(0)
  matrix_along_by_free <- t(matrix(0:14, nr = 3))
  ans_expected <- draw_vals_rw2(sd = vals_hyper[["sd"]],
                                sd_init = 0,
                                sd_slope = prior[["specific"]][["sd_slope"]],
                                matrix_along_by = matrix_along_by_free,
                                levels_effect = levels_svd,
                                df = Inf)
  expect_identical(ans_obtained, ans_expected)
})


## forecast_term ------------------------------------------------------------

test_that("'forecast_term' raises error with time-varying term for which method does not exist", {
  set.seed(0)
  prior <- Known(value = 1:5)
  dimnames_term <- list(year = 1:5)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 6:11
  components <- tibble::tibble(term = "year",
                               component = "effect",
                               level = letters[1:5],
                               .fitted = c(-2, -1, 0, 1, 2))
  expect_error(forecast_term(prior = prior,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender,
                             components = components,
                             labels_forecast = labels_forecast),
               "Can't forecast term \"year\"")
})

test_that("'forecast_term' works with bage_prior_ar", {
  set.seed(0)
  prior <- AR(n_coef = 3)
  dimnames_term <- list(year = letters[1:5])
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "coef", "coef", "sd"),
                                                .fitted = vctrs::vec_c(rvec_ar_coef(n_coef = 3, n_draw = 10), rvec::runif_rvec(n = 1, n_draw = 10))),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = letters[6:11])
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  psi_sq <- function(phi) sum(stats::ARMAtoMA(ar = phi, lag.max = 1000)^2)
  ratio <- apply(as.matrix(coef), 2, function(phi) 1 / sqrt(1 + psi_sq(phi)))
  sd_innov <- sd * rvec::rvec_dbl(matrix(ratio, nrow = 1))
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * components[[".fitted"]][4 + 3:5]),
                                              sd = sd_innov)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * c(components[[".fitted"]][4 + 4:5],
                                                                  ans_expected[[".fitted"]][1])),
                                              sd = sd_innov)
  ans_expected[[".fitted"]][3] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * c(components[[".fitted"]][4 + 5],
                                                                  ans_expected[[".fitted"]][1:2])),
                                              sd = sd_innov)
  ans_expected[[".fitted"]][4] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * ans_expected[[".fitted"]][1:3]),
                                              sd = sd_innov)
  ans_expected[[".fitted"]][5] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * ans_expected[[".fitted"]][2:4]),
                                              sd = sd_innov)
  ans_expected[[".fitted"]][6] <- rvec::rnorm_rvec(n = 1,
                                              mean = sum(rev(coef) * ans_expected[[".fitted"]][3:5]),
                                              sd = sd_innov)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_ar - con is 'by'", {
  set.seed(0)
  prior <- AR(con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(
    tibble::tibble(term = "year:reg",
                   component = "hyper",
                   level = c("coef", "coef", "coef", "sd"),
                   .fitted = vctrs::vec_c(rvec_ar_coef(n_coef = 3, n_draw = 10), rvec::runif_rvec(n = 1, n_draw = 10))),
    tibble::tibble(term = "year:reg", component = "effect",
                   level = paste(2001:2005, rep(1:2, each = 5), sep = "."),
                   .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10))
  )
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][1:6], -ans[[".fitted"]][7:12])  
})

test_that("'forecast_term' with AR con by continues one reduced series", {
  set.seed(0)
  prior <- AR(n_coef = 2, con = "by")
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(
    tibble::tibble(term = "year:reg",
                   component = "hyper",
                   level = c("coef", "coef", "sd"),
                   .fitted = vctrs::vec_c(rvec_ar_coef(n_coef = 2, n_draw = 10),
                                          rvec::runif_rvec(n = 1, n_draw = 10))),
    tibble::tibble(term = "year:reg",
                   component = "effect",
                   level = paste(2001:2005, rep(1:2, each = 5), sep = "."),
                   .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10))
  )
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_second_last <- components[[".fitted"]][c(7, 12)]
  beta_last <- components[[".fitted"]][c(8, 13)]
  alpha_second_last <- t(Z) %*% beta_second_last
  alpha_last <- t(Z) %*% beta_last
  n_along_est <- 5
  n_free <- 1
  ar_est_free <- rep(alpha_last[[1]], times = n_along_est * n_free)
  ar_est_free[n_along_est - 1L] <- alpha_second_last
  ar_est_free[n_along_est] <- alpha_last
  coef <- components[[".fitted"]][1:2]
  sd <- components[[".fitted"]][3]
  set.seed(1)
  alpha_forecast <- forecast_ar(ar_est = ar_est_free,
                                coef = coef,
                                sd = sd,
                                matrix_along_by_est = matrix(0:4, ncol = 1),
                                matrix_along_by_forecast = matrix(0:5, ncol = 1))
  m <- make_matrix_unconstr_constr_along(c(6, 2))
  expect_equal(ans[[".fitted"]], m %*% alpha_forecast)
})

test_that("'forecast_term' works with bage_prior_drwrandom", {
  set.seed(0)
  prior <- DRW()
  dimnames_term <- list(year = letters[1:5])
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  set.seed(1)
  expect_equal(ans[[".fitted"]][[1]],
               rvec::rnorm_rvec(n = 1,
                                mean = components[[".fitted"]][7] * components[[".fitted"]][1],
                                sd = components[[".fitted"]][2]))
})

test_that("'forecast_term' uses t innovations with DRW and DRW2 priors with df", {
  dimnames_term <- list(year = letters[1:5])
  labels_forecast <- letters[6:7]
  for (prior in list(DRW(df = 4), DRW(sd = 0, df = 4), DRW2(df = 4), DRW2(sd = 0, df = 4))) {
    set.seed(0)
    components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                  component = "hyper",
                                                  level = c("scale", "coef"),
                                                  .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                   tibble::tibble(term = "year",
                                                  component = "effect",
                                                  level = letters[1:5],
                                                  .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
    fitted <- components[[".fitted"]]
    set.seed(1)
    ans <- forecast_term(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = "year",
                         var_age = "age",
                         var_sexgender = "sex",
                         components = components,
                         labels_forecast = labels_forecast)
    is_drw2 <- inherits(prior, c("bage_prior_drw2random", "bage_prior_drw2zero"))
    forecast_fun <- if (is_drw2) forecast_drw2 else forecast_drw
    set.seed(1)
    expected <- forecast_fun(rw_est = fitted[3:7],
                             sd = fitted[1],
                             coef = fitted[2],
                             matrix_along_by_est = matrix(0:4, nc = 1),
                             matrix_along_by_forecast = matrix(0:1, nc = 1),
                             df = 4)
    expect_equal(ans[[".fitted"]], expected)
  }
})

test_that("'forecast_term' with DRW con by and finite df continues one reduced walk", {
  set.seed(0)
  prior <- DRW(con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_last <- components[[".fitted"]][c(7, 12)]
  alpha_last <- t(Z) %*% beta_last
  sd <- components[[".fitted"]][1]
  coef <- components[[".fitted"]][2]
  set.seed(1)
  alpha_forecast <- rep(alpha_last, times = 6)
  state <- alpha_last
  for (j in seq_len(6)) {
    state <- coef * state + draw_innov_rvec(n = 1L, sd = sd, df = 3)
    alpha_forecast[j] <- state
  }
  m <- make_matrix_unconstr_constr_along(c(6, 2))
  expect_equal(ans[[".fitted"]], m %*% alpha_forecast)
})

test_that("'forecast_term' works with bage_prior_drwzero", {
  set.seed(0)
  prior <- DRW(sd = 0)
  dimnames_term <- list(year = letters[1:5])
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  set.seed(1)
  expect_equal(ans[[".fitted"]][[1]],
               rvec::rnorm_rvec(n = 1,
                                mean = components[[".fitted"]][7] * components[[".fitted"]][1],
                                sd = components[[".fitted"]][2]))
})

test_that("'forecast_term' works with bage_prior_drw2random", {
  set.seed(0)
  prior <- DRW2()
  dimnames_term <- list(year = letters[1:5])
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  set.seed(1)
  expect_equal(ans[[".fitted"]][[1]],
               rvec::rnorm_rvec(n = 1,
                                mean = components[[".fitted"]][7] +
                                  components[[".fitted"]][1] * (components[[".fitted"]][7] - components[[".fitted"]][6]),
                                sd = components[[".fitted"]][2]))
})

test_that("'forecast_term' works with bage_prior_drw2zero", {
  set.seed(0)
  prior <- DRW2(sd = 0)
  dimnames_term <- list(year = letters[1:5])
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  set.seed(1)
  expect_equal(ans[[".fitted"]][[1]],
               rvec::rnorm_rvec(n = 1,
                                mean = components[[".fitted"]][7] +
                                  components[[".fitted"]][1] * (components[[".fitted"]][7] - components[[".fitted"]][6]),
                                sd = components[[".fitted"]][2]))
})

test_that("'forecast_term' with DRW2 con by and finite df continues one reduced walk", {
  set.seed(0)
  prior <- DRW2(con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_second_last <- components[[".fitted"]][c(6, 11)]
  beta_last <- components[[".fitted"]][c(7, 12)]
  alpha_second_last <- t(Z) %*% beta_second_last
  alpha_last <- t(Z) %*% beta_last
  sd <- components[[".fitted"]][1]
  coef <- components[[".fitted"]][2]
  set.seed(1)
  alpha_forecast <- rep(alpha_last, times = 6)
  state_prev <- alpha_second_last
  state <- alpha_last
  for (j in seq_len(6)) {
    state_new <- state + coef * (state - state_prev) +
      draw_innov_rvec(n = 1L, sd = sd, df = 3)
    state_prev <- state
    state <- state_new
    alpha_forecast[j] <- state
  }
  m <- make_matrix_unconstr_constr_along(c(6, 2))
  expect_equal(ans[[".fitted"]], m %*% alpha_forecast)
})

test_that("'forecast_term' works with bage_prior_lin - con is 'none'", {
  set.seed(0)
  prior <- Lin()
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("slope", "slope",
                                                          "sd"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  labels_forecast <- 2006:2011
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  slope <- components[[".fitted"]][components[["level"]] == "slope"]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  intercept <- -0.5 * 6 * slope
  ans_expected[[".fitted"]] <- c(rvec::rnorm_rvec(n = 6,
                                             mean = intercept[1] + (6:11) * slope[1],
                                             sd = sd),
                            rvec::rnorm_rvec(n = 6,
                                             mean = intercept[2] + (6:11) * slope[2],
                                             sd = sd))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_lin - con is 'by'", {
  set.seed(0)
  prior <- Lin(con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("slope", "slope",
                                                          "sd"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  labels_forecast <- 2006:2011
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][4], -ans[[".fitted"]][10])
})

test_that("'forecast_term' works with bage_prior_linar - n_by = 1", {
  set.seed(0)
  prior <- Lin_AR()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("slope", "sd", "coef1", "coef2"),
                                                .fitted = vctrs::vec_c(rvec::runif_rvec(n = 2, n_draw = 10), rvec_ar_coef(n_coef = 2, n_draw = 10))),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  labels_forecast <- 2006:2011
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  effect <- components[[".fitted"]][components[["component"]] == "effect"]
  slope <- components[[".fitted"]][components[["level"]] == "slope"]
  intercept <- -0.5 * 6 * slope
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  coef <- components[[".fitted"]][components[["level"]] %in% c("coef1", "coef2")]
  psi_sq <- function(phi) sum(stats::ARMAtoMA(ar = phi, lag.max = 1000)^2)
  ratio <- apply(as.matrix(coef), 2, function(phi) 1 / sqrt(1 + psi_sq(phi)))
  sd_innov <- sd * rvec::rvec_dbl(matrix(ratio, nrow = 1))
  error_forecast <- rep(effect[[1]], 6)
  set.seed(1)
  trend_forecast <- intercept + slope * (6:11)
  error_forecast[1] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * (components[[".fitted"]][4 + 4:5] -
                                                    (intercept + slope * (4:5)))),
                               sd = sd_innov)
  error_forecast[2] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * c(components[[".fitted"]][4 + 5] - (intercept + slope * 5),
                                                   error_forecast[1])),
                               sd = sd_innov)
  error_forecast[3] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * (error_forecast[1:2])),
                               sd = sd_innov)
  error_forecast[4] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * (error_forecast[2:3])),
                               sd = sd_innov)
  error_forecast[5] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * (error_forecast[3:4])),
                               sd = sd_innov)
  error_forecast[6] <- rvec::rnorm_rvec(n = 1,
                               mean = sum(rev(coef) * (error_forecast[4:5])),
                               sd = sd_innov)
  effect_forecast <- trend_forecast + error_forecast
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "error"), each = 6),
                                 level = rep(as.character(2006:2011), times = 3),
                                 .fitted = c(effect_forecast, trend_forecast, error_forecast))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_linar - con is 'by'", {
  priors <- list(Lin_AR(con = "by"),
                 Lin_AR1(con = "by"))
  dimnames_term <- list(year = 2001:2005, reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2006:2011
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  n_draw <- 10
  n_along_est <- 5
  n_along_forecast <- 6
  n_by <- 2
  levels_est <- paste(2001:2005, rep(1:2, each = 5), sep = ".")
  for (prior in priors) {
    n_coef <- prior[["specific"]][["n_coef"]]
    coef_level <- if (n_coef == 1L) "coef" else paste0("coef", seq_len(n_coef))
    hyper_level <- c("slope", "slope", "sd", coef_level)
    hyper_fitted <- vctrs::vec_c(rvec::runif_rvec(n = 3, n_draw = n_draw),
                                 rvec_ar_coef(n_coef = n_coef, n_draw = n_draw))
    components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                  component = "hyper",
                                                  level = hyper_level,
                                                  .fitted = hyper_fitted),
                                   tibble::tibble(term = "year:reg",
                                                  component = "effect",
                                                  level = levels_est,
                                                  .fitted = rvec::rnorm_rvec(n = length(levels_est),
                                                                              n_draw = n_draw)))
    set.seed(1)
    ans <- forecast_term(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         var_sexgender = var_sexgender,
                         components = components,
                         labels_forecast = labels_forecast)
    set.seed(1)
    term <- "year:reg"
    slope <- get_from_comp_slope(components = components, term = term)
    coef <- get_from_comp_coef(components = components, term = term)
    sd <- get_from_comp_sd(components = components, term = term)
    effect_est <- get_from_comp_effect(components = components, term = term)
    matrix_est <- make_matrix_along_by_effect(prior = prior,
                                              dimnames_term = dimnames_term,
                                              var_time = var_time,
                                              var_age = var_age)
    matrix_forecast <- make_matrix_along_by_effect(prior = prior,
                                                   dimnames_term = dimnames_forecast,
                                                   var_time = var_time,
                                                   var_age = var_age)
    trend_est <- make_lin_trend(slope = slope,
                                matrix_along_by = matrix_est)
    trend_forecast <- forecast_lin_trend(slope = slope,
                                         matrix_along_by_est = matrix_est,
                                         matrix_along_by_forecast = matrix_forecast)
    error_est <- effect_est - trend_est
    Z <- make_matrix_unconstr_constr(n_by)
    n_free <- ncol(Z)
    matrix_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                              nrow = n_along_est,
                              ncol = n_free)
    matrix_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                   nrow = n_along_forecast,
                                   ncol = n_free)
    s_tail <- seq(to = n_along_est, length.out = n_coef)
    beta_last <- error_est[matrix_est[n_along_est, ] + 1L]
    alpha_last <- t(Z) %*% beta_last
    error_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
    for (j in seq_len(n_coef)) {
      i_time <- s_tail[[j]]
      beta <- error_est[matrix_est[i_time, ] + 1L]
      alpha <- t(Z) %*% beta
      i_free <- matrix_est_free[i_time, ] + 1L
      error_free[i_free] <- alpha
    }
    error_forecast_free <- forecast_ar(ar_est = error_free,
                                       coef = coef,
                                       sd = sd,
                                       matrix_along_by_est = matrix_est_free,
                                       matrix_along_by_forecast = matrix_forecast_free)
    m <- make_matrix_unconstr_constr_along(c(n_along_forecast, n_by))
    error_forecast <- m %*% error_forecast_free
    effect_forecast <- trend_forecast + error_forecast
    n_level <- n_along_forecast * n_by
    expect_equal(ans[[".fitted"]][seq_len(n_level)],
                 effect_forecast,
                 info = prior[["specific"]][["nm"]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + n_level],
                 trend_forecast,
                 info = prior[["specific"]][["nm"]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + 2L * n_level],
                 error_forecast,
                 info = prior[["specific"]][["nm"]])
  }
})


test_that("'forecast_term' works with bage_prior_linex - con is 'none'", {
  set.seed(0)
  prior <- Lin(s = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("slope1", "slope2"),
                                                .fitted = rvec::rnorm_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  labels_forecast <- 2006:2011
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  slope <- components[[".fitted"]][components[["component"]] == "hyper"]
  effect <- components[[".fitted"]][components[["component"]] == "effect"]
  intercept <- -0.5 * 6 * slope
  ans_expected[[".fitted"]] <- c(intercept[1] + (6:11) * slope[1],
                            intercept[2] + (6:11) * slope[2])
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_linex - con is 'by'", {
  set.seed(0)
  prior <- Lin(con = 'by', s = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("slope1", "slope2"),
                                                .fitted = rvec::rnorm_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("slope", "slope"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  labels_forecast <- 2006:2011
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][4], -ans[[".fitted"]][10])
})

test_that("'forecast_term' works with bage_prior_norm", {
  set.seed(0)
  prior <- N()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  labels_forecast <- as.character(2006:2011)
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, mean = 0, sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_normfixed", {
  set.seed(0)
  prior <- NFix()
  components <- tibble::tibble(term = "year",
                               component = "effect",
                               level = letters[1:5],
                               .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10))
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  set.seed(1)
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, mean = 0, sd = 1, n_draw = 10)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwrandom - n_by = 1", {
  set.seed(0)
  prior <- RW()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][6],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwrandom - n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- RW()
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 5],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 10],
                                              sd = sd)
  for (i in 8:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwrandom - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW(con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][6], -ans[[".fitted"]][12])
})

test_that("'forecast_term' with RW con by and finite df continues one reduced walk", {
  set.seed(0)
  prior <- RW(con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_last <- components[[".fitted"]][c(6, 11)]
  alpha <- t(Z) %*% beta_last
  sd <- components[[".fitted"]][1]
  set.seed(1)
  alpha_forecast <- rep(alpha, times = 6)
  for (j in seq_len(6)) {
    alpha <- alpha + draw_innov_rvec(n = 1L, sd = sd, df = 3)
    alpha_forecast[j] <- alpha
  }
  m <- make_matrix_unconstr_constr_along(c(6, 2))
  expect_equal(ans[[".fitted"]], m %*% alpha_forecast)
})

test_that("'forecast_term' with RW con by continues the reduced walk when time is not first", {
  set.seed(0)
  prior <- RW(con = "by", df = 3)
  dimnames_term <- list(reg = 1:2,
                        year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2008)
  components <- vctrs::vec_rbind(tibble::tibble(term = "reg:year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 4)),
                                 tibble::tibble(term = "reg:year",
                                                component = "effect",
                                                level = paste(rep(1:2, times = 5),
                                                              rep(2001:2005, each = 2),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 4)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_last <- components[[".fitted"]][c(10, 11)]
  alpha <- t(Z) %*% beta_last
  sd <- components[[".fitted"]][1]
  set.seed(1)
  alpha_forecast <- rep(alpha, times = 3)
  for (j in seq_len(3)) {
    alpha <- alpha + draw_innov_rvec(n = 1L, sd = sd, df = 3)
    alpha_forecast[j] <- alpha
  }
  m_z <- make_matrix_unconstr_constr_along(c(3, 2))
  m_from <- make_matrix_perm_along_from_front(i_along = 2L,
                                              dim_after = c(2, 3))
  expect_equal(ans[[".fitted"]], (m_from %*% m_z) %*% alpha_forecast)
})

test_that("'forecast_term' works with bage_prior_rwrandomseasfix", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][2:6] - components[[".fitted"]][7:11]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw_est <- components[[".fitted"]][12:16]
  rw_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][[1]]
  set.seed(1)
  rw_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = rw_est[5], sd = sd)
  for (i in 2:6)
    rw_forecast[i] <- rvec::rnorm_rvec(n = 1, mean = rw_forecast[i-1], sd = sd)
  ans_expected[[".fitted"]][13] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][14] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][15] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][16] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][17] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][18] <- components[[".fitted"]][7]
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwrandomseasfix - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][2:11] - components[[".fitted"]][12:21]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' with RW_Seas con by and finite df continues the reduced series", {
  priors <- list(RW_Seas(n_seas = 2, s_seas = 0, con = "by", df = 3),
                 RW_Seas(n_seas = 2, s_seas = 1, con = "by", df = 3),
                 RW_Seas(n_seas = 2, s_seas = 0, sd = 0, con = "by", df = 3),
                 RW_Seas(n_seas = 2, s_seas = 1, sd = 0, con = "by", df = 3))
  dimnames_term <- list(year = 2001:2005, sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2008)
  n_draw <- 4
  n_along_est <- 5
  n_along_forecast <- 3
  n_by <- 2
  n_seas <- 2
  levels_est <- dimnames_to_levels(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  for (prior in priors) {
    vary <- inherits(prior, "bage_prior_rwrandomseasvary") ||
      inherits(prior, "bage_prior_rwzeroseasvary")
    if (vary)
      hyper <- tibble::tibble(term = "year:sex",
                              component = "hyper",
                              level = c("sd_seas", "scale"),
                              .fitted = rvec::runif_rvec(n = 2, n_draw = n_draw))
    else
      hyper <- tibble::tibble(term = "year:sex",
                              component = "hyper",
                              level = "scale",
                              .fitted = rvec::runif_rvec(n = 1, n_draw = n_draw))
    components <- vctrs::vec_rbind(hyper,
                                   tibble::tibble(term = "year:sex",
                                                  component = "trend",
                                                  level = levels_est,
                                                  .fitted = rvec::rnorm_rvec(n = length(levels_est),
                                                                              n_draw = n_draw)),
                                   tibble::tibble(term = "year:sex",
                                                  component = "season",
                                                  level = levels_est,
                                                  .fitted = rvec::rnorm_rvec(n = length(levels_est),
                                                                              n_draw = n_draw)))
    matrix_along_by_est <- make_matrix_along_by_effect(prior = prior,
                                                       dimnames_term = dimnames_term,
                                                       var_time = var_time,
                                                       var_age = var_age)
    matrix_along_by_forecast <- make_matrix_along_by_effect(prior = prior,
                                                            dimnames_term = dimnames_forecast,
                                                            var_time = var_time,
                                                            var_age = var_age)
    set.seed(1)
    ans <- forecast_term(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         var_sexgender = var_sexgender,
                         components = components,
                         labels_forecast = labels_forecast)
    rw_est <- get_from_comp_trend(components = components, term = "year:sex")
    seas_est <- get_from_comp_season(components = components, term = "year:sex")
    sd <- get_from_comp_sd(components = components, term = "year:sex")
    Z <- make_matrix_unconstr_constr(n_by)
    n_free <- ncol(Z)
    matrix_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                              nrow = n_along_est,
                              ncol = n_free)
    matrix_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                   nrow = n_along_forecast,
                                   ncol = n_free)
    i_last <- matrix_along_by_est[n_along_est, ] + 1L
    alpha_last <- t(Z) %*% rw_est[i_last]
    rw_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
    i_last_free <- matrix_est_free[n_along_est, ] + 1L
    rw_est_free[i_last_free] <- alpha_last
    s_tail <- seq.int(to = n_along_est, length.out = n_seas)
    seas_est_free <- rep(seas_est[[1L]], times = n_along_est * n_free)
    for (i_tail in s_tail) {
      i_beta <- matrix_along_by_est[i_tail, ] + 1L
      alpha <- t(Z) %*% seas_est[i_beta]
      i_alpha <- matrix_est_free[i_tail, ] + 1L
      seas_est_free[i_alpha] <- alpha
    }
    set.seed(1)
    rw_free <- forecast_rw(rw_est = rw_est_free,
                           sd = sd,
                           matrix_along_by_est = matrix_est_free,
                           matrix_along_by_forecast = matrix_forecast_free,
                           df = 3)
    if (vary) {
      sd_seas <- get_from_comp_sd_seas(components = components, term = "year:sex")
      seas_free <- forecast_seasvary(n_seas = n_seas,
                                     seas_est = seas_est_free,
                                     sd = sd_seas,
                                     matrix_along_by_est = matrix_est_free,
                                     matrix_along_by_forecast = matrix_forecast_free)
    }
    else
      seas_free <- forecast_seasfix(n_seas = n_seas,
                                    seas_est = seas_est_free,
                                    matrix_along_by_est = matrix_est_free,
                                    matrix_along_by_forecast = matrix_forecast_free)
    m <- make_matrix_unconstr_constr_along(c(n_along_forecast, n_by))
    rw_forecast <- m %*% rw_free
    seas_forecast <- m %*% seas_free
    n_level <- n_along_forecast * n_by
    expect_equal(ans[[".fitted"]][seq_len(n_level)],
                 rw_forecast + seas_forecast,
                 info = class(prior)[[1L]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + n_level],
                 rw_forecast,
                 info = class(prior)[[1L]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + 2L * n_level],
                 seas_forecast,
                 info = class(prior)[[1L]])
  }
})

test_that("'forecast_term' works with bage_prior_rwrandomseasvary", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 1)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][3:7] - components[[".fitted"]][8:12]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw_est <- components[[".fitted"]][13:17]
  rw_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_seas <- components[[".fitted"]][[1]]
  sd <- components[[".fitted"]][[2]]
  set.seed(1)
  rw_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = rw_est[5], sd = sd)
  for (i in 2:6)
    rw_forecast[i] <- rvec::rnorm_rvec(n = 1, mean = rw_forecast[i-1], sd = sd)
  ## forecast periods 6-11; with 2 seasons, periods 6, 8, 10 are
  ## the last season of their year, so equal minus the other season
  ans_expected[[".fitted"]][13] <- -components[[".fitted"]][12]
  ans_expected[[".fitted"]][14] <- rvec::rnorm_rvec(n = 1,
                                               components[[".fitted"]][12],
                                               sd = sd_seas)
  for (i in c(4, 6)) {
    ans_expected[[".fitted"]][11 + i] <- -ans_expected[[".fitted"]][10 + i]
    ans_expected[[".fitted"]][12 + i] <- rvec::rnorm_rvec(n = 1,
                                                     ans_expected[[".fitted"]][10 + i],
                                                     sd = sd_seas)
  }
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwrandomseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 1, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][3:12] - components[[".fitted"]][13:22]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})



test_that("'forecast_term' works with bage_prior_rwzero - n_by = 1", {
  set.seed(0)
  prior <- RW(sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][6],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwzero - n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- RW(sd = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 5],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 10],
                                              sd = sd)
  for (i in 8:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwzero - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW(con = 'by', sd = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][6], -ans[[".fitted"]][12])
})

test_that("'forecast_term' works with bage_prior_rwzeroseasfix", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = letters[1:5],
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][2:6] - components[[".fitted"]][7:11]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw_est <- components[[".fitted"]][12:16]
  rw_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][[1]]
  set.seed(1)
  rw_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = rw_est[5], sd = sd)
  for (i in 2:6)
    rw_forecast[i] <- rvec::rnorm_rvec(n = 1, mean = rw_forecast[i-1], sd = sd)
  ans_expected[[".fitted"]][13] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][14] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][15] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][16] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][17] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][18] <- components[[".fitted"]][7]
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwzeroseasfix - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 0, con = 'by', sd = 0)
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][2:11] - components[[".fitted"]][12:21]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' works with bage_prior_rwzeroseasvary", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 1, sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][3:7] - components[[".fitted"]][8:12]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw_est <- components[[".fitted"]][13:17]
  rw_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_seas <- components[[".fitted"]][[1]]
  sd <- components[[".fitted"]][[2]]
  set.seed(1)
  rw_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = rw_est[5], sd = sd)
  for (i in 2:6)
    rw_forecast[i] <- rvec::rnorm_rvec(n = 1, mean = rw_forecast[i-1], sd = sd)
  ## forecast periods 6-11; with 2 seasons, periods 6, 8, 10 are
  ## the last season of their year, so equal minus the other season
  ans_expected[[".fitted"]][13] <- -components[[".fitted"]][12]
  ans_expected[[".fitted"]][14] <- rvec::rnorm_rvec(n = 1,
                                               components[[".fitted"]][12],
                                               sd = sd_seas)
  for (i in c(4, 6)) {
    ans_expected[[".fitted"]][11 + i] <- -ans_expected[[".fitted"]][10 + i]
    ans_expected[[".fitted"]][12 + i] <- rvec::rnorm_rvec(n = 1,
                                                     ans_expected[[".fitted"]][10 + i],
                                                     sd = sd_seas)
  }
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rwzeroseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW_Seas(n_seas = 2, s_seas = 1, con = 'by', sd = 0)
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][3:12] - components[[".fitted"]][13:22]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' works with bage_prior_rw2random - n_by = 1", {
  set.seed(0)
  prior <- RW2()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][6] - components[[".fitted"]][5],
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][1] -
                                                components[[".fitted"]][6],
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2random - n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- RW2()
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][6] - components[[".fitted"]][5],
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][1] -
                                                components[[".fitted"]][6],
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][11] -
                                                components[[".fitted"]][10],
                                              sd = sd)
  ans_expected[[".fitted"]][8] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][7] -
                                                components[[".fitted"]][11],
                                              sd = sd)
  for (i in 9:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2random - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW2(con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][3], -ans[[".fitted"]][9])  
})

test_that("'forecast_term' with RW2 con by and finite df continues one reduced walk", {
  set.seed(0)
  prior <- RW2(con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  Z <- make_matrix_unconstr_constr(2)
  beta_second_last <- components[[".fitted"]][c(5, 10)]
  beta_last <- components[[".fitted"]][c(6, 11)]
  alpha_second_last <- t(Z) %*% beta_second_last
  alpha_last <- t(Z) %*% beta_last
  sd <- components[[".fitted"]][1]
  set.seed(1)
  alpha_forecast <- rep(alpha_last, times = 6)
  state_prev <- alpha_second_last
  state <- alpha_last
  for (j in seq_len(6)) {
    state_new <- 2 * state - state_prev + draw_innov_rvec(n = 1L, sd = sd, df = 3)
    state_prev <- state
    state <- state_new
    alpha_forecast[j] <- state
  }
  m <- make_matrix_unconstr_constr_along(c(6, 2))
  expect_equal(ans[[".fitted"]], m %*% alpha_forecast)
})

test_that("'forecast_term' works with bage_prior_rw2randomar - n_by = 1", {
  set.seed(0)
  prior <- RW2_AR1()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_rw", "coef", "sd_ar"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = rep(c("effect", "trend", "error"), each = 5),
                                                level = rep(as.character(2001:2005), 3),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "error"),
                                                 each = 6),
                                 level = rep(as.character(2006:2011), 3))
  rw <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_rw <- components[[".fitted"]][components[["level"]] == "sd_rw"]
  ar <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_ar <- components[[".fitted"]][components[["level"]] == "sd_ar"]
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd_ar_innov <- sd_ar * sqrt(1 - coef^2)
  set.seed(1)
  rw[1] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * components[[".fitted"]][13] - components[[".fitted"]][12],
                            sd = sd_rw)
  rw[2] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * rw[1] - components[[".fitted"]][13],
                            sd = sd_rw)
  for (i in 3:6)
    rw[i] <- rvec::rnorm_rvec(n = 1,
                              mean = 2 * rw[i-1] - rw[i-2],
                              sd = sd_rw)
  ar[1] <- rvec::rnorm_rvec(n = 1,
                            mean = coef * components[[".fitted"]][18],
                            sd = sd_ar_innov)
  for (i in 2:6)
    ar[i] <- rvec::rnorm_rvec(n = 1,
                              mean = coef * ar[i-1],
                              sd = sd_ar_innov)
  ans_expected[[".fitted"]] <- vctrs::vec_c(rw + ar, rw, ar)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2randomseasfix", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][2:6] - components[[".fitted"]][7:11]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw2_est <- components[[".fitted"]][12:16]
  rw2_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][[1]]
  set.seed(1)
  rw2_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_est[5] - rw2_est[4], sd = sd)
  rw2_forecast[2] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_forecast[1] - rw2_est[5], sd = sd)
  for (i in 3:6)
    rw2_forecast[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * rw2_forecast[i-1] - rw2_forecast[i-2],
                                        sd = sd)
  ans_expected[[".fitted"]][13] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][14] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][15] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][16] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][17] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][18] <- components[[".fitted"]][7]
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw2_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw2_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2randomseasfix - con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][2:11] - components[[".fitted"]][12:21]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' works with bage_prior_rw2randomseasvary", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 1)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][3:7] - components[[".fitted"]][8:12]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw2_est <- components[[".fitted"]][13:17]
  rw2_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_seas <- components[[".fitted"]][[1]]
  sd <- components[[".fitted"]][[2]]
  set.seed(1)
  rw2_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_est[5] - rw2_est[4], sd = sd)
  rw2_forecast[2] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_forecast[1] - rw2_est[5], sd = sd)
  for (i in 3:6)
    rw2_forecast[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * rw2_forecast[i-1] - rw2_forecast[i-2],
                                        sd = sd)
  ## forecast periods 6-11; with 2 seasons, periods 6, 8, 10 are
  ## the last season of their year, so equal minus the other season
  ans_expected[[".fitted"]][13] <- -components[[".fitted"]][12]
  ans_expected[[".fitted"]][14] <- rvec::rnorm_rvec(n = 1,
                                               components[[".fitted"]][12],
                                               sd = sd_seas)
  for (i in c(4, 6)) {
    ans_expected[[".fitted"]][11 + i] <- -ans_expected[[".fitted"]][10 + i]
    ans_expected[[".fitted"]][12 + i] <- rvec::rnorm_rvec(n = 1,
                                                     ans_expected[[".fitted"]][10 + i],
                                                     sd = sd_seas)
  }
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw2_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw2_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2randomseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0.1, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][3:12] - components[[".fitted"]][13:22]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' works with bage_prior_rw2zero - n_by = 1", {
  set.seed(0)
  prior <- RW2(sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = "effect",
                                 level = as.character(2006:2011))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][6] - components[[".fitted"]][5],
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][1] -
                                                components[[".fitted"]][6],
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2zero - n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- RW2(sd = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "effect",
                                 level = paste(2006:2011,
                                               rep(1:2, each = 6),
                                               sep = "."))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][6] - components[[".fitted"]][5],
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][1] -
                                                components[[".fitted"]][6],
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * components[[".fitted"]][11] -
                                                components[[".fitted"]][10],
                                              sd = sd)
  ans_expected[[".fitted"]][8] <- rvec::rnorm_rvec(n = 1,
                                              mean = 2 * ans_expected[[".fitted"]][7] -
                                                components[[".fitted"]][11],
                                              sd = sd)
  for (i in 9:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = 2 * ans_expected[[".fitted"]][i-1] -
                                                  ans_expected[[".fitted"]][i-2],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2zero - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW2(sd = 0, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][3], -ans[[".fitted"]][9])  
})

test_that("'forecast_term' works with bage_prior_rw2zeroseasfix - n_by = 1", {
  set.seed(0)
  prior <- RW2_Seas(sd = 0, n_seas = 2, s_seas = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][2:6] - components[[".fitted"]][7:11]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw2_est <- components[[".fitted"]][12:16]
  rw2_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd <- components[[".fitted"]][[1]]
  set.seed(1)
  rw2_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_est[5] - rw2_est[4], sd = sd)
  rw2_forecast[2] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_forecast[1] - rw2_est[5], sd = sd)
  for (i in 3:6)
    rw2_forecast[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * rw2_forecast[i-1] - rw2_forecast[i-2],
                                        sd = sd)
  ans_expected[[".fitted"]][13] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][14] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][15] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][16] <- components[[".fitted"]][7]
  ans_expected[[".fitted"]][17] <- components[[".fitted"]][8]
  ans_expected[[".fitted"]][18] <- components[[".fitted"]][7]
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw2_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw2_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2zeroseasfix - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(sd = 0, con = 'by', s_seas = 0, n_seas = 3)
  dimnames_term <- list(year = 2001:2004,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][3], -ans[[".fitted"]][9])  
})

test_that("'forecast_term' works with bage_prior_rw2zeroar - n_by = 1", {
  set.seed(0)
  prior <- RW2_AR1(sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_rw", "coef", "sd_ar"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = rep(c("effect", "trend", "error"), each = 5),
                                                level = rep(as.character(2001:2005), 3),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "error"),
                                                 each = 6),
                                 level = rep(as.character(2006:2011), 3))
  rw <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_rw <- components[[".fitted"]][components[["level"]] == "sd_rw"]
  ar <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_ar <- components[[".fitted"]][components[["level"]] == "sd_ar"]
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd_ar_innov <- sd_ar * sqrt(1 - coef^2)
  set.seed(1)
  rw[1] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * components[[".fitted"]][13] - components[[".fitted"]][12],
                            sd = sd_rw)
  rw[2] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * rw[1] - components[[".fitted"]][13],
                            sd = sd_rw)
  for (i in 3:6)
    rw[i] <- rvec::rnorm_rvec(n = 1,
                              mean = 2 * rw[i-1] - rw[i-2],
                              sd = sd_rw)
  ar[1] <- rvec::rnorm_rvec(n = 1,
                            mean = coef * components[[".fitted"]][18],
                            sd = sd_ar_innov)
  for (i in 2:6)
    ar[i] <- rvec::rnorm_rvec(n = 1,
                              mean = coef * ar[i-1],
                              sd = sd_ar_innov)
  ans_expected[[".fitted"]] <- vctrs::vec_c(rw + ar, rw, ar)
  expect_equal(ans_obtained, ans_expected)
})
                       
test_that("'forecast_term' works with bage_prior_rw2zeroar - n_by = 1", {
  set.seed(0)
  prior <- RW2_AR1(sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_rw", "coef", "sd_ar"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = rep(c("effect", "trend", "error"), each = 5),
                                                level = rep(as.character(2001:2005), 3),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "error"),
                                                 each = 6),
                                 level = rep(as.character(2006:2011), 3))
  rw <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_rw <- components[[".fitted"]][components[["level"]] == "sd_rw"]
  ar <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_ar <- components[[".fitted"]][components[["level"]] == "sd_ar"]
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd_ar_innov <- sd_ar * sqrt(1 - coef^2)
  set.seed(1)
  rw[1] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * components[[".fitted"]][13] - components[[".fitted"]][12],
                            sd = sd_rw)
  rw[2] <- rvec::rnorm_rvec(n = 1,
                            mean = 2 * rw[1] - components[[".fitted"]][13],
                            sd = sd_rw)
  for (i in 3:6)
    rw[i] <- rvec::rnorm_rvec(n = 1,
                              mean = 2 * rw[i-1] - rw[i-2],
                              sd = sd_rw)
  ar[1] <- rvec::rnorm_rvec(n = 1,
                            mean = coef * components[[".fitted"]][18],
                            sd = sd_ar_innov)
  for (i in 2:6)
    ar[i] <- rvec::rnorm_rvec(n = 1,
                              mean = coef * ar[i-1],
                              sd = sd_ar_innov)
  ans_expected[[".fitted"]] <- vctrs::vec_c(rw + ar, rw, ar)
  expect_equal(ans_obtained, ans_expected)
})


test_that("'forecast_term' works with bage_prior_rw2zeroseasvary", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 1, sd = 0)
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "season",
                                                level = as.character(2001:2005),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 5)))
  trend <- components[[".fitted"]][3:7] - components[[".fitted"]][8:12]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year",
                                                component = "trend",
                                                level = as.character(2001:2005),
                                                .fitted = trend))
  set.seed(1)
  ans_obtained <- forecast_term(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender,
                                components = components,
                                labels_forecast = labels_forecast)
  ans_expected <- tibble::tibble(term = "year",
                                 component = rep(c("effect", "trend", "season"), each = 6),
                                 level = rep(as.character(2006:2011), 3))
  ans_expected[[".fitted"]] <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  rw2_est <- components[[".fitted"]][13:17]
  rw2_forecast <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  sd_seas <- components[[".fitted"]][[1]]
  sd <- components[[".fitted"]][[2]]
  set.seed(1)
  rw2_forecast[1] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_est[5] - rw2_est[4], sd = sd)
  rw2_forecast[2] <- rvec::rnorm_rvec(n = 1, mean = 2 * rw2_forecast[1] - rw2_est[5], sd = sd)
  for (i in 3:6)
    rw2_forecast[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * rw2_forecast[i-1] - rw2_forecast[i-2],
                                        sd = sd)
  ## forecast periods 6-11; with 2 seasons, periods 6, 8, 10 are
  ## the last season of their year, so equal minus the other season
  ans_expected[[".fitted"]][13] <- -components[[".fitted"]][12]
  ans_expected[[".fitted"]][14] <- rvec::rnorm_rvec(n = 1,
                                               components[[".fitted"]][12],
                                               sd = sd_seas)
  for (i in c(4, 6)) {
    ans_expected[[".fitted"]][11 + i] <- -ans_expected[[".fitted"]][10 + i]
    ans_expected[[".fitted"]][12 + i] <- rvec::rnorm_rvec(n = 1,
                                                     ans_expected[[".fitted"]][10 + i],
                                                     sd = sd_seas)
  }
  effect_forecast <- ans_expected[[".fitted"]][13:18] + rw2_forecast
  ans_expected[[".fitted"]][1:6] <- effect_forecast
  ans_expected[[".fitted"]][7:12] <- rw2_forecast
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term' works with bage_prior_rw2zeroseasvary - con is 'by'", {
  set.seed(0)
  prior <- RW2_Seas(n_seas = 2, s_seas = 0.1, sd = 0, con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:sex",
                                                component = "hyper",
                                                level = c("sd_seas", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:sex",
                                                component = "season",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = rep(rvec::rnorm_rvec(n = 2, n_draw = 10),
                                                              length.out = 10)))
  trend <- components[[".fitted"]][3:12] - components[[".fitted"]][13:22]
  components <- vctrs::vec_rbind(components,
                                 tibble::tibble(term = "year:sex",
                                                component = "trend",
                                                level = paste(2001:2005,
                                                              rep(c("f", "m"), each = 5),
                                                              sep = "."),
                                                .fitted = trend))
  set.seed(1)
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][2], -ans[[".fitted"]][8])
  expect_equal(ans[[".fitted"]][15], -ans[[".fitted"]][21])
  expect_equal(ans[[".fitted"]][29], -ans[[".fitted"]][35])
})

test_that("'forecast_term' with RW2_Seas con by and finite df continues the reduced series", {
  priors <- list(RW2_Seas(n_seas = 2, s_seas = 0, con = "by", df = 3),
                 RW2_Seas(n_seas = 2, s_seas = 1, con = "by", df = 3),
                 RW2_Seas(n_seas = 2, s_seas = 0, sd = 0, con = "by", df = 3),
                 RW2_Seas(n_seas = 2, s_seas = 1, sd = 0, con = "by", df = 3))
  dimnames_term <- list(year = 2001:2005, sex = c("f", "m"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- as.character(2006:2008)
  n_draw <- 4
  n_along_est <- 5
  n_along_forecast <- 3
  n_by <- 2
  n_seas <- 2
  levels_est <- dimnames_to_levels(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  for (prior in priors) {
    vary <- inherits(prior, "bage_prior_rw2randomseasvary") ||
      inherits(prior, "bage_prior_rw2zeroseasvary")
    if (vary)
      hyper <- tibble::tibble(term = "year:sex",
                              component = "hyper",
                              level = c("sd_seas", "scale"),
                              .fitted = rvec::runif_rvec(n = 2, n_draw = n_draw))
    else
      hyper <- tibble::tibble(term = "year:sex",
                              component = "hyper",
                              level = "scale",
                              .fitted = rvec::runif_rvec(n = 1, n_draw = n_draw))
    components <- vctrs::vec_rbind(hyper,
                                   tibble::tibble(term = "year:sex",
                                                  component = "trend",
                                                  level = levels_est,
                                                  .fitted = rvec::rnorm_rvec(n = length(levels_est),
                                                                              n_draw = n_draw)),
                                   tibble::tibble(term = "year:sex",
                                                  component = "season",
                                                  level = levels_est,
                                                  .fitted = rvec::rnorm_rvec(n = length(levels_est),
                                                                              n_draw = n_draw)))
    matrix_along_by_est <- make_matrix_along_by_effect(prior = prior,
                                                       dimnames_term = dimnames_term,
                                                       var_time = var_time,
                                                       var_age = var_age)
    matrix_along_by_forecast <- make_matrix_along_by_effect(prior = prior,
                                                            dimnames_term = dimnames_forecast,
                                                            var_time = var_time,
                                                            var_age = var_age)
    set.seed(1)
    ans <- forecast_term(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         var_sexgender = var_sexgender,
                         components = components,
                         labels_forecast = labels_forecast)
    rw_est <- get_from_comp_trend(components = components, term = "year:sex")
    seas_est <- get_from_comp_season(components = components, term = "year:sex")
    sd <- get_from_comp_sd(components = components, term = "year:sex")
    Z <- make_matrix_unconstr_constr(n_by)
    n_free <- ncol(Z)
    matrix_est_free <- matrix(seq_len(n_along_est * n_free) - 1L,
                              nrow = n_along_est,
                              ncol = n_free)
    matrix_forecast_free <- matrix(seq_len(n_along_forecast * n_free) - 1L,
                                   nrow = n_along_forecast,
                                   ncol = n_free)
    i_last <- matrix_along_by_est[n_along_est, ] + 1L
    i_second_last <- matrix_along_by_est[n_along_est - 1L, ] + 1L
    alpha_last <- t(Z) %*% rw_est[i_last]
    alpha_second_last <- t(Z) %*% rw_est[i_second_last]
    rw_est_free <- rep(alpha_last[[1L]], times = n_along_est * n_free)
    i_last_free <- matrix_est_free[n_along_est, ] + 1L
    i_second_last_free <- matrix_est_free[n_along_est - 1L, ] + 1L
    rw_est_free[i_second_last_free] <- alpha_second_last
    rw_est_free[i_last_free] <- alpha_last
    s_tail <- seq.int(to = n_along_est, length.out = n_seas)
    seas_est_free <- rep(seas_est[[1L]], times = n_along_est * n_free)
    for (i_tail in s_tail) {
      i_beta <- matrix_along_by_est[i_tail, ] + 1L
      alpha <- t(Z) %*% seas_est[i_beta]
      i_alpha <- matrix_est_free[i_tail, ] + 1L
      seas_est_free[i_alpha] <- alpha
    }
    set.seed(1)
    rw_free <- forecast_rw2(rw2_est = rw_est_free,
                            sd = sd,
                            matrix_along_by_est = matrix_est_free,
                            matrix_along_by_forecast = matrix_forecast_free,
                            df = 3)
    if (vary) {
      sd_seas <- get_from_comp_sd_seas(components = components, term = "year:sex")
      seas_free <- forecast_seasvary(n_seas = n_seas,
                                     seas_est = seas_est_free,
                                     sd = sd_seas,
                                     matrix_along_by_est = matrix_est_free,
                                     matrix_along_by_forecast = matrix_forecast_free)
    }
    else
      seas_free <- forecast_seasfix(n_seas = n_seas,
                                    seas_est = seas_est_free,
                                    matrix_along_by_est = matrix_est_free,
                                    matrix_along_by_forecast = matrix_forecast_free)
    m <- make_matrix_unconstr_constr_along(c(n_along_forecast, n_by))
    rw_forecast <- m %*% rw_free
    seas_forecast <- m %*% seas_free
    n_level <- n_along_forecast * n_by
    expect_equal(ans[[".fitted"]][seq_len(n_level)],
                 rw_forecast + seas_forecast,
                 info = class(prior)[[1L]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + n_level],
                 rw_forecast,
                 info = class(prior)[[1L]])
    expect_equal(ans[[".fitted"]][seq_len(n_level) + 2L * n_level],
                 seas_forecast,
                 info = class(prior)[[1L]])
  }
})


test_that("'forecast_term' works with bage_prior_svd_ar - con is 'none'", {
  set.seed(0)
  prior <- SVD_AR(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("coef", "coef", "sd"),
                                                .fitted = vctrs::vec_c(rvec_ar_coef(n_coef = 2, n_draw = 10), rvec::runif_rvec(n = 1, n_draw = 10))),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_ar - con is 'by'", {
  set.seed(0)
  prior <- SVD_AR(HMD, con = 'by', n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("coef", "coef", "sd"),
                                                .fitted = vctrs::vec_c(rvec_ar_coef(n_coef = 2, n_draw = 10), rvec::runif_rvec(n = 1, n_draw = 10))),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_equal(rvec::draws_mean(sum(ans[[".fitted"]][57:70])), 0)
})

test_that("'forecast_term' works with bage_prior_svd_drwrandom - con is 'none'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_drwzero - con is 'none'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_drwrandom - con is 'by'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, con = 'by', n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
  expect_equal(rvec::draws_mean(sum(ans[[".fitted"]][57:70])), 0)
})

test_that("'forecast_term' works with bage_prior_svd_drw2random - con is 'by'", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_drw2zero - con is 'by'", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, con = 'by', sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
  expect_equal(rvec::draws_mean(sum(ans[[".fitted"]][57:70])), 0)
})
  
test_that("'forecast_term' works with bage_prior_svd_lin - con is 'none'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("slope.comp1", "slope.comp2", "slope.comp3"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_linex - con is 'none'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3, s = 0)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = c("slope.comp1", "slope.comp2", "slope.comp3"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_rwrandom - con is 'none'", {
  set.seed(0)
  prior <- SVD_RW(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_rwzero - con is 'none'", {
  set.seed(0)
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_rwrandom - con is 'by'", {
  set.seed(0)
  prior <- SVD_RW(HMD, con = 'by', n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
  expect_equal(rvec::draws_mean(sum(ans[[".fitted"]][57:70])), 0)
})

test_that("'forecast_term' works with bage_prior_svd_rw2random - con is 'by'", {
  set.seed(0)
  prior <- SVD_RW2(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
})

test_that("'forecast_term' works with bage_prior_svd_rw2zero - con is 'by'", {
  set.seed(0)
  prior <- SVD_RW2(HMD, con = 'by', sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- vctrs::vec_rbind(tibble::tibble(term = "age:time",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "age:time",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(2001:2010, each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  ans <- forecast_term(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       var_sexgender = var_sexgender,
                       components = components,
                       labels_forecast = labels_forecast)
  expect_identical(names(ans), c("term", "component", "level", ".fitted"))
  expect_setequal(ans[["component"]], c("svd", "effect"))
  expect_identical(nrow(ans), 15L + length(dimnames_term[["age"]]) * 5L)
  expect_equal(rvec::draws_mean(sum(ans[[".fitted"]][57:70])), 0)
})


## 'generate_prior_helper' ----------------------------------------------------

test_that("'generate_prior_helper' works with valid inputs, not along-by", {
  x <- N()
  ans_obtained <- generate_prior_helper(x = x, n_element = 5, n_draw = 2)
  draw <- factor(rep(c("Draw 1", "Draw 2"), each = 5))
  ans_expected <- list(ans = tibble::tibble(draw = draw,
                                            element = rep(1:5, times = 2)),
                       matrix_along_by = matrix(0:4, nc = 1, dimnames = list(seq_len(5), NULL)),
                       levels_effect = 1:5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'generate_prior_helper' works with valid inputs, along-by, n_by = 1", {
  x <- AR()
  ans_obtained <- generate_prior_helper(x = x, n_along = 5, n_by = 1, n_draw = 2)
  draw <- factor(rep(c("Draw 1", "Draw 2"), each = 5))
  by <- factor(rep("By 1", 10))
  levels_effect <- paste(1, 1:5, sep = ".")
  ans_expected <- list(ans = tibble::tibble(draw = draw,
                                            by = by,
                                            along = rep(1:5, times = 2)),
                       matrix_along_by = matrix(0:4, nc = 1, dimnames = list(seq_len(5), 1L)),
                       levels_effect = levels_effect)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'generate_prior_helper' works with valid inputs, along-by, n_by = 2", {
  x <- AR()
  ans_obtained <- generate_prior_helper(x = x, n_along = 5, n_by = 2, n_draw = 2)
  draw <- factor(rep(c("Draw 1", "Draw 2"), each = 10))
  by <- factor(rep(rep(paste("By", 1:2), each = 5), times = 2))
  ans_expected <- list(ans = tibble::tibble(draw = draw,
                                            by = by,
                                            along = rep(1:5, times = 4)),
                       matrix_along_by = matrix(0:9, nc = 2, dimnames = list(1:5, 1:2)),
                       levels_effect = paste(rep(1:2, each = 5), 1:5, sep = "."))
  expect_identical(ans_obtained, ans_expected)
})


## 'generate' -----------------------------------------------------------------

test_that("'generate' works with bage_prior_ar, n_by = 1", {
  x <- AR()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  ans_expected <- draw_vals_ar(coef = coef,
                               sd = sd,
                               matrix_along_by = matrix(0:19, nr = 20),
                               levels_effect = seq_len(20))
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_ar, n_by = 2", {
  x <- AR()
  set.seed(0)
  n_along <- 10
  n_draw <- 25
  n_by <- 2
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(0:19, nc = 2)
  ans_expected <- draw_vals_ar(coef = coef,
                               sd = sd,
                               matrix_along_by = matrix(0:19, nr = n_along),
                               levels_effect = paste(rep(1:2, each = n_along),
                                                     seq_len(n_along),
                                                     sep = "."))
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = 10), times = 25)),
                         along = rep(seq_len(10), times = 2 * n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_ar, n_by = 2, con = 'by'", {
  x <- AR(con = "by")
  set.seed(0)
  n_along <- 10
  n_draw <- 25
  n_by <- 2
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  value <- draw_vals_ar(coef = coef,
                        sd = sd,
                        matrix_along_by = matrix(seq_len(n_along) - 1L,
                                                 nrow = n_along,
                                                 ncol = 1),
                        levels_effect = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = 10), times = 25)),
                         along = rep(seq_len(10), times = 2 * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' uses t innovations with DRW and DRW2 priors with df", {
  n_along <- 20
  n_draw <- 25
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nc = 1)
  for (x in list(DRW(df = 3), DRW(sd = 0, df = 3), DRW2(df = 3), DRW2(sd = 0, df = 3))) {
    set.seed(0)
    ans_obtained <- generate(x, n_along = n_along, n_draw = n_draw)
    set.seed(0)
    sd <- draw_vals_sd(x, n_sim = n_draw)
    coef <- draw_vals_coef_drw(x, n_sim = n_draw)
    sd_init <- x[["specific"]][["sd"]]
    if (is.null(sd_init))
      sd_init <- 0
    if (inherits(x, c("bage_prior_drwrandom", "bage_prior_drwzero")))
      vals <- draw_vals_drw(sd = sd,
                            sd_init = sd_init,
                            coef = coef,
                            matrix_along_by = matrix_along_by,
                            levels_effect = seq_len(n_along),
                            df = 3)
    else
      vals <- draw_vals_drw2(sd = sd,
                             sd_init = sd_init,
                             sd_slope = 1,
                             coef = coef,
                             matrix_along_by = matrix_along_by,
                             levels_effect = seq_len(n_along),
                             df = 3)
    expect_identical(ans_obtained[["value"]], as.double(vals))
  }
})

test_that("'generate' uses t innovations with SVD_DRW and SVD_DRW2 priors with df", {
  for (x in list(SVD_DRW(HMD, df = 3), SVD_DRW2(HMD, sd = 0, df = 3))) {
    set.seed(0)
    ans_t <- generate(x, n_along = 5, n_draw = 10)
    x_normal <- x
    x_normal[["specific"]]["df"] <- list(NULL)
    set.seed(0)
    ans_normal <- generate(x_normal, n_along = 5, n_draw = 10)
    expect_identical(dim(ans_t), dim(ans_normal))
    expect_true(all(is.finite(ans_t[["value"]])))
    expect_false(isTRUE(all.equal(ans_t[["value"]], ans_normal[["value"]])))
  }
})

test_that("'generate' works with bage_prior_drwrandom", {
  x <- DRW()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  ans_expected <- draw_vals_drw(sd = sd,
                                sd_init = 1,
                                coef = coef,
                                matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                levels_effect = seq_len(n_along),
                                df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drwrandom, n_by = 2, con = 'by'", {
  x <- DRW(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_drw(sd = sd,
                         sd_init = 1,
                         coef = coef,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drwzero", {
  x <- DRW(sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  ans_expected <- draw_vals_drw(sd = sd,
                                sd_init = 0,
                                coef = coef,
                                matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                levels_effect = seq_len(n_along),
                                df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drwzero, n_by = 2, con = 'by'", {
  x <- DRW(con = "by", sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_drw(sd = sd,
                         sd_init = 0,
                         coef = coef,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with DRW con by and finite df maps one reduced walk", {
  x <- DRW(con = "by", df = 3)
  set.seed(0)
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  value <- draw_vals_drw(sd = sd,
                         sd_init = x[["specific"]][["sd"]],
                         coef = coef,
                         matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                         levels_effect = seq_len(n_along),
                         df = 3)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  expect_equal(ans_obtained[["value"]], as.double(m %*% value))
})

test_that("'generate' works with bage_prior_drw2random", {
  x <- DRW2()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  ans_expected <- draw_vals_drw2(sd = sd,
                                 sd_init = 1,
                                 sd_slope = 1,
                                 coef = coef,
                                 matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                 levels_effect = seq_len(n_along),
                                 df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drw2random, n_by = 2, con = 'by'", {
  x <- DRW2(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_drw2(sd = sd,
                          sd_init = 1,
                          sd_slope = 1,
                          coef = coef,
                          matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                   nrow = n_along,
                                                   ncol = n_by_free),
                          levels_effect = seq_len(n_along * n_by_free),
                          df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drw2zero", {
  x <- DRW2(sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  ans_expected <- draw_vals_drw2(sd = sd,
                                 sd_init = 0,
                                 sd_slope = 1,
                                 coef = coef,
                                 matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                 levels_effect = seq_len(n_along),
                                 df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_drw2random, n_by = 2, con = 'by'", {
  x <- DRW2(con = "by", sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_drw2(sd = sd,
                          sd_init = 0,
                          sd_slope = 1,
                          coef = coef,
                          matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                   nrow = n_along,
                                                   ncol = n_by_free),
                          levels_effect = seq_len(n_along * n_by_free),
                          df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with DRW2 con by and finite df maps one reduced walk", {
  x <- DRW2(con = "by", df = 3)
  set.seed(0)
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(x, n_sim = n_draw)
  value <- draw_vals_drw2(sd = sd,
                          sd_init = x[["specific"]][["sd"]],
                          sd_slope = x[["specific"]][["sd_slope"]],
                          coef = coef,
                          matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                          levels_effect = seq_len(n_along),
                          df = 3)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  expect_equal(ans_obtained[["value"]], as.double(m %*% value))
})

test_that("'generate' works with bage_prior_known", {
  x <- Known(values = 1:5)
  set.seed(0)
  n_element <- 20
  n_draw <- 25
  ans_obtained <- generate(x, n_element = n_element, n_draw = n_draw)
  set.seed(0)
  ans_expected <- rep(1:5, times = 25)
  draw <- rep(seq_len(n_draw), each = 5)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         element = rep(seq_len(5), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
  expect_message(generate(x, n_element = 3, n_draw = n_draw),
                 "Non-default value of `n_element` ignored with \"Known\\(\\)\" prior.")
})

test_that("'generate' works with bage_prior_lin, n_by = 1", {
  x <- Lin()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  slope <- rnorm(n = n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]])
  sd <- draw_vals_sd(x, n_sim = n_draw)
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_draw)
  lin <- lin * rep(slope, each = n_along)
  error <- matrix(rnorm(n_along * n_draw, sd = rep(sd, each = n_along)),
                  nrow = n_along)
  value <- lin + error
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_lin, n_by = 2", {
  x <- Lin()
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  slope <- rnorm(n = n_by * n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]])
  sd <- draw_vals_sd(x, n_sim = n_draw)
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_by * n_draw)
  lin <- lin * rep(slope, each = n_along)
  error <- matrix(rnorm(n_along * n_by * n_draw, sd = rep(sd, each = n_by * n_along)), nrow = n_along)
  value <- lin + error
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_lin, n_by = 2, con = 'by'", {
  x <- Lin(mean_slope = 0.4, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  matrix_along_by <- matrix(seq_len(n_along) - 1L,
                            nrow = n_along,
                            ncol = 1)
  slope <- draw_vals_slope(mean_slope = x[["specific"]][["mean_slope"]],
                           sd_slope = x[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by,
                           n_sim = n_draw)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  value <- draw_vals_lin(slope = slope,
                         sd = sd,
                         matrix_along_by = matrix_along_by,
                         labels = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  by <- factor(rep(rep(paste("By", 1:2), each = 10), times = n_draw))
  ans_expected <- tibble(draw = draw,
                         by = by,
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_linar, n_by = 1", {
  x <- Lin_AR()
  set.seed(0)
  n_along <- 20
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_draw = n_draw)
  set.seed(0)
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_draw)
  lin <- lin * rep(rnorm(n = n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]]),
                   each = n_along)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  error <- draw_vals_ar_inner(n = n_along, coef = coef, sd = sd)
  value <- lin + error
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_linar, n_by = 2", {
  x <- Lin_AR()
  set.seed(0)
  n_along <- 10
  n_draw <- 25
  n_by <- 2L
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  slope <- rnorm(n = n_by * n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]])
  sd <- draw_vals_sd(x, n_sim = n_draw)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_by * n_draw)
  lin <- lin * rep(slope, each = n_along)
  error <- draw_vals_ar_inner(n = n_along,
                              coef = coef[,rep(seq_len(n_draw), each = 2)],
                              sd = rep(sd, each = 2))
  value <- lin + error
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_linar, n_by = 2, con = 'by'", {
  priors <- list(Lin_AR(con = "by", mean_slope = 0.5),
                 Lin_AR1(con = "by", mean_slope = -0.4))
  n_along <- 10
  n_draw <- 25
  n_by <- 2L
  n_by_free <- n_by - 1L
  for (x in priors) {
    set.seed(0)
    ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
    set.seed(0)
    slope <- rnorm(n = n_by_free * n_draw,
                   mean = x[["specific"]][["mean_slope"]],
                   sd = x[["specific"]][["sd_slope"]])
    sd <- draw_vals_sd(x, n_sim = n_draw)
    coef <- draw_vals_coef(x, n_sim = n_draw)
    coef_rep <- coef[, rep(seq_len(n_draw), each = n_by_free), drop = FALSE]
    lin <- matrix(1:n_along - 0.5 * (n_along + 1),
                  nrow = n_along,
                  ncol = n_by_free * n_draw)
    lin <- lin * rep(slope, each = n_along)
    error <- draw_vals_ar_inner(n = n_along,
                                coef = coef_rep,
                                sd = rep(sd, each = n_by_free))
    value <- matrix(as.numeric(lin + error),
                    nrow = n_along * n_by_free,
                    ncol = n_draw)
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- as.double(m %*% value)
    draw <- rep(seq_len(n_draw), each = n_along * n_by)
    draw <- paste("Draw", draw)
    draw <- factor(draw, levels = unique(draw))
    ans_expected <- tibble(draw = draw,
                           by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                           along = rep(seq_len(n_along), times = n_by * n_draw),
                           value = value)
    expect_equal(ans_obtained, ans_expected, info = x[["specific"]][["nm"]])
  }
})

test_that("'generate' works with bage_prior_linex", {
  x <- Lin(s = 0)
  set.seed(0)
  n_along <- 20
  n_draw <- 25
  n_by <- 1
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_draw)
  lin <- lin * rep(rnorm(n = n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]]),
                   each = n_along)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(lin))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_linex, n_by = 2", {
  x <- Lin(s = 0)
  set.seed(0)
  n_along <- 10
  n_draw <- 25
  n_by <- 2
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  slope <- rnorm(n = n_by * n_draw, mean = x[["specific"]][["mean_slope"]], sd = x[["specific"]][["sd_slope"]])
  lin <- matrix(1:n_along - 0.5 * (n_along + 1), nrow = n_along, ncol = n_by * n_draw)
  lin <- lin * rep(slope, each = n_along)
  value <- as.numeric(lin)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_linex, n_by = 2, con = 'by'", {
  x <- Lin(s = 0, mean_slope = 0.4, con = "by")
  set.seed(0)
  n_along <- 10
  n_draw <- 25
  n_by <- 2
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  matrix_along_by <- matrix(seq_len(n_along) - 1L,
                            nrow = n_along,
                            ncol = 1)
  slope <- draw_vals_slope(mean_slope = x[["specific"]][["mean_slope"]],
                           sd_slope = x[["specific"]][["sd_slope"]],
                           matrix_along_by = matrix_along_by,
                           n_sim = n_draw)
  value <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = seq_len(n_along))
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_norm", {
  x <- N()
  set.seed(0)
  n_element <- 20
  n_draw <- 25
  ans_obtained <- generate(x, n_element = n_element, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  ans_expected <- matrix(rnorm(n_element * n_draw, sd = rep(sd, each = n_element)),
                         nrow = n_element)
  draw <- rep(seq_len(n_draw), each = n_element)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         element = rep(seq_len(n_element), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_normfixed", {
  x <- NFix(sd = 0.3)
  set.seed(0)
  n_element <- 20
  n_draw <- 25
  ans_obtained <- generate(x, n_element = n_element, n_draw = n_draw)
  set.seed(0)
  ans_expected <- matrix(rnorm(n_element * n_draw, sd = 0.3),
                         nrow = n_element)
  draw <- rep(seq_len(n_draw), each = n_element)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         element = rep(seq_len(n_element), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandom", {
  x <- RW()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  ans_expected <- draw_vals_rw(sd = sd,
                               sd_init = 1,
                               matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                               levels_effect = seq_len(n_along),
                               df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandom, n_by = 2", {
  x <- RW()
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  value <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix(seq_len(n_along * n_by) - 1L, nc = 2),
                        levels_effect = seq_len(n_along * n_by),
                        df = Inf)
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandom, n_by = 2, con = 'by'", {
  x <- RW(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                 nrow = n_along,
                                                 ncol = n_by_free),
                        levels_effect = seq_len(n_along * n_by_free),
                        df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with RW con by and finite df maps one reduced walk", {
  x <- RW(con = "by", df = 3)
  set.seed(0)
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  value <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                        levels_effect = seq_len(n_along),
                        df = 3)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  expect_equal(ans_obtained[["value"]], as.double(m %*% value))
})

test_that("'generate' works with bage_prior_rwrandomseasfix", {
  x <- RW_Seas(n = 3, s_seas = 0, sd_seas = 0.2)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandomseasfix, n_by = 2", {
  x <- RW_Seas(n = 3, s_seas = 0, sd_seas = 0.2)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along * n_by),
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- as.double(alpha + seas)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandomseasfix, n_by = 2, con = 'by'", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, s_seas = 0, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3,
                            sd_init = 0.2,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandomseasvary", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandomseasvary, n_by = 2", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along * n_by),
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwrandomseasvary, n_by = 2, con = 'by'", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 1,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzero", {
  x <- RW(sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  ans_expected <- draw_vals_rw(sd = sd,
                               sd_init = 0,
                               matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                               levels_effect = seq_len(n_along),
                               df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzero, n_by = 2", {
  x <- RW(sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  ans_expected <- draw_vals_rw(sd = sd,
                               sd_init = 0,
                               matrix_along_by = matrix(seq_len(n_along * n_by) - 1L, nc = n_by),
                               levels_effect = seq_len(n_along * n_by),
                               df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzero, n_by = 2, con = 'by'", {
  x <- RW(sd = 0, con = 'by')
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  value <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                 nrow = n_along,
                                                 ncol = n_by_free),
                        levels_effect = seq_len(n_along * n_by_free),
                        df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasfix", {
  x <- RW_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasfix, n_by = 2", {
  x <- RW_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along * n_by),
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasfix, n_by = 2, con = 'by'", {
  x <- RW_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3,
                            sd_init = 0.2,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasvary", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasvary, n_by = 2", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3)
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along * n_by),
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  value <- as.numeric(value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rwzeroseasvary, n_by = 2, con = 'by'", {
  x <- RW_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  alpha <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with RW_Seas con by and finite df maps the reduced series", {
  specs <- list(list(prior = RW_Seas(n_seas = 3, s_seas = 0, sd_seas = 0.2, con = "by", df = 3),
                     sd_init = 1),
                list(prior = RW_Seas(n_seas = 3, s_seas = 0.3, sd_seas = 0.2, con = "by", df = 3),
                     sd_init = 1),
                list(prior = RW_Seas(n_seas = 3, s_seas = 0, sd_seas = 0.2, sd = 0, con = "by", df = 3),
                     sd_init = 0),
                list(prior = RW_Seas(n_seas = 3, s_seas = 0.3, sd_seas = 0.2, sd = 0, con = "by", df = 3),
                     sd_init = 0))
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  matrix_along_by <- matrix(seq_len(n_along) - 1L, ncol = 1)
  levels_effect <- seq_len(n_along)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  for (spec in specs) {
    x <- spec[["prior"]]
    vary <- inherits(x, "bage_prior_rwrandomseasvary") ||
      inherits(x, "bage_prior_rwzeroseasvary")
    set.seed(0)
    ans <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
    set.seed(0)
    sd <- draw_vals_sd(x, n_sim = n_draw)
    if (vary)
      sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
    alpha <- draw_vals_rw(sd = sd,
                          sd_init = spec[["sd_init"]],
                          matrix_along_by = matrix_along_by,
                          levels_effect = levels_effect,
                          df = 3)
    if (vary)
      seas <- draw_vals_seasvary(n_seas = 3,
                                 sd_innov = sd_seas,
                                 sd_init = 0.2,
                                 matrix_along_by = matrix_along_by)
    else
      seas <- draw_vals_seasfix(n_seas = 3,
                                sd_init = 0.2,
                                matrix_along_by = matrix_along_by,
                                n_sim = n_draw)
    expect_equal(ans[["value"]], as.double(m %*% (alpha + seas)), info = class(x)[[1L]])
  }
})

test_that("'generate' works with bage_prior_rw2random", {
  x <- RW2()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  ans_expected <- draw_vals_rw2(sd = sd,
                                sd_init = sd_init,
                                sd_slope = sd_slope,
                                matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                levels_effect = seq_len(n_along),
                                df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2random, n_by = 2", {
  x <- RW2()
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  ans_expected <- draw_vals_rw2(sd = sd,
                                sd_init = sd_init,
                                sd_slope = sd_slope,
                                matrix_along_by = matrix(seq_len(n_along * n_by) - 1L, nc = n_by),
                                levels_effect = seq_len(n_along * n_by),
                                df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2random, n_by = 2, con = 'by'", {
  x <- RW2(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  n_by_free <- n_by - 1L
  value <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with RW2 con by and finite df maps one reduced walk", {
  x <- RW2(con = "by", df = 3)
  set.seed(0)
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = x[["specific"]][["sd"]],
                         sd_slope = x[["specific"]][["sd_slope"]],
                         matrix_along_by = matrix(seq_len(n_along) - 1L, ncol = 1),
                         levels_effect = seq_len(n_along),
                         df = 3)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  expect_equal(ans_obtained[["value"]], as.double(m %*% value))
})

test_that("'generate' works with bage_prior_rw2randomar, n_by = 1", {
  x <- RW2_AR()
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd_rw <- draw_vals_sd_rw(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = sd_init,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                      levels_effect = seq_len(n_along),
                      df = Inf)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                      matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                     levels_effect = seq_len(n_along))
  ans_expected <- rw + ar
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomar, n_by = 2, con = 'by'", {
  x <- RW2_AR1(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  ans <- xtabs(value ~ draw + by + along, ans)
  sum <- ans[,1,] + ans[,2,]
  expect_true(all(abs(sum) < 0.00001))
})

test_that("'generate' with RW2_AR con by and finite df maps the reduced series", {
  x <- RW2_AR(con = "by", df = 3)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_rw <- draw_vals_sd_rw(prior = x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = sd_init,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix_along_by,
                      levels_effect = levels_effect,
                      df = 3)
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(prior = x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect)
  value <- rw + ar
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2random, n_by = 2, con = 'by'", {
  x <- RW2(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  n_by_free <- n_by - 1L
  value <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2random, n_by = 2, con = 'by'", {
  x <- RW2(con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  n_by_free <- n_by - 1L
  value <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})


test_that("'generate' works with bage_prior_rw2randomseasfix", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomseasfix, n_by = 2", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_by),
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomseasfix, n_by = 2, con = 'by'", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomseasvary", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3)
  set.seed(0)
  n_along <- 10
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along),
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomseasvary, n_by = 2", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3)
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_by),
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2randomseasvary, n_by = 2, con = 'by'", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, s_seas = 0.3, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zero", {
  x <- RW2(sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  ans_expected <- draw_vals_rw2(sd = sd,
                                sd_init = 0,
                                sd_slope = sd_slope,
                                matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                                levels_effect = seq_len(n_along),
                                df = Inf)
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroar", {
  x <- RW2_AR(sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd_rw <- draw_vals_sd_rw(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = 0,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                      levels_effect = seq_len(n_along),
                      df = Inf)
  coef <- draw_vals_coef(x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                      matrix_along_by = matrix(seq_len(n_along) - 1L, nc = 1),
                     levels_effect = seq_len(n_along))
  ans_expected <- rw + ar
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroar, n_by = 2, con = 'by'", {
  x <- RW2_AR1(con = "by", sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  ans <- xtabs(value ~ draw + by + along, ans)
  sum <- ans[,1,] + ans[,2,]
  expect_true(all(abs(sum) < 0.00001))
})

test_that("'generate' with RW2_AR sd 0 con by and finite df maps the reduced series", {
  x <- RW2_AR(sd = 0, con = "by", df = 3)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_rw <- draw_vals_sd_rw(prior = x, n_sim = n_draw)
  sd_init <- 0
  sd_slope <- x[["specific"]][["sd_slope"]]
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = sd_init,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix_along_by,
                      levels_effect = levels_effect,
                      df = 3)
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(prior = x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect)
  value <- rw + ar
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zero, n_by = 2, con = 'by'", {
  x <- RW2(sd = 0, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_slope <- x[["specific"]][["sd_slope"]]
  n_by_free <- n_by - 1L
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix(seq_len(n_along * n_by_free) - 1L,
                                                  nrow = n_along,
                                                  ncol = n_by_free),
                         levels_effect = seq_len(n_along * n_by_free),
                         df = Inf)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasfix", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                        matrix_along_by = matrix_along_by,
                        levels_effect = seq_len(n_along),
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasfix, n_by = 2", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0)
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_by),
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasfix, n_by = 2, con = 'by'", {
  x <- RW2_Seas(n = 3, s_seas = 0, sd_seas = 0.2, sd = 0, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = Inf)
  seas <- draw_vals_seasfix(n_seas = 3, sd_init = 0.2, matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasvary", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3)
  set.seed(0)
  n_along <- 10
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along) - 1L, nr = n_along)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along),
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  ans_expected <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(ans_expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasvary, n_by = 2", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3)
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L, nr = n_along)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = seq_len(n_along * n_by),
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_rw2zeroseasvary, n_by = 2, con = 'by'", {
  x <- RW2_Seas(n = 3, sd_seas = 0.2, sd = 0, s_seas = 0.3, con = "by")
  set.seed(0)
  n_along <- 10
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  sd <- draw_vals_sd(x, n_sim = n_draw)
  sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
  n_by_free <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_along * n_by_free) - 1L,
                            nrow = n_along,
                            ncol = n_by_free)
  levels_effect <- seq_len(n_along * n_by_free)
  sd_slope <- x[["specific"]][["sd_slope"]]
  alpha <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = Inf)
  seas <- draw_vals_seasvary(n_seas = 3,
                             sd_innov = sd_seas,
                             sd_init = 0.2,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- as.double(m %*% value)
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' with RW2_Seas con by and finite df maps the reduced series", {
  specs <- list(list(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd_seas = 0.2, con = "by", df = 3),
                     sd_init = 1),
                list(prior = RW2_Seas(n_seas = 3, s_seas = 0.3, sd_seas = 0.2, con = "by", df = 3),
                     sd_init = 1),
                list(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd_seas = 0.2, sd = 0, con = "by", df = 3),
                     sd_init = 0),
                list(prior = RW2_Seas(n_seas = 3, s_seas = 0.3, sd_seas = 0.2, sd = 0, con = "by", df = 3),
                     sd_init = 0))
  n_along <- 8
  n_by <- 2
  n_draw <- 4
  matrix_along_by <- matrix(seq_len(n_along) - 1L, ncol = 1)
  levels_effect <- seq_len(n_along)
  m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  for (spec in specs) {
    x <- spec[["prior"]]
    vary <- inherits(x, "bage_prior_rw2randomseasvary") ||
      inherits(x, "bage_prior_rw2zeroseasvary")
    sd_slope <- x[["specific"]][["sd_slope"]]
    set.seed(0)
    ans <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
    set.seed(0)
    sd <- draw_vals_sd(x, n_sim = n_draw)
    if (vary)
      sd_seas <- draw_vals_sd_seas(x, n_sim = n_draw)
    alpha <- draw_vals_rw2(sd = sd,
                           sd_init = spec[["sd_init"]],
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           levels_effect = levels_effect,
                           df = 3)
    if (vary)
      seas <- draw_vals_seasvary(n_seas = 3,
                                 sd_innov = sd_seas,
                                 sd_init = 0.2,
                                 matrix_along_by = matrix_along_by)
    else
      seas <- draw_vals_seasfix(n_seas = 3,
                                sd_init = 0.2,
                                matrix_along_by = matrix_along_by,
                                n_sim = n_draw)
    expect_equal(ans[["value"]], as.double(m %*% (alpha + seas)), info = class(x)[[1L]])
  }
})

test_that("'generate' works with bage_prior_spline", {
  x <- Sp(n = 6)
  set.seed(0)
  n_along <- 20
  n_by <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  rw2 <- generate(RW2(), n_along = 6, n_draw = n_draw)[["value"]]
  rw2 <- matrix(rw2, nrow = 6)
  m <- make_matrix_spline(n_along = n_along, n_comp = 6)
  value <- m %*% rw2
  draw <- rep(seq_len(n_draw), each = n_along)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor("By 1"),
                         along = rep(seq_len(n_along), times = n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_spline, n_by = 2", {
  n_comp <- 6
  x <- Sp(n_comp = n_comp)
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  rw2 <- generate(RW2(), n_along = n_comp, n_by = n_by, n_draw = n_draw)[["value"]]
  rw2 <- matrix(rw2, nrow = n_comp)
  m <- make_matrix_spline(n_along = n_along, n_comp = n_comp)
  value <- m %*% rw2
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_spline, n_by = 2, con = 'by'", {
  n_comp <- 6
  x <- Sp(n_comp = n_comp, con = "by")
  set.seed(0)
  n_along <- 20
  n_by <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  set.seed(0)
  n_by_free <- n_by - 1L
  rw2 <- generate(RW2(), n_along = n_comp, n_by = n_by_free, n_draw = n_draw)[["value"]]
  rw2 <- matrix(rw2, nrow = n_comp)
  m_spline <- make_matrix_spline(n_along = n_along, n_comp = n_comp)
  value <- m_spline %*% rw2
  value <- matrix(value, nrow = n_along * n_by_free, ncol = n_draw)
  m_z <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
  value <- m_z %*% value
  draw <- rep(seq_len(n_draw), each = n_along * n_by)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- tibble(draw = draw,
                         by = factor(rep(rep(paste("By", 1:2), each = n_along), times = n_draw)),
                         along = rep(seq_len(n_along), times = n_by * n_draw),
                         value = as.double(value))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_svd - has sex", {
  x <- SVD(LFP)
  set.seed(0)
  n_element <- 1
  n_draw <- 25
  ans_obtained <- generate(x, n_element = n_element, n_draw = n_draw)
  set.seed(0)
  l <- generate_prior_svd_helper(x = x, n_element = n_element, n_draw = n_draw)
  alpha <- matrix(rnorm(ncol(l[["matrix"]]) * n_draw, sd = 1),
                  ncol = n_draw)
  value <- l[["matrix"]] %*% alpha + l[["offset"]]
  draw <- rep(seq_len(n_draw), each = n_element)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- l[["ans"]]
  ans_expected[["value"]] <- as.double(value)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'generate' works with bage_prior_svd - no sex", {
  x <- SVD(HFD)
  set.seed(0)
  n_element <- 2
  n_draw <- 25
  ans_obtained <- generate(x, n_element = n_element, n_draw = n_draw)
  set.seed(0)
  l <- generate_prior_svd_helper(x = x, n_element = n_element, n_draw = n_draw)
  alpha <- matrix(rnorm(ncol(l[["matrix"]]) * n_draw, sd = 1),
                  ncol = n_draw)
  value <- l[["matrix"]] %*% alpha + l[["offset"]]
  draw <- rep(seq_len(n_draw), each = n_element)
  draw <- paste("Draw", draw)
  draw <- factor(draw, levels = unique(draw))
  ans_expected <- l[["ans"]]
  ans_expected[["value"]] <- as.double(value)
  expect_equal(ans_obtained, ans_expected)
  !("sexgender" %in% names(ans_expected))
})

test_that("'generate' works with bage_prior_svd_ar - no sex, n_by = 2", {
  x <- SVD_AR(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_ar - no sex, n_by = 2", {
  x <- SVD_AR(HFD, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwrandom - no sex, n_by = 2", {
  x <- SVD_DRW(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwrandom - has sex, n_by = 2, indep = TRUE", {
  x <- SVD_DRW(LFP, indep = TRUE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwrandom - has sex, n_by = 2, indep = FALSE", {
  x <- SVD_DRW(LFP, indep = FALSE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwrandom - has sex, n_by = 2, indep = FALSE, con = 'by'", {
  x <- SVD_DRW(LFP, indep = FALSE, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwzero - no sex, n_by = 2", {
  x <- SVD_DRW(HFD, sd = 0)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drwzero - no sex, n_by = 2, con = 'by'", {
  x <- SVD_DRW(HFD, sd = 0, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drw2random - no sex, n_by = 2", {
  x <- SVD_DRW2(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drw2random - no sex, n_by = 2, con = 'by'", {
  x <- SVD_DRW2(HFD, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drw2zero - no sex, n_by = 2", {
  x <- SVD_DRW2(LFP, sd = 0)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_drw2zero - no sex, n_by = 2, con = 'by'", {
  x <- SVD_DRW2(LFP, sd = 0, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_lin - no sex, n_by = 2", {
  x <- SVD_Lin(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_lin - has sex, n_by = 2, indep = TRUE", {
  x <- SVD_Lin(LFP, indep = TRUE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_lin - has sex, n_by = 2, indep = FALSE", {
  x <- SVD_Lin(LFP, indep = FALSE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_lin - has sex, n_by = 2, indep = FALSE, con = 'by'", {
  x <- SVD_Lin(LFP, indep = FALSE, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_linex - no sex, n_by = 2", {
  x <- SVD_Lin(HFD, s = 0)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_linex - has sex, n_by = 2, indep = TRUE", {
  x <- SVD_Lin(LFP, s = 0, indep = TRUE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_linex - has sex, n_by = 2, indep = FALSE", {
  x <- SVD_Lin(LFP, s = 0, indep = FALSE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_linex - has sex, n_by = 2, indep = FALSE, con = 'by'", {
  x <- SVD_Lin(LFP, s = 0, indep = FALSE, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwrandom - no sex, n_by = 2", {
  x <- SVD_RW(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwrandom - has sex, n_by = 2, indep = TRUE", {
  x <- SVD_RW(LFP, indep = TRUE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwrandom - has sex, n_by = 2, indep = FALSE", {
  x <- SVD_RW(LFP, indep = FALSE)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwrandom - has sex, n_by = 2, indep = FALSE, con = 'by'", {
  x <- SVD_RW(LFP, indep = FALSE, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwzero - no sex, n_by = 2", {
  x <- SVD_RW(HFD, sd = 0)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rwzero - no sex, n_by = 2, con = 'by'", {
  x <- SVD_RW(HFD, sd = 0, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

expect_svd_rw_con_by <- function(x, n_along, n_by, n_draw, sd_init) {
  set.seed(0)
  ans_obtained <- generate(x,
                           n_along = n_along,
                           n_by = n_by,
                           n_draw = n_draw)
  set.seed(0)
  l <- generate_prior_svd_helper(x = x,
                                 n_along = n_along,
                                 n_by = n_by,
                                 n_draw = n_draw)
  ans <- l[["ans"]]
  levels_age <- unique(ans[["age"]])
  levels_age <- as.character(levels_age)
  has_sex <- "sex" %in% names(ans)
  if (has_sex) {
    levels_sex <- unique(ans[["sex"]])
    levels_sex <- as.character(levels_sex)
    dimnames_term <- list(age = levels_age,
                          sex = levels_sex,
                          time = seq_len(n_along),
                          by = seq_len(n_by))
    var_sexgender <- "sex"
  }
  else {
    dimnames_term <- list(age = levels_age,
                          time = seq_len(n_along),
                          by = seq_len(n_by))
    var_sexgender <- NULL
  }
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = x,
                                                           dimnames_term = dimnames_term,
                                                           var_time = "time",
                                                           var_age = "age",
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  n_level_svd <- length(matrix_along_by)
  levels_effect_svd <- seq_len(n_level_svd)
  alpha <- draw_vals_rw(sd = sd_innov,
                        sd_init = sd_init,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect_svd,
                        df = df_innov(x))
  matrix <- make_matrix_effectfree_effect_inner(prior = x,
                                                dimnames_term = dimnames_term,
                                                var_time = "time",
                                                var_age = "age",
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = "by")
  offset <- make_offset_effectfree_effect_svd(prior = x,
                                              dimnames_term = dimnames_term,
                                              var_time = "time",
                                              var_age = "age",
                                              var_sexgender = var_sexgender)
  value <- matrix %*% alpha + offset
  ans[["value"]] <- as.double(value)
  expect_equal(ans_obtained, ans)
  sum_age <- tapply(ans_obtained[["value"]],
                    ans_obtained[c("draw", "along", "by")],
                    sum)
  expect_lt(max(abs(sum_age)), 1e-8)
  sum_by <- tapply(ans_obtained[["value"]],
                   ans_obtained[c("draw", "along", "age")],
                   sum)
  expect_lt(max(abs(sum_by)), 1e-8)
}

test_that("'generate' with SVD_RW con by maps the free coefficient walks", {
  expect_svd_rw_con_by(x = SVD_RW(HFD, con = "by", n_comp = 2),
                       n_along = 4,
                       n_by = 2,
                       n_draw = 3,
                       sd_init = 1)
})

test_that("'generate' with SVD_RW con by maps the free coefficient walks, indep", {
  expect_svd_rw_con_by(x = SVD_RW(LFP, indep = TRUE, con = "by", n_comp = 2),
                       n_along = 4,
                       n_by = 3,
                       n_draw = 2,
                       sd_init = 1)
})

test_that("'generate' with SVD_RW con by maps the free coefficient walks, sd = 0", {
  expect_svd_rw_con_by(x = SVD_RW(HFD, sd = 0, con = "by", n_comp = 2),
                       n_along = 4,
                       n_by = 2,
                       n_draw = 3,
                       sd_init = 0)
})

test_that("'generate' with SVD_RW con by maps the free coefficient walks, finite df", {
  expect_svd_rw_con_by(x = SVD_RW(HFD, con = "by", n_comp = 2, df = 4),
                       n_along = 4,
                       n_by = 2,
                       n_draw = 3,
                       sd_init = 1)
})

test_that("'generate' with SVD_RW con by and n_by = 1 is zero", {
  x <- SVD_RW(HFD, con = "by", n_comp = 2)
  ans <- generate(x, n_along = 4, n_by = 1, n_draw = 2)
  expect_equal(ans[["value"]], rep(0, nrow(ans)))
})

test_that("'generate' works with bage_prior_svd_rw2random - no sex, n_by = 2", {
  x <- SVD_RW2(HFD)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rw2random - no sex, n_by = 2, con = 'by'", {
  x <- SVD_RW2(HFD, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rw2zero - no sex, n_by = 2", {
  x <- SVD_RW2(LFP, sd = 0)
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

test_that("'generate' works with bage_prior_svd_rw2zero - no sex, n_by = 2, con = 'by'", {
  x <- SVD_RW2(LFP, sd = 0, con = "by")
  set.seed(0)
  n_along <- 4
  n_by <- 2
  n_draw <- 5
  ans_obtained <- generate(x, n_along = n_along, n_by = n_by, n_draw = n_draw)
  expect_setequal(names(ans_obtained), c("draw", "by", "along", "sex", "age", "value"))
})

draw_alpha_svd_dynamic <- function(x, n_draw) {
  cls <- class(x)[[1L]]
  if (cls == "bage_prior_svd_ar") {
    function(matrix_along_by) {
      coef <- draw_vals_coef(prior = x, n_sim = n_draw)
      sd <- draw_vals_sd(prior = x, n_sim = n_draw)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_ar(coef = coef,
                   sd = sd,
                   matrix_along_by = matrix_along_by,
                   levels_effect = levels_effect_svd)
    }
  }
  else if (cls == "bage_prior_svd_drwrandom") {
    sd_init <- x[["specific"]][["sd"]]
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_drw(sd = sd_innov,
                    sd_init = sd_init,
                    coef = coef,
                    matrix_along_by = matrix_along_by,
                    levels_effect = levels_effect_svd,
                    df = df)
    }
  }
  else if (cls == "bage_prior_svd_drwzero") {
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_drw(sd = sd_innov,
                    sd_init = 0,
                    coef = coef,
                    matrix_along_by = matrix_along_by,
                    levels_effect = levels_effect_svd,
                    df = df)
    }
  }
  else if (cls == "bage_prior_svd_drw2random") {
    sd_init <- x[["specific"]][["sd"]]
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_drw2(sd = sd_innov,
                     sd_init = sd_init,
                     sd_slope = sd_slope,
                     coef = coef,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect_svd,
                     df = df)
    }
  }
  else if (cls == "bage_prior_svd_drw2zero") {
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_drw2(sd = sd_innov,
                     sd_init = 0,
                     sd_slope = sd_slope,
                     coef = coef,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect_svd,
                     df = df)
    }
  }
  else if (cls == "bage_prior_svd_lin") {
    mean_slope <- x[["specific"]][["mean_slope"]]
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      slope <- draw_vals_slope(mean_slope = mean_slope,
                               sd_slope = sd_slope,
                               matrix_along_by = matrix_along_by,
                               n_sim = n_draw)
      sd <- draw_vals_sd(prior = x, n_sim = n_draw)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_lin(slope = slope,
                    sd = sd,
                    matrix_along_by = matrix_along_by,
                    labels = levels_effect_svd)
    }
  }
  else if (cls == "bage_prior_svd_linex") {
    mean_slope <- x[["specific"]][["mean_slope"]]
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      slope <- draw_vals_slope(mean_slope = mean_slope,
                               sd_slope = sd_slope,
                               matrix_along_by = matrix_along_by,
                               n_sim = n_draw)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_lintrend(slope = slope,
                         matrix_along_by = matrix_along_by,
                         labels = levels_effect_svd)
    }
  }
  else if (cls == "bage_prior_svd_rw2random") {
    sd_init <- x[["specific"]][["sd"]]
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_rw2(sd = sd_innov,
                    sd_init = sd_init,
                    sd_slope = sd_slope,
                    matrix_along_by = matrix_along_by,
                    levels_effect = levels_effect_svd,
                    df = df)
    }
  }
  else if (cls == "bage_prior_svd_rw2zero") {
    sd_slope <- x[["specific"]][["sd_slope"]]
    function(matrix_along_by) {
      sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
      df <- df_innov(x)
      n_level_svd <- length(matrix_along_by)
      levels_effect_svd <- seq_len(n_level_svd)
      draw_vals_rw2(sd = sd_innov,
                    sd_init = 0,
                    sd_slope = sd_slope,
                    matrix_along_by = matrix_along_by,
                    levels_effect = levels_effect_svd,
                    df = df)
    }
  }
  else
    stop("No free-series draw for ", cls)
}

expect_svd_dynamic_con_by <- function(x, n_along, n_by, n_draw) {
  draw_alpha <- draw_alpha_svd_dynamic(x = x, n_draw = n_draw)
  set.seed(0)
  ans_obtained <- generate(x,
                           n_along = n_along,
                           n_by = n_by,
                           n_draw = n_draw)
  set.seed(0)
  l <- generate_prior_svd_helper(x = x,
                                 n_along = n_along,
                                 n_by = n_by,
                                 n_draw = n_draw)
  ans <- l[["ans"]]
  levels_age <- unique(ans[["age"]])
  levels_age <- as.character(levels_age)
  has_sex <- "sex" %in% names(ans)
  if (has_sex) {
    levels_sex <- unique(ans[["sex"]])
    levels_sex <- as.character(levels_sex)
    dimnames_term <- list(age = levels_age,
                          sex = levels_sex,
                          time = seq_len(n_along),
                          by = seq_len(n_by))
    var_sexgender <- "sex"
  }
  else {
    dimnames_term <- list(age = levels_age,
                          time = seq_len(n_along),
                          by = seq_len(n_by))
    var_sexgender <- NULL
  }
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = x,
                                                           dimnames_term = dimnames_term,
                                                           var_time = "time",
                                                           var_age = "age",
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  alpha <- draw_alpha(matrix_along_by)
  matrix <- make_matrix_effectfree_effect_inner(prior = x,
                                                dimnames_term = dimnames_term,
                                                var_time = "time",
                                                var_age = "age",
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = "by")
  offset <- make_offset_effectfree_effect_svd(prior = x,
                                              dimnames_term = dimnames_term,
                                              var_time = "time",
                                              var_age = "age",
                                              var_sexgender = var_sexgender)
  value <- matrix %*% alpha + offset
  ans[["value"]] <- as.double(value)
  expect_equal(ans_obtained, ans)
  sum_age <- tapply(ans_obtained[["value"]],
                    ans_obtained[c("draw", "along", "by")],
                    sum)
  expect_lt(max(abs(sum_age)), 1e-8)
  sum_by <- tapply(ans_obtained[["value"]],
                   ans_obtained[c("draw", "along", "age")],
                   sum)
  expect_lt(max(abs(sum_by)), 1e-8)
}

test_that("'generate' with SVD_RW2 con by maps the free coefficient walks", {
  expect_svd_dynamic_con_by(x = SVD_RW2(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_RW2 con by maps the free coefficient walks, indep", {
  expect_svd_dynamic_con_by(x = SVD_RW2(LFP, indep = TRUE, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 3,
                            n_draw = 2)
})

test_that("'generate' with SVD_RW2 con by maps the free coefficient walks, sd = 0", {
  expect_svd_dynamic_con_by(x = SVD_RW2(HFD, sd = 0, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_RW2 con by maps the free coefficient walks, finite df", {
  expect_svd_dynamic_con_by(x = SVD_RW2(HFD, con = "by", n_comp = 2, df = 4),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_DRW con by maps the free coefficient walks", {
  expect_svd_dynamic_con_by(x = SVD_DRW(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_DRW con by maps the free coefficient walks, sd = 0", {
  expect_svd_dynamic_con_by(x = SVD_DRW(HFD, sd = 0, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_DRW con by maps the free coefficient walks, finite df", {
  expect_svd_dynamic_con_by(x = SVD_DRW(HFD, con = "by", n_comp = 2, df = 4),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_DRW2 con by maps the free coefficient walks", {
  expect_svd_dynamic_con_by(x = SVD_DRW2(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_DRW2 con by maps the free coefficient walks, sd = 0", {
  expect_svd_dynamic_con_by(x = SVD_DRW2(HFD, sd = 0, con = "by", n_comp = 2, df = 4),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 2)
})

test_that("'generate' with SVD_Lin con by maps the free coefficient series", {
  expect_svd_dynamic_con_by(x = SVD_Lin(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_Lin con by maps the free coefficient series, s = 0", {
  expect_svd_dynamic_con_by(x = SVD_Lin(HFD, s = 0, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_Lin con by maps the free coefficient series, indep", {
  expect_svd_dynamic_con_by(x = SVD_Lin(LFP, indep = TRUE, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 2)
})

test_that("'generate' with SVD_AR con by maps the free coefficient series", {
  expect_svd_dynamic_con_by(x = SVD_AR(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_AR1 con by maps the free coefficient series", {
  expect_svd_dynamic_con_by(x = SVD_AR1(HFD, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 3)
})

test_that("'generate' with SVD_AR con by maps the free coefficient series, indep", {
  expect_svd_dynamic_con_by(x = SVD_AR(LFP, indep = TRUE, con = "by", n_comp = 2),
                            n_along = 4,
                            n_by = 2,
                            n_draw = 2)
})

test_that("'generate' with dynamic SVD con by and n_by = 1 is zero", {
  priors <- list(SVD_RW2(HFD, con = "by", n_comp = 2),
                 SVD_DRW(HFD, con = "by", n_comp = 2),
                 SVD_DRW2(HFD, con = "by", n_comp = 2),
                 SVD_Lin(HFD, con = "by", n_comp = 2),
                 SVD_Lin(HFD, s = 0, con = "by", n_comp = 2),
                 SVD_AR(HFD, con = "by", n_comp = 2),
                 SVD_AR1(HFD, con = "by", n_comp = 2))
  for (x in priors) {
    ans <- generate(x, n_along = 4, n_by = 1, n_draw = 2)
    expect_equal(ans[["value"]], rep(0, nrow(ans)))
  }
})


## 'has_hyperrandfree' --------------------------------------------------------

test_that("'has_hyperrandfree' returns FALSE with prior without hyperrandfree", {
  prior <- N()
  expect_false(has_hyperrandfree(prior))
})

test_that("'has_hyperrandfree' returns TRUE with prior with hyperrandfree", {
  expect_true(has_hyperrandfree(Lin()))
  expect_true(has_hyperrandfree(Lin_AR()))
  expect_true(has_hyperrandfree(RW_Seas(n_seas=2, s_seas = 0)))
  expect_true(has_hyperrandfree(RW_Seas(n_seas=2, sd = 0, s_seas = 0)))
  expect_true(has_hyperrandfree(RW_Seas(n_seas=2, s_seas = 0.1)))
  expect_true(has_hyperrandfree(RW_Seas(n_seas=2, s_seas = 0.1, sd = 0)))
  expect_true(has_hyperrandfree(RW2_AR()))
  expect_true(has_hyperrandfree(RW2_Seas(n_seas=2, s_seas = 0)))
  expect_true(has_hyperrandfree(RW2_Seas(n_seas=2, sd = 0, s_seas = 0)))
  expect_true(has_hyperrandfree(RW2_Seas(n_seas=2, s_seas = 0.1)))
  expect_true(has_hyperrandfree(RW2_AR1(sd = 0)))
  expect_true(has_hyperrandfree(RW2_Seas(n_seas=2, s_seas = 0.1, sd = 0)))
  expect_true(has_hyperrandfree(SVD_Lin(HMD)))
})


## is_known -------------------------------------------------------------------

test_that("'is_known' works with valid inputs", {
    expect_false(is_known(N()))
    expect_true(is_known(Known(values = 1:3)))
})


## is_prior_ok_for_term -------------------------------------------------------

test_that("'is_prior_ok_for_term' works with bage_prior_ar1 - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = AR1(),
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_ar - n_by = 3", {
    expect_true(is_prior_ok_for_term(prior = AR(n_coef = 3),
                                     dimnames_term = list(time = 2001:2010,
                                                          reg = 1:3),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_drwrandom", {
    expect_true(is_prior_ok_for_term(prior = DRW(),
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_true(is_prior_ok_for_term(prior = DRW(),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = DRW(),
                                      dimnames_term = list(time = 2001),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "`DRW\\(\\)` prior cannot be used for `time` term.")
})

test_that("'is_prior_ok_for_term' works with bage_prior_drwzero", {
    expect_true(is_prior_ok_for_term(prior = DRW(sd = 0),
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_true(is_prior_ok_for_term(prior = DRW(sd = 0),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = DRW(sd = 0),
                                      dimnames_term = list(time = 2001),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "`DRW\\(sd=0\\)` prior cannot be used for `time` term.")
})

test_that("'is_prior_ok_for_term' works with bage_prior_drw2random", {
    expect_true(is_prior_ok_for_term(prior = DRW2(),
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_drw2zero", {
    expect_true(is_prior_ok_for_term(prior = DRW2(sd = 0),
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' throws expected error with bage_prior_known", {
  expect_error(is_prior_ok_for_term(prior = Known(c(0.1, -0.1)),
                                    dimnames_term = list(sex = c("f", "m", "d")),
                                    var_time = "time",
                                    var_age = "age",
                                    var_sexgender = "sex"),
               "`Known\\(c\\(0.1,-0.1\\)\\)` prior for `sex` term invalid.")    
})

test_that("'is_prior_ok_for_term' works with bage_prior_lin - n_by = 2", {
    expect_true(is_prior_ok_for_term(prior = Lin(),
                                     dimnames_term = list(sex = c("f", "m"),
                                                          time = 1:6),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_lin - n_by = 1", {
  expect_true(is_prior_ok_for_term(prior = Lin(),
                                   dimnames_term = list(time = 1:2),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_linar - n_by = 1", {
  expect_true(is_prior_ok_for_term(prior = Lin_AR(),
                                   dimnames_term = list(time = 1:3),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_linex - n_by = 1", {
  expect_true(is_prior_ok_for_term(prior = Lin(s = 0),
                                   dimnames_term = list(time = 1:2),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_norm", {
    expect_true(is_prior_ok_for_term(prior = N(),
                                     dimnames_term = list(sex = c("f", "m")),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_normfixed", {
    expect_true(is_prior_ok_for_term(prior = NFix(),
                                     dimnames_term = list(sex = c("f", "m")),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwrandom - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW(),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_true(is_prior_ok_for_term(prior = RW(),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = RW(),
                                      dimnames_term = list(time = 2001),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "`RW\\(\\)` prior cannot be used for `time` term.")
})

test_that("'is_prior_ok_for_term' throws correct error with bage_prior_rwrandom - n_by = 3", {
  expect_true(is_prior_ok_for_term(prior = RW(),
                                   dimnames_term = list(age = 1:3,
                                                        time = 2001:2010),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwrandomseasfix", {
    expect_true(is_prior_ok_for_term(prior = RW_Seas(n_seas = 2, s_seas = 0),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwrandomseasvary", {
    expect_true(is_prior_ok_for_term(prior = RW_Seas(n_seas = 2, s_seas = 1),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwzero - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW(sd = 0),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_true(is_prior_ok_for_term(prior = RW(sd = 0),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = RW(sd = 0),
                                      dimnames_term = list(time = 2001),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "`RW\\(sd=0\\)` prior cannot be used for `time` term.")
})

test_that("'is_prior_ok_for_term' throws correct error with bage_prior_rwzero - n_by = 3", {
  expect_true(is_prior_ok_for_term(prior = RW(sd = 0),
                                   dimnames_term = list(age = 1:3,
                                                        time = 2001:2010),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwzeroseasfix", {
    expect_true(is_prior_ok_for_term(prior = RW_Seas(n_seas = 2, s_seas = 0, sd = 0),
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rwzeroseasvary", {
    expect_true(is_prior_ok_for_term(prior = RW_Seas(n_seas = 2, sd = 0, s_seas = 1),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' requires RW_Seas along length at least max of n_seas and 2", {
  priors_short <- list(RW_Seas(n_seas = 2, s_seas = 0),
                       RW_Seas(n_seas = 2, s_seas = 1),
                       RW_Seas(n_seas = 2, s_seas = 0, sd = 0),
                       RW_Seas(n_seas = 2, sd = 0, s_seas = 1))
  for (prior in priors_short) {
    expect_true(is_prior_ok_for_term(prior = prior,
                                     dimnames_term = list(time = 2001:2002),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = prior,
                                      dimnames_term = list(time = 2001),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "at least 2 elements")
  }
  priors_long <- list(RW_Seas(n_seas = 4, s_seas = 0),
                      RW_Seas(n_seas = 4, s_seas = 1),
                      RW_Seas(n_seas = 4, s_seas = 0, sd = 0),
                      RW_Seas(n_seas = 4, sd = 0, s_seas = 1))
  for (prior in priors_long) {
    expect_true(is_prior_ok_for_term(prior = prior,
                                     dimnames_term = list(time = 2001:2004),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = prior,
                                      dimnames_term = list(time = 2001:2003),
                                      var_time = "time",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "at least 4 elements")
  }
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2infant", {
    expect_true(is_prior_ok_for_term(prior = RW2_Infant(),
                                     dimnames_term = list(age = 0:4),
                                     var_time = "time",
                                     var_age = "age"))
})

test_that("'is_prior_ok_for_term' throws correct error with bage_prior_rw2random - n_by = 3", {
  expect_true(is_prior_ok_for_term(prior = RW2(),
                                   dimnames_term = list(age = 1:3, time = 2001:2010),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2random - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW2(),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2randomar - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW2_AR1(),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age"))
})

test_that("'is_prior_ok_for_term' requires RW2_AR along length at least max of 3 and n_coef + 1", {
  expect_true(is_prior_ok_for_term(prior = RW2_AR(),
                                   dimnames_term = list(time = 2001:2003),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(),
                                    dimnames_term = list(time = 2001:2002),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 3 elements")
  expect_true(is_prior_ok_for_term(prior = RW2_AR(n_coef = 1),
                                   dimnames_term = list(time = 2001:2003),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(n_coef = 1),
                                    dimnames_term = list(time = 2001:2002),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 3 elements")
  expect_true(is_prior_ok_for_term(prior = RW2_AR(n_coef = 4),
                                   dimnames_term = list(reg = 1:2, time = 2001:2005),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(n_coef = 4),
                                    dimnames_term = list(reg = 1:2, time = 2001:2004),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 5 elements")
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2randomseasfix", {
    expect_true(is_prior_ok_for_term(prior = RW2_Seas(n_seas = 2, s_seas = 0),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2randomseasvary", {
    expect_true(is_prior_ok_for_term(prior = RW2_Seas(n_seas = 2, s_seas = 1),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' throws correct error with bage_prior_rw2zero - n_by = 3", {
  expect_true(is_prior_ok_for_term(prior = RW2(sd = 0),
                                   dimnames_term = list(age = 1:3, time = 2001:2010),
                                   var_time = "time",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2zero - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW2(sd = 0),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2zeroar - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = RW2_AR1(sd = 0),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age"))
})

test_that("'is_prior_ok_for_term' requires RW2_AR sd 0 along length at least max of 3 and n_coef + 1", {
  expect_true(is_prior_ok_for_term(prior = RW2_AR(sd = 0),
                                   dimnames_term = list(time = 2001:2003),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(sd = 0),
                                    dimnames_term = list(time = 2001:2002),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 3 elements")
  expect_true(is_prior_ok_for_term(prior = RW2_AR(sd = 0, n_coef = 1),
                                   dimnames_term = list(time = 2001:2003),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(sd = 0, n_coef = 1),
                                    dimnames_term = list(time = 2001:2002),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 3 elements")
  expect_true(is_prior_ok_for_term(prior = RW2_AR(sd = 0, n_coef = 4),
                                   dimnames_term = list(reg = 1:2, time = 2001:2005),
                                   var_time = "time",
                                   var_age = "age"))
  expect_error(is_prior_ok_for_term(prior = RW2_AR(sd = 0, n_coef = 4),
                                    dimnames_term = list(reg = 1:2, time = 2001:2004),
                                    var_time = "time",
                                    var_age = "age"),
               "at least 5 elements")
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2zeroseasfix", {
    expect_true(is_prior_ok_for_term(prior = RW2_Seas(n_seas = 2, s_seas = 0, sd = 0),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_rw2zeroseasvary", {
    expect_true(is_prior_ok_for_term(prior = RW2_Seas(n_seas = 2, sd = 0, s_seas = 1),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_spline - n_by = 1", {
    expect_true(is_prior_ok_for_term(prior = Sp(),
                                     dimnames_term = list(time = 2001:2010),
                                     var_time = "time",
                                     var_age = "age",
                                     var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_ar, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_AR(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_drwrandom, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_DRW(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_drwzero, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_DRW(HMD, sd = 0),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_drw2random, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_DRW2(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_drw2zero, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_DRW2(HMD, sd = 0),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_lin, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_Lin(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_linex, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_Lin(HMD, s = 0),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_rwrandom, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_RW(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_rwzero, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_RW(HMD, sd = 0),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' requires the dynamic SVD time lengths", {
  ages <- c(0:59, "60+")
  expect_ok <- function(prior, years) {
    expect_true(is_prior_ok_for_term(prior = prior,
                                     dimnames_term = list(age = ages,
                                                          sex = 1:2,
                                                          year = years),
                                     var_time = "year",
                                     var_age = "age",
                                     var_sexgender = "sex"))
  }
  expect_short <- function(prior, years, msg) {
    expect_error(is_prior_ok_for_term(prior = prior,
                                      dimnames_term = list(age = ages,
                                                           sex = 1:2,
                                                           year = years),
                                      var_time = "year",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 msg)
  }
  for (prior in list(SVD_RW2(HMD), SVD_RW2(HMD, sd = 0),
                     SVD_DRW2(HMD), SVD_DRW2(HMD, sd = 0))) {
    expect_ok(prior, 2001:2003)
    expect_short(prior, 2001:2002, "at least 3 elements")
  }
  for (prior in list(SVD_DRW(HMD), SVD_DRW(HMD, sd = 0),
                     SVD_Lin(HMD), SVD_Lin(HMD, s = 0),
                     SVD_AR1(HMD))) {
    expect_ok(prior, 2001:2002)
    expect_short(prior, 2001, "at least 2 elements")
  }
  expect_ok(SVD_AR(HMD), 2001:2003)
  expect_short(SVD_AR(HMD), 2001:2002, "at least 3 elements")
  expect_ok(SVD_AR(HMD, n_coef = 4), 2001:2005)
  expect_short(SVD_AR(HMD, n_coef = 4), 2001:2004, "at least 5 elements")
})

test_that("'is_prior_ok_for_term' requires SVD_RW time length at least 2", {
  priors <- list(SVD_RW(HMD), SVD_RW(HMD, sd = 0))
  for (prior in priors) {
    expect_true(is_prior_ok_for_term(prior = prior,
                                     dimnames_term = list(age = c(0:59, "60+"),
                                                          sex = 1:2,
                                                          year = 2001:2002),
                                     var_time = "year",
                                     var_age = "age",
                                     var_sexgender = "sex"))
    expect_error(is_prior_ok_for_term(prior = prior,
                                      dimnames_term = list(age = c(0:59, "60+"),
                                                           sex = 1:2,
                                                           year = 2001),
                                      var_time = "year",
                                      var_age = "age",
                                      var_sexgender = "sex"),
                 "at least 2 elements")
  }
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_rw2random, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_RW2(HMD),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})

test_that("'is_prior_ok_for_term' works with bage_prior_svd_rw2zero, correct inputs", {
  expect_true(is_prior_ok_for_term(prior = SVD_RW2(HMD, sd = 0),
                                   dimnames_term = list(age = c(0:59, "60+"),
                                                        sex = 1:2,
                                                        year = 1:5),
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex"))
})


## is_spline ------------------------------------------------------------------

test_that("'is_spline' works with valid inputs", {
    expect_false(is_spline(N()))
    expect_true(is_spline(Sp()))
})


## is_svd ---------------------------------------------------------------------

test_that("'is_svd' works with valid inputs", {
    expect_false(is_svd(N()))
    expect_true(is_svd(SVD(HMD)))
    expect_true(is_svd(SVD_AR(HMD)))
    expect_true(is_svd(SVD_DRW(HMD)))
    expect_true(is_svd(SVD_DRW(HMD, sd = 0)))
    expect_true(is_svd(SVD_DRW2(HMD)))
    expect_true(is_svd(SVD_DRW2(HMD, sd = 0)))
    expect_true(is_svd(SVD_Lin(HMD)))
    expect_true(is_svd(SVD_Lin(HMD, s = 0)))
    expect_true(is_svd(SVD_RW(HMD)))
    expect_true(is_svd(SVD_RW(HMD, sd = 0)))
    expect_true(is_svd(SVD_RW2(HMD)))
    expect_true(is_svd(SVD_RW2(HMD, sd = 0)))
})


## length_hyperrandfree -------------------------------------------------------

test_that("'length_hyperrandfree' works with 'bage_prior_ar'", {
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = AR(n_coef = 2),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 0L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'length_hyperrandfree' works with 'bage_prior_lin', con is 'none'", {
  dimnames_term <- list(x = letters[1:13], y = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin(along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_lin', con is 'by'", {
  dimnames_term <- list(x = letters[1:13], y = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin(along = "x", con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_lin' - n_by = 1", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin(along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_linar', con is 'none'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin_AR(along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_linar', con is 'by'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin_AR(along = "x", con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_linar' - n_by = 1", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = Lin_AR(along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 2, s_seas = 0, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasfix' - interaction, con is 'none'", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 4L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasfix' - interaction, con is 'by'", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0, con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasvary' - interaction, con is 'none'", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 1),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 18L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwrandomseasvary' - interaction, con is 'by'", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 1, con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 9L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0, along = "x", sd = 0),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 2, s_seas = 0, sd = 0, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 0L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasfix' - interaction, con is 'none'", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasfix' - interaction, con is 'by'", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0, con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasvary' - interaction, con is 'none'", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, sd = 0, s_seas = 1),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 16L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rwzeroseasvary' - interaction, con is 'by'", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW_Seas(n_seas = 3, sd = 0, s_seas = 1, con = 'by'),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 8L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2randomar'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_AR(along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 13L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2randomseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2randomseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_Seas(n_seas = 3, s_seas = 1, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 9L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2zeroar'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_AR(along = "x", sd = 0),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 12L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2zeroseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd = 0, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_rw2zeroseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  var_time <- "time"
  var_age <- "age"
  var_varsexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = RW2_Seas(n_seas = 3, sd = 0, s_seas = 1, along = "x"),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 8L
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'length_hyperrandfree' works with 'bage_prior_svd_lin'", {
  dimnames_term <- list(age = c(0:60, "60+"), time = 2001:2010, sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- length_hyperrandfree(prior = SVD_Lin(HMD, n_comp = 3),
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  ans_expected <- 6L
  expect_identical(ans_obtained, ans_expected)                   
})


## levels_hyper ---------------------------------------------------------------

test_that("'levels_hyper' works with 'bage_prior_ar'", {
  expect_identical(levels_hyper(prior = AR(n_coef = 2)),
                   c("coef1", "coef2", "sd"))
  expect_identical(levels_hyper(prior = AR1()),
                   c("coef", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_drwrandom'", {
  expect_identical(levels_hyper(prior = DRW()),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_drwzero'", {
  expect_identical(levels_hyper(prior = DRW(sd = 0)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_drw2random'", {
  expect_identical(levels_hyper(prior = DRW2()),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_drw2zero'", {
  expect_identical(levels_hyper(prior = DRW2(sd = 0)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_known'", {
  expect_identical(levels_hyper(prior = Known(1)),
                   character())
})

test_that("'levels_hyper' works with 'bage_prior_lin'", {
  expect_identical(levels_hyper(prior = Lin()),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_linar'", {
  expect_identical(levels_hyper(prior = Lin_AR()),
                   c("coef1", "coef2", "sd"))
  expect_identical(levels_hyper(prior = Lin_AR1()),
                   c("coef", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_linex'", {
  expect_identical(levels_hyper(prior = Lin(s = 0)),
                   character())
})

test_that("'levels_hyper' works with 'bage_prior_norm'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(levels_hyper(prior = N()),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_normfixed'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(levels_hyper(prior = NFix()),
                   character())
})

test_that("'levels_hyper' works with 'bage_prior_rwrandom'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW()),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rwrandomseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW_Seas(n_seas = 3, s_seas = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rwrandomseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1)),
                   c("sd_seas", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_rwzero'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW(sd = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rwzeroseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rwzeroseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1, sd = 0)),
                   c("sd_seas", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_rw2infant'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_Infant()),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rw2random'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2()),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rw2randomar'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_AR()),
                   c("sd_rw", "coef1", "coef2", "sd_ar"))
})

test_that("'levels_hyper' works with 'bage_prior_rw2randomseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rw2randomseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1)),
                   c("sd_seas", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_rw2zero'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2(sd = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rw2zeroar'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_AR(sd = 0)),
                   c("sd_rw", "coef1", "coef2", "sd_ar"))
})

test_that("'levels_hyper' works with 'bage_prior_rw2zeroseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_rw2zeroseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(levels_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)),
                   c("sd_seas", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_spline'", {
  expect_identical(levels_hyper(prior = Sp()), 
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_svd'", {
  expect_identical(levels_hyper(prior = SVD(sim_ssvd())),
                   character())
})

test_that("'levels_hyper' works with 'bage_prior_svd_ar'", {
  expect_identical(levels_hyper(prior = SVD_AR(HMD)),
                   c("coef1", "coef2", "sd"))
  expect_identical(levels_hyper(prior = SVD_AR1(HMD)),
                   c("coef", "sd"))
})

test_that("'levels_hyper' works with 'bage_prior_svd_drwrandom'", {
  expect_identical(levels_hyper(prior = SVD_DRW(HMD)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_svd_drwzero'", {
  expect_identical(levels_hyper(prior = SVD_DRW(HMD, sd = 0)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_svd_drw2random'", {
  expect_identical(levels_hyper(prior = SVD_DRW2(HMD)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_svd_drw2zero'", {
  expect_identical(levels_hyper(prior = SVD_DRW2(HMD, sd = 0)),
                   c("sd", "coef"))
})

test_that("'levels_hyper' works with 'bage_prior_svd_lin'", {
  expect_identical(levels_hyper(prior = SVD_Lin(HMD)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_svd_linex'", {
  expect_identical(levels_hyper(prior = SVD_Lin(HMD, s = 0)),
                   character())
})

test_that("'levels_hyper' works with 'bage_prior_svd_rwrandom'", {
  expect_identical(levels_hyper(prior = SVD_RW(HMD)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_svd_rwzero'", {
  expect_identical(levels_hyper(prior = SVD_RW(HMD, sd = 0)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_svd_rw2random'", {
  expect_identical(levels_hyper(prior = SVD_RW2(HMD)),
                   "sd")
})

test_that("'levels_hyper' works with 'bage_prior_svd_rw2zero'", {
  expect_identical(levels_hyper(prior = SVD_RW2(HMD, sd = 0)),
                   "sd")
})


test_that("'levels_hyper' works with RW priors with and without df", {
  expect_identical(levels_hyper(RW()), "sd")
  expect_identical(levels_hyper(RW(df = 4)), "scale")
  expect_identical(levels_hyper(RW(sd = 0)), "sd")
  expect_identical(levels_hyper(RW(sd = 0, df = Inf)), "scale")
  expect_identical(levels_hyper(SVD_RW(HMD)), "sd")
  expect_identical(levels_hyper(SVD_RW(HMD, df = 4)), "scale")
  expect_identical(levels_hyper(SVD_RW(HMD, sd = 0)), "sd")
  expect_identical(levels_hyper(SVD_RW(HMD, sd = 0, df = 4)), "scale")
  expect_identical(levels_hyper(RW2()), "sd")
  expect_identical(levels_hyper(RW2(df = 4)), "scale")
  expect_identical(levels_hyper(RW2(sd = 0, df = 4)), "scale")
  expect_identical(levels_hyper(SVD_RW2(HMD)), "sd")
  expect_identical(levels_hyper(SVD_RW2(HMD, sd = 0, df = 4)), "scale")
})

test_that("'levels_hyper' works with seasonal priors with and without df", {
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 0)), "sd")
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 0, df = 4)), "scale")
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 1)), c("sd_seas", "sd"))
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 1, df = 4)), c("sd_seas", "scale"))
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 0, sd = 0, df = 4)), "scale")
  expect_identical(levels_hyper(RW_Seas(n_seas = 2, s_seas = 1, sd = 0, df = 4)),
                   c("sd_seas", "scale"))
  expect_identical(levels_hyper(RW2_Seas(n_seas = 2, s_seas = 0, df = 4)), "scale")
  expect_identical(levels_hyper(RW2_Seas(n_seas = 2, s_seas = 1, df = 4)), c("sd_seas", "scale"))
  expect_identical(levels_hyper(RW2_Seas(n_seas = 2, s_seas = 0, sd = 0)), "sd")
  expect_identical(levels_hyper(RW2_Seas(n_seas = 2, s_seas = 1, sd = 0, df = 4)),
                   c("sd_seas", "scale"))
})

test_that("'levels_hyper' works with RW2_AR priors with and without df", {
  expect_identical(levels_hyper(RW2_AR()), c("sd_rw", "coef1", "coef2", "sd_ar"))
  expect_identical(levels_hyper(RW2_AR(df = 4)), c("scale_rw", "coef1", "coef2", "sd_ar"))
  expect_identical(levels_hyper(RW2_AR1(sd = 0)), c("sd_rw", "coef", "sd_ar"))
  expect_identical(levels_hyper(RW2_AR1(sd = 0, df = Inf)), c("scale_rw", "coef", "sd_ar"))
})

test_that("'levels_hyper' works with DRW priors with and without df", {
  for (prior in list(DRW(), DRW(sd = 0), DRW2(), DRW2(sd = 0),
                     SVD_DRW(HMD), SVD_DRW(HMD, sd = 0),
                     SVD_DRW2(HMD), SVD_DRW2(HMD, sd = 0)))
    expect_identical(levels_hyper(prior), c("sd", "coef"))
  for (prior in list(DRW(df = 4), DRW(sd = 0, df = Inf), DRW2(df = 1), DRW2(sd = 0, df = 4),
                     SVD_DRW(HMD, df = 4), SVD_DRW(HMD, sd = 0, df = 4),
                     SVD_DRW2(HMD, df = 4), SVD_DRW2(HMD, sd = 0, df = 4)))
    expect_identical(levels_hyper(prior), c("scale", "coef"))
})

test_that("'levels_hyper' works with RW2_Infant priors with and without df", {
  expect_identical(levels_hyper(RW2_Infant()), "sd")
  expect_identical(levels_hyper(RW2_Infant(df = Inf)), "scale")
})

test_that("'transform_hyper' names match 'levels_hyper' for RW2_AR priors", {
  for (prior in list(RW2_AR(), RW2_AR(df = 4), RW2_AR1(sd = 0, df = 4)))
    expect_identical(sub("[0-9]+$", "", names(transform_hyper(prior))),
                     sub("[0-9]+$", "", levels_hyper(prior)))
})

## levels_hyperrand -----------------------------------------------------------

test_that("'levels_hyperrand' works with 'bage_prior_ar'", {
  dimnames_term <- list(time = 2001:2010)
  ans_obtained <- levels_hyperrand(prior = AR(n_coef = 2),
                                   dimnames_term = dimnames_term)
  ans_expected <- character()
  expect_identical(ans_obtained, ans_expected)
})

test_that("'levels_hyperrand' works with 'bage_prior_lin'", {
  dimnames_term <- list(x = letters[1:13], y = c("a", "b"))
  ans_obtained <- levels_hyperrand(prior = Lin(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- c("slope.a", "slope.b", rep(dimnames_to_levels(dimnames_term), 2))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_lin' - n_by = 1", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = Lin(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- c("slope", rep(dimnames_to_levels(dimnames_term), 2))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_linar'", {
  dimnames_term <- list(x = letters[1:13],
                        y = c("a", "b"))
  ans_obtained <- levels_hyperrand(prior = Lin_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- c("slope.a", "slope.b", rep(dimnames_to_levels(dimnames_term), 2))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_linar' - n_by = 1", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = Lin_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- c("slope", rep(dimnames_to_levels(dimnames_term), 2))
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwrandomseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwrandomseasfix' - interaction", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwrandomseasvary' - interaction", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 1),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwzeroseasfix' - main effect", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwzeroseasfix' - interaction", {
  dimnames_term <- list(sex = c("f", "m"),
                        time = 2001:2010)
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 0),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rwzeroseasvary' - interaction", {
  dimnames_term <- list(time = 2001:2013,
                        sex = c("f", "m"))
  ans_obtained <- levels_hyperrand(prior = RW_Seas(n_seas = 3, s_seas = 1),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2randomar'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2randomseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2randomseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 1, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2zeroar'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_AR(along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2zeroseasfix'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 0, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_rw2zeroseasvary'", {
  dimnames_term <- list(x = letters[1:13])
  ans_obtained <- levels_hyperrand(prior = RW2_Seas(n_seas = 3, s_seas = 1, along = "x"),
                                   dimnames_term = dimnames_term)
  ans_expected <- rep(dimnames_to_levels(dimnames_term), 2)
  expect_identical(ans_obtained, ans_expected)                   
})

test_that("'levels_hyperrand' works with 'bage_prior_svd_lin'", {
  dimnames_term <- list(age = c(0:59, "60+"), time = 2001:2005)
  ans_obtained <- levels_hyperrand(prior = SVD_Lin(HMD, n_comp = 3),
                                   dimnames_term = dimnames_term,
                                   var_age = "age",
                                   var_time = "time",
                                   var_sexgender = NULL)
  ans_expected <- c("slope.comp1", "slope.comp2", "slope.comp3",
                    rep(paste(c("comp1", "comp2", "comp3"),
                              rep(2001:2005, each = 3),
                              sep = "."),
                        times = 2))
  expect_identical(ans_obtained, ans_expected)                   
})


## 'make_hyperrand_one' ---------------------------------------------

test_that("'make_hyperrand_one' works with prior with no hyperrand", {
  set.seed(0)
  prior <- AR()
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                                     hyperrandfree = hyperrandfree,
                                     effectfree = effectfree,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  expect_identical(ans, NULL)
})

test_that("'make_hyperrand_one' works with bage_prior_lin", {
  set.seed(0)
  prior <- Lin()
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                                     hyperrandfree = hyperrandfree,
                                     effectfree = effectfree,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  expect_identical(length(ans), 21L)
})

test_that("'make_hyperrand_one' works with bage_prior_linar", {
  set.seed(0)
  prior <- Lin_AR()
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 21L)
})

test_that("'make_hyperrand_one' works with bage_prior_rwrandomseasfix", {
  set.seed(0)
  prior <- RW_Seas(n = 3, s_seas = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rwrandomseasvary", {
  set.seed(0)
  prior <- RW_Seas(n = 3, s_seas = 0.2)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rwzeroseasfix", {
  set.seed(0)
  prior <- RW_Seas(n = 3, s_seas = 0, sd = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rwzeroseasvary", {
  set.seed(0)
  prior <- RW_Seas(n = 3, s_seas = 0.2, sd = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2randomar", {
  set.seed(0)
  prior <- RW2_AR()
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_hyperrand_one(prior = prior,
                                     hyperrandfree = hyperrandfree,
                                     effectfree = effectfree,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  ans_expected <- vctrs::vec_c(effectfree - hyperrandfree,
                               hyperrandfree)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2randomseasfix", {
  set.seed(0)
  prior <- RW2_Seas(n = 3, s_seas = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2randomseasvary", {
  set.seed(0)
  prior <- RW2_Seas(n = 3, s_seas = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2zeroar", {
  set.seed(0)
  prior <- RW2_AR(sd = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 9, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_hyperrand_one(prior = prior,
                                     hyperrandfree = hyperrandfree,
                                     effectfree = effectfree,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  ans_expected <- vctrs::vec_c(0, effectfree[-1] - hyperrandfree,
                               effectfree[1], hyperrandfree)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2zeroseasfix", {
  set.seed(0)
  prior <- RW2_Seas(n = 3, s_seas = 0, sd = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})

test_that("'make_hyperrand_one' works with bage_prior_rw2zeroseasvary", {
  set.seed(0)
  prior <- RW2_Seas(n = 3, s_seas = 0, sd = 0)
  hyperrandfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  dimnames_term <- list(time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_hyperrand_one(prior = prior,
                            hyperrandfree = hyperrandfree,
                            effectfree = effectfree,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender)
  expect_identical(length(ans), 20L)
})


test_that("'make_hyperrand_one' works with 'bage_prior_svd_lin'", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(age = c(0:59, "60+"), time = 2001:2005)
  hyperrandfree <- rvec::rnorm_rvec(n = 3, n_draw = 10)
  effectfree <- rvec::rnorm_rvec(n = 15, n_draw = 10)
  ans_obtained <- make_hyperrand_one(prior = prior,
                                     hyperrandfree = hyperrandfree,
                                     effectfree = effectfree,
                                     dimnames_term = dimnames_term,
                                     var_age = "age",
                                     var_time = "time",
                                     var_sexgender = NULL)
  trend <- c(-2 * hyperrandfree,
             -1 * hyperrandfree,
             0 * hyperrandfree,
             1 * hyperrandfree,
             2 * hyperrandfree)
  ans_expected <- vctrs::vec_c(hyperrandfree,
                               trend,
                               effectfree - trend)
  expect_identical(ans_obtained, ans_expected)                   
})



## 'make_i_along' -------------------------------------------------------------

test_that("'make_i_along' works with bage_prior_ar", {
  prior <- AR()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_drwrandom", {
  prior <- DRW()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_drwzero", {
  prior <- DRW(sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_lin", {
  prior <- Lin()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_linar", {
  prior <- Lin_AR1()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_linex", {
  prior <- Lin(s = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwrandom", {
  prior <- RW()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwrandomseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwrandomseasvary", {
  prior <- RW_Seas(n_seas = 2, s_seas = 1)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwzero", {
  prior <- RW(sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwzeroseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rwzeroseasvary", {
  prior <- RW_Seas(n_seas = 2, s_seas = 1, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2infant", {
  prior <- RW2_Infant()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 1L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2random", {
  prior <- RW2()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2randomseasfix", {
  prior <- RW2_Seas(n = 2, s_seas = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2randomseasvary", {
  prior <- RW2_Seas(n = 2, s_seas = 0, s = 1)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2zero", {
  prior <- RW2(sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2zeroseasfix", {
  prior <- RW2_Seas(n = 2, s_seas = 0, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_rw2zeroseasvary", {
  prior <- RW2_Seas(n = 2, s_seas = 1, s = 1, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_sp", {
  prior <- Sp()
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_ar", {
  prior <- SVD_AR(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_drwrandom", {
  prior <- SVD_DRW(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_drwzero", {
  prior <- SVD_DRW(HMD, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_drw2random", {
  prior <- SVD_DRW2(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_drw2zero", {
  prior <- SVD_DRW2(HMD, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_lin", {
  prior <- SVD_Lin(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_linex", {
  prior <- SVD_Lin(HMD, s = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_rwrandom", {
  prior <- SVD_RW(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_rwzero", {
  prior <- SVD_RW(HMD, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_rw2random", {
  prior <- SVD_RW2(HMD)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_i_along' works with bage_prior_svd_rw2zero", {
  prior <- SVD_RW2(HMD, sd = 0)
  dimnames_term <- list(age = 1:3,
                        time = 2000:2005,
                        sex = c("f", "m"))
  var_time <- "time"
  var_age <- "age"
  ans_obtained <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  ans_expected <- 2L
  expect_identical(ans_obtained, ans_expected)
})


## 'make_implied_comp' --------------------------------------------------------

test_that("'make_implied_comp' works with bage_prior_linex - con is 'none'", {
  set.seed(0)
  prior <- Lin(s = 0)
  dimnames_term <- list(year = 2001:2005,
                        reg = c("a", "b"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- make_implied_comp(prior = prior,
                                    components = components,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "hyper",
                                 level = c("slope.a", "slope.b"),
                                 .fitted = c(components[[".fitted"]][3] - components[[".fitted"]][2],
                                             components[[".fitted"]][8] - components[[".fitted"]][7]))
  expect_identical(ans_obtained, ans_expected)  
})

test_that("'make_implied_comp' works with bage_prior_linex - con is 'by'", {
  set.seed(0)
  prior <- Lin(s = 0, con = "by")
  dimnames_term <- list(year = 2001:2005,
                        reg = c("a", "b"))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "effect",
                                                level = paste(2001:2005,
                                                              rep(1:2, each = 5),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)))
  set.seed(1)
  ans_obtained <- make_implied_comp(prior = prior,
                                    components = components,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  ans_expected <- tibble::tibble(term = "year:reg",
                                 component = "hyper",
                                 level = c("slope.a", "slope.b"),
                                 .fitted = c(components[[".fitted"]][3] - components[[".fitted"]][2],
                                             components[[".fitted"]][8] - components[[".fitted"]][7]))
  expect_identical(ans_obtained, ans_expected)  
})

test_that("'make_implied_comp' works with bage_prior_svd_linex - con is 'none'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3, s = 0)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- 2011:2015
  components <- tibble::tibble(term = "age:time",
                               component = "svd",
                               level = paste(paste0("comp", 1:3),
                                             rep(2001:2010, each = 3),
                                             sep = "."),
                               .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10))
  ans_obtained <- make_implied_comp(prior = prior,
                                    components = components,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  ans_expected <- tibble::tibble(term = "age:time",
                                 component = "hyper",
                                 level = c("slope.comp1", "slope.comp2", "slope.comp3"),
                                 .fitted = components[[".fitted"]][4:6] - components[[".fitted"]][1:3])
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_implied_comp' works with bage_prior_svd_linex - con is 'by'", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3, s = 0, con = "by")
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2003,
                        reg = c("a", "b", "c"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  components <- tibble::tibble(term = "age:time:reg",
                               component = "svd",
                               level = paste(paste0("comp", 1:3),
                                             rep(2001:2003, each = 3),
                                             rep(c("reg1", "reg2"), each = 9),
                                             sep = "."),
                               .fitted = rvec::rnorm_rvec(n = 18, n_draw = 10))
  ans_obtained <- make_implied_comp(prior = prior,
                                    components = components,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  ans_expected <- tibble::tibble(term = "age:time:reg",
                                 component = "hyper",
                                 level = c("slope.comp1.reg1", "slope.comp2.reg1", "slope.comp3.reg1",
                                           "slope.comp1.reg2", "slope.comp2.reg2", "slope.comp3.reg2"),
                                 .fitted = c(components[[".fitted"]][4:6] - components[[".fitted"]][1:3],
                                             components[[".fitted"]][13:15] - components[[".fitted"]][10:12]))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_matrix_along_by_effectfree' ------------------------------------------

test_that("default for 'make_matrix_along_by_effectfree' works - intercept", {
  prior <- NFix()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0L, nrow = 1L)
  expect_identical(ans_obtained, ans_expected)
})

test_that("default for 'make_matrix_along_by_effectfree' works", {
  prior <- N()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(reg = 1:3),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:2, nrow = 3L)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with bage_prior_ar", {
  prior <- AR1()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with bage_prior_ar = con is 'by'", {
  prior <- AR1(con = 'by')
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010,
                                                                       sex = c("f", "m")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_drwrandom", {
  prior <- DRW()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_drwzero', 2 dimensions, con is 'none'", {
  prior <- DRW(sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:17,
                         nr = 9)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_drw2random", {
  prior <- DRW2()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_drw2zero', 2 dimensions, con is 'none'", {
  prior <- DRW2(sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:17,
                         nr = 9)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_lin", {
  prior <- Lin()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_linar", {
  prior <- Lin_AR1()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_linex", {
  prior <- Lin(s = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rwrandom", {
  prior <- RW()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rwrandom', 2 dimensions, con is 'none'", {
  prior <- RW()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:19,
                         nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rwrandomseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rwrandomseasvary", {
  prior <- RW_Seas(n_seas = 3, s_seas = 1)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rwzero', 2 dimensions, con is 'none'", {
  prior <- RW(sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:17,
                         nr = 9)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rwzeroseasfix", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rwzeroseasvary", {
  prior <- RW_Seas(n_seas = 3, s_seas = 1, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rw2infant', 2 dimensions, con is 'none'", {
  prior <- RW2_Infant()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:19,
                         nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rw2infant', 2 dimensions, con is 'by'", {
  prior <- RW2_Infant(con = 'by')
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9,
                         nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2infant", {
  prior <- RW2_Infant()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:9),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2random, 1 dimension", {
  prior <- RW2()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:4, nr = 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rw2random', 2 dimensions", {
  prior <- RW2()
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:19,
                         nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2randomseasfix", {
  prior <- RW2_Seas(n_seas = 5, s_seas = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2randomseasvary", {
  prior <- RW2_Seas(n_seas = 4, s_seas = 1)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' respects along and con for RW2_Seas", {
  dimnames_term <- list(age = 0:2, time = 2021:2026)
  for (sd in c(0, 1)) {
    for (s_seas in c(0, 1)) {
      for (con in c("none", "by")) {
        prior <- RW2_Seas(n_seas = 3, sd = sd, s_seas = s_seas, con = con)
        ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                        dimnames_term = dimnames_term,
                                                        var_time = "time",
                                                        var_age = "age",
                                                        var_sexgender = NULL)
        n_by <- if (con == "by") 2L else 3L
        ans_expected <- t(matrix(seq_len(6L * n_by) - 1L, nrow = n_by))
        expect_identical(ans_obtained, ans_expected)
      }
    }
  }
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2zero, 1 dimension", {
  prior <- RW2(sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:4),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:3, nr = 4)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_rw2zero', 2 dimensions", {
  prior <- RW2(sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:17,
                         nr = 9)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2zeroseasfix", {
  prior <- RW2_Seas(n_seas = 5, s_seas = 0, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works - bage_prior_rw2zeroseasvary", {
  prior <- RW2_Seas(n_seas = 4, s_seas = 1, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(time = 2001:2010),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:9, nr = 10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_spline'", {
  prior <- Sp(n_comp = 6)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = 0:9, region = c("a", "b")),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:11,
                         nr = 6)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd' - total", {
  prior <- SVD(HMD)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                       region = c("a", "b")),
                                                  var_time = NULL,
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- matrix(0:5, nr = 3)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_ar' - indep", {
  prior <- SVD_AR(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  sex = c("f", "m"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = "sex")
  ans_expected <- t(matrix(0:29, nr = 6))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_ar'", {
  prior <- SVD_AR1(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_drwrandom'", {
  prior <- SVD_DRW(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_drwzero'", {
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:11, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_drw2random'", {
  prior <- SVD_DRW2(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_drw2zero'", {
  prior <- SVD_DRW2(HMD, sd = 0, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:11, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_lin'", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                       time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_linex'", {
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                       time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_rwrandom'", {
  prior <- SVD_RW(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_rwzero'", {
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:11, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_rw2random'", {
  prior <- SVD_RW2(HMD, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:14, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree' works with 'bage_prior_svd_rw2zero'", {
  prior <- SVD_RW2(HMD, sd = 0, n_comp = 3)
  ans_obtained <- make_matrix_along_by_effectfree(prior = prior,
                                                  dimnames_term = list(age = c(0:79, "80+"),
                                                                  time = 2001:2005),
                                                  var_time = "time",
                                                  var_age = "age",
                                                  var_sexgender = NULL)
  ans_expected <- t(matrix(0:11, nr = 3))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_matrix_along_by_effectfree_innermost' --------------------------------

test_that("default for 'make_matrix_along_by_effectfree_innermost' works", {
  prior <- RW()
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = NULL,
                                                            dim = 9L)
  ans_expected <- make_matrix_along_by_inner(1L, 9L)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_spline works", {
  prior <- Sp(n_comp = 5)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = 1:2,
                                                                                 age = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(2L, 5L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd works - age, sex", {
  prior <- SVD(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+")),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L))
  ans_expected <- make_matrix_along_by_inner(1L, 8L)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd works, - age, sex, reg", {
  prior <- SVD(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 region = 1:3),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 3L))
  ans_expected <- make_matrix_along_by_inner(1L, c(8L, 3L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_ar works, - age, sex, time", {
  prior <- SVD_AR(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_drwrandom works, - age, sex, time", {
  prior <- SVD_DRW(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_drwzero works, - age, sex, time", {
  prior <- SVD_DRW(HMD, n_comp = 4, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_drw2random works, - age, sex, time", {
  prior <- SVD_DRW2(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_drw2zero works, - age, sex, time", {
  prior <- SVD_DRW2(HMD, n_comp = 4, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_lin works, - age, sex, time", {
  prior <- SVD_Lin(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_linex works, - age, sex, time", {
  prior <- SVD_Lin(HMD, s = 0, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_rwrandom works, - age, sex, time", {
  prior <- SVD_RW(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_rwzero works, - age, sex, time", {
  prior <- SVD_RW(HMD, n_comp = 4, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_rw2random works, - age, sex, time", {
  prior <- SVD_RW2(HMD, n_comp = 4)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_along_by_effectfree_innermost' method for bage_prior_svd_rw2zero works, - age, sex, time", {
  prior <- SVD_RW2(HMD, n_comp = 4, sd = 0)
  ans_obtained <- make_matrix_along_by_effectfree_innermost(prior = prior,
                                                            dimnames_term = list(sex = c("f", "m"),
                                                                                 age = c(0:99,
                                                                                         "100+"),
                                                                                 time = 1:10),
                                                            var_time = "time",
                                                            var_age = "age",
                                                            var_sexgender = "sex",
                                                            dim = c(2L, 101L, 10L))
  ans_expected <- make_matrix_along_by_inner(2L, c(8L, 10L))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_matrix_draws_svd' ----------------------------------------------------

test_that("'make_matrix_draws_svd' works with bage_prior_norm", {
  set.seed(0)
  prior <- N()
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- NULL
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd", {
  set.seed(0)
  prior <- SVD(HMD)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_ar", {
  set.seed(0)
  prior <- SVD_AR(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_drwrandom", {
  set.seed(0)
  prior <- SVD_DRW(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_drwzero", {
  set.seed(0)
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                             var_sexgender = var_sexgender)
  x <- matrix(rnorm(3 * 9), nr = 3)
  ans_obtained <- as.numeric(m %*% as.numeric(x))
  ans_expected <- as.numeric(cbind(0, x))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_drw2random", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_drw2zero", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_draws_svd(prior = prior,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
  x <- matrix(rnorm(3 * 9), nr = 3)
  ans_obtained <- as.numeric(m %*% as.numeric(x))
  ans_expected <- as.numeric(cbind(0, x))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_lin", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_linex - age-time", {
  set.seed(0)
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(matrix(1:10 - 5.5, nc = 1), Matrix::.sparseDiagonal(3))
  expect_identical(unname(as.matrix(ans_obtained)), as.matrix(ans_expected))
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_linex - time-sex-age", {
  set.seed(0)
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  dimnames_term <- list(time = 2001:2010,
                        sex = c("f", "m"),
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(matrix(1:10 - 5.5, nc = 1), Matrix::.sparseDiagonal(6))
  expect_identical(unname(as.matrix(ans_obtained)), as.matrix(ans_expected))
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_rwrandom", {
  set.seed(0)
  prior <- SVD_RW(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_rwzero", {
  set.seed(0)
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                             var_sexgender = var_sexgender)
  x <- matrix(rnorm(3 * 9), nr = 3)
  ans_obtained <- as.numeric(m %*% as.numeric(x))
  ans_expected <- as.numeric(cbind(0, x))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_rw2random", {
  set.seed(0)
  prior <- SVD_RW2(HMD, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(30)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_draws_svd' works with bage_prior_svd_rw2zero", {
  set.seed(0)
  prior <- SVD_RW2(HMD, sd = 0, n_comp = 3)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2010)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_draws_svd(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                             var_sexgender = var_sexgender)
  x <- matrix(rnorm(3 * 9), nr = 3)
  ans_obtained <- as.numeric(m %*% as.numeric(x))
  ans_expected <- as.numeric(cbind(0, x))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_matrix_effectfree_effect' --------------------------------------------

test_that("'make_matrix_effectfree_effect' works with bage_prior_ar1 - con is 'none'", {
  prior <- AR1()
  dimnames_term <- list(time = 2001:2005)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- diag(5)
  expect_identical(unname(as.matrix(ans_obtained)), as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_ar1 - interaction, con is 'by'", {
  prior <- AR1(con = 'by')
  dimnames_term <- list(time = 2001:2005, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(5, 2))
  expect_identical(unname(as.matrix(ans_obtained)), as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_drwrandom - main effect", {
  prior <- DRW()
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_drwzero - main effect", {
  prior <- DRW(sd = 0)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- rbind(0, Matrix::.sparseDiagonal(9))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_drw2random - main effect", {
  prior <- DRW2()
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_drw2zero - main effect", {
  prior <- DRW2(sd = 0)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- rbind(0, Matrix::.sparseDiagonal(9))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_lin - interaction, con is 'by'", {
  prior <- Lin(con = 'by')
  dimnames_term <- list(time = 2001:2005, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(5, 2))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_linar - interaction, con is 'by'", {
  prior <- Lin_AR(con = 'by')
  dimnames_term <- list(time = 2001:2005, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(5, 2))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_linex - interaction, along first, con is 'none'", {
  prior <- Lin(s = 0)
  dimnames_term <- list(time = 2001:2005, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(Matrix::.sparseDiagonal(2),
                                    matrix(1:5 - 3, nc = 1))
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_linex - interaction, along second, con is 'none'", {
  prior <- Lin(s = 0)
  dimnames_term <- list(reg = 1:2, time = 2001:2005)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(matrix(1:5 - 3, nr = 5),
                                    Matrix::.sparseDiagonal(2))
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_linex - 3-way interaction, along second, con is 'none'", {
  prior <- Lin(s = 0)
  dimnames_term <- list(reg = 1:2, time = 2001:2005, type = c("a", "b", "c"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(matrix(1:5 - 3, nr = 5),
                                    Matrix::.sparseDiagonal(2))
  ans_expected <- Matrix::kronecker(Matrix::.sparseDiagonal(3), ans_expected)
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})


test_that("'make_matrix_effectfree_effect' works with bage_prior_linex - interaction, along first, con is 'by'", {
  prior <- Lin(s = 0, con = 'by')
  dimnames_term <- list(time = 2001:2005, reg = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  expect_equal(as.matrix(ans_obtained)[1:5], -as.matrix(ans_obtained)[6:10])
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_linex - interaction, along second, con is 'by'", {
  prior <- Lin(s = 0, con = 'by')
  dimnames_term <- list(reg = 1:3, time = 2001:2005)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_effectfree_effect(prior = prior,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  x <- rnorm(2)
  v <- matrix(as.numeric(m %*% x), nr = 3)
  expect_equal(colSums(v), rep(0, 5))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwrandom - main effect", {
  prior <- RW()
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwrandom - interaction, con is 'none'", {
  prior <- RW()
  dimnames_term <- list(age = 1:10, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(diag(3), Matrix::.sparseDiagonal(10))
  expect_identical(Matrix::as.matrix(ans_obtained), Matrix::as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwrandom - interaction, con is 'by'", {
  prior <- RW(con = 'by')
  dimnames_term <- list(age = 1:10, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(make_matrix_unconstr_constr(3),
                                    Matrix::.sparseDiagonal(10))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwrandomseasfix - interaction, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 0, con = 'by')
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwrandomseasvary - interaction, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, con = 'by', s_seas = 0.2)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwzero - main effect", {
  prior <- RW(sd = 0)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- rbind(0, Matrix::.sparseDiagonal(9))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwzero - interaction, con is 'none'", {
  prior <- RW(sd = 0)
  dimnames_term <- list(age = 1:10, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(Matrix::.sparseDiagonal(3),
                                    rbind(0, Matrix::.sparseDiagonal(9)))
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwzero - interaction, con is 'by'", {
  prior <- RW(con = 'by', sd = 0)
  dimnames_term <- list(age = 1:10, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::kronecker(make_matrix_unconstr_constr(3),
                                    rbind(0, Matrix::.sparseDiagonal(9)))
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwzeroseasfix - interaction, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, s_seas = 1, con = 'by', sd = 0)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rwzeroseasvary - interaction, con is 'by'", {
  prior <- RW_Seas(n_seas = 2, con = 'by', s_seas = 0.2, sd = 0)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2infant - interaction, con is 'by'", {
  prior <- RW2_Infant(con = 'by')
  dimnames_term <- list(age = 0:9, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2random", {
  prior <- RW2()
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2randomar", {
  prior <- RW2_AR1()
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2randomseasfix - interaction, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, con = 'by')
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2randomseasvary - interaction, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, con = 'by', s_seas = 0.2)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2zero", {
  prior <- RW2(sd = 0)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- rbind(0, Matrix::.sparseDiagonal(9))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2zeroar", {
  prior <- RW2_AR1(sd = 0)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- Matrix::.sparseDiagonal(10)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2zeroseasfix - interaction, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, s_seas = 0, con = 'by', sd = 0)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_rw2zeroseasvary - interaction, con is 'by'", {
  prior <- RW2_Seas(n_seas = 2, con = 'by', s_seas = 0.2, sd = 0)
  dimnames_term <- list(time = 2001:2010, reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- make_matrix_unconstr_constr_along(c(10, 3))
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_spline - main effect", {
  prior <- Sp(n_comp = 5)
  dimnames_term <- list(age = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  expect_identical(dim(ans_obtained), c(10L, 5L))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_spline - interaction", {
  prior <- Sp(con = 'by', n_comp = 5)
  dimnames_term <- list(age = 1:10,
                        reg = 1:3)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  expect_identical(dim(ans_obtained), c(30L, 10L))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd - age main effect", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3)
  dimnames_term <- list(age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "total"][[1L]][,1:3]
  ans_expected <- Matrix::sparseMatrix(i = row(ans_expected),
                                       j = col(ans_expected),
                                       x = as.double(ans_expected))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd - age-sex interaction, joint", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3, indep = FALSE)
  dimnames_term = list(sex = c("Female", "Male"),
                       age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "joint"][[1L]][c(1,3,2,4),1:3]
  ans_expected <- Matrix::sparseMatrix(i = row(ans_expected),
                                       j = col(ans_expected),
                                       x = as.double(ans_expected))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd - age x reg interaction", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3)
  dimnames_term <- list(reg = c("a", "b"),
                        age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  m2 <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "total"][[1L]][,1:3]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(2), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 2L, i_sexgender = 0L, dim_after = c(2, 2))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd - sex x reg x age interaction", {
  prior <- SVD(HMD)
  dimnames_term <- list(sex = c("F", "M"),
                        reg = c("A", "B"),
                        age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(2), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L, i_sexgender = 1L, dim_after = c(2, 2, 14))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_ar - age-time interaction", {
  prior <- SVD_AR(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_drwrandom - age-time interaction", {
  prior <- SVD_DRW(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_drwzero - age-time interaction", {
  prior <- SVD_DRW(HMD, n_comp = 2, sd = 0)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 8))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_drw2random - age-time interaction", {
  prior <- SVD_DRW2(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_drw2zero - age-time interaction", {
  prior <- SVD_DRW2(HMD, n_comp = 2, sd = 0)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 8))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_lin - age-time interaction", {
  prior <- SVD_Lin(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_linex - time-age interaction", {
  prior <- SVD_Lin(HMD, n_comp = 2, s = 0)
  dimnames_term <- list(time = 2001:2005,
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m1 <- make_matrix_effectfree_effect(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender)
  m2 <- make_matrix_effectfree_effect(prior = SVD_Lin(HMD, s = 0.000001, n_comp = 2),
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender)
  ans1 <- m1 %*% c(1, -2.34)
  ans2 <- m2 %*% Matrix::kronecker(matrix(seq(-2, 2), nc = 1), Matrix::.sparseDiagonal(2)) %*% c(1, -2.34)
  expect_equal(ans1, ans2, tolerance = 0.01)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_linex - age-time-reg interaction", {
  prior <- SVD_Lin(HMD, n_comp = 2, s = 0)
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2005,
                        reg = c("a", "b", "c"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m1 <- make_matrix_effectfree_effect(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender)
  m2 <- make_matrix_effectfree_effect(prior = SVD_Lin(HMD, n_comp = 2, s = 0.000001),
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender)
  ans1 <- m1 %*% c(1, -2.34, -0.02, 0.5, 3, 2)
  ans2 <- m2 %*% Matrix::kronecker(Matrix::.sparseDiagonal(3),
                                   Matrix::kronecker(matrix(seq(-2, 2), nc = 1),
                                                     Matrix::.sparseDiagonal(2))) %*% c(1, -2.34, -0.02, 0.5, 3, 2)
  expect_equal(ans1, ans2, tolerance = 0.01)
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_linex - age-time-reg interaction, con = 'by'", {
  prior <- SVD_Lin(HMD, n_comp = 2, s = 0, con = "by")
  dimnames_term <- list(age = poputils::age_labels(type = "lt", max = 60),
                        time = 2001:2005,
                        reg = c("a", "b", "c"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  m <- make_matrix_effectfree_effect(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender)
  ans <- m %*% c(1, -2.34, -0.02, 0.5)
  ans <- array(ans, dim = c(14, 5, 3))
  dimnames(ans) <- dimnames_term
  age_sums <- apply(ans, "age", sum)
  expect_true(all(abs(age_sums) < 0.0001))
  reg_sums <- apply(ans, "reg", sum)
  expect_true(all(abs(reg_sums) < 0.0001))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_rwrandom - age-time interaction", {
  prior <- SVD_RW(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_rwzero - age-time interaction", {
  prior <- SVD_RW(HMD, n_comp = 2, sd = 0)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 8))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_rw2random - age-time interaction", {
  prior <- SVD_RW2(HMD, n_comp = 2)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 10))
})

test_that("'make_matrix_effectfree_effect' works with bage_prior_svd_rw2zero - age-time interaction", {
  prior <- SVD_RW2(HMD, n_comp = 2, sd = 0)
  dimnames_term = list(time = 2001:2005,
                       age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_matrix_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(dim(ans), c(prod(lengths(dimnames_term)), 8))
})


## 'make_matrix_sub_orig' -----------------------------------------------------

test_that("'make_matrix_sub_orig' returns NULL with non-spline, non-SVD prior", {
  prior <- N()
  dimnames_term <- list(region = 1:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  dim_after <- 10L
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = dim_after)
  ans_expected <- NULL
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with 'bage_prior_spline' - main effect", {
  prior <- Sp(n = 4)
  dimnames_term <- list(age = 0:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  dim_after <- 11L
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = dim_after)
  ans_expected <- make_matrix_spline(n_comp = 4, n_along = 11)
  expect_identical(unname(as.matrix(ans_obtained)),
                   unname(as.matrix(ans_expected)))
})

test_that("'make_matrix_sub_orig' works with 'bage_prior_spline' - interaction", {
  prior <- Sp(n = 4)
  dimnames_term <- list(sex = c("f", "m"),
                        age = 0:10)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  dim_after = c(2L, 11L)
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = dim_after)
  m <- make_matrix_spline(n_comp = 4, n_along = 11)
  ans_expected <- rbind(cbind(m, matrix(0, nr = 11, nc = 4)),
                        cbind(matrix(0, nr = 11, nc = 4), m))[c(1, 12, 2, 13, 3, 14, 4, 15, 5, 16,
                                                                6, 17, 7, 18, 8, 19, 9, 20, 10, 21,
                                                                11, 22),c(1,5,2,6,3,7,4,8)]
  expect_identical(as.matrix(ans_obtained), as.matrix(ans_expected))
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd - age main effect", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3)
  dimnames_term <- list(age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = 2L)
  ans_expected <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "total"][[1L]][,1:3]
  ans_expected <- Matrix::sparseMatrix(i = row(ans_expected),
                                       j = col(ans_expected),
                                       x = as.double(ans_expected))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd - age-sex interaction, joint", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3, indep = FALSE)
  dimnames_term <- list(sex = c("Female", "Male"),
                        age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = c(2L, 2L))
  ans_expected <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "joint"][[1L]][c(1,3,2,4),1:3]
  ans_expected <- Matrix::sparseMatrix(i = row(ans_expected),
                                       j = col(ans_expected),
                                       x = as.double(ans_expected))
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig_svd' works with bage_prior_svd - age x reg interaction", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3)
  dimnames_term <- list(age = c("0-4", "5-9"),
                        x = 1:2)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = c(2L, 2L))
  ans_expected <- s[["data"]][["matrix"]][s[["data"]][["type"]] == "total"][[1L]][,1:3]
  ans_expected <- Matrix::kronecker(Matrix::.sparseDiagonal(2), ans_expected)
  expect_identical(unname(as.matrix(ans_obtained)),
                   as.matrix(ans_expected))
})

test_that("'make_matrix_sub_orig_svd' works with bage_prior_svd - sex x reg x age interaction", {
  prior <- SVD(HMD)
  dimnames_term = list(sex = c("F", "M"),
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"),
                       reg = c("A", "B"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(2), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 2L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig_svd' works with bage_prior_svd_ar - sex x time x age interaction, con is 'none'", {
  prior <- SVD_AR(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_ar - sex x time x age interaction, con is 'by'", {
  prior <- SVD_AR(HMD, con = 'by', n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = c(1L, 10L, 13L))
  m <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m <- t(make_matrix_unconstr_constr(c(2, 14))) %*% m
  m <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m)
  ans_expected <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                                     i_sexgender = 1L,
                                                     dim_after = c(1, 10, 13)) %*% m
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_drwrandom - sex x time x age interaction", {
  prior <- SVD_DRW(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_drwzero - sex x time x age interaction", {
  prior <- SVD_DRW(HMD, sd = 0, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_drw2random - sex x time x age interaction", {
  prior <- SVD_DRW2(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_drw2zero - sex x time x age interaction", {
  prior <- SVD_DRW2(HMD, sd = 0, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_lin - sex x time x age interaction", {
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_linex - sex x time x age interaction", {
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_rwrandom - sex x time x age interaction", {
  prior <- SVD_RW(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_rwzero - sex x time x age interaction", {
  prior <- SVD_RW(HMD, sd = 0, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_rw2random - sex x time x age interaction", {
  prior <- SVD_RW2(HMD, n_comp = 3)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_matrix_sub_orig' works with bage_prior_svd_rw2zero - sex x time x age interaction", {
  prior <- SVD_RW2(HMD, n_comp = 3, sd = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_matrix_sub_orig(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender,
                                       dim_after = lengths(dimnames_term))
  m2 <- HMD[["data"]][["matrix"]][[35]][as.integer(t(matrix(1:28,nr=14))), c(1:3, 6:8)]
  m2 <- Matrix::kronecker(Matrix::.sparseDiagonal(10), m2)
  m1 <- make_matrix_perm_agesex_from_front(i_age = 3L,
                                           i_sexgender = 1L,
                                           dim_after = lengths(dimnames_term))
  ans_expected <- m1 %*% m2
  expect_identical(ans_obtained, ans_expected)
})


## 'make_offset_effectfree_effect' --------------------------------------------------

test_that("'make_offset_effectfree_effect' works with bage_prior_ar1", {
  prior <- AR1()
  dimnames_term <- list(time = 2001:2005)
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_offset_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  ans_expected <- rep(0, 5)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd - age main effect", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3)
  dimnames_term <- list(age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_offset_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  offset <- s[["data"]][["offset"]][s[["data"]][["type"]] == "total"][[1L]][[3L]]
  ans_expected <- unname(offset)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd - age-sex interaction, joint", {
  s <- sim_ssvd()
  prior <- SVD(ssvd = s, n_comp = 3, indep = FALSE)
  dimnames_term <- list(sex = c("Female", "Male"),
                        age = c("0-4", "5-9"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans_obtained <- make_offset_effectfree_effect(prior = prior,
                                                dimnames_term = dimnames_term,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender)
  offset <- s[["data"]][["offset"]][s[["data"]][["type"]] == "joint"][[1L]][[3L]]
  ans_expected <- unname(offset[c(1, 3, 2, 4)])
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_ar - sex x time x age interaction", {
  prior <- SVD_AR1(HMD)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_drwrandom - sex x time x age interaction", {
  prior <- SVD_DRW(HMD, con = 'by')
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_drwzero - sex x time x age interaction", {
  prior <- SVD_DRW(HMD, con = 'by', sd = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_drw2random - sex x time x age interaction", {
  prior <- SVD_DRW2(HMD)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_drw2zero - sex x time x age interaction", {
  prior <- SVD_DRW2(HMD, sd = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_lin - sex x time x age interaction", {
  prior <- SVD_Lin(HMD, con = 'by')
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_linex - sex x time x age interaction", {
  prior <- SVD_Lin(HMD, con = 'by', s = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_rwrandom - sex x time x age interaction", {
  prior <- SVD_RW(HMD, con = 'by')
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_rwzero - sex x time x age interaction", {
  prior <- SVD_RW(HMD, con = 'by', sd = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_rw2random - sex x time x age interaction", {
  prior <- SVD_RW2(HMD)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})

test_that("'make_offset_effectfree_effect' works with bage_prior_svd_rw2zero - sex x time x age interaction", {
  prior <- SVD_RW2(HMD, sd = 0)
  dimnames_term = list(sex = c("F", "M"),
                       time = 2001:2010,
                       age = c(0, "1-4", paste(seq(5, 55, 5), seq(9, 59, 5), sep = "--"), "60+"))
  var_time <- "time"
  var_age <- "age"
  var_sexgender <- "sex"
  ans <- make_offset_effectfree_effect(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
  expect_equal(length(ans), prod(lengths(dimnames_term)))
})


## make_param_hyper -----------------------------------------------------------

test_that("'make_param_hyper' works with 'bage_prior_ar'", {
  expect_identical(make_param_hyper(prior = AR(n_coef = 2)),
                   c(0, 0, log(0.05)))
  expect_identical(make_param_hyper(prior = AR1()),
                   c(0, log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_drwrandom'", {
  expect_identical(make_param_hyper(prior = DRW()),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_drwzero'", {
  expect_identical(make_param_hyper(prior = DRW(sd = 0)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_drw2random'", {
  expect_identical(make_param_hyper(prior = DRW2()),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_drw2zero'", {
  expect_identical(make_param_hyper(prior = DRW2(sd = 0)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_known'", {
  expect_identical(make_param_hyper(prior = Known(1)),
                   numeric())
})

test_that("'make_param_hyper' works with 'bage_prior_lin'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(make_param_hyper(prior = Lin()),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_linar'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(make_param_hyper(prior = Lin_AR()),
                   c(0, 0, log(0.05)))
  expect_identical(make_param_hyper(prior = Lin_AR1()),
                   c(0, log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_linex'", {
  expect_identical(make_param_hyper(prior = Lin(s = 0)),
                   numeric())
})

test_that("'make_param_hyper' works with 'bage_prior_norm'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(make_param_hyper(prior = N()),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_normfixed'", {
  matrix_along_by <- matrix(0:9, ncol = 1L)
  expect_identical(make_param_hyper(prior = NFix()),
                   numeric())
})

test_that("'make_param_hyper' works with 'bage_prior_rwrandom'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW()),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rwrandomseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW_Seas(n_seas = 3, s_seas = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rwrandomseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1)),
                   c(log(0.05), log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_rwzero'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW(sd = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rwzeroseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW_Seas(n_seas = 3, s_seas = 0, sd = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rwzeroseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1, sd = 0)),
                   c(log(0.05), log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2infant'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2_Infant()),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2random'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2()),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2randomar'", {
  expect_identical(make_param_hyper(prior = RW2_AR(n_coef = 2)),
                   c(log(0.05), 0, 0, log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2randomseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2randomseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1)),
                   c(log(0.05), log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2zero'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2(sd = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2zeroar'", {
  expect_identical(make_param_hyper(prior = RW2_AR(n_coef = 2, sd = 0)),
                   c(log(0.05), 0, 0, log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2zeroseasfix'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_rw2zeroseasvary'", {
  matrix_along_by <- matrix(0:9, ncol = 2L)
  expect_identical(make_param_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)),
                   c(log(0.05), log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_spline'", {
  expect_identical(make_param_hyper(prior = Sp()), 
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_svd'", {
  expect_identical(make_param_hyper(prior = SVD(sim_ssvd())),
                   numeric())
})

test_that("'make_param_hyper' works with 'bage_prior_svd_ar'", {
  expect_identical(make_param_hyper(prior = SVD_AR(HMD)),
                   c(0, 0, log(0.05)))
  expect_identical(make_param_hyper(prior = SVD_AR1(HMD)),
                   c(0, log(0.05)))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_drwrandom'", {
  expect_identical(make_param_hyper(prior = SVD_DRW(HMD)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_drwzero'", {
  expect_identical(make_param_hyper(prior = SVD_DRW(HMD, sd = 0)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_drw2random'", {
  expect_identical(make_param_hyper(prior = SVD_DRW2(HMD)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_drw2zero'", {
  expect_identical(make_param_hyper(prior = SVD_DRW2(HMD, sd = 0)),
                   c(log(0.05), 0))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_lin'", {
  expect_identical(make_param_hyper(prior = SVD_Lin(HMD)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_linex'", {
  expect_identical(make_param_hyper(prior = SVD_Lin(HMD, s = 0)),
                   numeric())
})

test_that("'make_param_hyper' works with 'bage_prior_svd_rwrandom'", {
  expect_identical(make_param_hyper(prior = SVD_RW(HMD)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_rwzero'", {
  expect_identical(make_param_hyper(prior = SVD_RW(HMD, sd = 0)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_rw2random'", {
  expect_identical(make_param_hyper(prior = SVD_RW2(HMD)),
                   log(0.05))
})

test_that("'make_param_hyper' works with 'bage_prior_svd_rw2zero'", {
  expect_identical(make_param_hyper(prior = SVD_RW2(HMD, sd = 0)),
                   log(0.05))
})


## 'print' --------------------------------------------------------------------

test_that("'print' works", {
  skip_on_cran()
  expect_snapshot(print(AR()))
  expect_snapshot(print(AR1(min = 0.2)))
  expect_snapshot(print(DRW()))
  expect_snapshot(print(DRW(sd=0)))
  expect_snapshot(print(DRW2()))
  expect_snapshot(print(DRW2(sd=0)))
  expect_snapshot(print(Known(c(0.2, -0.2))))
  expect_snapshot(print(Lin()))
  expect_snapshot(print(Lin(s = 0)))
  expect_snapshot(print(Lin_AR()))
  expect_snapshot(print(Lin_AR1()))
  expect_snapshot(print(N()))
  expect_snapshot(print(NFix()))
  expect_snapshot(print(RW()))
  expect_snapshot(print(RW_Seas(n_seas = 2, s_seas = 0)))
  expect_snapshot(print(RW_Seas(n_seas = 2, s_seas = 1)))
  expect_snapshot(print(RW(sd = 0)))
  expect_snapshot(print(RW_Seas(n_seas = 2, s_seas = 0, sd = 0)))
  expect_snapshot(print(RW_Seas(n_seas = 2, s_seas = 1, sd = 0)))
  expect_snapshot(print(RW2_Infant()))
  expect_snapshot(print(RW2()))
  expect_snapshot(print(RW2_AR()))
  expect_snapshot(print(RW2_AR1()))
  expect_snapshot(print(RW2_AR(sd = 0)))
  expect_snapshot(print(RW2_AR1(sd = 0)))
  expect_snapshot(print(RW2_Seas(n_seas = 2, s_seas = 0)))
  expect_snapshot(print(RW2_Seas(n_seas = 2, s_seas = 1)))
  expect_snapshot(print(RW2(sd = 0)))
  expect_snapshot(print(RW2_Seas(n_seas = 2, s_seas = 0, sd = 0)))
  expect_snapshot(print(RW2_Seas(n_seas = 2, sd = 0, s_seas = 1)))
  expect_snapshot(print(Sp()))
  expect_snapshot(print(SVD(HMD)))
  expect_snapshot(print(SVD(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_AR(HMD)))
  expect_snapshot(print(SVD_AR(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_AR1(HMD)))
  expect_snapshot(print(SVD_AR1(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_DRW(HMD)))
  expect_snapshot(print(SVD_DRW(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_DRW(HMD, sd = 0)))
  expect_snapshot(print(SVD_DRW(HMD, sd = 0, indep = FALSE)))
  expect_snapshot(print(SVD_DRW2(HMD)))
  expect_snapshot(print(SVD_DRW2(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_DRW2(HMD, sd = 0)))
  expect_snapshot(print(SVD_DRW2(HMD, sd = 0, indep = FALSE)))
  expect_snapshot(print(SVD_Lin(HMD)))
  expect_snapshot(print(SVD_Lin(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_Lin(HMD, s = 0)))
  expect_snapshot(print(SVD_Lin(HMD, s = 0, indep = FALSE)))
  expect_snapshot(print(SVD_RW(HMD)))
  expect_snapshot(print(SVD_RW(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_RW(HMD, sd = 0)))
  expect_snapshot(print(SVD_RW(HMD, sd = 0, indep = FALSE)))
  expect_snapshot(print(SVD_RW2(HMD)))
  expect_snapshot(print(SVD_RW2(HMD, indep = FALSE)))
  expect_snapshot(print(SVD_RW2(HMD, sd = 0)))
  expect_snapshot(print(SVD_RW2(HMD, sd = 0, indep = FALSE)))
})


test_that("'print' works with RW priors with df", {
  skip_on_cran()
  expect_snapshot(print(RW(df = 4)))
  expect_snapshot(print(RW(sd = 0, df = Inf)))
  expect_snapshot(print(SVD_RW(HMD, df = 4)))
  expect_snapshot(print(SVD_RW(HMD, sd = 0, df = 4)))
  expect_snapshot(print(RW2(df = 4)))
  expect_snapshot(print(RW2(sd = 0, df = 3)))
  expect_snapshot(print(SVD_RW2(HMD, df = 4)))
  expect_snapshot(print(SVD_RW2(HMD, sd = 0, df = 4)))
  expect_snapshot(print(RW_Seas(n_seas = 4, s_seas = 0, df = 4)))
  expect_snapshot(print(RW_Seas(n_seas = 4, s_seas = 1, sd = 0, df = 4)))
  expect_snapshot(print(RW2_Seas(n_seas = 4, s_seas = 1, df = 4)))
  expect_snapshot(print(RW2_Seas(n_seas = 4, s_seas = 0, sd = 0, df = 4)))
  expect_snapshot(print(RW2_AR(df = 4)))
  expect_snapshot(print(RW2_AR1(sd = 0, df = 4)))
  expect_snapshot(print(RW2_Infant(df = 4)))
  expect_snapshot(print(DRW(df = 4)))
  expect_snapshot(print(DRW(sd = 0, df = 4)))
  expect_snapshot(print(DRW2(df = 4)))
  expect_snapshot(print(DRW2(sd = 0, df = 4)))
  expect_snapshot(print(SVD_DRW(HMD, df = 4)))
  expect_snapshot(print(SVD_DRW(HMD, sd = 0, df = 4)))
  expect_snapshot(print(SVD_DRW2(HMD, df = 4)))
  expect_snapshot(print(SVD_DRW2(HMD, sd = 0, df = 4)))
})

## 'str_call_prior' -----------------------------------------------------------

test_that("'str_call_prior' works with RW priors with df", {
  expect_identical(str_call_prior(RW(df = 4)), "RW(df=4)")
  expect_identical(str_call_prior(RW(s = 0.3, df = Inf)), "RW(s=0.3,df=Inf)")
  expect_identical(str_call_prior(RW(sd = 0, along = "age", df = 2.5)),
                   "RW(sd=0,along=\"age\",df=2.5)")
  expect_identical(str_call_prior(SVD_RW(HMD, df = 4)), "SVD_RW(HMD,df=4)")
  expect_identical(str_call_prior(SVD_RW(HMD, sd = 0, con = "by", df = 4)),
                   "SVD_RW(HMD,sd=0,con=\"by\",df=4)")
  expect_identical(str_call_prior(RW2(df = 4)), "RW2(df=4)")
  expect_identical(str_call_prior(RW2(sd = 0, sd_slope = 0.5, df = 2)),
                   "RW2(sd=0,sd_slope=0.5,df=2)")
  expect_identical(str_call_prior(SVD_RW2(HMD, df = 4)), "SVD_RW2(HMD,df=4)")
  expect_identical(str_call_prior(SVD_RW2(HMD, sd = 0, df = 4)),
                   "SVD_RW2(HMD,sd=0,df=4)")
  expect_identical(str_call_prior(RW_Seas(n_seas = 4, s_seas = 0, df = 4)),
                   "RW_Seas(n_seas=4,s_seas=0,df=4)")
  expect_identical(str_call_prior(RW_Seas(n_seas = 4, s_seas = 1, sd = 0, df = 4)),
                   "RW_Seas(n_seas=4,s_seas=1,sd=0,df=4)")
  expect_identical(str_call_prior(RW2_Seas(n_seas = 4, s_seas = 1, df = Inf)),
                   "RW2_Seas(n_seas=4,s_seas=1,df=Inf)")
  expect_identical(str_call_prior(RW2_Seas(n_seas = 4, s_seas = 0, sd = 0, con = "by", df = 2)),
                   "RW2_Seas(n_seas=4,s_seas=0,sd=0,con=\"by\",df=2)")
  expect_identical(str_call_prior(RW2_AR(df = 4)), "RW2_AR(df=4)")
  expect_identical(str_call_prior(RW2_AR(sd = 0, n_coef = 3, df = 2)),
                   "RW2_AR(sd=0,n_coef=3,df=2)")
  expect_identical(str_call_prior(RW2_AR1(df = Inf)), "RW2_AR1(df=Inf)")
  expect_identical(str_call_prior(RW2_AR1(sd = 0, con = "by", df = 4)),
                   "RW2_AR1(sd=0,con=\"by\",df=4)")
  expect_identical(str_call_prior(RW2_Infant(df = 4)), "RW2_Infant(df=4)")
  expect_identical(str_call_prior(RW2_Infant(s = 0.5, con = "by", df = 2)),
                   "RW2_Infant(s=0.5,con=\"by\",df=2)")
  expect_identical(str_call_prior(DRW(df = 4)), "DRW(df=4)")
  expect_identical(str_call_prior(DRW(sd = 0, min = 0, df = 4)), "DRW(sd=0,min=0,df=4)")
  expect_identical(str_call_prior(DRW2(df = Inf)), "DRW2(df=Inf)")
  expect_identical(str_call_prior(DRW2(sd = 0, con = "by", df = 2)),
                   "DRW2(sd=0,con=\"by\",df=2)")
  expect_identical(str_call_prior(SVD_DRW(HMD, df = 4)), "SVD_DRW(HMD,df=4)")
  expect_identical(str_call_prior(SVD_DRW(HMD, sd = 0, df = 4)), "SVD_DRW(HMD,sd=0,df=4)")
  expect_identical(str_call_prior(SVD_DRW2(HMD, df = 4)), "SVD_DRW2(HMD,df=4)")
  expect_identical(str_call_prior(SVD_DRW2(HMD, sd = 0, df = 4)), "SVD_DRW2(HMD,sd=0,df=4)")
})

test_that("'str_call_prior' works with bage_prior_ar - AR1", {
    expect_identical(str_call_prior(AR1()), "AR1()")
    expect_identical(str_call_prior(AR1(min = 0.5)), "AR1(min=0.5)")
    expect_identical(str_call_prior(AR1(max = 0.95)),"AR1(max=0.95)")
    expect_identical(str_call_prior(AR1(s = 0.3)), "AR1(s=0.3)")
    expect_identical(str_call_prior(AR1(min = 0.5, max = 0.95, along = "age",
                                        s = 0.3, con = 'by', shape2 = 3,
                                        shape1 = 2)),
                     "AR1(s=0.3,shape1=2,shape2=3,min=0.5,max=0.95,along=\"age\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_ar - AR", {
    expect_identical(str_call_prior(AR(n_coef = 1)), "AR(n_coef=1)")
    expect_identical(str_call_prior(AR(n_coef = 3, s = 0.3)), "AR(n_coef=3,s=0.3)")
    expect_identical(str_call_prior(AR(s = 0.3, shape1 = 2, shape2 = 2,
                                       con = "by", along = "cohort", n = 2)),
                     "AR(s=0.3,shape1=2,shape2=2,along=\"cohort\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_drwrandom", {
    expect_identical(str_call_prior(DRW()), "DRW()")
    expect_identical(str_call_prior(DRW(min = 0.5)), "DRW(min=0.5)")
    expect_identical(str_call_prior(DRW(max = 0.95)),"DRW(max=0.95)")
    expect_identical(str_call_prior(DRW(s = 0.3)), "DRW(s=0.3)")
    expect_identical(str_call_prior(DRW(min = 0.5, max = 0.95, along = "age",
                                        s = 0.3, con = 'by', shape2 = 3,
                                        shape1 = 2,
                                        sd = 0.2)),                     "DRW(s=0.3,sd=0.2,shape1=2,shape2=3,min=0.5,max=0.95,along=\"age\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_drwzero", {
    expect_identical(str_call_prior(DRW(sd = 0)), "DRW(sd=0)")
    expect_identical(str_call_prior(DRW(min = 0.5, sd = 0)), "DRW(sd=0,min=0.5)")
    expect_identical(str_call_prior(DRW(max = 0.95,sd=0)),"DRW(sd=0,max=0.95)")
    expect_identical(str_call_prior(DRW(sd=0,s = 0.3)), "DRW(s=0.3,sd=0)")
    expect_identical(str_call_prior(DRW(min = 0.5, max = 0.95, along = "age",
                                        s = 0.3, con = 'by', shape2 = 3,
                                        shape1 = 2,sd = 0)),                     "DRW(s=0.3,sd=0,shape1=2,shape2=3,min=0.5,max=0.95,along=\"age\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_drw2random", {
    expect_identical(str_call_prior(DRW2()), "DRW2()")
    expect_identical(str_call_prior(DRW2(min = 0.5)), "DRW2(min=0.5)")
    expect_identical(str_call_prior(DRW2(max = 0.95)),"DRW2(max=0.95)")
    expect_identical(str_call_prior(DRW2(s = 0.3)), "DRW2(s=0.3)")
    expect_identical(str_call_prior(DRW2(min = 0.5, max = 0.95, along = "age",
                                        s = 0.3, con = 'by', shape2 = 3,
                                        shape1 = 2, sd = 0.2, sd_slope = 0.1)),                     "DRW2(s=0.3,sd=0.2,sd_slope=0.1,shape1=2,shape2=3,min=0.5,max=0.95,along=\"age\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_drw2zero", {
    expect_identical(str_call_prior(DRW2(sd = 0)), "DRW2(sd=0)")
    expect_identical(str_call_prior(DRW2(min = 0.5, sd = 0, sd_slop = 0.1)), "DRW2(sd=0,sd_slope=0.1,min=0.5)")
    expect_identical(str_call_prior(DRW2(max = 0.95,sd=0)),"DRW2(sd=0,max=0.95)")
    expect_identical(str_call_prior(DRW2(sd=0,s = 0.3)), "DRW2(s=0.3,sd=0)")
    expect_identical(str_call_prior(DRW2(min = 0.5, max = 0.95, along = "age",
                                        s = 0.3, con = 'by', shape2 = 3,
                                        shape1 = 2,sd = 0,
                                        sd_slope = 0.5)),                     "DRW2(s=0.3,sd=0,sd_slope=0.5,shape1=2,shape2=3,min=0.5,max=0.95,along=\"age\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_known", {
    expect_identical(str_call_prior(Known(1)), "Known(1)")
    expect_identical(str_call_prior(Known(c(2, 3, -2, 0))),
                                    "Known(c(2,3,-2,0))")
    expect_identical(str_call_prior(Known(c(2, 3, -2, 0,7, 3))),
                                    "Known(c(2,...,3))")
})

test_that("'str_call_prior' works with bage_prior_lin", {
    expect_identical(str_call_prior(Lin()), "Lin()")
    expect_identical(str_call_prior(Lin(sd_slope = 0.5, mean_slope = -0.2, s = 2,
                                        con = 'by', along = "a")),
                     "Lin(s=2,mean_slope=-0.2,sd_slope=0.5,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_linar - AR format", {
    expect_identical(str_call_prior(Lin_AR()), "Lin_AR()")
    expect_identical(str_call_prior(Lin_AR(sd = 0.5)), "Lin_AR(sd_slope=0.5)")
    expect_identical(str_call_prior(Lin_AR(sd=2L,mean_slope=0.1,s = 0.95,
                                           shape1 = 2, shape2 = 2)),
                     "Lin_AR(s=0.95,shape1=2,shape2=2,mean_slope=0.1,sd_slope=2)")
    expect_identical(str_call_prior(Lin_AR(sd = 0.1, along = "cohort", con = "by",
                                           s = 0.95,n=3)),
                     "Lin_AR(n_coef=3,s=0.95,sd_slope=0.1,along=\"cohort\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_linar - AR1 format", {
    expect_identical(str_call_prior(Lin_AR1()), "Lin_AR1()")
    expect_identical(str_call_prior(Lin_AR1(along="age",sd = 0.5)),
                     "Lin_AR1(sd_slope=0.5,along=\"age\")")
    expect_identical(str_call_prior(Lin_AR1(sd=2L,s = 0.95)), "Lin_AR1(s=0.95,sd_slope=2)")
    expect_identical(str_call_prior(Lin_AR1(sd = 0.1, mean_slope = 0.2,
                                            con = "by", max=0.9,s = 0.95, min = 0.5,
                                            shape1 = 1, shape2 = 0.1)),
                     "Lin_AR1(s=0.95,shape1=1,shape2=0.1,min=0.5,max=0.9,mean_slope=0.2,sd_slope=0.1,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_linex", {
    expect_identical(str_call_prior(Lin(s = 0)), "Lin(s=0)")
    expect_identical(str_call_prior(Lin(sd_slope = 0.5, mean_slope = -0.2, s = 0,
                                        con = 'by', along = "a")),
                     "Lin(s=0,mean_slope=-0.2,sd_slope=0.5,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_norm", {
    expect_identical(str_call_prior(N()), "N()")
    expect_identical(str_call_prior(N(s = 0.95)), "N(s=0.95)")
})

test_that("'str_call_prior' works with bage_prior_normfixed", {
    expect_identical(str_call_prior(NFix()), "NFix()")
    expect_identical(str_call_prior(NFix(sd = 0.95)), "NFix(sd=0.95)")
})

test_that("'str_call_prior' works with bage_prior_rwrandom", {
    expect_identical(str_call_prior(RW()), "RW()")
    expect_identical(str_call_prior(RW(along = "a", s = 2, sd = 0.2, con="by")),
                     "RW(s=2,sd=0.2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rwrandomseasfix", {
    expect_identical(str_call_prior(RW_Seas(n_seas=2,s_seas=0)), "RW_Seas(n_seas=2,s_seas=0)")
    expect_identical(str_call_prior(RW_Seas(along = "a", s = 2, n = 5, sd_seas = 2.0,
                                            con="by",sd=0.2, s_seas=0)),
                     "RW_Seas(n_seas=5,s_seas=0,s=2,sd=0.2,sd_seas=2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rwrandomseasvary", {
    expect_identical(str_call_prior(RW_Seas(n_seas=2, s_seas = 1)), "RW_Seas(n_seas=2,s_seas=1)")
    expect_identical(str_call_prior(RW_Seas(along = "a", sd_seas = 3.00, s = 2,
                                            sd=0.2,con = "by", n = 5, s_seas=0.1)),
                     "RW_Seas(n_seas=5,s_seas=0.1,s=2,sd=0.2,sd_seas=3,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rwzero", {
    expect_identical(str_call_prior(RW(sd = 0)), "RW(sd=0)")
    expect_identical(str_call_prior(RW(along = "a", s = 2, sd = 0, con="by")),
                     "RW(s=2,sd=0,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rwzeroseasfix", {
    expect_identical(str_call_prior(RW_Seas(n_seas=2,s_seas=0,sd = 0)), "RW_Seas(n_seas=2,s_seas=0,sd=0)")
    expect_identical(str_call_prior(RW_Seas(along = "a", s = 2, n = 5, sd_seas = 2.0,
                                            con="by",sd=0, s_seas = 0)),
                     "RW_Seas(n_seas=5,s_seas=0,s=2,sd=0,sd_seas=2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rwzeroseasvary", {
    expect_identical(str_call_prior(RW_Seas(n_seas=2,s_seas = 1, sd=0)), "RW_Seas(n_seas=2,s_seas=1,sd=0)")
    expect_identical(str_call_prior(RW_Seas(along = "a", sd_seas = 3.00, s = 2,
                                            sd=0,con = "by", n = 5, s_seas=0.1)),
                     "RW_Seas(n_seas=5,s_seas=0.1,s=2,sd=0,sd_seas=3,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2infant", {
  expect_identical(str_call_prior(RW2_Infant()), "RW2_Infant()")
  expect_identical(str_call_prior(RW2_Infant(s = 2, con = 'by')),
                   "RW2_Infant(s=2,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2random", {
  expect_identical(str_call_prior(RW2()), "RW2()")
  expect_identical(str_call_prior(RW2(along = "a", s = 2, sd = 0.5, con = 'by')),
                   "RW2(s=2,sd=0.5,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2randomar", {
  expect_identical(str_call_prior(RW2_AR1()), "RW2_AR1()")
  expect_identical(str_call_prior(RW2_AR(along = "a", s_rw = 0.2, s_ar = 2, sd = 0.5, con = 'by')),
                   "RW2_AR(s_rw=0.2,sd=0.5,s_ar=2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2randomseasfix", {
  expect_identical(str_call_prior(RW2_Seas(n_seas=2, s_seas = 0)),
                   "RW2_Seas(n_seas=2,s_seas=0)")
  expect_identical(str_call_prior(RW2_Seas(along = "a", s_seas = 0, sd_seas = 3, s = 2, sd = 0.2,
                                           con = 'by', n = 5)),
                     "RW2_Seas(n_seas=5,s_seas=0,s=2,sd=0.2,sd_seas=3,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2randomseasvary", {
    expect_identical(str_call_prior(RW2_Seas(n_seas=2, s_seas = 1)), "RW2_Seas(n_seas=2,s_seas=1)")
    expect_identical(str_call_prior(RW2_Seas(along = "a",
                                             s = 2, n = 5, s_seas=0.1,
                                             con="by",sd_seas = 0.2)),
                     "RW2_Seas(n_seas=5,s_seas=0.1,s=2,sd_seas=0.2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2zero", {
  expect_identical(str_call_prior(RW2(sd = 0)), "RW2(sd=0)")
  expect_identical(str_call_prior(RW2(along = "a", s = 2, sd = 0, con = 'by')),
                   "RW2(s=2,sd=0,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2zeroar", {
  expect_identical(str_call_prior(RW2_AR1(sd=0)), "RW2_AR1(sd=0)")
  expect_identical(str_call_prior(RW2_AR(along = "a", sd=0, s_rw = 0.2, s_ar = 2, con = 'by')),
                   "RW2_AR(s_rw=0.2,sd=0,s_ar=2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2zeroseasfix", {
  expect_identical(str_call_prior(RW2_Seas(n_seas=2, sd = 0, s_seas = 0)),
                   "RW2_Seas(n_seas=2,s_seas=0,sd=0)")
  expect_identical(str_call_prior(RW2_Seas(along = "a", s_seas = 0, sd_seas = 3, s = 2, sd = 0,
                                           con = 'by', n = 5)),
                     "RW2_Seas(n_seas=5,s_seas=0,s=2,sd=0,sd_seas=3,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_rw2zeroseasvary", {
    expect_identical(str_call_prior(RW2_Seas(sd=0,s_seas= 1,n_seas=2)), "RW2_Seas(n_seas=2,s_seas=1,sd=0)")
    expect_identical(str_call_prior(RW2_Seas(along = "a",
                                             s = 2, n = 5, s_seas=0.1, sd=0,
                                             con="by",sd_seas = 0.2)),
                     "RW2_Seas(n_seas=5,s_seas=0.1,s=2,sd=0,sd_seas=0.2,along=\"a\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_spline", {
    expect_identical(str_call_prior(Sp()), "Sp()")
    expect_identical(str_call_prior(Sp(n = 5L)), "Sp(n_comp=5)")
    expect_identical(str_call_prior(Sp(s = 0.1, sd = 0.5)), "Sp(s=0.1,sd=0.5)")
    expect_identical(str_call_prior(Sp(s = 3,along = "cohort", n = 5L,
                                       con="by",sd=2.0000)),
                     "Sp(n_comp=5,s=3,sd=2,along=\"cohort\",con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD(s)), "SVD(s)")
    expect_identical(str_call_prior(SVD(s,indep = FALSE)), "SVD(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD(s,n = 6L)), "SVD(s,n_comp=6)")
    expect_identical(str_call_prior(SVD(s,indep=T,n_comp = 3L)),
                     "SVD(s)")
})

test_that("'str_call_prior' works with bage_prior_svd_ar", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_AR1(s)), "SVD_AR1(s)")
    expect_identical(str_call_prior(SVD_AR1(s,indep = FALSE)), "SVD_AR1(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD_AR1(s,min = 0.2, n = 6L)), "SVD_AR1(s,n_comp=6,min=0.2)")
    expect_identical(str_call_prior(SVD_AR(s,indep=T,n_comp = 2L,n_coef=3,con="by")),
                     "SVD_AR(s,n_comp=2,n_coef=3,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_drwrandom", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_DRW(s)), "SVD_DRW(s)")
    expect_identical(str_call_prior(SVD_DRW(s,indep = FALSE)), "SVD_DRW(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD_DRW(s,indep = TRUE,con="by",
                                           n_comp = 1L,sd=3,s=0.3,
                                           shape2=3,max=0.95,min=0.5,shape1=2)),
                     "SVD_DRW(s,n_comp=1,s=0.3,sd=3,shape1=2,shape2=3,min=0.5,max=0.95,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_drwzero", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_DRW(s,sd= 0)), "SVD_DRW(s,sd=0)")
    expect_identical(str_call_prior(SVD_DRW(sd=0,s,indep = FALSE)), "SVD_DRW(s,indep=FALSE,sd=0)")
    expect_identical(str_call_prior(SVD_DRW(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd=0,s=0.3,
                                           shape2=3,max=0.95,min=0.5,shape1=2)),
                     "SVD_DRW(s,n_comp=4,s=0.3,sd=0,shape1=2,shape2=3,min=0.5,max=0.95,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_drw2random", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_DRW2(s)), "SVD_DRW2(s)")
    expect_identical(str_call_prior(SVD_DRW2(s,indep = FALSE)), "SVD_DRW2(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD_DRW2(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd=3,s=0.3,sd_slope=2,
                                           shape2=3,max=0.95,min=0.5,shape1=2)),
                     "SVD_DRW2(s,n_comp=4,s=0.3,sd=3,sd_slope=2,shape1=2,shape2=3,min=0.5,max=0.95,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_drw2zero", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_DRW2(s,sd= 0)), "SVD_DRW2(s,sd=0)")
    expect_identical(str_call_prior(SVD_DRW2(sd=0,s,indep = FALSE)), "SVD_DRW2(s,indep=FALSE,sd=0)")
    expect_identical(str_call_prior(SVD_DRW2(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd=0,s=0.3,sd_slope=2,
                                           shape2=3,max=0.95,min=0.5,shape1=2)),
                     "SVD_DRW2(s,n_comp=4,s=0.3,sd=0,sd_slope=2,shape1=2,shape2=3,min=0.5,max=0.95,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_lin", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_Lin(s)), "SVD_Lin(s)")
    expect_identical(str_call_prior(SVD_Lin(s,indep = FALSE)), "SVD_Lin(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD_Lin(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd_slope=3,mean_slope = -1, s=0.3)),
                     "SVD_Lin(s,n_comp=4,s=0.3,mean_slope=-1,sd_slope=3,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_linex", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_Lin(s,s=0)), "SVD_Lin(s,s=0)")
    expect_identical(str_call_prior(SVD_Lin(s,indep = FALSE,s=0)), "SVD_Lin(s,indep=FALSE,s=0)")
    expect_identical(str_call_prior(SVD_Lin(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd_slope=3,mean_slope = -1, s=0)),
                     "SVD_Lin(s,n_comp=4,s=0,mean_slope=-1,sd_slope=3,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_rwrandom", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_RW(s)), "SVD_RW(s)")
    expect_identical(str_call_prior(SVD_RW(s,indep = FALSE)), "SVD_RW(s,indep=FALSE)")
    expect_identical(str_call_prior(SVD_RW(s,indep = TRUE,con="by",
                                           n_comp = 4L,sd=3,s=0.3)),
                     "SVD_RW(s,n_comp=4,s=0.3,sd=3,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_rwzero", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_RW(s,sd = 0)), "SVD_RW(s,sd=0)")
    expect_identical(str_call_prior(SVD_RW(s,indep = FALSE, sd = 0)), "SVD_RW(s,indep=FALSE,sd=0)")
    expect_identical(str_call_prior(SVD_RW(s,indep = TRUE,con="by",
                                           n_comp = 4L,s=0.3,sd=0)),
                     "SVD_RW(s,n_comp=4,s=0.3,sd=0,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_rw2random", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_RW2(s)), "SVD_RW2(s)")
    expect_identical(str_call_prior(SVD_RW2(s,indep=F,sd=0.1)), "SVD_RW2(s,indep=FALSE,sd=0.1)")
    expect_identical(str_call_prior(SVD_RW2(s,indep=T,sd_slope=0.2,n_comp = 4L,s=0.3,sd=2,con="by")),
                     "SVD_RW2(s,n_comp=4,s=0.3,sd=2,sd_slope=0.2,con=\"by\")")
})

test_that("'str_call_prior' works with bage_prior_svd_rw2zero", {
    s <- sim_ssvd()
    expect_identical(str_call_prior(SVD_RW2(s,sd=0)), "SVD_RW2(s,sd=0)")
    expect_identical(str_call_prior(SVD_RW2(s,indep=F,sd=0)), "SVD_RW2(s,indep=FALSE,sd=0)")
    expect_identical(str_call_prior(SVD_RW2(s,indep=T,sd_slope=0.2,sd=0,n_comp = 4L,s=0.3,con="by")),
                     "SVD_RW2(s,n_comp=4,s=0.3,sd=0,sd_slope=0.2,con=\"by\")")
})


## 'str_nm_prior' -----------------------------------------------------------

test_that("'str_nm_prior' works with bage_prior_ar - AR1", {
  expect_identical(str_nm_prior(AR1(s = 3)), "AR1()")
})

test_that("'str_nm_prior' works with bage_prior_ar - AR", {
   expect_identical(str_nm_prior(AR(n_coef = 1)), "AR()")
   expect_identical(str_nm_prior(AR(n_coef = 3, s = 0.3)), "AR()")
})

test_that("'str_nm_prior' works with bage_prior_drwrandom", {
   expect_identical(str_nm_prior(DRW()), "DRW()")
})

test_that("'str_nm_prior' works with bage_prior_drwzero", {
   expect_identical(str_nm_prior(DRW(sd=0)), "DRW()")
})

test_that("'str_nm_prior' works with bage_prior_drw2random", {
   expect_identical(str_nm_prior(DRW2()), "DRW2()")
})

test_that("'str_nm_prior' works with bage_prior_drw2zero", {
   expect_identical(str_nm_prior(DRW2(sd=0)), "DRW2()")
})

test_that("'str_nm_prior' works with bage_prior_known", {
    expect_identical(str_nm_prior(Known(1)), "Known()")
    expect_identical(str_nm_prior(Known(c(2, 3, -2, 0,7, 3))), "Known()")
})

test_that("'str_nm_prior' works with bage_prior_lin", {
    expect_identical(str_nm_prior(Lin()), "Lin()")
    expect_identical(str_nm_prior(Lin(sd = 0.1, s = 0.95)), "Lin()")
})

test_that("'str_nm_prior' works with bage_prior_linar - AR", {
   expect_identical(str_nm_prior(Lin_AR(n_coef = 1)), "Lin_AR()")
   expect_identical(str_nm_prior(Lin_AR(n_coef = 3, s = 0.3)), "Lin_AR()")
})

test_that("'str_nm_prior' works with bage_prior_linar - AR1", {
   expect_identical(str_nm_prior(Lin_AR1(max = 0.9)), "Lin_AR1()")
   expect_identical(str_nm_prior(Lin_AR1(sd = 3, s = 0.3)), "Lin_AR1()")
})

test_that("'str_nm_prior' works with bage_prior_linex", {
   expect_identical(str_nm_prior(Lin(s = 0)), "Lin()")
   expect_identical(str_nm_prior(Lin(s = 0, sd_slope = 3)), "Lin()")
})

test_that("'str_nm_prior' works with bage_prior_norm", {
    expect_identical(str_nm_prior(N()), "N()")
    expect_identical(str_nm_prior(N(s = 0.95)), "N()")
})

test_that("'str_nm_prior' works with bage_prior_normfixed", {
    expect_identical(str_nm_prior(NFix()), "NFix()")
    expect_identical(str_nm_prior(NFix(sd = 0.95)), "NFix()")
})

test_that("'str_nm_prior' works with bage_prior_rwrandom", {
    expect_identical(str_nm_prior(RW()), "RW()")
    expect_identical(str_nm_prior(RW(s = 0.95)), "RW()")
})

test_that("'str_nm_prior' works with bage_prior_rwrandomseasfix", {
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 0)), "RW_Seas()")
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s = 0.95, s_seas = 0)), "RW_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rwrandomseasvary", {
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 4)), "RW_Seas()")
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 1, s = 0.95)), "RW_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rwzero", {
    expect_identical(str_nm_prior(RW(sd = 0)), "RW()")
    expect_identical(str_nm_prior(RW(s = 0.95, sd = 0)), "RW()")
})

test_that("'str_nm_prior' works with bage_prior_rwzeroseasfix", {
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 0, sd = 0)), "RW_Seas()")
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 0, s = 0.95, sd = 0)), "RW_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rwzeroseasvary", {
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, sd = 0,  s_seas = 4)), "RW_Seas()")
    expect_identical(str_nm_prior(RW_Seas(n_seas = 3, s_seas = 1, s = 0.95, sd = 0)), "RW_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rw2infant", {
    expect_identical(str_nm_prior(RW2_Infant()), "RW2_Infant()")
    expect_identical(str_nm_prior(RW2_Infant(s = 0.95)), "RW2_Infant()")
})

test_that("'str_nm_prior' works with bage_prior_rw2random", {
    expect_identical(str_nm_prior(RW2()), "RW2()")
    expect_identical(str_nm_prior(RW2(s = 0.95)), "RW2()")
})

test_that("'str_nm_prior' works with bage_prior_rw2randomar", {
    expect_identical(str_nm_prior(RW2_AR()), "RW2_AR()")
    expect_identical(str_nm_prior(RW2_AR1(s_rw = 0.95)), "RW2_AR1()")
})

test_that("'str_nm_prior' works with bage_prior_rw2randomseasfix", {
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s_seas = 0)), "RW2_Seas()")
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s = 0.95, s_seas = 0)), "RW2_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rw2randomseasvary", {
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s_seas = 4)), "RW2_Seas()")
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s = 0.95, s_seas=1)), "RW2_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rw2zero", {
    expect_identical(str_nm_prior(RW2(sd = 0)), "RW2()")
    expect_identical(str_nm_prior(RW2(sd = 0, s = 0.95)), "RW2()")
})

test_that("'str_nm_prior' works with bage_prior_rw2zeroar", {
    expect_identical(str_nm_prior(RW2_AR(sd = 0)), "RW2_AR()")
    expect_identical(str_nm_prior(RW2_AR1(s_rw = 0.95, sd = 0)), "RW2_AR1()")
})

test_that("'str_nm_prior' works with bage_prior_rw2zeroseasfix", {
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)), "RW2_Seas()")
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s = 0.95, sd = 0, s_seas = 0)), "RW2_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_rw2zeroseasvary", {
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s_seas = 4, sd = 0)), "RW2_Seas()")
    expect_identical(str_nm_prior(RW2_Seas(n_seas = 3, s_seas = 1, s = 0.95, sd = 0)), "RW2_Seas()")
})

test_that("'str_nm_prior' works with bage_prior_spline", {
    expect_identical(str_nm_prior(Sp()), "Sp()")
    expect_identical(str_nm_prior(Sp(s = 3,n = 5L)), "Sp()")
})

test_that("'str_nm_prior' works with bage_prior_svd", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD(s)), "SVD()")
    expect_identical(str_nm_prior(SVD(s,indep=T,n = 3L)), "SVD()")
})

test_that("'str_nm_prior' works with bage_prior_svd_ar", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_AR(s)), "SVD_AR()")
    expect_identical(str_nm_prior(SVD_AR1(s,indep=T,n = 3L)), "SVD_AR1()")
})

test_that("'str_nm_prior' works with bage_prior_svd_drwrandom", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_DRW(s)), "SVD_DRW()")
    expect_identical(str_nm_prior(SVD_DRW(s,indep=T)), "SVD_DRW()")
})

test_that("'str_nm_prior' works with bage_prior_svd_drwzero", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_DRW(s, sd = 0)), "SVD_DRW()")
    expect_identical(str_nm_prior(SVD_DRW(s,indep=T, sd = 0)), "SVD_DRW()")
})

test_that("'str_nm_prior' works with bage_prior_svd_drw2random", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_DRW2(s)), "SVD_DRW2()")
    expect_identical(str_nm_prior(SVD_DRW2(s,indep=T)), "SVD_DRW2()")
})

test_that("'str_nm_prior' works with bage_prior_svd_drw2zero", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_DRW2(s, sd = 0)), "SVD_DRW2()")
    expect_identical(str_nm_prior(SVD_DRW2(s,indep=T, sd = 0)), "SVD_DRW2()")
})

test_that("'str_nm_prior' works with bage_prior_svd_lin", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_Lin(s)), "SVD_Lin()")
    expect_identical(str_nm_prior(SVD_Lin(s,indep=T)), "SVD_Lin()")
})

test_that("'str_nm_prior' works with bage_prior_svd_linex", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_Lin(s, s = 0)), "SVD_Lin()")
    expect_identical(str_nm_prior(SVD_Lin(s,indep=T, s=0)), "SVD_Lin()")
})

test_that("'str_nm_prior' works with bage_prior_svd_rwrandom", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_RW(s)), "SVD_RW()")
    expect_identical(str_nm_prior(SVD_RW(s,indep=T)), "SVD_RW()")
})

test_that("'str_nm_prior' works with bage_prior_svd_rwzero", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_RW(s, sd = 0)), "SVD_RW()")
    expect_identical(str_nm_prior(SVD_RW(s,indep=T, sd = 0)), "SVD_RW()")
})

test_that("'str_nm_prior' works with bage_prior_svd_rw2random", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_RW2(s)), "SVD_RW2()")
    expect_identical(str_nm_prior(SVD_RW2(s,indep=T)), "SVD_RW2()")
})

test_that("'str_nm_prior' works with bage_prior_svd_rw2zero", {
    s <- sim_ssvd()
    expect_identical(str_nm_prior(SVD_RW2(s, sd = 0)), "SVD_RW2()")
    expect_identical(str_nm_prior(SVD_RW2(s,indep=T, sd = 0)), "SVD_RW2()")
})


## transform_hyper ------------------------------------------------------------

test_that("'transform_hyper' works with 'bage_prior_ar - AR1'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = AR1())
  expect_equal(l[[1]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[2]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_ar - AR'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    2 * ans - 1
  }
  l <- transform_hyper(prior = AR(n_coef = 2))
  expect_equal(l[[1]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[3]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_drwrandom'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = DRW())
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_drwzero'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = DRW(sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_drw2random'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = DRW2())
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_drw2zero'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = DRW2(sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_known'", {
  l <- transform_hyper(prior = Known(1))
  expect_identical(l, list())
})

test_that("'transform_hyper' works with 'bage_prior_lin'", {
  l <- transform_hyper(prior = Lin())
  expect_equal(exp(0.35), l[[1]](0.35))
})

test_that("'transform_hyper' works with 'bage_prior_linar - AR'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    2 * ans - 1
  }
  l <- transform_hyper(prior = Lin_AR(n_coef = 2))
  expect_equal(l[[1]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[3]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_linar - AR1'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.18 * ans + 0.8
  }
  l <- transform_hyper(prior = Lin_AR1())
  expect_equal(l[[1]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[2]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_linex'", {
  l <- transform_hyper(prior = Lin(s = 0))
  expect_equal(l, list())
})

test_that("'transform_hyper' works with 'bage_prior_norm'", {
  l <- transform_hyper(prior = N())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_normfixed'", {
  l <- transform_hyper(prior = NFix())
  expect_identical(l, list())
})

test_that("'transform_hyper' works with 'bage_prior_rwrandom'", {
  l <- transform_hyper(prior = RW())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rwrandomseasfix'", {
  l <- transform_hyper(prior = RW_Seas(n_seas = 3, s_seas = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rwrandomseasvary'", {
  l <- transform_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1))
  expect_equal(0.35, l[[1]](log(0.35)))
  expect_equal(0.35, l[[2]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rwzero'", {
  l <- transform_hyper(prior = RW(sd = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rwzeroseasfix'", {
  l <- transform_hyper(prior = RW_Seas(n_seas = 3, sd = 0, s_seas = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rwzeroseasvary'", {
  l <- transform_hyper(prior = RW_Seas(n_seas = 3, s_seas = 1, sd = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
  expect_equal(0.35, l[[2]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2infant'", {
  l <- transform_hyper(prior = RW2_Infant())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2random'", {
  l <- transform_hyper(prior = RW2())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2randomar'", {
  l <- transform_hyper(prior = RW2_AR1())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2randomseasfix'", {
  l <- transform_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2randomseasvary'", {
  l <- transform_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1))
  expect_equal(0.35, l[[1]](log(0.35)))
  expect_equal(0.35, l[[2]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2zero'", {
  l <- transform_hyper(prior = RW2(sd = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2zeroar'", {
  l <- transform_hyper(prior = RW2_AR(sd = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2zeroseasfix'", {
  l <- transform_hyper(prior = RW2_Seas(n_seas = 3, sd = 0, s_seas = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_rw2zeroseasvary'", {
  l <- transform_hyper(prior = RW2_Seas(n_seas = 3, s_seas = 1, sd = 0))
  expect_equal(0.35, l[[1]](log(0.35)))
  expect_equal(0.35, l[[2]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_spline'", {
  l <- transform_hyper(prior = Sp())
  expect_equal(0.35, l[[1]](log(0.35)))
})

test_that("'transform_hyper' works with 'bage_prior_svd'", {
  l <- transform_hyper(prior = SVD(HMD))
  expect_identical(l, list())
})

test_that("'transform_hyper' works with 'bage_prior_svd_ar - AR1'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.8 + ans * 0.18
  }
  l <- transform_hyper_ar(prior = SVD_AR1(HMD))
  expect_equal(l[[1]](0.35), shifted_invlogit(0.35))
  expect_equal(l[[2]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_drwrandom'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.8 + ans * 0.18
  }
  l <- transform_hyper(prior = SVD_DRW(LFP))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_drwzero'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.8 + ans * 0.18
  }
  l <- transform_hyper(prior = SVD_DRW(LFP, sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_drw2random'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.8 + ans * 0.18
  }
  l <- transform_hyper(prior = SVD_DRW2(LFP))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_drw2zero'", {
  shifted_invlogit <- function(x) {
    ans <- exp(x) / (1 + exp(x))
    0.8 + ans * 0.18
  }
  l <- transform_hyper(prior = SVD_DRW2(LFP, sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
  expect_equal(l[[2]](0.35), shifted_invlogit(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_lin'", {
  l <- transform_hyper(prior = SVD_Lin(LFP))
  expect_equal(l[[1]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_linex'", {
  l <- transform_hyper(prior = SVD_Lin(LFP, s = 0))
  expect_equal(l, list())
})

test_that("'transform_hyper' works with 'bage_prior_svd_rwrandom'", {
  l <- transform_hyper(prior = SVD_RW(LFP))
  expect_equal(l[[1]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_rwzero'", {
  l <- transform_hyper(prior = SVD_RW(LFP, sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_rw2random'", {
  l <- transform_hyper(prior = SVD_RW2(LFP))
  expect_equal(l[[1]](0.35), exp(0.35))
})

test_that("'transform_hyper' works with 'bage_prior_svd_rw2zero'", {
  l <- transform_hyper(prior = SVD_RW2(LFP, sd = 0))
  expect_equal(l[[1]](0.35), exp(0.35))
})


## transform_hyper_draws ------------------------------------------------------

test_that("'transform_hyper_draws' default method applies transforms row by row", {
  x <- matrix(c(0.35, -1.2, 0.4), nrow = 1)
  ans <- transform_hyper_draws(prior = RW(), x = x)
  expect_equal(ans, exp(x))
  x <- matrix(double(), nrow = 0, ncol = 3)
  expect_identical(transform_hyper_draws(prior = NFix(), x = x), x)
})

test_that("'transform_hyper_draws' leaves AR1 coefficient as partial autocorrelation", {
  x <- rbind(c(0.35, -1.2), c(0.1, 0.2))
  ans <- transform_hyper_draws(prior = AR1(), x = x)
  expect_equal(ans[1, ], 0.18 * plogis(x[1, ]) + 0.8)
  expect_equal(ans[2, ], exp(x[2, ]))
})

test_that("'transform_hyper_draws' converts partial autocorrelations - AR, Lin_AR, SVD_AR", {
  x <- rbind(c(0.35, -1.2), c(1, -0.5), c(0.1, 0.2))
  r <- 2 * plogis(x[1:2, ]) - 1
  phi <- rbind(r[1, ] * (1 - r[2, ]), r[2, ])
  for (prior in list(AR(), Lin_AR(), SVD_AR(HMD))) {
    ans <- transform_hyper_draws(prior = prior, x = x)
    expect_equal(ans[1:2, ], phi)
    expect_equal(ans[3, ], exp(x[3, ]))
  }
})

test_that("'transform_hyper_draws' converts partial autocorrelations - RW2_AR", {
  x <- rbind(c(0.3, 0.4), c(0.35, -1.2), c(1, -0.5), c(0.1, 0.2))
  r <- 2 * plogis(x[2:3, ]) - 1
  phi <- rbind(r[1, ] * (1 - r[2, ]), r[2, ])
  for (prior in list(RW2_AR(), RW2_AR(sd = 0))) {
    ans <- transform_hyper_draws(prior = prior, x = x)
    expect_equal(ans[1, ], exp(x[1, ]))
    expect_equal(ans[2:3, ], phi)
    expect_equal(ans[4, ], exp(x[4, ]))
  }
})

## uses_along -----------------------------------------------------------------

test_that("'uses_along' works with valid inputs", {
  expect_true(uses_along(AR()))
  expect_true(uses_along(DRW()))
  expect_true(uses_along(DRW(sd=0)))
  expect_true(uses_along(DRW2()))
  expect_true(uses_along(DRW2(sd=0)))
  expect_false(uses_along(Known(c(a = 1))))
  expect_true(uses_along(Lin()))
  expect_true(uses_along(Lin_AR()))
  expect_true(uses_along(Lin(s = 0)))
  expect_false(uses_along(N()))
  expect_false(uses_along(NFix()))
  expect_true(uses_along(RW()))
  expect_true(uses_along(RW_Seas(n_seas = 3, s_seas = 0)))
  expect_true(uses_along(RW_Seas(n_seas = 3, s_seas = 1)))
  expect_true(uses_along(RW(sd = 0)))
  expect_true(uses_along(RW_Seas(n_seas = 3, s_seas = 0, sd = 0)))
  expect_true(uses_along(RW_Seas(n_seas = 3, s_seas = 1, sd = 0)))
  expect_true(uses_along(RW2_AR()))
  expect_true(uses_along(RW2_AR1(sd = 0)))
  expect_true(uses_along(RW2_Infant()))
  expect_true(uses_along(RW2()))
  expect_true(uses_along(RW2_Seas(n_seas = 3, s_seas = 0)))
  expect_true(uses_along(RW2_Seas(n_seas = 3, s_seas = 1)))
  expect_true(uses_along(RW2(sd = 0)))
  expect_true(uses_along(RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)))
  expect_true(uses_along(RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)))
  expect_true(uses_along(Sp()))
  expect_false(uses_along(SVD(HMD)))
  expect_true(uses_along(SVD_AR(HMD)))
  expect_true(uses_along(SVD_DRW(HMD)))
  expect_true(uses_along(SVD_DRW(HMD, sd = 0)))
  expect_true(uses_along(SVD_DRW2(HMD)))
  expect_true(uses_along(SVD_DRW2(HMD, sd = 0)))
  expect_true(uses_along(SVD_Lin(HMD)))
  expect_true(uses_along(SVD_Lin(HMD, s = 0)))
  expect_true(uses_along(SVD_RW(HMD)))
  expect_true(uses_along(SVD_RW(HMD, sd = 0)))
  expect_true(uses_along(SVD_RW2(HMD)))
  expect_true(uses_along(SVD_RW2(HMD, sd = 0)))
})


## uses_hyperrandfree ------------------------------------------------------

test_that("'uses_hyperrandfree' returns FALSE with priors that do not use hyperrandfree parameters", {
  expect_false(uses_hyperrandfree(AR1()))
  expect_false(uses_hyperrandfree(Known(c(a = 1, b = -1))))
  expect_false(uses_hyperrandfree(Lin(s = 0)))
  expect_false(uses_hyperrandfree(N()))
  expect_false(uses_hyperrandfree(NFix()))
  expect_false(uses_hyperrandfree(RW()))
  expect_false(uses_hyperrandfree(RW(sd = 0)))
  expect_false(uses_hyperrandfree(RW2()))
  expect_false(uses_hyperrandfree(RW2(sd = 0)))
  expect_false(uses_hyperrandfree(Sp()))
  expect_false(uses_hyperrandfree(SVD(HMD)))
  expect_false(uses_hyperrandfree(SVD_AR(HMD)))
  expect_false(uses_hyperrandfree(SVD_Lin(HMD, s = 0)))
  expect_false(uses_hyperrandfree(SVD_RW(HMD)))
  expect_false(uses_hyperrandfree(SVD_RW2(HMD)))
})

test_that("'uses_hyperrandfree' returns TRUE with priors do use hyperrandfree parameters", {
  expect_true(uses_hyperrandfree(Lin()))
  expect_true(uses_hyperrandfree(Lin_AR()))
  expect_true(uses_hyperrandfree(RW_Seas(n_seas = 3, s_seas = 0)))
  expect_true(uses_hyperrandfree(RW_Seas(n_seas = 3, s_seas = 1)))
  expect_true(uses_hyperrandfree(RW_Seas(n_seas = 3, s_seas = 0, sd = 0)))
  expect_true(uses_hyperrandfree(RW_Seas(n_seas = 3, s_seas = 1, sd = 0)))
  expect_true(uses_hyperrandfree(RW2_AR()))
  expect_true(uses_hyperrandfree(RW2_AR(sd = 0)))
  expect_true(uses_hyperrandfree(RW2_Seas(n_seas = 3, s_seas = 0)))
  expect_true(uses_hyperrandfree(RW2_Seas(n_seas = 3, s_seas = 1)))
  expect_true(uses_hyperrandfree(RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)))
  expect_true(uses_hyperrandfree(RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)))
  expect_true(uses_hyperrandfree(SVD_Lin(HMD)))
})


## uses_matrix_effectfree_effect ----------------------------------------------

test_that("'uses_matrix_effectfree_effect' works with valid inputs", {
  expect_true(uses_matrix_effectfree_effect(AR()))
  expect_true(uses_matrix_effectfree_effect(AR(con = "by")))
  expect_true(uses_matrix_effectfree_effect(AR1()))
  expect_true(uses_matrix_effectfree_effect(AR1(con = "by")))
  expect_true(uses_matrix_effectfree_effect(DRW()))
  expect_true(uses_matrix_effectfree_effect(DRW(sd=0)))
  expect_true(uses_matrix_effectfree_effect(DRW2()))
  expect_true(uses_matrix_effectfree_effect(DRW2(sd=0)))
  expect_false(uses_matrix_effectfree_effect(Known(c(a = 1))))
  expect_false(uses_matrix_effectfree_effect(Lin()))
  expect_true(uses_matrix_effectfree_effect(Lin(con = "by")))
  expect_true(uses_matrix_effectfree_effect(Lin(s=0)))
  expect_false(uses_matrix_effectfree_effect(Lin_AR()))
  expect_true(uses_matrix_effectfree_effect(Lin_AR(con = "by")))
  expect_false(uses_matrix_effectfree_effect(N()))
  expect_true(uses_matrix_effectfree_effect(RW()))
  expect_true(uses_matrix_effectfree_effect(RW_Seas(n = 2, s_seas = 0)))
  expect_true(uses_matrix_effectfree_effect(RW_Seas(n = 2, s_seas = 1)))
  expect_true(uses_matrix_effectfree_effect(RW(sd = 0)))
  expect_true(uses_matrix_effectfree_effect(RW_Seas(n = 2, sd = 0, s_seas = 0)))
  expect_true(uses_matrix_effectfree_effect(RW_Seas(n = 2, sd = 0, s_seas = 1)))
  expect_true(uses_matrix_effectfree_effect(RW2_Infant()))
  expect_true(uses_matrix_effectfree_effect(RW2()))
  expect_true(uses_matrix_effectfree_effect(RW2_AR()))
  expect_true(uses_matrix_effectfree_effect(RW2_AR(sd = 0)))
  expect_true(uses_matrix_effectfree_effect(RW2_Seas(n = 2, s_seas = 0)))
  expect_true(uses_matrix_effectfree_effect(RW2_Seas(n = 2, s_seas = 1)))
  expect_true(uses_matrix_effectfree_effect(RW2(sd = 0)))
  expect_true(uses_matrix_effectfree_effect(RW2_Seas(n = 2, s_seas = 0, sd = 0)))
  expect_true(uses_matrix_effectfree_effect(RW2_Seas(n = 2, s_seas = 1, sd = 0)))
  expect_true(uses_matrix_effectfree_effect(Sp()))
  expect_true(uses_matrix_effectfree_effect(SVD(HMD)))
  expect_true(uses_matrix_effectfree_effect(SVD_AR(HMD)))
  expect_true(uses_matrix_effectfree_effect(SVD_Lin(HMD)))
  expect_true(uses_matrix_effectfree_effect(SVD_Lin(HMD, s = 0)))
  expect_true(uses_matrix_effectfree_effect(SVD_RW(HMD)))
  expect_true(uses_matrix_effectfree_effect(SVD_RW(HMD, sd = 0)))
  expect_true(uses_matrix_effectfree_effect(SVD_RW2(HMD)))
  expect_true(uses_matrix_effectfree_effect(SVD_RW2(HMD, sd = 0)))
})


## uses_offset_effectfree_effect ----------------------------------------------

test_that("'uses_offset_effectfree_effect' works with valid inputs", {
  expect_false(uses_offset_effectfree_effect(N()))
  expect_false(uses_offset_effectfree_effect(Sp()))
  expect_true(uses_offset_effectfree_effect(SVD(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_AR(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_DRW(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_DRW(HMD, sd = 0)))
  expect_true(uses_offset_effectfree_effect(SVD_DRW2(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_DRW2(HMD, sd = 0)))
  expect_true(uses_offset_effectfree_effect(SVD_Lin(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_Lin(HMD, s = 0)))
  expect_true(uses_offset_effectfree_effect(SVD_RW(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_RW(HMD, sd = 0)))
  expect_true(uses_offset_effectfree_effect(SVD_RW2(HMD)))
  expect_true(uses_offset_effectfree_effect(SVD_RW2(HMD, sd = 0)))
})


## values_known ---------------------------------------------------------------

test_that("'values_known' works with valid inputs", {
    expect_identical(values_known(Known(values = 1:3)),
                     as.double(1:3))
})
