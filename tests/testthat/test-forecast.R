
## 'forecast_ar' --------------------------------------------------------------

test_that("'forecast_ar' works, n_by = 1", {
  set.seed(0)
  ar_est <- rvec::rnorm_rvec(n = 5, n_draw = 10)
  coef <- rvec_ar_coef(n_coef = 3, n_draw = 10)
  psi_sq <- function(phi) sum(stats::ARMAtoMA(ar = phi, lag.max = 1000)^2)
  ratio <- apply(as.matrix(coef), 2, function(phi) 1 / sqrt(1 + psi_sq(phi)))
  sd_marg <- rvec::runif_rvec(n = 1, n_draw = 10)
  sd_innov <- sd_marg * rvec::rvec_dbl(matrix(ratio, nrow = 1))
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  levels_forecast <- letters[6:11]
  set.seed(1)
  ans_obtained <- forecast_ar(ar_est = ar_est,
                              coef = coef,
                              sd = sd_marg,
                              matrix_along_by_est = matrix_along_by_est,
                              matrix_along_by_forecast = matrix_along_by_forecast)
  set.seed(1)
  ans_expected <- rep(ar_est[1], 6)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ar_est[3:5]),
                                      sd = sd_innov)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * c(ar_est[4:5],
                                                          ans_expected[1])),
                                      sd = sd_innov)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * c(ar_est[5], ans_expected[1:2])),
                                      sd = sd_innov)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[1:3]),
                                      sd = sd_innov)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[2:4]),
                                      sd = sd_innov)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[3:5]),
                                      sd = sd_innov)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_ar' works, n_by = 2", {
  set.seed(0)
  ar_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  coef <- rvec_ar_coef(n_coef = 2, n_draw = 10)
  psi_sq <- function(phi) sum(stats::ARMAtoMA(ar = phi, lag.max = 1000)^2)
  ratio <- apply(as.matrix(coef), 2, function(phi) 1 / sqrt(1 + psi_sq(phi)))
  sd_marg <- rvec::runif_rvec(n = 1, n_draw = 10)
  sd_innov <- sd_marg * rvec::rvec_dbl(matrix(ratio, nrow = 1))
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  levels_forecast <- letters[11:22]
  set.seed(1)
  ans_obtained <- forecast_ar(ar_est = ar_est,
                              coef = coef,
                              sd = sd_marg,
                              matrix_along_by_est = matrix_along_by_est,
                              matrix_along_by_forecast = matrix_along_by_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ar_est[4:5]),
                                      sd = sd_innov)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * c(ar_est[5],
                                                          ans_expected[1])),
                                      sd = sd_innov)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[1:2]),
                                      sd = sd_innov)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[2:3]),
                                      sd = sd_innov)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[3:4]),
                                      sd = sd_innov)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[4:5]),
                                      sd = sd_innov)
  ans_expected[7] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ar_est[9:10]),
                                      sd = sd_innov)
  ans_expected[8] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * c(ar_est[10],
                                                          ans_expected[7])),
                                      sd = sd_innov)
  ans_expected[9] <- rvec::rnorm_rvec(n = 1,
                                      mean = sum(rev(coef) * ans_expected[7:8]),
                                      sd = sd_innov)
  ans_expected[10] <- rvec::rnorm_rvec(n = 1,
                                       mean = sum(rev(coef) * ans_expected[8:9]),
                                       sd = sd_innov)
  ans_expected[11] <- rvec::rnorm_rvec(n = 1,
                                       mean = sum(rev(coef) * ans_expected[9:10]),
                                       sd = sd_innov)
  ans_expected[12] <- rvec::rnorm_rvec(n = 1,
                                       mean = sum(rev(coef) * ans_expected[10:11]),
                                       sd = sd_innov)
  expect_equal(ans_obtained, ans_expected)
})


## 'make_ar_ratio_sd_innov' ---------------------------------------------------

test_that("'make_ar_ratio_sd_innov' works with AR1", {
  coef <- matrix(c(0, 0.5, -0.9, 0.95), nrow = 1)
  ans_obtained <- make_ar_ratio_sd_innov(coef)
  ans_expected <- sqrt(1 - c(0, 0.5, -0.9, 0.95)^2)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_ar_ratio_sd_innov' works with AR2", {
  coef <- cbind(c(0.5, 0.2), c(1.2, -0.5), c(-0.3, 0.4))
  ans_obtained <- make_ar_ratio_sd_innov(coef)
  ## gamma_0 / sigma^2 for AR2, from standard formula
  phi1 <- coef[1, ]
  phi2 <- coef[2, ]
  var_ratio <- (1 - phi2) / ((1 + phi2) * ((1 - phi2)^2 - phi1^2))
  ans_expected <- 1 / sqrt(var_ratio)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_ar_ratio_sd_innov' gives innovation sd for simulated series", {
  set.seed(0)
  phi <- c(0.6, -0.2, 0.3)
  x <- stats::arima.sim(model = list(ar = phi), n = 200000)
  ans_obtained <- make_ar_ratio_sd_innov(matrix(phi))
  ans_expected <- 1 / sd(x)
  expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})


## 'forecast_ar_svd' ----------------------------------------------------------

test_that("'forecast_ar_svd' works - con is 'none'", {
  set.seed(0)
  prior <- SVD_AR1(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_ar_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  sd_innov <- sd * sqrt(1 - coef^2)
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                          mean = coef * components[[".fitted"]][14 + i],
                                          sd = sd_innov)
    for (j in 1:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = coef * ans_expected[i + (j-1) * 3],
                                                  sd = sd_innov)
  }
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_ar_svd' works - con is 'by' (does not affect results)", {
  set.seed(0)
  prior <- SVD_AR1(HMD, con = "by", n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = c("coef", "sd"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_ar_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  sd_innov <- sd * sqrt(1 - coef^2)
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                          mean = coef * components[[".fitted"]][14 + i],
                                          sd = sd_innov)
    for (j in 1:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = coef * ans_expected[i + (j-1) * 3],
                                                  sd = sd_innov)
  }
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_components' ------------------------------------------------------

test_that("'forecast_components' works", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- expand.grid(labels_forecast,
                               age = 0:9,
                               sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  set.seed(1)
  ans <- forecast_components(mod = mod,
                             components_est = components_est,
                             data_forecast = data_forecast,
                             labels_forecast = labels_forecast,
                             has_newdata = TRUE,
                             is_forecast_obs = FALSE)
  expect_setequal(2006:2008,
                  ans[["level"]][ans[["term"]] == "time"])
  expect_setequal(c(paste("F", 2006:2008, sep = "."),
                    paste("M", 2006:2008, sep = ".")),
                  ans[["level"]][ans[["term"]] == "sex:time"])
})

test_that("'forecast_components' works - includes data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL) |>
    set_n_draw(n = 10) |>
    set_datamod_undercount(prob = data.frame(mean = 0.9, disp = 0.1)) |>
    fit()
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- expand.grid(time = labels_forecast,
                               age = 0:9,
                               sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  set.seed(1)
  ans <- forecast_components(mod = mod,
                             components_est = components_est,
                             data_forecast = data_forecast,
                             labels_forecast = labels_forecast,
                             has_newdata = TRUE,
                             is_forecast_obs = TRUE)
  expect_setequal(2006:2008,
                  ans[["level"]][ans[["term"]] == "time"])
  expect_setequal(c(paste("F", 2006:2008, sep = "."),
                    paste("M", 2006:2008, sep = ".")),
                  ans[["level"]][ans[["term"]] == "sex:time"])
  expect_equal(nrow(subset(ans, term == "datamod")), 1L)
})

test_that("'forecast_components' throws error if can't forecast data model and is_forecast_obs is TRUE", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL) |>
    set_n_draw(n = 10) |>
    set_datamod_undercount(prob = data.frame(time = 2000:2005,
                                             mean = 0.9,
                                             disp = 0.1)) |>
    fit()
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- expand.grid(time = labels_forecast,
                               age = 0:9,
                               sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  set.seed(1)
  expect_error(
    forecast_components(mod = mod,
                        components_est = components_est,
                        data_forecast = data_forecast,
                        labels_forecast = labels_forecast,
                        has_newdata = TRUE,
                        is_forecast_obs = TRUE),
    "`prob` does not include all levels of")
})


test_that("'forecast_components' ignore data model if can't forecast is and is_forecast_obs is FALSE", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL) |>
    set_n_draw(n = 10) |>
    set_datamod_undercount(prob = data.frame(time = 2000:2005,
                                             mean = 0.9,
                                             disp = 0.1)) |>
    fit()
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- expand.grid(time = labels_forecast,
                               age = 0:9,
                               sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  set.seed(1)
  ans <- forecast_components(mod = mod,
                             components_est = components_est,
                             data_forecast = data_forecast,
                             labels_forecast = labels_forecast,
                             has_newdata = TRUE,
                             is_forecast_obs = FALSE)
  expect_setequal(2006:2008,
                  ans[["level"]][ans[["term"]] == "time"])
  expect_setequal(c(paste("F", 2006:2008, sep = "."),
                    paste("M", 2006:2008, sep = ".")),
                  ans[["level"]][ans[["term"]] == "sex:time"])
  expect_false("datamod" %in% ans[["term"]])
})


## 'forecast_drw' -------------------------------------------------------------

test_that("'forecast_drw' works, n_by = 1", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 5, n_draw = 10)
  coef <- rvec::runif_rvec(n = 1, min = 0.8, max = 0.98, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  levels_forecast <- letters[6:11]
  set.seed(1)
  ans_obtained <- forecast_drw(rw_est = rw_est,
                               coef = coef,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = Inf)
  set.seed(1)
  ans_expected <- rep(rw_est[1], 6)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * rw_est[5],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[1],
                                      sd = sd)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[2],
                                      sd = sd)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[3],
                                      sd = sd)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[4],
                                      sd = sd)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[5],
                                      sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_drw' works, n_by = 2", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  coef <- rvec::runif_rvec(n = 1, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  levels_forecast <- letters[11:22]
  set.seed(1)
  ans_obtained <- forecast_drw(rw_est = rw_est,
                               coef = coef,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * rw_est[5],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[1],
                                      sd = sd)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[2],
                                      sd = sd)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[3],
                                      sd = sd)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[4],
                                      sd = sd)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[5],
                                      sd = sd)
  ans_expected[7] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * rw_est[10],
                                      sd = sd)
  ans_expected[8] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[7],
                                      sd = sd)
  ans_expected[9] <- rvec::rnorm_rvec(n = 1,
                                      mean = coef * ans_expected[8],
                                      sd = sd)
  ans_expected[10] <- rvec::rnorm_rvec(n = 1,
                                       mean = coef * ans_expected[9],
                                       sd = sd)
  ans_expected[11] <- rvec::rnorm_rvec(n = 1,
                                       mean = coef * ans_expected[10],
                                       sd = sd)
  ans_expected[12] <- rvec::rnorm_rvec(n = 1,
                                       mean = coef * ans_expected[11],
                                       sd = sd)
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_drw_svd' ----------------------------------------------------------

test_that("'forecast_drw' works with t innovations", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 6, n_draw = 4)
  sd <- rvec::runif_rvec(n = 1, n_draw = 4)
  coef <- rvec::runif_rvec(n = 1, n_draw = 4)
  matrix_along_by_est <- matrix(0:5, nc = 2)
  matrix_along_by_forecast <- matrix(0:3, nc = 2)
  set.seed(1)
  ans_obtained <- forecast_drw(rw_est = rw_est,
                               sd = sd,
                               coef = coef,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = 4)
  set.seed(1)
  innov <- function() sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected <- rep(rw_est[1], 4)
  ans_expected[1] <- coef * rw_est[3] + innov()
  ans_expected[2] <- coef * ans_expected[1] + innov()
  ans_expected[3] <- coef * rw_est[6] + innov()
  ans_expected[4] <- coef * ans_expected[3] + innov()
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_drw_svd' passes df to 'forecast_drw'", {
  set.seed(0)
  prior <- SVD_DRW(HMD, n_comp = 3, df = 4)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  labels_forecast <- letters[6:7]
  dimnames_forecast <- replace(dimnames_term, "year", list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = c("scale", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_drw_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = "year",
                                   var_age = "age",
                                   var_sexgender = "sex",
                                   components = components,
                                   labels_forecast = labels_forecast)
  fitted <- components[[".fitted"]]
  set.seed(1)
  ans_expected <- forecast_drw(rw_est = fitted[3:17],
                               sd = fitted[1],
                               coef = fitted[2],
                               matrix_along_by_est = t(matrix(0:14, nr = 3)),
                               matrix_along_by_forecast = t(matrix(0:5, nr = 3)),
                               df = 4)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_drw_svd' works", {
  set.seed(0)
  prior <- SVD_DRW(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_drw_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = coef * components[[".fitted"]][14 + i],
                                        sd = sd)
    for (j in 1:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = coef * ans_expected[i + (j-1) * 3],
                                                  sd = sd)
  }
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_drw2' ------------------------------------------------------------

test_that("'forecast_drw2' works, n_by = 1", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 5, n_draw = 10)
  coef <- rvec::runif_rvec(n = 1, min = 0.8, max = 0.98, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  levels_forecast <- letters[6:11]
  set.seed(1)
  ans_obtained <- forecast_drw2(rw_est = rw_est,
                                coef = coef,
                                sd = sd,
                                matrix_along_by_est = matrix_along_by_est,
                                matrix_along_by_forecast = matrix_along_by_forecast,
                                df = Inf)
  set.seed(1)
  ans_expected <- rep(rw_est[1], 6)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * rw_est[5] -
                                        coef * rw_est[4],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[1] -
                                        coef * rw_est[5],
                                      sd = sd)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[2] -
                                        coef * ans_expected[1],
                                      sd = sd)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[3] -
                                        coef * ans_expected[2],
                                      sd = sd)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[4] -
                                        coef * ans_expected[3],
                                      sd = sd)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[5] -
                                        coef * ans_expected[4],
                                      sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_drw2' works, n_by = 2", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  coef <- rvec::runif_rvec(n = 1, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  levels_forecast <- letters[11:22]
  set.seed(1)
  ans_obtained <- forecast_drw2(rw_est = rw_est,
                                coef = coef,
                                sd = sd,
                                matrix_along_by_est = matrix_along_by_est,
                                matrix_along_by_forecast = matrix_along_by_forecast,
                                df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * rw_est[5] -
                                     coef * rw_est[4],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[1] -
                                        coef * rw_est[5],
                                      sd = sd)
  ans_expected[3] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[2] -
                                        coef * ans_expected[1],
                                      sd = sd)
  ans_expected[4] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[3] -
                                        coef * ans_expected[2],
                                      sd = sd)
  ans_expected[5] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[4] -
                                        coef * ans_expected[3],
                                      sd = sd)
  ans_expected[6] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[5] -
                                        coef * ans_expected[4],
                                      sd = sd)
  ans_expected[7] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * rw_est[10] -
                                        coef * rw_est[9],
                                      sd = sd)
  ans_expected[8] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[7] -
                                        coef * rw_est[10],
                                      sd = sd)
  ans_expected[9] <- rvec::rnorm_rvec(n = 1,
                                      mean = (1 + coef) * ans_expected[8] -
                                        coef * ans_expected[7],
                                      sd = sd)
  ans_expected[10] <- rvec::rnorm_rvec(n = 1,
                                       mean = (1 + coef) * ans_expected[9] -
                                         coef * ans_expected[8],
                                       sd = sd)
  ans_expected[11] <- rvec::rnorm_rvec(n = 1,
                                       mean = (1 + coef) * ans_expected[10] -
                                         coef * ans_expected[9],
                                       sd = sd)
  ans_expected[12] <- rvec::rnorm_rvec(n = 1,
                                       mean = (1 + coef) * ans_expected[11] -
                                         coef * ans_expected[10],
                                       sd = sd)
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_drw2_svd' ----------------------------------------------------------

test_that("'forecast_drw2' works with t innovations", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 6, n_draw = 4)
  sd <- rvec::runif_rvec(n = 1, n_draw = 4)
  coef <- rvec::runif_rvec(n = 1, n_draw = 4)
  matrix_along_by_est <- matrix(0:5, nc = 2)
  matrix_along_by_forecast <- matrix(0:3, nc = 2)
  set.seed(1)
  ans_obtained <- forecast_drw2(rw_est = rw_est,
                                sd = sd,
                                coef = coef,
                                matrix_along_by_est = matrix_along_by_est,
                                matrix_along_by_forecast = matrix_along_by_forecast,
                                df = 4)
  set.seed(1)
  innov <- function() sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected <- rep(rw_est[1], 4)
  ans_expected[1] <- rw_est[3] + coef * (rw_est[3] - rw_est[2]) + innov()
  ans_expected[2] <- ans_expected[1] + coef * (ans_expected[1] - rw_est[3]) + innov()
  ans_expected[3] <- rw_est[6] + coef * (rw_est[6] - rw_est[5]) + innov()
  ans_expected[4] <- ans_expected[3] + coef * (ans_expected[3] - rw_est[6]) + innov()
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_drw2_svd' works", {
  set.seed(0)
  prior <- SVD_DRW2(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = c("sd", "coef"),
                                                .fitted = rvec::runif_rvec(n = 2, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_drw2_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    dimnames_forecast = dimnames_forecast,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender,
                                    components = components,
                                    labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = components[[".fitted"]][14 + i]  +
                                          coef * (components[[".fitted"]][14 + i] - components[[".fitted"]][11 + i]),
                                        sd = sd)
    ans_expected[i + 3] <- rvec::rnorm_rvec(n = 1,
                                            mean = ans_expected[i] +
                                              coef * (ans_expected[i] - components[[".fitted"]][14 + i]),
                                            sd = sd)
    for (j in 2:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = ans_expected[i + (j-1) * 3] + 
                                                    coef * (ans_expected[i + (j-1) * 3] - ans_expected[i + (j-2) * 3]),
                                                  sd = sd)
  }
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_lin' -------------------------------------------------------------

test_that("'forecast_lin' works with n_by = 1", {
  set.seed(0)
  slope <- rvec::rnorm_rvec(n = 1, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_lin(slope = slope,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast)
  set.seed(1)
  intercept <- -1 * (5 + 1) * slope / 2
  ans_expected <- rvec::rnorm_rvec(n = 6,
                                   mean = intercept + 6:11 * slope,
                                   sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_lin' works with  n_by = 2", {
  set.seed(0)
  slope <- rvec::rnorm_rvec(n = 2, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- t(matrix(0:9, nr = 2))
  matrix_along_by_forecast <- t(matrix(0:11, nr = 2))
  set.seed(1)
  ans_obtained <- forecast_lin(slope = slope,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast)
  set.seed(1)
  intercept <- -0.5 * (5 + 1) * slope
  ans_expected <- c(rvec::rnorm_rvec(n = 6, mean = intercept[1] + 6:11 * slope[1], sd = sd),
                    rvec::rnorm_rvec(n = 6, mean = intercept[2] + 6:11 * slope[2], sd = sd))
  ans_expected <- ans_expected[c(1, 7, 2, 8, 3, 9, 4, 10, 5, 11, 6, 12)]
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_lin_svd' ----------------------------------------------------------

test_that("'forecast_lin_svd' works", {
  set.seed(0)
  prior <- SVD_Lin(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = paste0("slope.comp", 1:3),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_lin_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  slope <- components[[".fitted"]][components[["level"]] %in% c("slope.comp1", "slope.comp2", "slope.comp3")]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  intercept <- -0.5 * (5 + 1) * slope
  ans_expected <- c(rvec::rnorm_rvec(n = 6, mean = intercept[1] + 6:11 * slope[1], sd = sd),
                    rvec::rnorm_rvec(n = 6, mean = intercept[2] + 6:11 * slope[2], sd = sd),
                    rvec::rnorm_rvec(n = 6, mean = intercept[3] + 6:11 * slope[3], sd = sd))
  ans_expected <- ans_expected[c(1, 7, 13, 2, 8, 14, 3, 9, 15, 4, 10, 16, 5, 11, 17, 6, 12, 18)]
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_lin_trend' -------------------------------------------------------

test_that("'forecast_lin_trend' works with n_by = 1", {
  set.seed(0)
  slope <- rvec::rnorm_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_lin_trend(slope = slope,
                                     matrix_along_by_est = matrix_along_by_est,
                                     matrix_along_by_forecast = matrix_along_by_forecast)
  set.seed(1)
  intercept <- -0.5 * 6 * slope
  ans_expected <- intercept + 6:11 * slope
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_lin_trend' works with  n_by = 2, transposed", {
  set.seed(0)
  slope <- rvec::rnorm_rvec(n = 2, n_draw = 10)
  matrix_along_by_est <- t(matrix(0:9, nr = 2))
  matrix_along_by_forecast <- t(matrix(0:11, nr = 2))
  set.seed(1)
  ans_obtained <- forecast_lin_trend(slope = slope,
                                     matrix_along_by_est = matrix_along_by_est,
                                     matrix_along_by_forecast = matrix_along_by_forecast)
  set.seed(1)
  intercept <- -0.5 * 6 * slope
  ans_expected <- c(intercept[1] + 6:11 * slope[1], intercept[2] + 6:11 * slope[2])
  ans_expected <- ans_expected[c(1, 7, 2, 8, 3, 9, 4, 10, 5, 11, 6, 12)]
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_lin_trend_svd' ----------------------------------------------------------

test_that("'forecast_lin_trend_svd' works", {
  set.seed(0)
  prior <- SVD_Lin(HMD, s = 0, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = paste0("slope.comp", 1:3),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_lin_trend_svd(prior = prior,
                                         dimnames_term = dimnames_term,
                                         dimnames_forecast = dimnames_forecast,
                                         var_time = var_time,
                                         var_age = var_age,
                                         var_sexgender = var_sexgender,
                                         components = components,
                                         labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  slope <- components[[".fitted"]][components[["level"]] %in% c("slope.comp1", "slope.comp2", "slope.comp3")]
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  intercept <- -0.5 * (5 + 1) * slope
  ans_expected <- c(intercept[1] + 6:11 * slope[1],
                    intercept[2] + 6:11 * slope[2],
                    intercept[3] + 6:11 * slope[3])
  ans_expected <- ans_expected[c(1, 7, 13, 2, 8, 14, 3, 9, 15, 4, 10, 16, 5, 11, 17, 6, 12, 18)]
  expect_equal(ans_obtained, ans_expected)
})


## 'draw_innov_rvec' ----------------------------------------------------------

test_that("'draw_innov_rvec' with df = Inf gives same draws as 'rnorm_rvec'", {
  sd <- rvec::rvec_dbl(matrix(c(0.5, 2, 3), nrow = 1))
  set.seed(0)
  ans_obtained <- draw_innov_rvec(n = 2, sd = sd, df = Inf)
  set.seed(0)
  ans_expected <- rvec::rnorm_rvec(n = 2, sd = sd)
  expect_identical(ans_obtained, ans_expected)
})

test_that("'draw_innov_rvec' with finite df gives scaled t draws", {
  sd <- rvec::rvec_dbl(matrix(c(0.5, 2, 3), nrow = 1))
  set.seed(0)
  ans_obtained <- draw_innov_rvec(n = 2, sd = sd, df = 4)
  set.seed(0)
  ans_expected <- sd * rvec::rt_rvec(n = 2, df = 4, n_draw = 3)
  expect_identical(ans_obtained, ans_expected)
})


## 'forecast_rw' --------------------------------------------------------------

test_that("'forecast_rw' works with n_by = 1", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 5, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_rw(rw_est = rw_est,
                              sd = sd,
                              matrix_along_by_est = matrix_along_by_est,
                              matrix_along_by_forecast = matrix_along_by_forecast,
                              df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = rw_est[5],
                                      sd = sd)
  for (i in 2:6)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = ans_expected[i-1],
                                        sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_rw' works with  n_by = 2", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_rw(rw_est = rw_est,
                              sd = sd,
                              matrix_along_by_est = matrix_along_by_est,
                              matrix_along_by_forecast = matrix_along_by_forecast,
                              df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = rw_est[5],
                                      sd = sd)
  for (i in 2:6)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = ans_expected[i-1],
                                        sd = sd)
  ans_expected[7] <- rvec::rnorm_rvec(n = 1,
                                      mean = rw_est[10],
                                      sd = sd)
  for (i in 8:12)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = ans_expected[i-1],
                                        sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_rw' works with t innovations", {
  set.seed(0)
  rw_est <- rvec::rnorm_rvec(n = 6, n_draw = 4)
  sd <- rvec::runif_rvec(n = 1, n_draw = 4)
  matrix_along_by_est <- matrix(0:5, nc = 2)
  matrix_along_by_forecast <- matrix(0:3, nc = 2)
  set.seed(1)
  ans_obtained <- forecast_rw(rw_est = rw_est,
                              sd = sd,
                              matrix_along_by_est = matrix_along_by_est,
                              matrix_along_by_forecast = matrix_along_by_forecast,
                              df = 4)
  set.seed(1)
  ans_expected <- rep(rw_est[1], 4)
  ans_expected[1] <- rw_est[3] + sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected[2] <- ans_expected[1] + sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected[3] <- rw_est[6] + sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected[4] <- ans_expected[3] + sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  expect_equal(ans_obtained, ans_expected)
})

## 'forecast_rw_svd' ----------------------------------------------------------

test_that("'forecast_rw_svd' works", {
  set.seed(0)
  prior <- SVD_RW(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_rw_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = components[[".fitted"]][13 + i],
                                        sd = sd)
    for (j in 1:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = ans_expected[i + (j-1) * 3],
                                                  sd = sd)
  }
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_rw2' -------------------------------------------------------------

test_that("'forecast_rw2' works with n_by = 1", {
  set.seed(0)
  rw2_est <- rvec::rnorm_rvec(n = 5, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:4, nr = 5)
  matrix_along_by_forecast <- matrix(0:5, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_rw2(rw2_est = rw2_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 6, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * rw2_est[5] - rw2_est[4],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * ans_expected[1] - rw2_est[5],
                                      sd = sd)
  for (i in 3:6)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * ans_expected[i-1] - ans_expected[i-2],,
                                        sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_rw2' works with  n_by = 2", {
  set.seed(0)
  rw2_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_rw2(rw2_est = rw2_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = Inf)
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * rw2_est[5] - rw2_est[4],
                                      sd = sd)
  ans_expected[2] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * ans_expected[1] - rw2_est[5],
                                      sd = sd)
  for (i in 3:6)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * ans_expected[i-1] - ans_expected[i-2],,
                                        sd = sd)
  ans_expected[7] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * rw2_est[10] - rw2_est[9],
                                      sd = sd)
  ans_expected[8] <- rvec::rnorm_rvec(n = 1,
                                      mean = 2 * ans_expected[7] - rw2_est[10],
                                      sd = sd)
  for (i in 9:12)
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * ans_expected[i-1] - ans_expected[i-2],
                                        sd = sd)
  expect_equal(ans_obtained, ans_expected)
})


test_that("'forecast_rw2' works with t innovations", {
  set.seed(0)
  rw2_est <- rvec::rnorm_rvec(n = 6, n_draw = 4)
  sd <- rvec::runif_rvec(n = 1, n_draw = 4)
  matrix_along_by_est <- matrix(0:5, nc = 2)
  matrix_along_by_forecast <- matrix(0:3, nc = 2)
  set.seed(1)
  ans_obtained <- forecast_rw2(rw2_est = rw2_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = 4)
  set.seed(1)
  innov <- function() sd * rvec::rt_rvec(n = 1, df = 4, n_draw = 4)
  ans_expected <- rep(rw2_est[1], 4)
  ans_expected[1] <- 2 * rw2_est[3] - rw2_est[2] + innov()
  ans_expected[2] <- 2 * ans_expected[1] - rw2_est[3] + innov()
  ans_expected[3] <- 2 * rw2_est[6] - rw2_est[5] + innov()
  ans_expected[4] <- 2 * ans_expected[3] - rw2_est[6] + innov()
  expect_equal(ans_obtained, ans_expected)
})

## 'forecast_rw2_ar' ----------------------------------------------------------

test_that("'forecast_rw2_ar' works with bage_prior_rw2randomar - n_by = 1", {
  set.seed(0)
  prior <- RW2_AR1()
  dimnames_term <- list(year = 2001:2005)
  var_time <- "year"
  var_age <- "age"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year",
                                                component = "hyper",
                                                level = c("coef", "sd_rw", "sd_ar"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = rep(c("effect", "trend", "error"), each = 5),
                                                level = rep(as.character(2001:2005), 3),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_rw2_ar(prior = prior,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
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

test_that("'forecast_rw2_ar' works with bage_prior_rw2randomar - n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- RW2_AR(con = 'by')
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  labels_forecast <- as.character(2006:2011)
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("coef", "sd_rw", "sd_ar"),
                                                .fitted = rvec::runif_rvec(n = 3, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = rep(c("effect", "trend", "error"), each = 10),
                                                level = rep(paste(2001:2005,
                                                                  rep(1:2, each = 5),
                                                                  sep = "."), times = 3),
                                                .fitted = rvec::rnorm_rvec(n = 30, n_draw = 10)))
  set.seed(1)
  ans <- forecast_rw2_ar(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         components = components,
                         labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][3], -ans[[".fitted"]][9])  
})

test_that("'forecast_rw2_ar' with finite df continues the reduced walk and AR", {
  prior <- RW2_AR(con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  labels_forecast <- as.character(2006:2011)
  fitted_hyper <- rvec::runif_rvec(n = 4, n_draw = 10)
  pacf <- rbind(as.numeric(fitted_hyper[2]),
                as.numeric(fitted_hyper[3]))
  phi <- pacf_to_ar(pacf)
  fitted_hyper[2] <- rvec::rvec_dbl(matrix(phi[1, ], nrow = 1L))
  fitted_hyper[3] <- rvec::rvec_dbl(matrix(phi[2, ], nrow = 1L))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("scale_rw", "coef1", "coef2", "sd_ar"),
                                                .fitted = fitted_hyper),
                                 tibble::tibble(term = "year:reg",
                                                component = rep(c("trend", "error"), each = 10),
                                                level = rep(paste(2001:2005,
                                                                  rep(1:2, each = 5),
                                                                  sep = "."), times = 2),
                                                .fitted = rvec::rnorm_rvec(n = 20, n_draw = 10)))
  set.seed(1)
  ans <- forecast_rw2_ar(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         components = components,
                         labels_forecast = labels_forecast)
  set.seed(1)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  matrix_est <- make_matrix_along_by_effect(prior = prior,
                                            dimnames_term = dimnames_term,
                                            var_time = var_time,
                                            var_age = var_age)
  matrix_forecast <- make_matrix_along_by_effect(prior = prior,
                                                 dimnames_term = dimnames_forecast,
                                                 var_time = var_time,
                                                 var_age = var_age)
  term <- "year:reg"
  rw2_est <- get_from_comp_trend(components = components, term = term)
  ar_est <- get_from_comp_error(components = components, term = term)
  sd_rw <- get_from_comp_sd_rw(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd_ar <- get_from_comp_sd_ar(components = components, term = term)
  rw <- forecast_rw2_con_by(prior = prior,
                            rw2_est = rw2_est,
                            sd = sd_rw,
                            matrix_along_by_est = matrix_est,
                            matrix_along_by_forecast = matrix_forecast,
                            dimnames_term = dimnames_forecast,
                            var_time = var_time,
                            var_age = var_age,
                            df = 3)
  ar <- forecast_ar_con_by(prior = prior,
                           ar_est = ar_est,
                           coef = coef,
                           sd = sd_ar,
                           matrix_along_by_est = matrix_est,
                           matrix_along_by_forecast = matrix_forecast,
                           dimnames_term = dimnames_forecast,
                           var_time = var_time,
                           var_age = var_age)
  expect_equal(ans[[".fitted"]], vctrs::vec_c(rw + ar, rw, ar))
})

test_that("'forecast_rw2_ar' with sd 0 and finite df continues the reduced walk and AR", {
  prior <- RW2_AR(sd = 0, con = "by", df = 3)
  dimnames_term <- list(year = 2001:2005,
                        reg = 1:2)
  var_time <- "year"
  var_age <- "age"
  labels_forecast <- as.character(2006:2011)
  fitted_hyper <- rvec::runif_rvec(n = 4, n_draw = 10)
  pacf <- rbind(as.numeric(fitted_hyper[2]),
                as.numeric(fitted_hyper[3]))
  phi <- pacf_to_ar(pacf)
  fitted_hyper[2] <- rvec::rvec_dbl(matrix(phi[1, ], nrow = 1L))
  fitted_hyper[3] <- rvec::rvec_dbl(matrix(phi[2, ], nrow = 1L))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = c("scale_rw", "coef1", "coef2", "sd_ar"),
                                                .fitted = fitted_hyper),
                                 tibble::tibble(term = "year:reg",
                                                component = rep(c("trend", "error"), each = 10),
                                                level = rep(paste(2001:2005,
                                                                  rep(1:2, each = 5),
                                                                  sep = "."), times = 2),
                                                .fitted = rvec::rnorm_rvec(n = 20, n_draw = 10)))
  set.seed(1)
  ans <- forecast_rw2_ar(prior = prior,
                         dimnames_term = dimnames_term,
                         var_time = var_time,
                         var_age = var_age,
                         components = components,
                         labels_forecast = labels_forecast)
  set.seed(1)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  matrix_est <- make_matrix_along_by_effect(prior = prior,
                                            dimnames_term = dimnames_term,
                                            var_time = var_time,
                                            var_age = var_age)
  matrix_forecast <- make_matrix_along_by_effect(prior = prior,
                                                 dimnames_term = dimnames_forecast,
                                                 var_time = var_time,
                                                 var_age = var_age)
  term <- "year:reg"
  rw2_est <- get_from_comp_trend(components = components, term = term)
  ar_est <- get_from_comp_error(components = components, term = term)
  sd_rw <- get_from_comp_sd_rw(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd_ar <- get_from_comp_sd_ar(components = components, term = term)
  rw <- forecast_rw2_con_by(prior = prior,
                            rw2_est = rw2_est,
                            sd = sd_rw,
                            matrix_along_by_est = matrix_est,
                            matrix_along_by_forecast = matrix_forecast,
                            dimnames_term = dimnames_forecast,
                            var_time = var_time,
                            var_age = var_age,
                            df = 3)
  ar <- forecast_ar_con_by(prior = prior,
                           ar_est = ar_est,
                           coef = coef,
                           sd = sd_ar,
                           matrix_along_by_est = matrix_est,
                           matrix_along_by_forecast = matrix_forecast,
                           dimnames_term = dimnames_forecast,
                           var_time = var_time,
                           var_age = var_age)
  expect_equal(ans[[".fitted"]], vctrs::vec_c(rw + ar, rw, ar))
})



## 'forecast_rw2_svd' ----------------------------------------------------------

test_that("'forecast_rw2_svd' works", {
  set.seed(0)
  prior <- SVD_RW2(HMD, n_comp = 3)
  dimnames_term <- list(year = letters[1:5],
                        age = poputils::age_labels(type = "lt", max = 60))
  var_time <- "year"
  var_age <- "age"
  var_sexgender <- "sex"
  labels_forecast <- letters[6:11]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  components <- vctrs::vec_rbind(tibble::tibble(term = "year:age",
                                                component = "hyper",
                                                level = "sd",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year:age",
                                                component = "svd",
                                                level = paste(paste0("comp", 1:3),
                                                              rep(letters[1:5], each = 3),
                                                              sep = "."),
                                                .fitted = rvec::rnorm_rvec(n = 15, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_rw2_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast = labels_forecast)
  ans_expected <- rvec::rnorm_rvec(n = 18, n_draw = 10)
  sd <- components[[".fitted"]][components[["level"]] == "sd"]
  set.seed(1)
  for (i in 1:3) {
    ans_expected[i] <- rvec::rnorm_rvec(n = 1,
                                        mean = 2 * components[[".fitted"]][13 + i] -
                                          components[[".fitted"]][10 + i],
                                        sd = sd)
    ans_expected[i + 3] <- rvec::rnorm_rvec(n = 1,
                                            mean = 2 * ans_expected[i] -
                                              components[[".fitted"]][13 + i],
                                            sd = sd)
    for (j in 2:5)
      ans_expected[i + j * 3] <- rvec::rnorm_rvec(n = 1,
                                                  mean = 2 * ans_expected[i + (j-1) * 3] -
                                                 ans_expected[i + (j-2) * 3],
                                                  sd = sd)
  }
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_seasfix' ---------------------------------------------------------

test_that("'forecast_seasfix' works", {
  set.seed(0)
  seas_est <- rvec::rnorm_rvec(n = 4, n_draw = 10)
  seas_est <- seas_est[c(1,2,1,2,1, 3,4,3,4,3)]
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_seasfix(n = 2L,
                                   seas_est,
                                   matrix_along_by_est = matrix_along_by_est,
                                   matrix_along_by_forecast = matrix_along_by_forecast)
  ans_expected <- rep(seas_est[1], 12)
  ans_expected[c(1, 3, 5)] <- seas_est[2]
  ans_expected[c(2, 4, 6)] <- seas_est[1]
  ans_expected[c(7, 9, 11)] <- seas_est[7]
  ans_expected[c(8, 10, 12)] <- seas_est[6]
  expect_equal(ans_obtained, ans_expected)
})


## 'forecast_seasvary' --------------------------------------------------------

test_that("'forecast_seasvary' works", {
  set.seed(0)
  seas_est <- rvec::rnorm_rvec(n = 10, n_draw = 10)
  sd <- rvec::runif_rvec(n = 1, n_draw = 10)
  matrix_along_by_est <- matrix(0:9, nr = 5)
  matrix_along_by_forecast <- matrix(0:11, nr = 6)
  set.seed(1)
  ans_obtained <- forecast_seasvary(n = 2L,
                                    seas_est = seas_est,
                                    sd = sd,
                                    matrix_along_by_est = matrix_along_by_est,
                                    matrix_along_by_forecast = matrix_along_by_forecast)
  ## estimation periods 1-5, forecast periods 6-11; with 2 seasons,
  ## periods 6, 8, 10 are the last season of their year
  ans_expected <- rvec::rnorm_rvec(n = 12, n_draw = 10)
  set.seed(1)
  ans_expected[1] <- -seas_est[5]
  ans_expected[2] <- rvec::rnorm_rvec(n = 1, mean = seas_est[5], sd = sd)
  ans_expected[3] <- -ans_expected[2]
  ans_expected[4] <- rvec::rnorm_rvec(n = 1, mean = ans_expected[2], sd = sd)
  ans_expected[5] <- -ans_expected[4]
  ans_expected[6] <- rvec::rnorm_rvec(n = 1, mean = ans_expected[4], sd = sd)
  ans_expected[7] <- -seas_est[10]
  ans_expected[8] <- rvec::rnorm_rvec(n = 1, mean = seas_est[10], sd = sd)
  ans_expected[9] <- -ans_expected[8]
  ans_expected[10] <- rvec::rnorm_rvec(n = 1, mean = ans_expected[8], sd = sd)
  ans_expected[11] <- -ans_expected[10]
  ans_expected[12] <- rvec::rnorm_rvec(n = 1, mean = ans_expected[10], sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_seasvary' gives years that sum to zero", {
  set.seed(0)
  n_seas <- 4L
  seas_est <- rvec::rnorm_rvec(n = 6, n_draw = 5)
  sd <- rvec::runif_rvec(n = 1, n_draw = 5)
  matrix_along_by_est <- matrix(0:5, nr = 6)
  matrix_along_by_forecast <- matrix(0:9, nr = 10)
  ans <- forecast_seasvary(n_seas = n_seas,
                           seas_est = seas_est,
                           sd = sd,
                           matrix_along_by_est = matrix_along_by_est,
                           matrix_along_by_forecast = matrix_along_by_forecast)
  ## estimation periods 1-6, forecast periods 7-16: years 2, 3, 4
  ## are periods 5-8, 9-12, 13-16
  all <- c(seas_est, ans)
  for (year in 2:4) {
    i <- seq.int(to = 4 * year, length.out = 4)
    expect_equal(as.matrix(sum(all[i])), matrix(0, nrow = 1, ncol = 5),
                 ignore_attr = TRUE)
  }
})


## 'forecast_term_drw' --------------------------------------------------------

test_that("'forecast_term_drw' works n_by = 1", {
  set.seed(0)
  prior <- DRW()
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
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term_drw(prior = prior,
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
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = coef * components[[".fitted"]][7],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = coef * ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term_dpm' works with n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- DRW()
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
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term_drw(prior = prior,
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
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = coef * components[[".fitted"]][1 + 5],
                                              sd = sd)
  for (i in 2:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = coef * ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = coef * components[[".fitted"]][1 + 10],
                                              sd = sd)
  for (i in 8:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = coef * ans_expected[[".fitted"]][i-1],
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term_drw' works with n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- DRW(con = 'by')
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
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term_drw(prior = prior,
                           dimnames_term = dimnames_term,
                           var_time = var_time,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           components = components,
                           labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][6], -ans[[".fitted"]][12])
})


## 'forecast_term_drw2' --------------------------------------------------------

test_that("'forecast_term_drw2' works n_by = 1", {
  set.seed(0)
  prior <- DRW2()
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
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)),
                                 tibble::tibble(term = "year",
                                                component = "effect",
                                                level = as.character(2001:2005),
                                                .fitted = rvec::rnorm_rvec(n = 5, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term_drw2(prior = prior,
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
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][7] +
                                                coef * (components[[".fitted"]][7] - components[[".fitted"]][6]),
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = ans_expected[[".fitted"]][1] +
                                                coef * (ans_expected[[".fitted"]][1] - components[[".fitted"]][7]),
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1] +
                                                  coef * (ans_expected[[".fitted"]][i-1] - ans_expected[[".fitted"]][i-2]),
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term_dpm' works with n_by = 2, con is 'none'", {
  set.seed(0)
  prior <- DRW2()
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
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)))
  set.seed(1)
  ans_obtained <- forecast_term_drw2(prior = prior,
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
  coef <- components[[".fitted"]][components[["level"]] == "coef"]
  set.seed(1)
  ans_expected[[".fitted"]][1] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 5] +
                                                coef * (components[[".fitted"]][1 + 5] - components[[".fitted"]][1 + 4]),
                                              sd = sd)
  ans_expected[[".fitted"]][2] <- rvec::rnorm_rvec(n = 1,
                                              mean = ans_expected[[".fitted"]][1] +
                                                coef * (ans_expected[[".fitted"]][1] - components[[".fitted"]][1 + 5]),
                                              sd = sd)
  for (i in 3:6)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1] +
                                                  coef * (ans_expected[[".fitted"]][i-1] - ans_expected[[".fitted"]][i-2]),
                                                sd = sd)
  ans_expected[[".fitted"]][7] <- rvec::rnorm_rvec(n = 1,
                                              mean = components[[".fitted"]][1 + 10] +
                                                coef * (components[[".fitted"]][1 + 10] - components[[".fitted"]][1 + 9]),
                                              sd = sd)
  ans_expected[[".fitted"]][8] <- rvec::rnorm_rvec(n = 1,
                                              mean = ans_expected[[".fitted"]][7] +
                                                coef * (ans_expected[[".fitted"]][7] - components[[".fitted"]][1 + 10]),
                                              sd = sd)
  for (i in 9:12)
    ans_expected[[".fitted"]][i] <- rvec::rnorm_rvec(n = 1,
                                                mean = ans_expected[[".fitted"]][i-1] +
                                                  coef * (ans_expected[[".fitted"]][i-1] - ans_expected[[".fitted"]][i-2]),
                                                sd = sd)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'forecast_term_drw2' works with n_by = 2, con is 'by'", {
  set.seed(0)
  prior <- DRW2(con = 'by')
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
                                                .fitted = rvec::rnorm_rvec(n = 10, n_draw = 10)),
                                 tibble::tibble(term = "year:reg",
                                                component = "hyper",
                                                level = "coef",
                                                .fitted = rvec::runif_rvec(n = 1, n_draw = 10)))
  set.seed(1)
  ans <- forecast_term_drw2(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age,
                            var_sexgender = var_sexgender,
                            components = components,
                            labels_forecast = labels_forecast)
  expect_equal(ans[[".fitted"]][6], -ans[[".fitted"]][12])
})


## 'warn_forecast_labels_not_next' --------------------------------------------

test_that("'warn_forecast_labels_not_next' is silent when labels follow the data", {
  expect_no_warning(warn_forecast_labels_not_next(labels = 2011:2013,
                                                  time_est = rep(2001:2010, 2),
                                                  var_time = "time",
                                                  nm_arg = "labels"))
  expect_no_warning(warn_forecast_labels_not_next(labels = c(2012, 2014),
                                                  time_est = seq(2000, 2010, by = 2),
                                                  var_time = "time",
                                                  nm_arg = "labels"))
})

test_that("'warn_forecast_labels_not_next' warns when numeric labels are out of order, have gaps, or start late", {
  time_est <- 2001:2010
  for (labels in list(c(2012, 2011), c(2011, 2015), 2020)) {
    expect_warning(warn_forecast_labels_not_next(labels = labels,
                                                 time_est = time_est,
                                                 var_time = "time",
                                                 nm_arg = "labels"),
                   "`labels` are not the periods that follow the data\\.")
  }
  expect_warning(warn_forecast_labels_not_next(labels = c(2012, 2011),
                                               time_est = time_est,
                                               var_time = "time",
                                               nm_arg = "newdata"),
                 "Times in `newdata` are not the periods that follow the data\\.")
})

test_that("'warn_forecast_labels_not_next' is silent when the step cannot be worked out", {
  expect_no_warning(warn_forecast_labels_not_next(labels = 2020,
                                                  time_est = c(2001, 2002, 2004),
                                                  var_time = "time",
                                                  nm_arg = "labels"))
  expect_no_warning(warn_forecast_labels_not_next(labels = 2020,
                                                  time_est = c(2001, 2001),
                                                  var_time = "time",
                                                  nm_arg = "labels"))
  expect_no_warning(warn_forecast_labels_not_next(labels = c("b", "a"),
                                                  time_est = c("x", "y"),
                                                  var_time = "time",
                                                  nm_arg = "labels"))
})

test_that("'warn_forecast_labels_not_next' warns when date labels are not increasing", {
  time_est <- as.Date(c("2001-01-01", "2002-01-01"))
  expect_no_warning(warn_forecast_labels_not_next(labels = as.Date(c("2003-01-01", "2004-01-01")),
                                                  time_est = time_est,
                                                  var_time = "time",
                                                  nm_arg = "labels"))
  expect_warning(warn_forecast_labels_not_next(labels = as.Date(c("2004-01-01", "2003-01-01")),
                                               time_est = time_est,
                                               var_time = "time",
                                               nm_arg = "labels"),
                 "`labels` are not in increasing order\\.")
})

test_that("'forecast' warns when labels are not the periods that follow the data", {
  set.seed(0)
  data <- expand.grid(age = 0:2, time = 2001:2005)
  data[["popn"]] <- 100
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  mod <- mod_pois(deaths ~ age + time, data = data, exposure = popn) |>
    set_n_draw(n_draw = 10) |>
    fit()
  expect_warning(forecast(mod, labels = c(2007, 2006), quiet = TRUE),
                 "`labels` are not the periods that follow the data\\.")
  expect_no_warning(forecast(mod, labels = 2006:2007, quiet = TRUE))
})


## 'make_data_forecast_labels' ------------------------------------------------

test_that("'make_data_forecast_labels' works - no covariates", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = 2006:2008)
  expect_identical(names(ans), names(data))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[["exposure"]])))
  expect_true(all(is.na(ans[["unused"]])))
  expect_setequal(ans[["age"]], data[["age"]])
  expect_setequal(ans[["sex"]], data[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  cells <- unique(data[c("age", "sex")])
  expect_equal(nrow(ans), nrow(cells) * 3L)
  expect_false(anyDuplicated(ans[c("age", "sex", "time")]) > 0L)
  for (year in 2006:2008)
    expect_equal(ans[ans[["time"]] == year, c("age", "sex")],
                 tibble::as_tibble(cells))

  expect_true(is.integer(ans[["time"]]))
})

test_that("'make_data_forecast_labels' works - original timevar is factor", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["time"]] <- factor(data[["time"]])
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = 2006:2008)
  expect_identical(names(ans), names(data))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[["exposure"]])))
  expect_true(all(is.na(ans[["unused"]])))
  expect_setequal(ans[["age"]], data[["age"]])
  expect_setequal(ans[["sex"]], data[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_true(is.factor(ans[["time"]]))
})

test_that("'make_data_forecast_labels' works - original timevar is integer, labels is character", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = as.character(2006:2008))
  expect_identical(names(ans), names(data))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[["exposure"]])))
  expect_true(all(is.na(ans[["unused"]])))
  expect_setequal(ans[["age"]], data[["age"]])
  expect_setequal(ans[["sex"]], data[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_true(is.integer(ans[["time"]]))
})

test_that("'make_data_forecast_labels' works - original timevar is character, labels is integer", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["time"]] <- as.character(data[["time"]])
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = 2006:2008)
  expect_identical(names(ans), names(data))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[["exposure"]])))
  expect_true(all(is.na(ans[["unused"]])))
  expect_setequal(ans[["age"]], data[["age"]])
  expect_setequal(ans[["sex"]], data[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_true(is.character(ans[["time"]]))
})

test_that("'make_data_forecast_labels' works - original timevar is integer, labels is non-numeric character", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = c("2006a", "2006b"))
  expect_true(is.character(ans[["time"]]))
  expect_setequal(ans[["time"]], c("2006a", "2006b"))
  expect_true(all(is.na(ans[["deaths"]])))
})

test_that("'make_data_forecast_labels' works - with covariates", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- data[["age"]] + 1
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure) |>
    set_covariates(~income)
  ans <- make_data_forecast_labels(mod = mod,
                                   labels_forecast = 2006:2008)
  expect_identical(names(ans), names(data))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[["exposure"]])))
  expect_true(all(is.na(ans[["unused"]])))
  expect_setequal(ans[["age"]], data[["age"]])
  expect_setequal(ans[["sex"]], data[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_setequal(ans[["income"]], ans[["age"]] + 1)
})

test_that("'make_data_forecast_labels' throws error when only variable is time", {
  set.seed(0)
  data <- data.frame(time = 2000:2005)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- data[["time"]] + 1
  formula <- deaths ~ time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure) |>
    set_covariates(~income)
  expect_error(make_data_forecast_labels(mod = mod,
                                         labels_forecast = 2006:2008),
               "Unable to derive covariate values for forecasted periods.")
})

test_that("'make_data_forecast_labels' throws error when label overlaps", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["time"]] <- as.character(data[["time"]])
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  expect_error(
    make_data_forecast_labels(mod = mod,
                              labels_forecast = as.character(2005:2008)),
    "`labels` has value already present in `time`."
  )
})


## 'make_data_forecast_labels_covariates' -------------------------------------

test_that("'make_data_forecast_labels_covariates' works - numeric covariate", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- 3 * data[["age"]]
  data_forecast <- expand.grid(age = 0:9, time = 2006:2007, sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  data_forecast[["unused"]] <- NA_real_
  data_forecast[["income"]] <- NA_real_
  mod <- mod_pois(deaths ~ age * sex + sex * time,
                  data = data,
                  exposure = exposure) |>
    set_covariates(~income)
  ans_obtained <- make_data_forecast_labels_covariates(mod = mod,
                                                       data_forecast = data_forecast)
  ans_expected <- data_forecast
  ans_expected[["income"]] <- ans_expected[["age"]] * 3
  ans_expected <- tibble::tibble(ans_expected)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_data_forecast_labels_covariates' works with numeric and categorical covariates", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["reg"]] <- ifelse(data[["age"]] %in% 0:4, "a", "b")
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- 3 * data[["age"]]
  data_forecast <- expand.grid(age = 0:9, time = 2006:2007, sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  data_forecast[["region"]] <- NA_character_
  data_forecast[["unused"]] <- NA_real_
  data_forecast[["income"]] <- NA_real_
  mod <- mod_pois(deaths ~ age * sex + sex * time,
                  data = data,
                  exposure = exposure) |>
    set_covariates(~income + reg)
  ans_obtained <- make_data_forecast_labels_covariates(mod = mod,
                                                       data_forecast = data_forecast)
  ans_expected <- data_forecast
  ans_expected[["income"]] <- ans_expected[["age"]] * 3
  ans_expected[["reg"]] <- ifelse(ans_expected[["age"]] %in% 0:4, "a", "b")
  ans_expected <- tibble::tibble(ans_expected)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_data_forecast_labels_covariates' throws appropriate error when cannot infer future values", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data <- merge(data,
                expand.grid(age = 0:9, sex = c("F", "M"), reg = letters[1:4]),
                by = c("age", "sex"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- 3 * data[["age"]]
  data_forecast <- expand.grid(age = 0:9, time = 2006:2007, sex = c("F", "M"),
                               KEEP.OUT.ATTRS = FALSE)
  data_forecast[["region"]] <- NA_character_
  data_forecast[["unused"]] <- NA_real_
  data_forecast[["income"]] <- NA_real_
  mod <- mod_pois(deaths ~ age * sex + sex * time,
                  data = data,
                  exposure = exposure) |>
    set_covariates(~income + reg)
  expect_error(make_data_forecast_labels_covariates(mod = mod,
                                                    data_forecast = data_forecast),
               "Unable to derive covariate values for forecasted periods.")
})


## 'make_data_forecast_newdata' -----------------------------------------------

test_that("'make_data_forecast_newdata' works", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = 2006:2008)
  ans_obtained <- make_data_forecast_newdata(mod = mod, newdata = newdata)
  expect_identical(ans_obtained, newdata)
})

test_that("'make_data_forecast_newdata' works with covariates", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  data[["income"]] <- data[["age"]]  + 1
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  mod <- set_covariates(mod, ~ income)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = 2006:2008)
  ans_obtained <- make_data_forecast_newdata(mod = mod, newdata = newdata)
  expect_identical(ans_obtained, newdata)
})

test_that("'make_data_forecast_newdata' raises correct error with variables missing", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = 2006:2008)
  newdata <- newdata[-1]
  expect_error(make_data_forecast_newdata(mod = mod, newdata = newdata),
               "Variable in model but not in `newdata`: \"age\".")
  newdata <- newdata[-1]
  expect_error(make_data_forecast_newdata(mod = mod, newdata = newdata),
               "Variables in model but not in `newdata`: \"age\" and \"time\".")
})

test_that("'make_data_forecast_newdata' raises correct error with values missing", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = 2006:2008)
  newdata <- rbind(newdata, data.frame(age = 0, time = 2006, sex = "D", deaths = NA, exposure = NA))
  expect_error(make_data_forecast_newdata(mod = mod, newdata = newdata),
               "`newdata` contains value not found in `data`.")
})

test_that("'make_data_forecast_newdata' raises correct error when periods overlap - time is integer", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = 2006:2008)
  newdata[["time"]] <- newdata[["time"]] - 1L
  expect_error(make_data_forecast_newdata(mod = mod, newdata = newdata),
               "Times in `newdata` and `data` overlap.")
})

test_that("'make_data_forecast_newdata' raises correct error when periods overlap - time is date", {
  set.seed(0)
  data <- expand.grid(age = 0:9,
                      time = as.Date(paste0(2000:2005,"-01-01")),
                      sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  data[["unused"]] <- 33
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  newdata <- make_data_forecast_labels(mod = mod,
                                       labels_forecast = as.Date(paste0(2006:2008, "-01-01")))
  newdata[["time"]] <- newdata[["time"]] - 365
  expect_error(make_data_forecast_newdata(mod = mod, newdata = newdata),
               "Times in `newdata` and `data` overlap.")
})


## 'make_dimnames_terms_forecast' ---------------------------------------------

test_that("'make_dimnames_terms_forecast' works - time_only is FALSE", {
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  labels_forecast <- as.character(2006:2007)
  ans_obtained <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                               var_time = mod[["var_time"]],
                                               labels_forecast = labels_forecast,
                                               time_only = FALSE)
  ans_expected <- mod[["dimnames_terms"]]
  ans_expected[["time"]][["time"]] <- labels_forecast
  ans_expected[["sex:time"]][["time"]] <- labels_forecast
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_dimnames_terms_forecast' works - time_only is TRUE", {
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  labels_forecast <- as.character(2006:2007)
  ans_obtained <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                               var_time = mod[["var_time"]],
                                               labels_forecast = labels_forecast,
                                               time_only = TRUE)
  ans_expected <- mod[["dimnames_terms"]][c("time", "sex:time")]
  ans_expected[["time"]][["time"]] <- labels_forecast
  ans_expected[["sex:time"]][["time"]] <- labels_forecast
  expect_identical(ans_obtained, ans_expected)
})


## 'make_mapping_final_time_effect' -------------------------------------------

test_that("'make_mapping_time_effect' works", {
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans_obtained <- make_mapping_final_time_effect(mod, labels_forecast = 2006:2007)
  ans_expected <- tibble::tibble(level = c(2006:2007, "F.2006", "F.2007", "M.2006", "M.2007"),
                                 level_final = rep(c("2005", "F.2005", "M.2005"), each = 2))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_mapping_final_time_svd' ----------------------------------------------

test_that("'make_mapping_final_time_svd' works", {
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 2000:2005,
                      sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + age * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure) |>
                  set_prior(age:sex ~ SVD(HMD)) |>
                  set_prior(age:time ~ SVD_RW(HMD, n_comp = 3))
  ans_obtained <- make_mapping_final_time_svd(mod, labels_forecast = 2006:2007)
  ans_expected <- tibble::tibble(level = paste(rep(paste0("comp", 1:3), each = 2),
                                               2006:2007,
                                               sep = "."),
                                 level_final = rep(paste0("comp", 1:3, ".2005"), each = 2))
  expect_identical(ans_obtained, ans_expected)
})
                  

## 'make_term_level_final_time_effect' ----------------------------------------

test_that("'make_term_level_final_time' works", {
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  ans_obtained <- make_term_level_final_time_effect(mod)
  ans_expected <- tibble::tibble(term = c("time", "sex:time", "sex:time"),
                                 level = c("2005", "F.2005", "M.2005"))
  expect_identical(ans_obtained, ans_expected)
})


## 'make_term_level_final_time_svd' -------------------------------------------

test_that("'make_term_level_final_time_svd' works", {
  data <- expand.grid(age = poputils::age_labels(type = "lt", max = 60),
                      time = 2000:2005,
                      sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- 100
  formula <- deaths ~ age * sex + age * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure) |>
                  set_prior(age:sex ~ SVD(HMD)) |>
                  set_prior(age:time ~ SVD_RW(HMD, n_comp = 3))
  ans_obtained <- make_term_level_final_time_svd(mod)
  ans_expected <- tibble::tibble(term = "age:time",
                                 level = paste0(paste0("comp", 1:3),  ".2005"))
  expect_identical(ans_obtained, ans_expected)
})





## 'check_newdata_covariate_categories' ---------------------------------------

test_that("'check_newdata_covariate_categories' accepts numeric values, NAs, and known categories", {
  expect_true(check_newdata_covariate_categories(var_data = c(1, 2),
                                                 var_newdata = c(3, NA),
                                                 nm = "x"))
  expect_true(check_newdata_covariate_categories(var_data = c("a", "b"),
                                                 var_newdata = c("b", NA),
                                                 nm = "x"))
  expect_true(check_newdata_covariate_categories(var_data = factor(c("a", "b")),
                                                 var_newdata = c("a", "a"),
                                                 nm = "x"))
})

test_that("'check_newdata_covariate_categories' rejects new categories", {
  expect_error(check_newdata_covariate_categories(var_data = c("a", "b"),
                                                  var_newdata = c("a", "z"),
                                                  nm = "x"),
               "Covariate `x` in `newdata` has a category not found in `data`.")
})

test_that("'forecast' works with new values for numeric covariates, and NA covariates", {
  set.seed(1)
  data <- expand.grid(age = c("0-19", "20-39", "40-59", "60+"),
                      sex = c("F", "M"),
                      time = 2001:2006,
                      stringsAsFactors = FALSE)
  data[["popn"]] <- 1000
  data[["income"]] <- round(rnorm(nrow(data)), 2)
  data[["grp"]] <- sample(c("a", "b"), nrow(data), replace = TRUE)
  data[["deaths"]] <- rpois(nrow(data), 50)
  mod <- mod_pois(deaths ~ age + sex + time, data = data, exposure = popn)
  mod <- set_covariates(mod, ~ income + grp)
  mod <- set_n_draw(mod, n_draw = 10)
  mod <- fit(mod)
  newdata <- expand.grid(age = c("0-19", "20-39", "40-59", "60+"),
                         sex = c("F", "M"),
                         time = 2007:2008,
                         stringsAsFactors = FALSE)
  newdata[["popn"]] <- 1000
  newdata[["income"]] <- seq(-1, 1, length.out = nrow(newdata))
  newdata[["grp"]] <- "a"
  newdata[["income"]][3] <- NA
  newdata[["grp"]][5] <- NA
  ans <- forecast(mod, newdata = newdata, quiet = TRUE)
  expect_identical(nrow(ans), nrow(newdata))
  expect_identical(which(rvec::draws_any(is.na(ans[[".fitted"]]))), c(3L, 5L))
  newdata[["grp"]][1] <- "z"
  expect_error(forecast(mod, newdata = newdata, quiet = TRUE),
               "has a category not found")
})
