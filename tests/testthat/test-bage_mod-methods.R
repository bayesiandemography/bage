## 'augment' ---------------------------------------------------------------

test_that("'augment' works with Poisson, disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".observed", ".fitted", ".expected")))
})

test_that("'augment' works with Poisson, disp, count has NAs", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["deaths"]][1] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".deaths", ".observed", ".fitted", ".expected")))
})


test_that("'augment' works with Poisson, disp, count has NAs", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["deaths"]][1] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".deaths", ".observed", ".fitted", ".expected")))
})

test_that("'augment' works with Binomial, disp, count has NAs", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  data[["deaths"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  mod_fitted <- fit(mod)
  ans <- augment(mod_fitted, quiet = TRUE)
  expect_true(is.data.frame(ans))
  expect_identical(names(ans),
                   c(names(data), c(".deaths", ".observed", ".fitted", ".expected")))
})

test_that("'augment' works with Poisson, disp, count has NAs, no exposure", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["deaths"]][1] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = NULL)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".deaths", ".fitted", ".expected")))
})

test_that("'augment' works with Poisson, disp - has data, rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans_obtained <- augment(mod_fitted, rows = 1:3, quiet = TRUE)
    ans_expected <- augment(mod_fitted, quiet = TRUE)[1:3,]
    for (nm in c(".fitted", ".expected")) {
      ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
      ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
    }
    expect_equal(ans_obtained, ans_expected, tolerance = 0.05)
    set.seed(1)
    ans_obtained <- augment(mod_fitted, rows = age == 5, quiet = TRUE)
    set.seed(1)
    ans_expected <- augment(mod_fitted, rows = data[["age"]] == 5, quiet = TRUE)
    expect_identical(ans_obtained, ans_expected)
})

test_that("'augment' calculates fitted in cells with missing outcome or offset -  Poisson", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2010, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["popn"]][1] <- NA
    data[["deaths"]][2] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    suppressWarnings(ans_unfit <- augment(mod, quiet = TRUE)) ## high value for lambda
    mod_fitted <- fit(mod)
    ans_fit <- augment(mod_fitted, quiet = TRUE)
    expect_false(any(rvec::draws_any(is.na(ans_fit[[".fitted"]]))))
    expect_true(".deaths" %in% names(ans_fit))
    expect_true(all(rvec::draws_all(ans_fit[[".deaths"]][-2] == ans_fit[["deaths"]][-2])))
    expect_equal(rvec::draws_mean(ans_fit[[".deaths"]][2]),
                 rvec::draws_mean(ans_fit[[".fitted"]][2] * ans_fit[["popn"]][2]),
                 tolerance = 0.02)
    expect_false(".deaths" %in% names(ans_unfit))
})

test_that("'augment' works with Poisson, disp - no data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    aug_notfitted <- suppressWarnings(augment(mod, quiet = TRUE)) ## high values for lambda
    mod_fitted <- fit(mod)
    aug_fitted <- augment(mod_fitted, quiet = TRUE)
    expect_identical(names(aug_fitted), names(aug_notfitted))
})

test_that("'augment' works with binomial, no disp - has data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.5)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_disp(mod, mean = 0)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".observed", ".fitted")))
})

test_that("'augment' works with normal - with data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]][1] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data)
    mod_fitted <- fit(mod)
    ans <- augment(mod_fitted, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), ".deaths", ".fitted"))
})

test_that("'augment' works with normal - no data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
    formula <- deaths ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data)
    ans <- augment(mod, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), ".fitted"))
})

test_that("'augment' gives same answer when run twice - with data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.5)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans1 <- augment(mod_fitted, quiet = TRUE)
    ans2 <- augment(mod_fitted, quiet = TRUE)
    expect_identical(ans1, ans2)
})

test_that("'augment' gives same answer when run twice - no data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.5)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    ans1 <- suppressWarnings(augment(mod, quiet = TRUE)) ## high values for lambda
    ans2 <- suppressWarnings(augment(mod, quiet = TRUE)) ## high values for lambda
    expect_identical(ans1, ans2)
})

test_that("'augment' gives message when used unfitted and quiet is FALSE", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_prior(age ~ NFix(sd = 0.1)) |>
    set_prior(time ~ NFix(sd = 0.1)) |>
    set_prior(sex ~ NFix(sd = 0.1))
  suppressMessages(
    expect_message(augment(mod),
                   "Model not fitted, so drawing values straight from prior distribution.")
    )
})


## 'can_aggregate' ------------------------------------------------------------

test_that("'can_aggregate' works with bage_mod_pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_false(can_aggregate(mod))
  mod_tiny <- set_disp(mod, mean = 1e-8)
  expect_true(can_aggregate(mod_tiny))
  mod <- mod |>
    set_disp(mean = 0)
  expect_true(can_aggregate(mod))
  mod <- mod |>
    set_datamod_noise(sd = 1)
  expect_false(can_aggregate(mod))
  data[["deaths"]] <- 3L
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_confidential_rr3()
  expect_false(can_aggregate(mod))
})

test_that("'can_aggregate' works with bage_mod_binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.02)
  formula <- deaths ~ age + time + sex
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  expect_false(can_aggregate(mod))
  mod_tiny <- set_disp(mod, mean = 1e-8)
  expect_true(can_aggregate(mod_tiny))
  mod <- mod |>
    set_disp(mean = 0)
  expect_true(can_aggregate(mod))
  prob <- data.frame(mean = 0.9, disp = 0.2)
  mod <- set_datamod_undercount(mod, prob = prob)
  expect_false(can_aggregate(mod))
  data[["deaths"]] <- 3L
  data[["popn"]] <- pmax(data[["popn"]], 3L)
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn) |>
    set_disp(mean = 0) |>
    set_confidential_rr3()
  expect_false(can_aggregate(mod))
})

test_that("'can_aggregate' works with bage_mod_norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data), sd = 10)
  formula <- income ~ age + time + sex
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  expect_false(can_aggregate(mod))
})


## 'components' ---------------------------------------------------------------

test_that("'components' works with no disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_disp(mod, mean = 0)
    mod_fitted <- fit(mod)
    ans <- components(mod_fitted)
    expect_true(is.data.frame(ans))
    expect_identical(unique(ans[["component"]]), c("effect", "hyper"))
})

test_that("'components' works with no data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    comp_nodata <- components(mod, quiet = TRUE)
    mod_data <- fit(mod)
    comp_data <- components(mod_data)
    comp_merge <- merge(comp_nodata, comp_data, by = c("term", "component", "level"))
    expect_identical(nrow(comp_merge), nrow(comp_data))
})

test_that("'components' gives same answer when run twice - with data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_disp(mod, mean = 0)
    mod_fitted <- fit(mod)
    ans1 <- components(mod_fitted, quiet = TRUE)
    ans2 <- components(mod_fitted, quiet = TRUE)
    expect_identical(ans1, ans2)
})

test_that("'components' gives same answer when run twice - no data", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    ans1 <- components(mod, quiet = TRUE)
    ans2 <- components(mod, quiet = TRUE)
    expect_identical(ans1, ans2)
})

test_that("'components' gives message when used unfitted and quiet is FALSE", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    expect_message(components(mod),
                   "Model not fitted, so values drawn straight from prior distribution.")
})

test_that("'disp' estimates not affected by weights in normal model", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["income"]] <- rnorm(n = nrow(data), mean = 10, sd = 3)
    data[["wt1"]] <- runif(n = nrow(data), max = 5)
    data[["wt2"]] <- 20 * data[["wt1"]]
    formula <- income ~ age + sex + time
    mod1 <- mod_norm(formula = formula,
                    data = data,
                    weights = wt1)
    mod1_fitted <- fit(mod1)
    comp1 <- components(mod1_fitted, quiet = TRUE)
    disp1 <- comp1[[".fitted"]][comp1[["term"]] == "disp"]
    mod2 <- mod_norm(formula = formula,
                    data = data,
                    weights = wt2)
    mod2_fitted <- fit(mod2)
    comp2 <- components(mod1_fitted, quiet = TRUE)
    disp2 <- comp2[[".fitted"]][comp1[["term"]] == "disp"]
    expect_equal(rvec::draws_mean(disp1), rvec::draws_mean(disp2))
})

test_that("'components' gives expected message when 'original_scale' is FALSE and model is normal", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["income"]] <- rnorm(n = nrow(data), mean = 10, sd = 3)
    data[["wt"]] <- runif(n = nrow(data), max = 5)
    formula <- income ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = wt) |>
      fit()
    expect_message(components(mod),
                   "Values for `.fitted`")
})


## 'computations' -------------------------------------------------------------

test_that("'computations' returns NULL (with warning) if applied to unfitted model", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    expect_message({x <- computations(mod)},
                   "Model not fitted..")
    expect_true(is.null(x))
})

test_that("'computations' returns tibble if applied to fitted model", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      fit()
    expect_true(tibble::is_tibble(computations(mod)))
})


## 'dispersion' ---------------------------------------------------------------

test_that("'dispersion' works with pois", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_n_draw(mod, n_draw = 10000)
    disp <- dispersion(mod)
    expect_true(rvec::is_rvec(disp))
    expect_equal(mean(as.numeric(disp)),
                 mean(abs(rexp(n = 10000))),
                 tolerance = 0.05)
    disp2 <- dispersion(mod)
    expect_identical(disp, disp2)
    mod <- set_disp(mod, mean = 0)
    expect_identical(dispersion(mod), NULL)
    mod <- set_disp(mod, mean = 0.2)
    mod_fitted <- fit(mod)
    disp <- dispersion(mod_fitted)
    expect_identical(length(disp), 1L)
})

test_that("'dispersion' works with binom", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_n_draw(mod, n_draw = 10000)
    disp <- dispersion(mod)
    expect_true(rvec::is_rvec(disp))
    expect_equal(mean(as.numeric(disp)),
                 mean(abs(rexp(n = 10000))),
                 tolerance = 0.05)
    disp2 <- dispersion(mod)
    expect_identical(disp, disp2)
    mod <- set_disp(mod, mean = 0)
    expect_identical(dispersion(mod), NULL)
    mod <- set_disp(mod, mean = 0.2)
    mod_fitted <- fit(mod)
    disp <- dispersion(mod_fitted)
    expect_identical(length(disp), 1L)
})

test_that("'disp' estimates not affected by weights in normal model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data), mean = 10, sd = 3)
  data[["wt1"]] <- runif(n = nrow(data), max = 5)
  data[["wt2"]] <- 20 * data[["wt1"]]
  formula <- income ~ age + sex + time
  mod1 <- mod_norm(formula = formula,
                   data = data,
                   weights = wt1)
  mod1_fitted <- fit(mod1)
  disp1 <- dispersion(mod1_fitted, quiet = TRUE)
  mod2 <- mod_norm(formula = formula,
                   data = data,
                   weights = wt2)
  mod2_fitted <- fit(mod2)
  disp2 <- dispersion(mod2_fitted, quiet = TRUE)
  expect_equal(rvec::draws_mean(disp1), rvec::draws_mean(disp2),
               tolerance = 0.01)
})

test_that("'dispersion' gives expected message when 'original_scale' is FALSE and model is normal", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["income"]] <- rnorm(n = nrow(data), mean = 10, sd = 3)
    data[["wt"]] <- runif(n = nrow(data), max = 5)
    formula <- income ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = wt) |>
      fit()
    expect_message(dispersion(mod),
                   "Values for dispersion")
    expect_silent(dispersion(mod, original_scale = TRUE))
})


## 'draw_vals_augment_fitted' -------------------------------------------------

test_that("'draw_vals_augment_fitted' works with Poisson, rows NULL, has disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_n_draw(n_draw = 5) |>
      fit()
    ans <- draw_vals_augment_fitted(mod, rows = NULL, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".observed", ".fitted", ".expected")))
})

test_that("'draw_vals_augment_fitted' works with Poisson, rows non-NULL, has disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      fit()
    ans_obtained <- draw_vals_augment_fitted(mod, rows = 1:10, quiet = TRUE)
    ans_expected <- draw_vals_augment_fitted(mod, rows = NULL, quiet = TRUE)[1:10,]
    ans_obtained[[".expected"]] <- draws_median(ans_obtained[[".expected"]])
    ans_obtained[[".fitted"]] <- draws_median(ans_obtained[[".fitted"]])
    ans_expected[[".expected"]] <- draws_median(ans_expected[[".expected"]])
    ans_expected[[".fitted"]] <- draws_median(ans_expected[[".fitted"]])
    expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})

test_that("'draw_vals_augment_fitted' works with Poisson, has disp, rr3, rows NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2002, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_confidential_rr3()
    mod_fitted <- fit(mod)
    expect_message(
      ans <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = FALSE),
      "Adding variable `\\.deaths` with true values for `deaths`."
    )
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".deaths",
                                      ".observed",
                                      ".fitted",
                                      ".expected")))
})

test_that("'draw_vals_augment_fitted' works with Poisson, has disp, rr3, rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2002, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 100) * 3
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_confidential_rr3()
    mod_fitted <- fit(mod)
    ans_obtained <- draw_vals_augment_fitted(mod_fitted, rows = 1:5, quiet = TRUE)
    ans_expected <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)[1:5,]
    ans_obtained[[".expected"]] <- draws_median(ans_obtained[[".expected"]])
    ans_obtained[[".fitted"]] <- draws_median(ans_obtained[[".fitted"]])
    ans_expected[[".expected"]] <- draws_median(ans_expected[[".expected"]])
    ans_expected[[".fitted"]] <- draws_median(ans_expected[[".fitted"]])
    expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})

test_that("'draw_vals_augment_fitted' calculates fitted in cells with missing outcome or offset -  Poisson, rows NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["popn"]][1] <- NA
    data[["deaths"]][2] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)
    expect_false(any(rvec::draws_any(is.na(ans[[".fitted"]]))))
})

test_that("'draw_vals_augment_fitted' calculates fitted in cells with missing outcome or offset -  Poisson, rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    data[["popn"]][1] <- NA
    data[["deaths"]][2] <- NA
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod_fitted <- fit(mod)
    ans_obtained <- draw_vals_augment_fitted(mod_fitted, rows = 1:5, quiet = TRUE)
    ans_expected <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)[1:5,]
    ans_obtained[[".expected"]] <- draws_median(ans_obtained[[".expected"]])
    ans_obtained[[".fitted"]] <- draws_median(ans_obtained[[".fitted"]])
    ans_expected[[".expected"]] <- draws_median(ans_expected[[".expected"]])
    ans_expected[[".fitted"]] <- draws_median(ans_expected[[".fitted"]])
    expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})

test_that("'draw_vals_augment_fitted' works with binomial, no disp, rows NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.5)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_disp(mod, mean = 0)
    mod_fitted <- fit(mod)
    ans <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)
    expect_true(is.data.frame(ans))
    expect_identical(names(ans),
                     c(names(data), c(".observed", ".fitted")))
})

test_that("'draw_vals_augment_fitted' works with binomial, no disp, rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.5)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_disp(mod, mean = 0)
    mod_fitted <- fit(mod)
    ans_obtained <- draw_vals_augment_fitted(mod_fitted, rows = 5, quiet = TRUE)
    ans_expected <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)[5,]
    ans_obtained[[".fitted"]] <- draws_median(ans_obtained[[".fitted"]])
    ans_expected[[".fitted"]] <- draws_median(ans_expected[[".fitted"]])
    expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})

test_that("'draw_vals_augment_fitted' works with normal - rows NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]][1] <- NA
    data[["wt"]] <- runif(n = nrow(data), max = 1000)
    formula <- deaths ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = wt)
    mod_fitted <- fit(mod)
    expect_message(
      ans <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = FALSE),
      "Adding variable `.deaths` with true values for `deaths`."
    )
    expect_true(is.data.frame(ans))
    expect_setequal(names(ans),
                    c(names(data), ".deaths", ".fitted"))
    expect_equal(rvec::draws_mean(mean(ans[[".fitted"]])), mean(data[["deaths"]], na.rm = TRUE), tolerance = 0.1)
    expect_equal(rvec::draws_mean(mean(ans[[".deaths"]])), mean(data[["deaths"]], na.rm = TRUE), tolerance = 0.1)
})

test_that("'draw_vals_augment_fitted' works with normal - rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                        KEEP.OUT.ATTRS = FALSE)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]][1] <- NA
    data[["wt"]] <- runif(n = nrow(data), max = 1000)
    formula <- deaths ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = wt)
    mod_fitted <- fit(mod)
    ans_obtained <- draw_vals_augment_fitted(mod_fitted, rows = 3:5, quiet = TRUE)
    ans_expected <- draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = TRUE)[3:5,]
    ans_obtained[[".fitted"]] <- draws_median(ans_obtained[[".fitted"]])
    ans_expected[[".fitted"]] <- draws_median(ans_expected[[".fitted"]])
    expect_equal(ans_obtained, ans_expected, tolerance = 0.01)
})

test_that("'draw_vals_augment_fitted' gives message if imputes exposure", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_exposure(cv = 0.01)
  mod_fitted <- fit(mod)
  expect_message(draw_vals_augment_fitted(mod_fitted, rows = NULL, quiet = FALSE),
                 "Adding variable `.popn` with true values for `popn`.")
})


test_that("'augment' with 'rows' lines up data-model parameters with the selected rows", {
  set.seed(1)
  data <- expand.grid(age = c("0-19", "20-39", "40-59", "60+"),
                      sex = c("F", "M"),
                      time = 2001:2004)
  data[["popn"]] <- 1000
  data[["deaths"]] <- rpois(n = nrow(data), lambda = ifelse(data[["sex"]] == "F", 20, 80))
  data[["y"]] <- rnorm(n = nrow(data), mean = ifelse(data[["sex"]] == "F", 0, 5))
  rows <- which(data[["sex"]] == "M")
  prob <- data.frame(sex = c("F", "M"), mean = c(0.95, 0.5), disp = 0.05)
  cv <- data.frame(sex = c("F", "M"), cv = c(0.01, 0.3))
  sd <- data.frame(sex = c("F", "M"), sd = c(0.01, 2))
  mods <- list(
    undercount = mod_pois(deaths ~ age + sex + time, data = data, exposure = popn) |>
      set_datamod_undercount(prob = prob),
    undercount_binom = mod_binom(deaths ~ age + sex + time, data = data, size = popn) |>
      set_disp(mean = 0) |>
      set_datamod_undercount(prob = prob),
    exposure = mod_pois(deaths ~ age + sex + time, data = data, exposure = popn) |>
      set_disp(mean = 0) |>
      set_datamod_exposure(cv = cv),
    noise = mod_norm(y ~ age + sex + time, data = data, weights = 1) |>
      set_datamod_noise(sd = sd)
  )
  nms_var <- c(undercount = ".deaths", undercount_binom = ".deaths",
               exposure = ".popn", noise = ".y")
  for (nm in names(mods)) {
    mod <- mods[[nm]] |>
      set_n_draw(n_draw = 1000) |>
      fit()
    nm_var <- nms_var[[nm]]
    full <- augment(mod, quiet = TRUE)[rows, ]
    sub <- augment(mod, rows = rows, quiet = TRUE)
    expect_identical(nrow(sub), length(rows))
    med_full <- rvec::draws_median(full[[nm_var]])
    med_sub <- rvec::draws_median(sub[[nm_var]])
    sd_full <- rvec::draws_sd(full[[nm_var]])
    expect_true(all(abs(med_sub - med_full) < 0.2 * sd_full + 0.5),
                label = nm)
    sd_sub <- rvec::draws_sd(sub[[nm_var]])
    expect_true(all(abs(sd_sub / sd_full - 1) < 0.2), label = nm)
  }
})

test_that("'augment' with 'rows' works for an unfitted model with a data model", {
  set.seed(1)
  data <- expand.grid(age = 0:2, sex = c("F", "M"), time = 2001:2003)
  data[["popn"]] <- 1000
  data[["deaths"]] <- 50
  prob <- data.frame(sex = c("F", "M"), mean = c(0.95, 0.5), disp = 0.05)
  mod <- mod_binom(deaths ~ age + sex + time, data = data, size = popn) |>
    set_disp(mean = 0) |>
    set_datamod_undercount(prob = prob) |>
    set_n_draw(n_draw = 20)
  ans <- augment(mod, rows = 1:5, quiet = TRUE)
  expect_identical(nrow(ans), 5L)
  expect_false(anyNA(rvec::draws_median(ans[[".deaths"]])))
})

## 'draw_vals_augment_unfitted' -----------------------------------------------

test_that("'draw_vals_augment_unfitted' works with covariates when every outcome is missing", {
  set.seed(0)
  data <- expand.grid(age = 0:2, time = 2000:2001, sex = c("F", "M"))
  data[["popn"]] <- seq_len(nrow(data))
  data[["deaths"]] <- NA
  data[["income"]] <- rnorm(n = nrow(data))
  data[["is_male"]] <- data[["sex"]] == "M"
  mod <- mod_pois(deaths ~ age:sex + time,
                  data = data,
                  exposure = popn) |>
    set_covariates(~ income + is_male) |>
    set_n_draw(n_draw = 10)
  ans <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  expect_identical(nrow(ans), nrow(data))
  expect_true(all(is.finite(rvec::draws_min(ans[[".fitted"]]))))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, no exposure, rows NULL", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL)
  mod <- set_n_draw(mod, 10)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod, n_sim = 10)
  disp <- components[[".fitted"]][components[["component"]] == "disp"]
  expected <- exp(make_linpred_from_components(mod = mod,
                                               components = components,
                                               data = mod[["data"]],
                                               dimnames_terms = mod[["dimnames_terms"]],
                                               rows = NULL))
  fitted <- draw_fitted(nm_distn = "pois",
                        expected = expected,
                        disp = disp)
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = disp,
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".fitted"]] <- fitted
  ans_expected[[".expected"]] <- expected
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod, quiet = TRUE))), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, no exposure, rows non-NULL", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["population"]] <- rpois(n = nrow(data), lambda = 100) + 10000
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = population) |>
    set_prior(`(Intercept)` ~ Known(2)) |>
    set_prior(age ~ NFix(sd = 0.1)) |>
    set_prior(sex ~ NFix(sd = 0.1)) |>
    set_prior(time ~ NFix(sd = 0.1))
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = 20:24, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod, n_sim = 1000)
  disp <- components[[".fitted"]][components[["component"]] == "disp"]
  expected <- exp(make_linpred_from_components(mod = mod,
                                               components = components,
                                               data = mod[["data"]],
                                               dimnames_terms = mod[["dimnames_terms"]],
                                               rows = NULL))
  fitted <- draw_fitted(nm_distn = "pois",
                        expected = expected,
                        disp = disp)
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = disp,
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".observed"]] <- ans_expected[["deaths"]] / ans_expected[["population"]]
  ans_expected[[".fitted"]] <- fitted
  ans_expected[[".expected"]] <- expected
  ans_expected <- ans_expected[20:24, ]
  for (nm in c("deaths", ".observed", ".fitted", ".expected")) {
    ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
    ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
  }
  expect_equal(ans_obtained, ans_expected, tolerance = 0.05)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - no disp, has exposure, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = NULL,
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".observed"]] <- outcome / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - no disp, has exposure, rows non-NULL", {
  set.seed(0)
  n_sim <- 1000
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  formula <- deaths ~ age
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = 1:10, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = NULL,
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".observed"]] <- outcome / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  ans_expected <- ans_expected[1:10, ]
  for (nm in c("deaths", ".observed", ".fitted")) {
    ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
    ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
  }
  expect_equal(ans_obtained, ans_expected, tolerance = 0.05)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, has exposure, has NA, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = get_disp(mod),
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".observed"]] <- outcome / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, has exposure, has NA, no outcome variable, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE)
  expect_true("deaths" %in% names(ans_obtained))
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = get_disp(mod),
                               offset = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome
  ans_expected[[".observed"]] <- outcome / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, has exposure, has RR3, rows non-NULL", {
  set.seed(0)
  n_sim <- 1000
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_confidential_rr3(mod)
  suppressMessages(
    expect_message(
      ans_obtained <- draw_vals_augment_unfitted(mod, rows = 1:10, quiet = FALSE),
      "Overwriting existing values for `deaths`."
    )
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = 1:10))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = get_disp(mod),
                               offset = mod[["offset"]][1:10])
  outcome_obs <- poputils::rr3(outcome_true)
  ans_expected <- tibble::as_tibble(data)[1:10,]
  ans_expected[[".deaths"]] <- outcome_true
  ans_expected[["deaths"]] <- outcome_obs
  ans_expected <- ans_expected[c("age", "time", "sex", "deaths",
                                 ".deaths", "popn")]
  ans_expected[[".observed"]] <- outcome_obs / data[["popn"]][1:10]
  ans_expected[[".fitted"]] <- fitted
  for (nm in c("deaths", ".deaths", ".observed", ".fitted")) {
    ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
    ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
  }
  expect_equal(ans_obtained, ans_expected, tolerance = 0.05)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, has exposure, has RR3, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- set_disp(mod, mean = 0)
  mod <- set_confidential_rr3(mod)
  suppressMessages(
    expect_message(
      ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE),
      "Overwriting existing values for `deaths`."
    )
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = get_disp(mod),
                               offset = mod[["offset"]])
  outcome_obs <- poputils::rr3(outcome_true)
  ans_expected <- tibble::as_tibble(data)
  ans_expected[[".deaths"]] <- outcome_true
  ans_expected[["deaths"]] <- outcome_obs
  ans_expected <- ans_expected[c("age", "time", "sex", "deaths",
                                 ".deaths", "popn")]
  ans_expected[[".observed"]] <- outcome_obs / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has disp, has exposure, has RR3, rows non-NULL", {
  set.seed(0)
  n_sim <- 1000
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_confidential_rr3(mod)
  suppressMessages(
    expect_message(
      ans_obtained <- draw_vals_augment_unfitted(mod, rows = 11:15, quiet = FALSE),
      "Overwriting existing values for `deaths`."
    )
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = 11:15))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                               fitted = fitted,
                               disp = get_disp(mod),
                               offset = mod[["offset"]][11:15])
  outcome_obs <- poputils::rr3(outcome_true)
  ans_expected <- tibble::as_tibble(data)[11:15,]
  ans_expected[[".deaths"]] <- outcome_true
  ans_expected[["deaths"]] <- outcome_obs
  ans_expected <- ans_expected[c("age", "time", "sex", "deaths",
                                 ".deaths", "popn")]
  ans_expected[[".observed"]] <- outcome_obs / data[["popn"]][11:15]
  ans_expected[[".fitted"]] <- fitted
  for (nm in c("deaths", ".deaths", ".observed", ".fitted")) {
    ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
    ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
  }
  expect_equal(ans_obtained, ans_expected, tolerance = 0.1)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - no disp, has exposure, has datamod_noise, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  mod <- set_datamod_noise(mod, sd = 0.2)
  suppressMessages(
    expect_message(
      ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE),
      "Overwriting existing values for `deaths`."
    )
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                                    fitted = fitted,
                                    disp = get_disp(mod),
                                    offset = mod[["offset"]])
  outcome_obs <- draw_outcome_obs_given_true(datamod = mod[["datamod"]],
                                             components = components,
                                             outcome_true = outcome_true,
                                             offset = mod[["offset"]],
                                             fitted = fitted)
  ans_expected <- tibble::as_tibble(data)
  ans_expected[[".deaths"]] <- outcome_true
  ans_expected[["deaths"]] <- outcome_obs
  ans_expected <- ans_expected[c("age", "time", "sex", "deaths",
                                 ".deaths", "popn")]
  ans_expected[[".observed"]] <- outcome_obs / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - no disp, has exposure, has datamod_noise, no outcome, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  mod <- set_datamod_noise(mod, sd = 0.2)
  suppressMessages(
    ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE)
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                                    fitted = fitted,
                                    disp = get_disp(mod),
                                    offset = mod[["offset"]])
  outcome_obs <- draw_outcome_obs_given_true(datamod = mod[["datamod"]],
                                             components = components,
                                             outcome_true = outcome_true,
                                             offset = mod[["offset"]],
                                             fitted = fitted)
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome_obs
  ans_expected[[".deaths"]] <- outcome_true
  ans_expected[[".observed"]] <- outcome_obs / data[["popn"]]
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_pois' - has datamod_exposure, rows = NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3) * 3
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  data[["popn"]][1] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_disp(mod, mean = 0)
  mod <- set_n_draw(mod, 10)
  mod <- set_datamod_exposure(mod, cv = 0.2)
  suppressMessages(
    expect_message(
      expect_message(
        ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE),
        "Adding variable `.popn` with true values for `popn`."
      ),
      "Overwriting existing values for `deaths`."
    )
  )
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  fitted <- exp(make_linpred_from_components(mod = mod,
                                             components = components,
                                             data = mod[["data"]],
                                             dimnames_term = mod[["dimnames_terms"]],
                                             rows = NULL))
  outcome_true <- draw_outcome_true(nm_distn = "pois",
                                    fitted = fitted,
                                    disp = get_disp(mod),
                                    offset = mod[["offset"]])
  offset_obs <- draw_offset_obs_given_true(datamod = mod[["datamod"]],
                                           components = components,
                                           offset_true = mod[["offset"]])
  ans_expected <- tibble::as_tibble(data)
  ans_expected[["deaths"]] <- outcome_true
  ans_expected[["popn"]] <- offset_obs
  ans_expected[[".popn"]] <- mod[["offset"]]
  ans_expected <- ans_expected[c("age", "time", "sex", "deaths",
                                 "popn", ".popn")]
  ans_expected[[".observed"]] <- outcome_true / offset_obs
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
})

test_that("'draw_vals_augment_unfitted' works with bage_mod_norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data), mean = 100, sd = 5)
  data[["wt"]] <- runif(n = nrow(data), max = 1000)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  expect_message(
    ans <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE),
    "Overwriting existing values for `income`."
  )
  expect_true(is.data.frame(ans))
  expect_identical(names(ans), c(names(data), ".fitted"))
  expect_true(abs(rvec::draws_mean(mean(ans[[".fitted"]])) - 100) < 2)
  expect_true(abs(rvec::draws_mean(mean(ans[[".fitted"]])) - 100) < 2)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_norm', rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["income"]] <- rnorm(n = nrow(data), mean = 200, sd = 30)
  data[["wt"]] <- rpois(n = nrow(data), lambda = 100)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod <- set_n_draw(mod, n_sim)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  disp <- components[[".fitted"]][components[["component"]] == "disp"]
  fitted <- make_linpred_from_components(mod = mod,
                                         components = components,
                                         data = mod[["data"]],
                                         dimnames_term = mod[["dimnames_terms"]],
                                         rows = NULL)
  scale <- make_norm_scale(mod)
  fitted <- fitted * scale[["outcome_sd"]] + scale[["outcome_mean"]]
  disp <- disp * scale[["outcome_sd"]] * sqrt(scale[["offset_mean"]])
  outcome <- draw_outcome_true(nm_distn = "norm",
                               fitted = fitted,
                               disp = disp,
                               offset = data[["wt"]])
  ans_expected <- tibble::as_tibble(mod[["data"]])
  ans_expected[["income"]] <- outcome
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_identical(names(augment(fit(mod), quiet = TRUE)), names(ans_obtained))
  expect_equal(rvec::draws_mean(mean(ans_obtained[[".fitted"]])),
               mean(rvec::draws_mean(ans_obtained[["income"]])), tolerance = 0.1)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_norm', rows non-NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["income"]] <- rnorm(n = nrow(data), mean = 200, sd = 30)
  data[["wt"]] <- rpois(n = nrow(data), lambda = 100)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod <- set_n_draw(mod, n_sim)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = 1:3, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  disp <- components[[".fitted"]][components[["component"]] == "disp"]
  fitted <- make_linpred_from_components(mod = mod,
                                         components = components,
                                         data = mod[["data"]],
                                         dimnames_term = mod[["dimnames_terms"]],
                                         rows = NULL)
  scale <- make_norm_scale(mod)
  fitted <- fitted * scale[["outcome_sd"]] + scale[["outcome_mean"]]
  disp <- disp * scale[["outcome_sd"]] * sqrt(scale[["offset_mean"]])
  outcome <- draw_outcome_true(nm_distn = "norm",
                               fitted = fitted,
                               disp = disp,
                               offset = data[["wt"]])
  ans_expected <- tibble::as_tibble(mod[["data"]])
  ans_expected[["income"]] <- outcome
  ans_expected[[".fitted"]] <- fitted
  ans_expected <- ans_expected[1:3,]
  for (nm in c("income", ".fitted")) {
    ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
    ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
  }
  expect_equal(ans_obtained, ans_expected, tolerance = 0.1)
})

test_that("'draw_vals_augment_unfitted' works with 'bage_mod_norm' - no outcome, rows NULL", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod <- set_n_draw(mod, n_sim)
  ans_obtained <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = TRUE)
  set.seed(mod[["seed_augment"]])
  components <- draw_vals_components_unfitted(mod = mod,
                                              n_sim = n_sim)
  disp <- components[[".fitted"]][components[["component"]] == "disp"]
  fitted <- make_linpred_from_components(mod = mod,
                                         components = components,
                                         data = mod[["data"]],
                                         dimnames_term = mod[["dimnames_terms"]],
                                         rows = NULL)
  scale <- make_norm_scale(mod)
  fitted <- fitted * scale[["outcome_sd"]] + scale[["outcome_mean"]]
  disp <- disp * scale[["outcome_sd"]] * sqrt(scale[["offset_mean"]])
  outcome <- draw_outcome_true(nm_distn = "norm",
                               fitted = fitted,
                               disp = disp,
                               offset = data[["wt"]])
  ans_expected <- tibble::as_tibble(mod[["data"]])
  ans_expected[["income"]] <- outcome
  ans_expected[[".fitted"]] <- fitted
  expect_equal(ans_obtained, ans_expected)
  expect_equal(rvec::draws_mean(mean(ans_obtained[[".fitted"]])),
               mean(rvec::draws_mean(ans_obtained[["income"]])), tolerance = 0.1)
})

test_that("'draw_vals_augment_unfitted' works with bage_mod_norm, noise data model, rows NULL", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data), mean = 100, sd = 5)
  data[["wt"]] <- runif(n = nrow(data), max = 1000)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt) |>
    set_datamod_noise(sd = 1)
  suppressMessages(
    expect_message(
      ans <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE),
      "Overwriting existing values for `income`.",
      )
  )
  expect_true(is.data.frame(ans))
  expect_setequal(names(ans), c(names(data), ".fitted", ".income"))
  expect_true(abs(rvec::draws_mean(mean(ans[[".fitted"]])) - 100) < 2)
})

test_that("'draw_vals_augment_unfitted' works with bage_mod_norm, noise data model, rows non-NULL", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data), mean = 100, sd = 5)
  data[["wt"]] <- runif(n = nrow(data), max = 1000)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt) |>
    set_datamod_noise(sd = 1)
  suppressMessages(
    expect_message(
      ans <- draw_vals_augment_unfitted(mod, rows = 1:20, quiet = FALSE),
      "Overwriting existing values for `income`.",
      )
  )
  expect_true(is.data.frame(ans))
  expect_setequal(names(ans), c(names(data), ".fitted", ".income"))
  expect_true(abs(rvec::draws_mean(mean(ans[[".fitted"]])) - 100) < 2)
})

test_that("'draw_vals_augment_unfitted' works with bage_mod_norm, noise data model - no outcome, rows NULL", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["wt"]] <- runif(n = nrow(data), max = 1000)
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt) |>
    set_datamod_noise(sd = 1)
  suppressMessages(
    ans <- draw_vals_augment_unfitted(mod, rows = NULL, quiet = FALSE)
  )
  expect_true(is.data.frame(ans))
  expect_setequal(names(ans), c(names(data), ".fitted", ".income", "income"))
})


## 'draw_fitted_given_outcome' ------------------------------------------------

test_that("'draw_fitted_given_outcome' works with 'bage_mod_pois'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  data[["popn"]][1] <- NA
  data[["deaths"]][2] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expected <- exp(rvec::rnorm_rvec(n = nrow(data), n_draw = 10))
  disp <- rvec::runif_rvec(n = 1, n_draw = 10)
  offset <- rvec::rpois_rvec(n = nrow(data), lambda = 100, n_draw = 10)
  offset[1] <- NA
  set.seed(1)
  ans_obtained <- draw_fitted_given_outcome(mod,
                                            outcome = data[["deaths"]],
                                            offset = offset,
                                            expected = expected,
                                            disp = disp)
  set.seed(1)
  d <- data[["deaths"]]
  p <- offset
  d[1:2] <- 0
  p[1:2] <- 0
  ans_expected <- rvec::rgamma_rvec(n = nrow(data),
                                    shape = d + 1 / disp,
                                    rate = p  + 1 / (disp * expected))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_fitted_given_outcome' works with 'bage_mod_binom'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  data[["popn"]][1] <- NA
  data[["deaths"]][2] <- NA
  formula <- deaths ~ age + sex + time
  mod <- mod_binom(formula = formula,
                  data = data,
                  size = popn)
  expected <- rvec::runif_rvec(n = nrow(data), n_draw = 10)
  disp <- rvec::runif_rvec(n = 1, n_draw = 10)
  offset <- rvec::rpois_rvec(n = nrow(data), lambda = 100, n_draw = 10)
  offset[1] <- NA
  set.seed(1)
  ans_obtained <- draw_fitted_given_outcome(mod,
                                            outcome = data[["deaths"]],
                                            offset = offset,
                                            expected = expected,
                                            disp = disp)
  set.seed(1)
  d <- data[["deaths"]]
  p <- offset
  d[1:2] <- 0
  p[1:2] <- 0
  ans_expected <- rvec::rbeta_rvec(n = nrow(data),
                                   shape1 = d + expected / disp,
                                   shape2 = p - d  + (1 - expected) / disp)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_fitted_full' works when outcome and offset are rvecs", {
  outcome <- rvec::rvec_dbl(matrix(c(1, NA, 3, 4, 5, 6), nrow = 3))
  offset <- rvec::rvec_dbl(matrix(c(10, 20, 30, 40, 50, NA), nrow = 3))
  expected <- rvec::rvec_dbl(matrix(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6), nrow = 3))
  disp <- rvec::rvec_dbl(matrix(c(0.5, 0.7), nrow = 1))
  calc <- function(outcome, offset, expected, disp)
    outcome + 10 * offset + 100 * expected + 1000 * disp
  ans_obtained <- draw_fitted_full(outcome = outcome,
                                   offset = offset,
                                   expected = expected,
                                   disp = disp,
                                   calc = calc)
  ## missing outcome or offset set to 0 in both
  outcome_m <- matrix(c(1, 0, 3, 4, 5, 0), nrow = 3)
  offset_m <- matrix(c(10, 0, 30, 40, 50, 0), nrow = 3)
  expected_m <- matrix(c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6), nrow = 3)
  disp_m <- matrix(rep(c(0.5, 0.7), each = 3), nrow = 3)
  ans_expected <- rvec::rvec_dbl(outcome_m + 10 * offset_m + 100 * expected_m + 1000 * disp_m)
  expect_equal(ans_obtained, ans_expected)
})

test_that("'draw_fitted_given_outcome' matches the full-vector calculations", {
  local_mocked_bindings(chunk_size_linpred = function(n_row, n_draw) 3L)
  draw_reference <- function(distribution, outcome, offset, expected, disp) {
    n_val <- length(expected)
    n_draw <- rvec::n_draw(expected)
    if (rvec::is_rvec(outcome))
      outcome <- as.numeric(outcome)
    else
      outcome <- rep(outcome, times = n_draw)
    if (rvec::is_rvec(offset))
      offset <- as.numeric(offset)
    else
      offset <- rep(offset, times = n_draw)
    expected <- as.numeric(expected)
    disp <- as.numeric(disp)
    disp <- rep(disp, each = n_val)
    is_na <- is.na(outcome) | is.na(offset)
    outcome[is_na] <- 0
    offset[is_na] <- 0
    if (distribution == "pois")
      ans <- stats::rgamma(n = length(expected),
                           shape = outcome + 1 / disp,
                           rate = offset + 1 / (disp * expected))
    else
      ans <- stats::rbeta(n = length(expected),
                          shape1 = outcome + expected / disp,
                          shape2 = offset - outcome + (1 - expected) / disp)
    rvec::rvec_dbl(matrix(ans, nrow = n_val, ncol = n_draw))
  }
  compare_one <- function(mod, distribution, outcome, offset, expected, disp) {
    set.seed(1)
    obtained <- draw_fitted_given_outcome(mod,
                                          outcome = outcome,
                                          offset = offset,
                                          expected = expected,
                                          disp = disp)
    set.seed(1)
    reference <- draw_reference(distribution = distribution,
                                outcome = outcome,
                                offset = offset,
                                expected = expected,
                                disp = disp)
    expect_identical(obtained, reference)
  }
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- 100
  data[["deaths"]] <- 10
  data[["popn"]][1] <- NA
  data[["deaths"]][2] <- NA
  mod_pois <- mod_pois(deaths ~ age + sex + time, data = data, exposure = popn)
  mod_binom <- mod_binom(deaths ~ age + sex + time, data = data, size = popn)
  n_val <- nrow(data)
  expected_rate <- exp(rvec::rnorm_rvec(n = n_val, n_draw = 10))
  expected_prob <- rvec::runif_rvec(n = n_val, n_draw = 10, min = 0.05, max = 0.8)
  disp <- rvec::runif_rvec(n = 1, n_draw = 10, min = 0.2, max = 2)
  offset_rvec <- rvec::rpois_rvec(n = n_val, lambda = 100, n_draw = 10)
  offset_rvec[1] <- NA
  outcome_rvec <- rvec::rpois_rvec(n = n_val, lambda = 8, n_draw = 10)
  outcome_rvec[3] <- NA
  compare_one(mod_pois, "pois", data[["deaths"]], offset_rvec, expected_rate, disp)
  compare_one(mod_pois, "pois", outcome_rvec, data[["popn"]], expected_rate, disp)
  compare_one(mod_binom, "binom", data[["deaths"]], offset_rvec, expected_prob, disp)
  compare_one(mod_binom, "binom", outcome_rvec, data[["popn"]], expected_prob, disp)
})


## 'fit' -----------------------------------------------------------------

test_that("'fit' works with valid inputs - pois has exposure", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with valid inputs - pois has exposure", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10000)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = NULL)
    mod <- set_prior(mod, age ~ RW2(sd = 0))
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with valid inputs - binom", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn)
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with valid inputs - binom, disp is 0", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn) |>
                    set_disp(mean = 0)
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with valid inputs - norm", {
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[] <- lapply(data, factor)
    data[["wt"]] <- rpois(n = nrow(data), lambda = 100)
    data[["val"]] <- rnorm(n = nrow(data), mean = (data[["sex"]] == "F"))
    formula <- val ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = wt)
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with known intercept and sex effect", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, `(Intercept)` ~ Known(values = -2))
    mod <- set_prior(mod, sex ~ Known(values = c(-0.1, 0.1)))
    ans_obtained <- fit(mod)
    expect_equal(ans_obtained[["draws_effectfree"]][1,1], -2)
    expect_equal(ans_obtained[["draws_effectfree"]][12:13,1], c(-0.1, 0.1))
})

test_that("'fit' works with AR1", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age:sex + age:time + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, time ~ AR1())
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' gives the similar imputed rate when outcome is NA and offset is NA", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age:sex + age:time + time
    ## outcome NA
    set.seed(0)
    data_outcome <- data
    data_outcome[["deaths"]][5] <- NA
    mod_outcome <- mod_pois(formula = formula,
                            data = data_outcome,
                            exposure = popn)
    mod_outcome <- fit(mod_outcome)
    ans_outcome <- rvec::draws_median(augment(mod_outcome, quiet = TRUE)[[".fitted"]][5])
    ## offset NA
    set.seed(0)
    data_offset <- data
    data_offset[["popn"]][5] <- NA
    mod_offset <- mod_pois(formula = formula,
                           data = data_offset,
                           exposure = popn)
    mod_offset <- fit(mod_offset)
    ans_offset <- rvec::draws_median(augment(mod_offset, quiet = TRUE)[[".fitted"]][5])
    ## compare
    expect_equal(ans_outcome, ans_offset, tolerance = 0.05)
})

test_that("'fit' works when all observed values for one year are NA", {
    data <- data.frame(deaths = c(NA, 2:10),
                       age = rep(1:2, each = 5),
                       time = 2001:2010)
    mod <- mod_pois(deaths ~ age + time,
                    data = data,
                    exposure = NULL)
    mod_fitted <- fit(mod)
    expect_true(is_fitted(mod_fitted))
})

test_that("'fit' works when model consists of intercept only", {
    data <- data.frame(deaths = 1:10,
                       age = rep(1:2, each = 5),
                       time = 2001:2010)
    mod <- mod_pois(deaths ~ 1,
                    data = data,
                    exposure = NULL)
    mod_fitted <- fit(mod)
    expect_true(is_fitted(mod_fitted))
})

test_that("'fit' works when model has no hyper-parameters", {
    data <- data.frame(deaths = 1:10,
                       age = rep(1:2, each = 5),
                       time = 2001:2010)
    mod <- mod_pois(deaths ~ 1,
                    data = data,
                    exposure = NULL) |>
                    set_disp(mean = 0)
    mod_fitted <- fit(mod)
    expect_true(is_fitted(mod_fitted))
})

test_that("'fit' works when single dimension", {
    data <- data.frame(deaths = 1:10,
                       time = 2001:2010)
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = NULL) |>
      set_prior(time ~ RW(sd = 0))
    mod_fitted <- fit(mod)
    expect_identical(nrow(mod_fitted[["draws_effectfree"]]), nrow(data))
})

test_that("'fit' raises error when outcome variable not present", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    formula <- deaths ~ sex + age + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    expect_error(fit(mod),
                 "Outcome variable `deaths` is not in `data`.")
    err <- tryCatch(fit(mod), error = function(e) conditionMessage(e))
    expect_match(err, "Variables in `data`: `age`, `time`, `sex`, and `popn`.", fixed = TRUE)
})

test_that("'fit' works with SVD", {
    set.seed(0)
    data <- expand.grid(age = poputils::age_labels(type = "five", max = 60),
                        time = 2000:2005,
                        sex = c("Female", "Male"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age:sex + age:time + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, age:sex ~ SVD(HMD))
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with Lin", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex + age + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, time ~ Lin())
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with Lin, n_by > 1", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex * time + age
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, sex:time ~ Lin())
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with RW - n_by > 0", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex * time + age
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, sex:time ~ RW())
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with RW2, n_by > 1", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2019, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex * time + age
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, sex:time ~ RW2())
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with no hyper", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with AR", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ sex * time + age
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, time ~ AR(n = 2))
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with SVD, n_by > 1", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_prior(mod, age:reg ~ SVD(HMD))
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with SVD, n_by > 1", {
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2001, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:sex:time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_prior(mod, age:sex:time ~ SVD(HMD))
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with Lin_AR", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_prior(mod, time ~ Lin_AR(s = 0.2))
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with Lin(s = 0)", {
    set.seed(0)
    data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age:reg + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_prior(mod, time ~ Lin(s = 0))
    ans_obtained <- fit(mod)
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with RW2_Infant()", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = poputils::age_labels("lt", max = 60),
                      time = 2000:2001, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_prior(mod, age:reg ~ RW2_Infant())
  ans_obtained <- fit(mod)
  mod <- set_prior(mod, age:reg ~ RW2_Infant(con = "by"))
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' and 'forecast' work with SVD_AR", {
  data <- expand.grid(age = poputils::age_labels(type = "five", min = 15, max = 60),
                      time = 2001:2010)
  data[["population"]] <- runif(n = nrow(data), min = 100, max = 300)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.05 * data[["population"]])
  data[["deaths"]][1] <- NA
  mod <- mod_pois(deaths ~ age:time,
                  data = data,
                  exposure = population) |>
                  set_prior(age:time ~ SVD_AR1(LFP))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
  f <- forecast(mod, labels = 2011:2012)
  expect_setequal(c(names(f), ".deaths"),
                  names(augment(mod, quiet = TRUE)))
})

test_that("'fit' and 'forecast' work with SVD_RW", {
  data <- expand.grid(age = poputils::age_labels(type = "five", min = 15, max = 60),
                      time = 2001:2010)
  data[["population"]] <- runif(n = nrow(data), min = 100, max = 300)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.05 * data[["population"]])
  data[["deaths"]][1] <- NA
  mod <- mod_pois(deaths ~ age:time,
                  data = data,
                  exposure = population) |>
                  set_prior(age:time ~ SVD_RW(LFP))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
  f <- forecast(mod, labels = 2011:2012)
  expect_setequal(c(names(f), ".deaths"),
                  names(augment(mod, quiet = TRUE)))
  mod <- mod |>
    set_prior(age:time ~ SVD_RW(LFP, sd = 0))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
})

test_that("'fit' and 'forecast' work with SVD_RW2", {
  data <- expand.grid(age = poputils::age_labels(type = "five", min = 15, max = 60),
                      time = 2001:2010)
  data[["population"]] <- runif(n = nrow(data), min = 100, max = 300)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.05 * data[["population"]])
  data[["deaths"]][1] <- NA
  mod <- mod_pois(deaths ~ age:time,
                  data = data,
                  exposure = population) |>
                  set_prior(age:time ~ SVD_RW2(LFP))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
  f <- forecast(mod, labels = 2011:2012)
  expect_setequal(c(names(f), ".deaths"),
                  names(augment(mod, quiet = TRUE)))
  mod <- mod |>
    set_prior(age:time ~ SVD_RW2(LFP, sd = 0))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
})

test_that("'fit' works inner-outer", {
  set.seed(0)
  ## structure of data
  data <- expand.grid(age = poputils::age_labels(type = "lt"),
                      sex = c("Female", "Male"),
                      time = 2011:2015,
                      region = 1:10)
  data[["population"]] <- runif(n = nrow(data), min = 10, max = 1000)
  data[["deaths"]] <- NA
  ## generate single dataset
  mod_sim <- mod_pois(deaths ~ age * sex + region + time,
                      data = data,
                      exposure = population) |>
                      set_prior(`(Intercept)` ~ NFix(sd = 0.1)) |>
                      set_prior(age ~ RW(s = 0.02)) |>
                      set_prior(sex ~ NFix(sd = 0.1)) |>
                      set_prior(age:sex ~ SVD(HMD)) |>
                      set_prior(time ~ Lin_AR1(s = 0.05, sd = 0.02)) |>
                      set_prior(region ~ NFix(sd = 0.05)) |>
                      set_disp(mean = 0.005)
  data_sim <- mod_sim |>
  set_n_draw(n = 1) |>
  augment(quiet = TRUE) |>
  dplyr::mutate(deaths = rvec::draws_median(deaths)) |>
  dplyr::select(age, sex, time, region, population, deaths)
  ## specify estimation model
  mod_est <- mod_pois(deaths ~ age * sex + region + time,
                      data = data_sim,
                      exposure = population) |>
                      set_prior(age:sex ~ SVD(HMD)) |>
                      set_prior(time ~ Lin_AR())
  ## fit estimation model
  mod_est <- mod_est |>
  fit(method = "inner-outer")
  expect_true(is_fitted(mod_est))
})

test_that("'fit' works when optimizer is 'optim'", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works when 'quiet' is FALSE and optimizer is 'nlminb'", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  suppressMessages(
    capture.output(ans_obtained <- fit(mod, quiet = FALSE), file = NULL)
  )
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works when 'quiet' is FALSE and optimizer is 'BFGS'", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  suppressMessages(
    capture.output(ans_obtained <- fit(mod, optimizer = "BFGS", quiet = FALSE), file = NULL)
  )
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works when 'quiet' is FALSE and optimizer is 'CG'", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = c(0:59, "60+"), time = 2000:2005, reg = c("a", "b"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age:reg + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  suppressMessages(
    capture.output(ans_obtained <- fit(mod, optimizer = "CG", quiet = FALSE), file = NULL)
  )
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' works with covariates - no shrinkage", {
  set.seed(0)
  data <- expand.grid(age = 0:9,
                      region = c("a", "b"),
                      sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  data[["income"]] <- runif(n = nrow(data))
  data[["distance"]] <- runif(n = nrow(data))
  mod <- mod_pois(formula = deaths ~ age * sex ,
                  data = data,
                  exposure = popn)
  mod <- set_covariates(mod, ~ income + distance)
  ans_obtained <- fit(mod)
  expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'fit' throws error when jitter negative", {
  set.seed(0)
  data <- expand.grid(age = 0:9,
                      region = c("a", "b"),
                      sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  mod <- mod_pois(formula = deaths ~ age * sex ,
                  data = data,
                  exposure = popn)
  expect_error(fit(mod, max_jitter = -1),
               "`max_jitter` is negative.")
})


## 'forecast' -----------------------------------------------------------------

test_that("'forecast' works with fitted model - output is 'augment'", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    ans_no_est <- forecast(mod, labels = 2005:2006)
    ans_est <- forecast(mod, labels = 2005:2006, include_estimates = TRUE)
    expect_identical(names(ans_est), names(ans_no_est))
})

test_that("'forecast' works with character-numeric region labels - output is 'augment'", {
    set.seed(0)
    data <- expand.grid(age = 0:4,
                        region = c("1", "2"),
                        time = 2000:2004,
                        sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age + sex + region + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    ans <- forecast(mod, labels = "2005", include_estimates = TRUE)
    expect_identical(names(ans), names(augment(mod)))
})

test_that("'forecast' works with fitted model - output is 'augment', rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    ans_obtained <- forecast(mod, labels = 2005:2006, rows = age < 2)
    ans_expected <- forecast(mod, labels = 2005:2006)
    ans_expected <- subset(ans_expected, age < 2)
    for (nm in c(".fitted", ".expected")) {
      ans_obtained[[nm]] <- draws_median(ans_obtained[[nm]])
      ans_expected[[nm]] <- draws_median(ans_expected[[nm]])
    }
    expect_equal(ans_obtained, ans_expected, tolerance = 0.05)
})

test_that("'forecast' works with unfitted model and no response - output is 'augment'", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    formula <- deaths ~ age  + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_prior(`(Intercept)` ~ Known(-3)) |>
      set_prior(age ~ RW(s = 0.01, sd = 0)) |>
      set_prior(sex ~ NFix(sd = 0.1)) |>
      set_prior(time ~ RW(s = 0.01, sd = 0)) |>
      set_disp(mean = 0.01)
    ans_no_est <- forecast(mod, labels = 2005:2006, quiet = TRUE)
    ans_est <- forecast(mod, labels = 2005:2006, include_estimates = TRUE, quiet = TRUE)
    expect_identical(names(ans_est), names(ans_no_est))
})

test_that("'forecast' works with fitted model - uses newdata", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    newdata <- make_data_forecast_labels(mod, labels = 2005)
    newdata[["deaths"]] <- rpois(n = nrow(newdata), lambda = 10)
    ans_est <- forecast(mod, newdata = newdata, include_estimates = TRUE)
    expect_identical(names(ans_est), names(augment(mod, quiet = TRUE)))
})

test_that("'forecast' gives same answer when run twice - output is 'augment'", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_n_draw(mod, n = 10)
    mod <- fit(mod)
    ans1 <- forecast(mod, labels = 2005:2006)
    ans2 <- forecast(mod, labels = 2005:2006)
    ans3 <- forecast(mod, labels = 2005:2006,
                     output = "aug",
                     include_estimates = TRUE)
    ans3 <- ans3[ans3[["time"]] >= 2005,]
    expect_identical(ans1, ans2)
    expect_identical(ans1, ans3)
})

test_that("'forecast' gives same answer when run twice - output is 'augment', rows non-NULL", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_n_draw(mod, n = 10)
    mod <- fit(mod)
    ans1 <- forecast(mod, labels = 2005:2006, rows = sex == "Female")
    ans2 <- forecast(mod, labels = 2005:2006, rows = sex == "Female")
    expect_identical(ans1, ans2)
})


test_that("'forecast' works with fitted model - output is 'components'", {
  set.seed(0)
  data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- fit(mod)
  ans_no_est <- forecast(mod,
                         labels = 2005:2006,
                         output = "comp")
  ans_est <- forecast(mod,
                      labels = 2005:2006,
                      output = "comp",
                      include_estimates = TRUE)
  expect_identical(names(ans_est), names(ans_no_est))
})

test_that("'forecast' gives same answer when run twice - output is 'components'", {
  set.seed(0)
  data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  ans1 <- forecast(mod,
                   labels = 2005:2006,
                   output = "comp")
  ans2 <- forecast(mod,
                   labels = 2005:2006,
                   output = "components")
  expect_identical(ans1, ans2)
})

test_that("'forecast' gives same answer when run twice - output is 'components'", {
  set.seed(0)
  data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  ans1 <- forecast(mod,
                   labels = 2005:2006,
                   output = "comp")
  ans2 <- forecast(mod,
                   labels = 2005:2006,
                   output = "components")
  expect_identical(ans1, ans2)
})

test_that("'forecast' throws correct error when time var not identified'", {
    set.seed(0)
    data <- expand.grid(age = 0:4, epoch = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    expect_error(forecast(mod,
                          labels = 2005:2006,
                          output = "comp"),
                 "Can't forecast when time variable not identified.")
})

test_that("'forecast' throws correct error when labels and newdata both supplied'", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    labels <- 2007:2008
    newdata <- make_data_forecast_labels(mod = mod, labels = labels)
    expect_error(forecast(mod,
                          labels = labels,
                          newdata = newdata),
                 "Values supplied for `newdata` and for `labels`.")
})

test_that("'forecast' throws error when neither labels nor newdata supplied", {
    set.seed(0)
    data <- expand.grid(age = 0:4, time = 2000:2004, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 10)
    formula <- deaths ~ age * sex + sex * time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    newdata <- make_data_forecast_labels(mod, 2005:2006)
    newdata[["deaths"]] <- rpois(n = nrow(newdata), lambda = 10)
    expect_error(forecast(mod, include_estimates = TRUE),
                 "No value supplied for `newdata` or for `labels`.")
})


## 'forecast_augment' --------------------------------------------------------

test_that("'forecast_augment' works - Poisson, has disp, no forecasted offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- rpois(n = nrow(data), lambda = 1000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod = mod, labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = FALSE)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
})


test_that("'forecast_augment' works - Poisson, no offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod)
  data_forecast <- make_data_forecast_labels(mod = mod, labels_forecast = 2006:2008)
  labels_forecast <- 2006:2008
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = FALSE)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_false(rvec::is_rvec(ans[["deaths"]]))
  expect_false(".observed" %in% names(ans))
})

test_that("'forecast_augment' works - Poisson, has disp, has forecasted offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["exposure"]] <- rpois(n = nrow(data), lambda = 1000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod)
  data_forecast <- make_data_forecast_labels(mod = mod, labels_forecast = 2006:2008)
  labels_forecast <- 2006:2008
  data_forecast[["exposure"]] <- rpois(n = nrow(data_forecast), lambda = 1000)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = TRUE,
                          has_newdata = FALSE)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(rvec::is_rvec(ans[["deaths"]]))
  expect_true(all(is.na(ans[[".observed"]])))
})

test_that("'forecast_augment' works - Poisson, has disp, has forecasted offset, imputed historical est", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]][1] <- NA
  data[["exposure"]] <- rpois(n = nrow(data), lambda = 1000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod)
  data_forecast <- make_data_forecast_labels(mod = mod, labels_forecast = 2006:2008)
  labels_forecast <- 2006:2008
  data_forecast[["exposure"]] <- rpois(n = nrow(data_forecast), lambda = 1000)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = TRUE,
                          has_newdata = FALSE)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(all(is.na(ans[["deaths"]])))
  expect_true(all(is.na(ans[[".observed"]])))
  expect_true(rvec::is_rvec(ans[[".deaths"]]))
})

test_that("'forecast_augment' works - Poisson, has disp, has forecasted offset, confidentialization", {
  set.seed(0)
  data <- expand.grid(age = 0:5, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 30) * 3
  data[["deaths"]][1] <- NA
  data[["exposure"]] <- rpois(n = nrow(data), lambda = 1000)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = exposure)
  mod <- set_n_draw(mod, n = 10)
  mod <- set_confidential_rr3(mod)
  mod <- fit(mod)
  components_est <- components(mod)
  data_forecast <- make_data_forecast_labels(mod = mod, labels_forecast = 2006:2008)
  labels_forecast <- 2006:2008
  data_forecast[["exposure"]] <- rpois(n = nrow(data_forecast), lambda = 1000)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = TRUE,
                          has_newdata = FALSE)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(rvec::is_rvec(ans[["deaths"]]))
  expect_true(all(is.na(ans[[".observed"]])))
  expect_true(rvec::is_rvec(ans[[".deaths"]]))
  expect_true(all(rvec::extract_draw(ans[["deaths"]]) %% 3 == 0))
})

test_that("'forecast_augment' works - binomial, no disp", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  formula <- deaths ~ age + sex + time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- set_disp(mod, mean = 0)
  mod <- fit(mod)
  components_est <- components(mod)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod, labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
})

test_that("'forecast_augment' works - normal", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod, labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
})

test_that("'forecast_augment' works - normal, has forecasted offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data), mean = 1000, sd = 100)
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod, labels_forecast = labels_forecast)
  data_forecast[["popn"]] <- rpois(n = nrow(data_forecast), lambda = 1000)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = TRUE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(rvec::is_rvec(ans[["income"]]))
})

test_that("'forecast_augment' works - normal, no offset, no NA in outcome", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["income"]] <- rnorm(n = nrow(data), mean = 10000, sd = 500)
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod,
                                             labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(is.numeric(ans[["income"]]))
})

test_that("'forecast_augment' works - normal, has offset, offset not in forecast data", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["income"]] <- rnorm(n = nrow(data))
  data[["wt"]] <- runif(n = nrow(data))
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod,
                                             labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_identical(ans[["income"]], rep(NA_real_, nrow(ans)))
})

test_that("'forecast_augment' works - normal, estimated has imputed, has offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  data[["income"]][1] <- NA
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = popn)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod, labels_forecast = labels_forecast)
  data_forecast[["popn"]] <- rpois(n = nrow(data_forecast), lambda = 1000)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = TRUE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(rvec::is_rvec(ans[[".income"]]))
  expect_true(all(is.na(ans[["income"]])))
})


test_that("'forecast_augment' works - normal, estimated has imputed, no offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["income"]] <- rnorm(n = nrow(data))
  data[["income"]][1] <- NA
  formula <- income ~ age + sex * time
  mod <- mod_norm(formula = formula,
                  data = data)
  mod <- set_n_draw(mod, n = 10)
  mod <- fit(mod)
  components_est <- components(mod, quiet = TRUE)
  labels_forecast <- 2006:2008
  data_forecast <- make_data_forecast_labels(mod= mod, labels_forecast = labels_forecast)
  set.seed(1)
  components_forecast <- forecast_components(mod = mod,
                                             components_est = components_est,
                                             labels_forecast = labels_forecast)
  components <- vctrs::vec_rbind(components_est, components_forecast)
  dimnames_forecast <- make_dimnames_terms_forecast(dimnames_terms = mod[["dimnames_terms"]],
                                                    var_time = mod[["var_time"]],
                                                    labels_forecast = labels_forecast,
                                                    time_only = FALSE)
  linpred_forecast <- make_linpred_from_components(mod = mod,
                                                   components = components,
                                                   data = data_forecast,
                                                   dimnames_terms = dimnames_forecast,
                                                   rows = NULL)
  ans <- forecast_augment(mod = mod,
                          data_forecast = data_forecast,
                          components_forecast = components_forecast,
                          linpred_forecast = linpred_forecast,
                          has_offset_forecast = FALSE,
                          has_newdata = has_newdata)
  aug_est <- augment(mod, quiet = TRUE)
  expect_setequal(ans[["age"]], aug_est[["age"]])
  expect_setequal(ans[["sex"]], aug_est[["sex"]])
  expect_setequal(ans[["time"]], 2006:2008)
  expect_identical(names(ans), names(aug_est))
  expect_true(all(is.na(ans[[".income"]])))
  expect_true(all(is.na(ans[["income"]])))
})


## 'get_fun_ag_offset' --------------------------------------------------------

test_that("'get_fun_ag_offset' works with Poisson - varying offset", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  formula <- deaths ~ age + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  f <- get_fun_ag_offset(mod)
  ans_obtained <- f(mod[["offset"]])
  ans_expected <- sum(mod[["offset"]])
  expect_identical(ans_obtained, ans_expected)
})

test_that("'get_fun_ag_offset' works with Poisson - offset = 1", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  formula <- deaths ~ age + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL)
  f <- get_fun_ag_offset(mod)
  ans_obtained <- f(mod[["offset"]])
  ans_expected <- 1
  expect_identical(ans_obtained, ans_expected)
})

test_that("'get_fun_ag_offset' works with binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  formula <- deaths ~ age + sex
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  f <- get_fun_ag_offset(mod)
  ans_obtained <- f(mod[["offset"]])
  ans_expected <- sum(mod[["offset"]])
  expect_identical(ans_obtained, ans_expected)
})

test_that("'get_fun_ag_offset' sums weights with norm, and 'get_fun_ag_outcome' gives internal error", {
  data <- data.frame(age = 1:3, y = 1:3)
  mod <- mod_norm(y ~ age, data = data, weights = 1)
  expect_identical(get_fun_ag_offset(mod), sum)
  expect_error(get_fun_ag_outcome(mod), "Normal outcomes are aggregated with a weighted mean.")
})


## 'can_aggregate_inner' -------------------------------------------------------

test_that("'can_aggregate_inner' is TRUE for normal models, and otherwise matches 'can_aggregate'", {
  data <- expand.grid(age = 0:2, time = 2001:2003)
  data[["y"]] <- rnorm(nrow(data))
  data[["popn"]] <- 100
  data[["deaths"]] <- 5
  mod_norm <- mod_norm(y ~ age + time, data = data, weights = 1)
  expect_false(can_aggregate(mod_norm))
  expect_true(can_aggregate_inner(mod_norm))
  mod_norm_dm <- set_datamod_noise(mod_norm, sd = 1)
  expect_false(can_aggregate_inner(mod_norm_dm))
  mod_pois <- mod_pois(deaths ~ age + time, data = data, exposure = popn)
  expect_identical(can_aggregate_inner(mod_pois), can_aggregate(mod_pois))
  mod_pois <- set_disp(mod_pois, mean = 0)
  expect_identical(can_aggregate_inner(mod_pois), can_aggregate(mod_pois))
})


## 'get_fun_ag_outcome' --------------------------------------------------------

test_that("'get_fun_ag_outcome' works with binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
  formula <- deaths ~ age + sex + time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  f <- get_fun_ag_outcome(mod)
  ans_obtained <- f(mod[["outcome"]])
  ans_expected <- sum(mod[["outcome"]])
  expect_identical(ans_obtained, ans_expected)
})

## 'get_fun_inv_transform' ----------------------------------------------------

test_that("'get_fun_inv_transform' works with valid inputs", {
    set.seed(0)
    x <- runif(100)
    logit <- function(x) log(x) - log(1 - x)
    expect_equal(get_fun_inv_transform(structure(1, class = "bage_mod_pois"))(log(x)), x)
    expect_equal(get_fun_inv_transform(structure(1, class = "bage_mod_binom"))(logit(x)), x)
    expect_equal(get_fun_inv_transform(structure(1, class = "bage_mod_norm"))(x), x)
})


## 'get_fun_orig_scale_disp' --------------------------------------------------

test_that("'get_fun_orig_scale_disp' works with valid inputs", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data))
  data[["wt"]] <- runif(n = nrow(data))
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  f <- get_fun_orig_scale_disp(mod)
  x <- runif(1)
  ans_obtained <- f(x)
  ans_expected <- x * sd(data[["income"]]) * sqrt(mean(data[["wt"]]))
  expect_equal(ans_obtained, ans_expected)
})


## 'get_fun_orig_scale_linpred' -----------------------------------------------

test_that("'get_fun_orig_scale_linpred' works with valid inputs", {
  mod <- structure(list(stored_scale = list(outcome_mean = 3,
                                            outcome_sd = 2,
                                            offset_mean = 4)),
                   class = c("bage_mod_norm", "bage_mod"))
  expect_equal(get_fun_orig_scale_linpred(mod)(1), 5)
})


## 'get_fun_orig_scale_offset' ------------------------------------------------

test_that("'get_fun_orig_scale_offset' works with valid inputs", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"),
                      KEEP.OUT.ATTRS = FALSE)
  data[["income"]] <- rnorm(n = nrow(data))
  data[["wt"]] <- runif(n = nrow(data))
  formula <- income ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  f <- get_fun_orig_scale_offset(mod)
  x <- runif(n = nrow(data))
  ans_obtained <- f(x)
  ans_expected <- x * mean(data[["wt"]])
  expect_equal(ans_obtained, ans_expected)
})


## 'get_nm_offset_data' -------------------------------------------------------

test_that("'get_nm_offset_data' works with 'bage_mod_pois' - variable name", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_identical(get_nm_offset_data(mod), "popn")
})


## 'get_nm_offset_mod' --------------------------------------------------------

test_that("'get_nm_offset_mod' works with 'bage_mod_pois'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_identical(get_nm_offset_mod(mod), "exposure")
})

test_that("'get_nm_offset_mod' works with 'bage_mod_binom'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 20)
  data[["deaths"]] <- rbinom(n = nrow(data), prob = 0.5, size = data[["popn"]])
  formula <- deaths ~ age + sex + time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  expect_identical(get_nm_offset_mod(mod), "size")
})

test_that("'get_nm_offset_mod' works with 'bage_mod_norm'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["wt"]] <- runif(n = nrow(data))
  formula <- deaths ~ age + sex + time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  expect_identical(get_nm_offset_mod(mod), "weights")
})


## 'get_nm_outcome_data' ------------------------------------------------------

test_that("'get_nm_outcome_data' works with 'bage_mod_pois'", {
  set.seed(0)
  n_sim <- 10
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 20)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 30)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_identical(get_nm_outcome_data(mod), "deaths")
})


## 'has_confidential' ---------------------------------------------------------

test_that("'has_confidential' works with valid inputs", {
    data <- data.frame(deaths = 1:10 * 3,
                       time = 2001:2010,
                       income = rnorm(10))
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = NULL)
    expect_false(has_confidential(mod))
    mod <- set_confidential_rr3(mod)
    expect_true(has_confidential(mod))
})


## 'has_covariates' -----------------------------------------------------------

test_that("'has_covariates' works with valid inputs", {
    data <- data.frame(deaths = 1:10,
                       time = 2001:2010,
                       income = rnorm(10))
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = NULL)
    expect_false(has_covariates(mod))
    mod <- set_covariates(mod, ~ income)
    expect_true(has_covariates(mod))
})


## 'has_datamod' --------------------------------------------------------------

test_that("'has_datamod' works with valid inputs", {
    data <- data.frame(deaths = 1:10 * 3,
                       time = 2001:2010,
                       income = rnorm(10))
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = NULL)
    expect_false(has_datamod(mod))
    mod <- mod |>
      set_datamod_undercount(prob = data.frame(mean = 0.9, disp = 0.2))
    expect_true(has_datamod(mod))
})


## 'has_datamod_outcome' ------------------------------------------------------

test_that("'has_datamod_outcome' works with valid inputs", {
    data <- data.frame(deaths = 1:10 * 3,
                       time = 2001:2010,
                       popn = rep(100, 10),
                       income = rnorm(10))
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = popn) |>
      set_disp(mean = 0)
    expect_false(has_datamod_outcome(mod))
    mod <-
      set_datamod_exposure(mod, cv = 0.1)
    expect_true(has_datamod(mod))
    suppressMessages(
    mod <- set_datamod_undercount(mod,
                                  prob = data.frame(mean = 0.9, disp = 0.2))
    )
    expect_true(has_datamod(mod))
})


## 'has_datamod_param' --------------------------------------------------------

test_that("'has_datamod_param' works with Poisson", {
  data <- data.frame(deaths = 1:10 * 3,
                     time = 2001:2010)
  mod <- mod_pois(deaths ~ time,
                  data = data,
                  exposure = NULL)
  expect_false(has_datamod_param(mod))
  mod <- mod |>
    set_datamod_overcount(rate = data.frame(mean = 0.1, disp = 0.2))
  expect_true(has_datamod_param(mod))
})

test_that("'has_datamod_param' works with normal", {
  data <- data.frame(time = 2001:2010,
                     income = rnorm(10))
  mod <- mod_norm(income ~ time,
                  data = data)
    expect_false(has_datamod_param(mod))
  mod <- mod |>
    set_datamod_noise(sd = 0.2)
  expect_false(has_datamod_param(mod))
})


## 'has_disp' -----------------------------------------------------------------

test_that("'has_disp' works with valid inputs", {
    data <- data.frame(deaths = 1:10,
                       time = 2001:2010)
    mod <- mod_pois(deaths ~ time,
                    data = data,
                    exposure = NULL)
    expect_true(has_disp(mod))
    mod <- set_disp(mod, mean = 0)
    expect_false(has_disp(mod))
})

test_that("'has_disp' uses one cutoff for Poisson and binomial models", {
  data <- data.frame(deaths = c(1, 2),
                     trials = c(10, 10),
                     time = c(2001, 2002),
                     income = c(1, 2),
                     wt = c(1, 1))
  mod_pois <- mod_pois(deaths ~ time,
                       data = data,
                       exposure = NULL)
  mod_pois <- set_disp(mod_pois, mean = 1e-6)
  expect_false(has_disp(mod_pois))
  mod_pois <- set_disp(mod_pois, mean = 1e-5)
  expect_true(has_disp(mod_pois))
  mod_binom <- mod_binom(deaths ~ time,
                         data = data,
                         size = trials)
  mod_binom <- set_disp(mod_binom, mean = 1e-8)
  expect_false(has_disp(mod_binom))
  mod_norm <- mod_norm(income ~ time,
                       data = data,
                       weights = wt)
  mod_norm <- set_disp(mod_norm, mean = 1e-8)
  expect_true(has_disp(mod_norm))
})


## 'is_fitted' ----------------------------------------------------------------

test_that("'is_fitted' works with valid inputs", {
  data <- data.frame(deaths = 1:10,
                     time = 2001:2010)
  mod <- mod_pois(deaths ~ time,
                  data = data,
                  exposure = NULL)
  expect_false(is_fitted(mod))
  mod <- fit(mod)
  expect_true(is_fitted(mod))
})


## 'is_outcome_in_data' -------------------------------------------------------

test_that("'is_outcome_in_data' works with valid inputs", {
  data <- data.frame(deaths = 1:10,
                     time = 2001:2010)
  mod <- mod_pois(deaths ~ time,
                  data = data,
                  exposure = NULL)
  expect_true(is_outcome_in_data(mod))
  mod <- mod_pois(births ~ time,
                  data = data,
                  exposure = NULL)
  expect_false(is_outcome_in_data(mod))
})


## 'make_disp_obs' ------------------------------------------------------------

test_that("'make_disp_obs' works with Poisson, exposure data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  cv <- data.frame(time = 2000:2006, cv = 2)
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_exposure(cv = cv)
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  d <- get_datamod_disp(mod[["datamod"]])
  ans_expected <- 1 / (3 + d^{-1})
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_disp_obs' works with Poisson", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  rate <- data.frame(sex = c("F", "M"), mean = c(1.1, 1.2), disp = c(0.5, 0.3))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    fit()
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- rep(get_disp(mod), times = nrow(data))
  expect_equal(ans_obtained, ans_expected)
  mod <- mod |>
    set_disp(mean = 0) |>
    fit()
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_disp_obs' works with Poisson, overcount data model, mean_disp is 0", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  rate <- data.frame(sex = c("F", "M"), mean = c(1.1, 1.2), disp = c(0.5, 0.3))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_overcount(rate = rate)
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_disp_obs' works with binomial, undercount data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  prob <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2), disp = c(0.5, 0.3))
  mod <- mod_binom(formula = formula,
                  data = data,
                  size = popn) |>
    set_datamod_undercount(prob = prob) |>
    fit()
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
  expect_false(has_disp(mod))
})

test_that("'make_disp_obs' works with binomial, mean_disp is 0", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  prob <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2), disp = c(0.5, 0.3))
  mod <- mod_binom(formula = formula,
                  data = data,
                  size = popn) |>
    set_n_draw(10) |>
    fit()
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- rep(get_disp(mod), times = nrow(data))
  expect_equal(ans_obtained, ans_expected)
  mod <- mod |>
    set_disp(mean = 0) |>
    fit()
  ans_obtained <- make_disp_obs(mod = mod,
                                outcome = data[["deaths"]])
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
})


## 'make_expected_obs' --------------------------------------------------------

test_that("'make_expected_obs' works with Poisson, no data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 6)),
                           component = c("(Intercept)", rep("disp", 6)),
                           level = c("(Intercept)", 2000:2005),
                           .fitted = rvec::runif_rvec(7, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  ans_expected <- expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' works with Poisson, exposure data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  cv <- data.frame(time = 2000:2006, cv = 2)
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_exposure(cv)
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = NULL,
                                    expected = expected)
  d <- get_datamod_disp(mod[["datamod"]])
  ans_expected <- ((3 + d^{-1})/(1 + d^{-1})) * expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' works with Poisson, miscount data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  prob <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2), disp = c(1, 3))
  rate <- data.frame(time = 2000:2006, mean = 2, disp = c(0.5, 0.2, 0.3, 0.4, 0.2, 0.1, 0.1))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_datamod_miscount(prob = prob, rate = rate)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 8)),
                           component = c("(Intercept)", rep(c("prob", "rate"), times = c(2, 6))),
                           level = c("(Intercept)", c("F", "M", 2000:2005)),
                           .fitted = rvec::runif_rvec(9, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  p <- get_datamod_prob(mod[["datamod"]], components)
  r <- get_datamod_rate(mod[["datamod"]], components)
  ans_expected <- (p + r) * expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' works with Poisson, overcount data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  rate <- data.frame(time = 2000:2006, mean = 2, disp = c(0.5, 0.2, 0.3, 0.4, 0.2, 0.1, 0.1))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_datamod_overcount(rate = rate)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 6)),
                           component = c("(Intercept)", rep("rate", times = 6)),
                           level = c("(Intercept)", 2000:2005),
                           .fitted = rvec::runif_rvec(7, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  r <- get_datamod_rate(mod[["datamod"]], components)
  ans_expected <- (1 + r) * expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' works with Poisson throws error with invalid data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  rate <- data.frame(time = 2000:2006, mean = 2, disp = c(0.5, 0.2, 0.3, 0.4, 0.2, 0.1, 0.1))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_datamod_overcount(rate = rate)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 6)),
                           component = c("(Intercept)", rep("rate", times = 6)),
                           level = c("(Intercept)", 2000:2005),
                           .fitted = rvec::runif_rvec(7, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  class(mod[["datamod"]]) <- "wrong"
  expect_error(make_expected_obs(mod = mod,
                                 components = components,
                                 expected = expected),
               "Can't handle data model with class")
})


test_that("'make_expected_obs' works with Poisson, undercount data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  prob <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2), disp = c(1, 3))
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_datamod_undercount(prob = prob)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 2)),
                           component = c("(Intercept)", rep("prob", times = 2)),
                           level = c("(Intercept)", c("F", "M")),
                           .fitted = rvec::runif_rvec(3, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  p <- get_datamod_prob(mod[["datamod"]], components)
  ans_expected <- p * expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs'  with binom throws expected error with invalid data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- round(0.5 * data[["popn"]])
  formula <- deaths ~ age + time + sex
  mean <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2))
  sd <- data.frame(sex = c("F", "M"), sd = c(0.1, 0.2))
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  datamod <- new_bage_datamod_noise(sd_sd = 0.3,
                                    sd_levels = "sd",
                                    sd_matrix_outcome = Matrix::sparseMatrix(x = rep(1, 120),
                                                                             i = seq_len(120),
                                                                             j = rep(1, 120)),
                                    sd_arg = sd,
                                    nms_by = c("age", "sex"),
                                    outcome_sd = 2)
  mod[["datamod"]] <- datamod
  components <- data.frame(term = c("(Intercept)", rep("datamod", 2)),
                           component = c("(Intercept)", rep("prob", times = 2)),
                           level = c("(Intercept)", c("F", "M")),
                           .fitted = rvec::runif_rvec(3, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  expect_error(make_expected_obs(mod = mod,
                                 components = components,
                                 expected = expected),
               "Can't handle data model")
})

test_that("'make_expected_obs' works with binomial, no data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 6)),
                           component = c("(Intercept)", rep("disp", 6)),
                           level = c("(Intercept)", 2000:2005),
                           .fitted = rvec::runif_rvec(7, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  ans_expected <- expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' works with Binomial, undercount data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  prob <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2), disp = c(1, 3))
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn) |>
    set_datamod_undercount(prob = prob)
  components <- data.frame(term = c("(Intercept)", rep("datamod", 2)),
                           component = c("(Intercept)", rep("prob", times = 2)),
                           level = c("(Intercept)", c("F", "M")),
                           .fitted = rvec::runif_rvec(3, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  ans_obtained <- make_expected_obs(mod = mod,
                                    components = components,
                                    expected = expected)
  p <- get_datamod_prob(mod[["datamod"]], components)
  ans_expected <- p * expected
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_expected_obs' with binomial throws expected error with invalid data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mean <- data.frame(sex = c("F", "M"), mean = c(0.1, 0.2))
  sd <- data.frame(sex = c("F", "M"), sd = c(0.1, 0.2))
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  datamod <- new_bage_datamod_noise(sd_sd = 0.3,
                                    sd_levels = "sd",
                                    sd_matrix_outcome = Matrix::sparseMatrix(x = rep(1, 120),
                                                                             i = seq_len(120),
                                                                             j = rep(1, 120)),
                                    sd_arg = sd,
                                    nms_by = c("age", "sex"),
                                    outcome_sd = 2)
  mod[["datamod"]] <- datamod
  components <- data.frame(term = c("(Intercept)", rep("datamod", 2)),
                           component = c("(Intercept)", rep("prob", times = 2)),
                           level = c("(Intercept)", c("F", "M")),
                           .fitted = rvec::runif_rvec(3, n_draw = 10))
  expected <- rvec::runif_rvec(n = 120, n_draw = 10)
  expect_error(make_expected_obs(mod = mod,
                                 components = components,
                                 expected = expected),
               "Can't handle data model")
})



## 'make_i_lik' ---------------------------------------------------------------

test_that("'make_i_lik' works with bage_mod_pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_identical(make_i_lik(mod), 100000L)
  mod <- mod |>
    set_datamod_overcount(rate = data.frame(mean = 0.2, disp = 3))
  expect_identical(make_i_lik(mod), 104000L)
  mod <- mod |>
    set_confidential_rr3()
  expect_identical(make_i_lik(mod), 104010L)
})


## 'make_i_lik_part' ----------------------------------------------------------

test_that("'make_i_lik_part' works with bage_mod_pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_identical(make_i_lik_part(mod), 100000L)
  mod0 <- set_disp(mod, mean = 0)
  expect_identical(make_i_lik_part(mod0), 200000L)
})

test_that("'make_i_lik_part' works with bage_mod_binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.02)
  formula <- deaths ~ age + time + sex
  mod <- mod_binom(formula = formula,
                  data = data,
                  size = popn)
  expect_identical(make_i_lik_part(mod), 300000L)
  mod0 <- set_disp(mod, mean = 0)
  expect_identical(make_i_lik_part(mod0), 400000L)
})

test_that("'make_i_lik_part' works with bage_mod_norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data), sd = 10)
  formula <- income ~ age + time + sex
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  expect_identical(make_i_lik_part(mod), 500000L)
})


## 'make_mod_disp' -----------------------------------------------------------

test_that("'make_mod_disp' works with pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.3 * data[["popn"]])
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- fit(mod)
  mod_disp <- make_mod_disp(mod)
  expect_setequal(names(mod_disp[["priors"]]), "(Intercept)")
  mu <- exp(make_linpred_from_stored_draws(mod, point = TRUE, rows = NULL))
  expect_equal(mod_disp[["offset"]], mod[["offset"]] * mu)
  expect_true(mod_disp[["mean_disp"]] > 0)
  expect_identical(length(mod_disp[["dimnames_terms"]]), 1L)
})

test_that("'make_mod_disp' works with pois - large dataset", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(time = 1:6000, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.3 * data[["popn"]])
  formula <- deaths ~ sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_prior(time ~ RW(sd = 0))
  mod[["point_effectfree"]] <- rnorm(1 + 5999 + 2)
  mod_disp <- make_mod_disp(mod)
  expect_true(identical(nrow(mod_disp[["data"]]), 10000L))
})

test_that("'make_mod_disp' works with binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size =  data[["popn"]], prob = 0.3)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  mod <- fit(mod)
  mod_disp <- make_mod_disp(mod)
  expect_setequal(names(mod_disp[["priors"]]), names(mod[["priors"]]))
  expect_true(mod_disp[["mean_disp"]] > 0)
  expect_s3_class(mod_disp[["priors"]][["age"]], "bage_prior_known")
  expect_equal(mod_disp[["offset"]], mod[["offset"]])
})

test_that("'make_mod_disp' works with binom", {
  set.seed(0)
  data <- expand.grid(time = 1:6, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), prob = 0.2, size = data[["popn"]])
  formula <- deaths ~ sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  mod <- fit(mod)
  mod_disp <- make_mod_disp(mod)
  expect_setequal(names(mod_disp[["priors"]]), "(Intercept)")
  mu <- exp(make_linpred_from_stored_draws(mod, point = TRUE, rows = NULL))
  expect_true(mod_disp[["mean_disp"]] > 0)
})

test_that("'make_mod_disp' works with binom - large dataset", {
  set.seed(0)
  data <- expand.grid(time = 1:6000, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), prob = 0.3, size = data[["popn"]])
  formula <- deaths ~ sex + time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn) |>
    set_prior(time ~ RW2(sd = 0))
  mod[["point_effectfree"]] <- rnorm(1 + 5999 + 2)
  mod[["draws_effectfree"]]  <- 1 ## to fool 'is_fitted'
  mod_disp <- make_mod_disp(mod)
  expect_true(identical(nrow(mod_disp[["data"]]), 10000L))
  expect_identical(mod_disp[["nm_offset_data"]], "offset_inner_outer")
})

test_that("'make_mod_coef' holds non-intercept terms at their point estimates", {
  set.seed(0)
  data <- expand.grid(age = 0:2, time = 2000:2001, sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  data[["income"]] <- data[["age"]] + rnorm(n = nrow(data))
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL) |>
    set_covariates(~ income) |>
    set_n_draw(20)
  mod <- fit(mod, optimizer = "nlminb")
  mod_coef <- make_mod_coef(mod)
  expect_true(is_fitted(mod))
  expect_s3_class(mod_coef[["priors"]][["age"]], "bage_prior_known")
  expect_false(is_known(mod_coef[["priors"]][["(Intercept)"]]))
  expect_identical(mod_coef[["mean_disp"]], 0)
  expect_true(has_covariates(mod_coef))
  mod_disp <- make_mod_disp(mod)
  expect_false(has_covariates(mod_disp))
})

test_that("'make_mod_disp' works with norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- income ~ age * sex + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod <- fit(mod)
  mod_disp <- make_mod_disp(mod)
  expect_setequal(names(mod_disp[["priors"]]), "(Intercept)")
  mu <- make_linpred_from_stored_draws(mod, point = TRUE, rows = NULL)
  scale <- make_norm_scale(mod)
  outcome <- scale_norm_outcome(outcome = mod[["outcome"]], scale = scale)
  expect_equal(mod_disp[["outcome"]], outcome - mu)
  expect_true(mod_disp[["mean_disp"]] > 0)
  expect_identical(length(mod_disp[["dimnames_terms"]]), 1L)
  expect_identical(mod_disp[["nm_offset_data"]], "offset_inner_outer")
})

test_that("'make_mod_disp' works with norm - large dataset", {
  testthat::skip_on_cran()
  set.seed(0)
  data <- expand.grid(time = 2000:8000, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- income ~ time + sex
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  mod[["point_effectfree"]] <- rnorm(1 + 6001 + 2)
  mod_disp <- make_mod_disp(mod)
  expect_true(identical(nrow(mod_disp[["data"]]), 10000L))
  expect_identical(mod_disp[["nm_offset_data"]], "offset_inner_outer")
})


## 'make_mod_inner' -----------------------------------------------------------

test_that("'make_mod_inner' works with pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.3 * data[["popn"]])
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_covariates(~ income)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  ans_obtained <- make_mod_inner(mod, use_term)
  ans_expected <- reduce_model_terms(mod, use_term = use_term)
  ans_expected["formula_covariates"] <- list(NULL)
  ans_expected["covariates_nms"] <- list(NULL)
  ans_expected[["mean_disp"]] <- 0
  expect_identical(ans_obtained, ans_expected)
})

test_that("'make_mod_inner' works with norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- income ~ age * sex + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  ans_obtained <- make_mod_inner(mod, use_term = use_term)
  ans_expected <- reduce_model_terms(mod, use_term = use_term)
  scale <- make_norm_scale(mod)
  ans_expected[["outcome"]] <- scale_norm_outcome(outcome = ans_expected[["outcome"]],
                                             scale = scale)
  ans_expected[["offset"]] <- scale_norm_offset(offset = ans_expected[["offset"]],
                                           scale = scale)
  ans_expected[["stored_scale"]] <- scale
  expect_identical(ans_obtained, ans_expected)
})


## 'make_mod_outer' -----------------------------------------------------------

test_that("'make_mod_outer' works with pois", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.3 * data[["popn"]])
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  mod_inner <- reduce_model_terms(mod, use_term = use_term)
  mod_inner <- fit(mod_inner)
  mod_outer <- make_mod_outer(mod,
                              mod_inner = mod_inner,
                              use_term = use_term)
  expect_setequal(names(mod_outer[["priors"]]), c("time", "sex:time"))
  mu <- exp(make_linpred_from_stored_draws(mod_inner,
                                           point = TRUE,
                                           rows = NULL))
  expect_equal(mod_outer[["offset"]], mod[["offset"]] * mu)
  expect_identical(mod_outer[["nm_offset_data"]], "offset_inner_outer")
  expect_equal(mod_outer[["mean_disp"]], 0)
})

test_that("'make_mod_outer' uses the inner rate as exposure when none is supplied", {
  set.seed(0)
  data <- expand.grid(age = 0:2,
                      time = 2000:2001,
                      sex = c("F", "M"))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = NULL)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  mod_inner <- reduce_model_terms(mod, use_term = use_term)
  mod_inner <- fit(mod_inner)
  mod_outer <- make_mod_outer(mod,
                              mod_inner = mod_inner,
                              use_term = use_term)
  expect_identical(mod_outer[["nm_offset_data"]], "offset_inner_outer")
  mu <- exp(make_linpred_from_stored_draws(mod_inner,
                                           point = TRUE,
                                           rows = NULL))
  offset_expected <- mod[["offset"]] * mu
  offset_expected <- as.numeric(offset_expected)
  expect_equal(mod_outer[["offset"]], offset_expected)
  est_row <- make_outcome_offset_est(mod_outer, aggregate = FALSE)
  expect_equal(est_row[["offset"]], offset_expected)
  aggregate <- can_aggregate(mod_outer)
  expect_true(aggregate)
  est <- make_outcome_offset_est(mod_outer, aggregate = aggregate)
  vars <- all.vars(mod_outer[["formula"]][-2L])
  data_mu <- data[vars]
  data_mu[["offset_expected"]] <- offset_expected
  offset_ag <- stats::aggregate(offset_expected ~ .,
                                data = data_mu,
                                FUN = sum)
  est_df <- est[["data_df"]][vars]
  est_df[["offset"]] <- est[["offset"]]
  merged <- merge(est_df, offset_ag, by = vars)
  expect_equal(merged[["offset"]], merged[["offset_expected"]])
})

test_that("'make_mod_outer' keeps covariates", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.3 * data[["popn"]])
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_covariates(~ income)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  mod_inner <- reduce_model_terms(mod, use_term = use_term)
  mod_inner <- fit(mod_inner)
  mod_outer <- make_mod_outer(mod,
                              mod_inner = mod_inner,
                              use_term = use_term)
  expect_true(has_covariates(mod_outer))
})

test_that("'make_mod_outer' works with binom", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["deaths"]] <- rbinom(n = nrow(data), size =  data[["popn"]], prob = 0.3)
  formula <- deaths ~ age * sex + sex * time
  mod <- mod_binom(formula = formula,
                   data = data,
                   size = popn)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  mod_inner <- reduce_model_terms(mod, use_term = use_term)
  mod_inner <- fit(mod_inner)
  mod_outer <- make_mod_outer(mod,
                              mod_inner = mod_inner,
                              use_term = use_term)
  expect_setequal(names(mod_outer[["priors"]]), names(mod[["priors"]]))
  expect_s3_class(mod_outer[["priors"]][["age"]], "bage_prior_known")
  expect_equal(mod_outer[["offset"]], mod[["offset"]])
  expect_equal(mod_outer[["mean_disp"]], 0)
})

test_that("'make_mod_outer' works with norm", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["wt"]] <- rpois(n = nrow(data), lambda = 1000)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- income ~ age * sex + sex * time
  mod <- mod_norm(formula = formula,
                  data = data,
                  weights = wt)
  use_term <- make_use_term(mod, vars_inner = c("age", "sex"))
  mod_inner <- reduce_model_terms(mod, use_term = use_term)
  mod_inner <- fit(mod_inner)
  mod_outer <- make_mod_outer(mod,
                              mod_inner = mod_inner,
                              use_term = use_term)
  expect_setequal(names(mod_outer[["priors"]]), c("time", "sex:time"))
  mu <- make_linpred_from_stored_draws(mod_inner,
                                       point = TRUE,
                                       rows = NULL)
  scale <- make_norm_scale(mod)
  outcome <- scale_norm_outcome(outcome = mod[["outcome"]], scale = scale)
  expect_equal(mod_outer[["outcome"]], outcome - mu)
  expect_true(mod_outer[["mean_disp"]] > 0)
})


## 'make_sd_obs' --------------------------------------------------------------

test_that("'make_sd_obs' works with Poisson, noise data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_noise(sd = 1)
  ans_obtained <- make_sd_obs(mod)
  ans_expected <- rep(1, times = nrow(data))
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_sd_obs' works with Poisson, no data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 5)
  formula <- deaths ~ age + time + sex
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  ans_obtained <- make_sd_obs(mod)
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
})

test_that("'make_sd_obs' works with binomial, no data model", {
  set.seed(0)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- round(0.5 * data[["popn"]])
  formula <- deaths ~ age + time + sex
  mod <- mod_binom(formula = formula,
                  data = data,
                  size = popn)
  ans_obtained <- make_sd_obs(mod)
  ans_expected <- NULL
  expect_equal(ans_obtained, ans_expected)
})


## 'model_descr' --------------------------------------------------------------

test_that("'model_descr' works with valid inputs", {
    expect_identical(model_descr(structure(1, class = "bage_mod_pois")), "Poisson")
    expect_identical(model_descr(structure(1, class = "bage_mod_binom")), "binomial")
    expect_identical(model_descr(structure(1, class = "bage_mod_norm")), "normal")
})


## 'n_draw' -------------------------------------------------------------------

test_that("'n_draw' works with mod_pois", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.4 * data[["popn"]])
    data[["income"]] <- rnorm(n = nrow(data))
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    expect_identical(n_draw(mod), 1000L)
    mod <- set_n_draw(mod, n_draw = 10)
    expect_identical(n_draw(mod), 10L)
})


## 'nm_distn' -----------------------------------------------------------------

test_that("'nm_distn' works with valid inputs", {
    expect_identical(nm_distn(structure(1, class = "bage_mod_pois")), "pois")
    expect_identical(nm_distn(structure(1, class = "bage_mod_binom")), "binom")
    expect_identical(nm_distn(structure(1, class = "bage_mod_norm")), "norm")
})


## 'print' --------------------------------------------------------------------

test_that("'print' works with mod_pois", {
    set.seed(0)
    data <- expand.grid(age = 0:1, time = 2000:2001, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.4 * data[["popn"]])
    data[["income"]] <- rnorm(n = nrow(data))
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_confidential_rr3() |>
      set_covariates(~ income) |>
      set_datamod_undercount(prob = data.frame(mean = 0.9, disp = 0.2))
    expect_snapshot(print(mod))
    ## don't use snapshot, since printed option includes timings, which can change
    capture.output(print(fit(mod)), file = NULL)
})

test_that("'print' leaves out the optimizer message, which 'computations' keeps", {
  set.seed(0)
  mod <- mod_pois(injuries ~ age + sex + year,
                  data = nzl_injuries,
                  exposure = popn) |>
    fit()
  out <- capture.output(print(mod))
  expect_true(any(grepl("converged", out)))
  expect_false(any(grepl("message", out)))
  expect_true("message" %in% names(computations(mod)))
})

test_that("'print' works with mod_pois - inner-outer fitting method", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.4 * data[["popn"]])
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    expect_snapshot(print(mod))
    ## don't use snapshot, since printed option includes timings, which can change
    capture.output(print(fit(mod,
                             method = "inner-outer",
                             vars_inner = "age")),
                   file = NULL)
})


## 'remove_covariates' --------------------------------------------------------

test_that("'remove_covariates' works", {
  data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
  data[["popn"]] <- seq_len(nrow(data))
  data[["deaths"]] <- rpois(n = nrow(data), lambda = 3)
  data[["income"]] <- rnorm(n = nrow(data))
  formula <- deaths ~ age:sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
  expect_true("formula_covariates" %in% names(mod))
  expect_true("covariates_nms" %in% names(mod))
  expect_identical(mod[["formula_covariates"]], NULL)
  expect_identical(mod[["covariates_nms"]], NULL)
  mod <- set_covariates(mod, ~ income)
  expect_equal(mod[["formula_covariates"]], ~ income)
  expect_equal(mod[["covariates_nms"]], "income")
  mod <- remove_covariates(mod)
  expect_true("formula_covariates" %in% names(mod))
  expect_true("covariates_nms" %in% names(mod))
  expect_identical(mod[["formula_covariates"]], NULL)
  expect_identical(mod[["covariates_nms"]], NULL)
})


## 'replicate_data' -----------------------------------------------------------

test_that("'replicate_data' works with mod_pois - has disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.4 * data[["popn"]])
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- fit(mod)
    set.seed(1)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], sd)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.01)
    set.seed(1)
    ans2 <- replicate_data(mod, condition_on = "expected")
    expect_equal(ans, ans2)
})

test_that("'replicate_data' works with mod_pois - no disp", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rpois(n = nrow(data), lambda = 0.4 * data[["popn"]])
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn) |>
      set_disp(mean = 0)
    mod <- fit(mod)
    ans <- replicate_data(mod, n = 99)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 100L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], sd)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.01)
})

test_that("'replicate_data' works with mod_pois, rr3 confidential", {
    set.seed(10)
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 1000)
    data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.1 * data[["popn"]])
    formula <- deaths ~ age + sex + time
    mod <- mod_pois(formula = formula,
                    data = data,
                    exposure = popn)
    mod <- set_confidential_rr3(mod)
    mod <- fit(mod)
    ans <- replicate_data(mod, n = 99)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 100L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], sd)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.1)
    expect_true(all(ans_fit[["deaths"]] %% 3 == 0))
})

test_that("'replicate_data' works with mod_pois, exposure datamodel", {
  set.seed(10)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.1 * data[["popn"]])
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_exposure(cv = 0.02) |>
    fit()
  ans <- replicate_data(mod)
  expect_identical(names(ans), c(".replicate", names(data)))
  expect_identical(nrow(ans), nrow(data) * 20L)
  tab <- tapply(ans[["deaths"]], ans[[".replicate"]], sd)
  expect_true(var(tab) > 0)
  ans_fit <- replicate_data(mod, condition_on = "fitted")
  expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.02)
})


test_that("'replicate_data' works with mod_pois, noise datamodel", {
  set.seed(10)
  data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
  data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.1 * data[["popn"]])
  formula <- deaths ~ age + sex + time
  mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn) |>
    set_disp(mean = 0) |>
    set_datamod_noise(sd = 2) |>
    fit()
  ans <- replicate_data(mod)
  expect_identical(names(ans), c(".replicate", names(data)))
  expect_identical(nrow(ans), nrow(data) * 20L)
  tab <- tapply(ans[["deaths"]], ans[[".replicate"]], sd)
  expect_true(var(tab) > 0)
  ans_fit <- replicate_data(mod, condition_on = "fitted")
  expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.02)
})


test_that("'replicate_data' works with mod_binom - has disp", {
    set.seed(0)
    data <- expand.grid(age = 0:29, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn)
    mod <- fit(mod)
    set.seed(1)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], mean)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.01)
    set.seed(1)
    ans2 <- replicate_data(mod, condition_on = "expected")
    expect_equal(ans, ans2)
})

test_that("'replicate_data' works with mod_binom - no disp", {
    set.seed(0)
    data <- expand.grid(age = 0:29, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn) |>
      set_disp(mean = 0)
    mod <- fit(mod)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], mean)
    expect_true(var(tab) > 0)
})

test_that("'replicate_data' works with mod_binom, rr3 ", {
    set.seed(0)
    data <- expand.grid(age = 0:29, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- 3 * rbinom(n = nrow(data), size = data[["popn"]], prob = 0.1)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn)
    mod <- set_confidential_rr3(mod)
    mod <- fit(mod)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], mean)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.03)
    expect_true(all(ans_fit[["deaths"]] %% 3 == 0))
})

test_that("'replicate_data' works with mod_binom, undercount data model ", {
    set.seed(0)
    data <- expand.grid(age = 0:29, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn) |>
      set_datamod_undercount(prob = data.frame(mean = 0.9, disp = 0.001)) |>
      fit()
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], mean)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.03)
})

test_that("'replicate_data' works with mod_binom, rr3, disp 0", {
    set.seed(0)
    data <- expand.grid(age = 0:2, time = 2000:2002, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- 3 * rbinom(n = nrow(data), size = data[["popn"]], prob = 0.1)
    formula <- deaths ~ age + sex + time
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn)
    mod <- set_disp(mod, mean = 0)
    mod <- set_confidential_rr3(mod)
    mod <- fit(mod)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    tab <- tapply(ans[["deaths"]], ans[[".replicate"]], mean)
    expect_true(var(tab) > 0)
    ans_fit <- replicate_data(mod, condition_on = "fitted")
    expect_equal(mean(ans_fit[["deaths"]]), mean(ans[["deaths"]]), tolerance = 0.03)
    expect_true(all(ans_fit[["deaths"]] %% 3 == 0))
})

test_that("'replicate_data' works with mod_norm", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["income"]] <- rnorm(n = nrow(data), mean = 100, sd = 2)
    data[["w"]] <- runif(n = nrow(data), min = 500, max = 1000)
    formula <- income ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = w)
    mod <- set_prior(mod, age ~ N())
    mod <- set_prior(mod, time ~ N())
    mod <- fit(mod)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    expect_equal(ans[["income"]][ans[[".replicate"]] == "Original"], data[["income"]])
    expect_equal(mean(ans[["income"]][ans[[".replicate"]] == "Original"]),
                 mean(ans[["income"]][ans[[".replicate"]] == "Replicate 1"]),
                 tolerance = 0.1)
    expect_equal(mad(ans[["income"]][ans[[".replicate"]] == "Original"]),
                 mad(ans[["income"]][ans[[".replicate"]] == "Replicate 1"]),
                 tolerance = 0.2)
    tab <- tapply(ans[["income"]], ans[[".replicate"]], mean)
    expect_false(any(duplicated(tab)))
    expect_warning(replicate_data(mod, condition_on = "expected"),
                   "Ignoring value for `condition_on`.")
})

test_that("'replicate_data' works with mod_norm, noise data model", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["income"]] <- rnorm(n = nrow(data), mean = 100, sd = 2)
    data[["w"]] <- runif(n = nrow(data), min = 500, max = 1000)
    formula <- income ~ age + sex + time
    mod <- mod_norm(formula = formula,
                    data = data,
                    weights = w)
    mod <- set_prior(mod, age ~ N())
    mod <- set_prior(mod, time ~ N())
    mod <- set_datamod_noise(mod, sd = 2)
    mod <- fit(mod)
    ans <- replicate_data(mod)
    expect_identical(names(ans), c(".replicate", names(data)))
    expect_identical(nrow(ans), nrow(data) * 20L)
    expect_equal(ans[["income"]][ans[[".replicate"]] == "Original"], data[["income"]])
    expect_equal(mean(ans[["income"]][ans[[".replicate"]] == "Original"]),
                 mean(ans[["income"]][ans[[".replicate"]] == "Replicate 1"]),
                 tolerance = 0.1)
    expect_equal(mad(ans[["income"]][ans[[".replicate"]] == "Original"]),
                 mad(ans[["income"]][ans[[".replicate"]] == "Replicate 1"]),
                 tolerance = 0.2)
    tab <- tapply(ans[["income"]], ans[[".replicate"]], mean)
    expect_false(any(duplicated(tab)))
    expect_warning(replicate_data(mod, condition_on = "expected"),
                   "Ignoring value for `condition_on`.")
})


## 'tidy' ---------------------------------------------------------------------

test_that("'tidy' works with valid inputs", {
    set.seed(0)
    data <- expand.grid(age = 0:9, time = 2000:2005, sex = c("F", "M"))
    data[["popn"]] <- rpois(n = nrow(data), lambda = 100)
    data[["deaths"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.3)
    formula <- deaths ~ age * sex
    mod <- mod_binom(formula = formula,
                    data = data,
                    size = popn)
    ans_unfit <- tidy(mod)
    expect_true(is.data.frame(ans_unfit))
    expect_identical(names(ans_unfit), c("term", "prior", "along",
                                         "n_par", "n_par_free"))
    mod_fitted <- fit(mod)
    ans_fitted <- tidy(mod_fitted)
    expect_true(is.data.frame(ans_fitted))
    expect_identical(names(ans_fitted), c("term", "prior", "along",
                                          "n_par", "n_par_free",
                                          "std_dev"))
})


## NA covariates --------------------------------------------------------------

test_that("augment, replicate_data give NA only for rows with NA covariates", {
  set.seed(0)
  data <- expand.grid(age = c("0-19", "20-39", "40-59", "60+"),
                      sex = c("F", "M"),
                      time = 2001:2005,
                      stringsAsFactors = FALSE)
  data[["popn"]] <- 1000
  data[["income"]] <- rnorm(nrow(data))
  data[["grp"]] <- sample(c("a", "b", "c"), nrow(data), replace = TRUE)
  data[["deaths"]] <- rpois(nrow(data), 10)
  data[["income"]][2] <- NA
  data[["grp"]][7] <- NA
  mods <- list(mod_pois(deaths ~ age + sex + time, data = data, exposure = popn),
               mod_binom(deaths ~ age + sex + time, data = data, size = popn),
               mod_norm(deaths ~ age + sex + time, data = data, weights = 1))
  for (mod in mods) {
    mod <- set_covariates(mod, ~ income + grp)
    mod <- set_n_draw(mod, n_draw = 10)
    expect_no_warning(aug_unfit <- augment(mod, quiet = TRUE))
    expect_identical(which(rvec::draws_any(is.na(aug_unfit[[".fitted"]]))), c(2L, 7L))
    mod <- fit(mod)
    expect_no_warning(aug <- augment(mod, quiet = TRUE))
    expect_identical(nrow(aug), nrow(data))
    expect_identical(which(rvec::draws_any(is.na(aug[[".fitted"]]))), c(2L, 7L))
    aug_rows <- augment(mod, rows = -2, quiet = TRUE)
    expect_identical(which(rvec::draws_any(is.na(aug_rows[[".fitted"]]))), 6L)
    expect_no_warning(rep <- replicate_data(mod, n = 2))
    expect_identical(nrow(rep), 3L * nrow(data))
  }
})


## Single-variable keys -------------------------------------------------------

test_that("augment and forecast work with POSIXct time variable", {
  set.seed(1)
  data <- expand.grid(age = c("0-19", "20-39", "40-59", "60+"),
                      sex = c("F", "M"),
                      time = 2001:2005,
                      stringsAsFactors = FALSE)
  data[["popn"]] <- 1000
  data[["deaths"]] <- rpois(nrow(data), 50)
  data[["time"]] <- as.POSIXct(paste0(data[["time"]], "-01-01"), tz = "UTC")
  mod <- mod_pois(deaths ~ age + sex + time, data = data, exposure = popn)
  mod <- set_n_draw(mod, n_draw = 10)
  mod <- fit(mod)
  aug <- augment(mod, quiet = TRUE)
  expect_false(anyNA(as.matrix(aug[[".expected"]])))
  fc <- forecast(mod, labels = as.POSIXct("2006-01-01", tz = "UTC"), quiet = TRUE)
  expect_false(anyNA(as.matrix(fc[[".expected"]])))
})

test_that("unfitted components and augment work with data model 'by' variable that is numeric", {
  set.seed(1)
  data <- expand.grid(age = c("0-4", "5-9", "10+"), time = 2011:2016)
  data[["popn"]] <- 500
  data[["y"]] <- rpois(nrow(data), 50)
  rate <- data.frame(time = 2011:2016, mean = 0.05, disp = 0.2)
  mod <- mod_pois(y ~ age + time, data = data, exposure = popn)
  mod <- set_datamod_overcount(mod, rate = rate)
  mod <- set_n_draw(mod, n_draw = 10)
  expect_no_error(components(mod, quiet = TRUE))
  aug <- augment(mod, quiet = TRUE)
  expect_identical(nrow(aug), nrow(data))
})


test_that("'fit' passes 'max_jitter' to inner-outer method", {
  set.seed(0)
  data <- expand.grid(age = 0:4, time = 2001:2005, reg = c("a", "b"))
  data[["popn"]] <- 1000
  data[["deaths"]] <- rpois(nrow(data), 20)
  mod <- mod_pois(deaths ~ age + time + reg, data = data, exposure = popn)
  local_mocked_bindings(fit_inner_outer = function(mod, optimizer, quiet, vars_inner,
                                                   max_jitter, start_oldpar) max_jitter)
  expect_identical(fit(mod, method = "inner-outer", max_jitter = 0.5), 0.5)
})


test_that("'forecast' with quiet = TRUE does not show progress messages", {
  data <- data.frame(time = 2001:2010, popn = 1000, y = 50:59)
  mod <- fit(mod_pois(y ~ time, data = data, exposure = popn))
  local_mocked_bindings(is_not_testing_or_snapshot = function() TRUE)
  expect_no_message(forecast(mod, labels = 2011, quiet = TRUE))
  expect_message(forecast(mod, labels = 2011, quiet = FALSE), "for future values")
})


test_that("normal models give NA, without warnings, for rows with weight 0", {
  set.seed(1)
  data <- expand.grid(age = c("0-4", "5-9", "10+"), time = 2011:2016)
  data[["y"]] <- rnorm(nrow(data), 5)
  data[["wt"]] <- 1
  data[["wt"]][2] <- 0
  mod <- mod_norm(y ~ age + time, data = data, weights = wt)
  mod <- set_n_draw(mod, n_draw = 10)
  data_unfit <- data
  data_unfit[["y"]] <- NULL
  mod_unfit <- mod_norm(y ~ age + time, data = data_unfit, weights = wt)
  mod_unfit <- set_n_draw(mod_unfit, n_draw = 10)
  expect_no_warning(aug <- augment(mod_unfit, quiet = TRUE))
  expect_identical(which(rvec::draws_any(is.na(aug[["y"]]))), 2L)
  mod <- fit(mod)
  expect_no_warning(rep <- replicate_data(mod, n = 2))
  y_rep <- rep[["y"]][rep[[".replicate"]] != "Original"]
  expect_identical(which(is.na(y_rep)), c(2L, nrow(data) + 2L))
})

test_that("Poisson models give NA, without warnings, in 'replicate_data' for rows with NA exposure", {
  set.seed(1)
  data <- expand.grid(age = c("0-4", "5-9", "10+"), time = 2011:2016)
  data[["popn"]] <- 500
  data[["y"]] <- rpois(nrow(data), 50)
  data[["popn"]][2] <- NA
  mod <- fit(mod_pois(y ~ age + time, data = data, exposure = popn))
  expect_no_warning(rep <- replicate_data(mod, n = 2))
  y_rep <- rep[["y"]][rep[[".replicate"]] != "Original"]
  expect_identical(which(is.na(y_rep)), c(2L, nrow(data) + 2L))
})


test_that("'fit' does not aggregate normal models with repeated cells", {
  set.seed(0)
  data <- expand.grid(rep = 1:3, age = c("a", "b"), time = 2001:2003)
  data[["wt"]] <- rep(c(1, 10), length.out = nrow(data))
  data[["y"]] <- rnorm(nrow(data))
  mod <- mod_norm(y ~ age + time, data = data, weights = wt)
  expect_identical(nrow(make_data_processed(mod)), nrow(data))
  mod <- fit(mod)
  aug <- augment(mod, quiet = TRUE)
  expect_identical(nrow(aug), nrow(data))
})
