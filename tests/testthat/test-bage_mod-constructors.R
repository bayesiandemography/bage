
## 'mod_pois' -----------------------------------------------------------------

test_that("'mod_pois' works with valid inputs - with exposure", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- rev(seq_len(nrow(data)))
    formula <- deaths ~ age:sex + time
    ans_obtained <- mod_pois(formula = formula,
                             data = data,
                             exposure = popn)
    expect_s3_class(ans_obtained, "bage_mod_pois")
    expect_s3_class(ans_obtained, "bage_mod")
    set.seed(0)
    ans_noquote <- mod_pois(formula = formula,
                            data = data,
                            exposure = popn)
    set.seed(0)
    ans_withquote <- mod_pois(formula = formula,
                              data = data,
                              exposure = "popn")
    expect_identical(ans_noquote, ans_withquote)
    set.seed(0)
    ans_squote <- mod_pois(formula = formula,
                           data = data,
                           exposure = 'popn')
    expect_identical(ans_noquote, ans_squote)
})

test_that("'mod_pois' works with valid inputs - no exposure", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- rev(seq_len(nrow(data)))
    formula <- deaths ~ age:sex + time
    ans_obtained <- mod_pois(formula = formula,
                             data = data,
                             exposure = NULL)
    expect_s3_class(ans_obtained, "bage_mod_pois")
    ans_obtained <- mod_pois(formula = formula,
                             data = data,
                             exposure = NULL)
    expect_s3_class(ans_obtained, "bage_mod_pois")
})

test_that("'mod_pois' works with valid inputs - no response variable", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    formula <- deaths ~ age:sex + time
    ans_obtained <- mod_pois(formula = formula,
                             data = data,
                             exposure = NULL)
    expect_s3_class(ans_obtained, "bage_mod_pois")
})

test_that("'mod_pois' gives correct error when no exposure specified", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- rev(seq_len(nrow(data)))
    formula <- deaths ~ age:sex + time
    expect_error(mod_pois(formula = formula,
                          data = data),
                 "Argument `exposure` is missing, with no default.")
})

test_that("'mod_pois' rejects a formula for exposure", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- rev(seq_len(nrow(data)))
    formula <- deaths ~ age:sex + time
    expect_error(mod_pois(formula = formula,
                          data = data,
                          exposure = ~popn),
                 "`exposure` not found in `data`")
})


## 'mod_binom' ----------------------------------------------------------------

test_that("'mod_binom' works with valid inputs", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- round(data[["popn"]] / 3)
    formula <- deaths ~ age:sex + time
    ans_obtained <- mod_binom(formula = formula,
                              data = data,
                              size = popn)
    expect_s3_class(ans_obtained, "bage_mod_binom")
    expect_s3_class(ans_obtained, "bage_mod")
    set.seed(0)
    ans_noquote <- mod_binom(formula = formula,
                             data = data,
                             size = popn)
    set.seed(0)
    ans_withquote <- mod_binom(formula = formula,
                               data = data,
                               size = "popn")
    expect_identical(ans_noquote, ans_withquote)
})

test_that("'mod_binom' works with no response", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    formula <- deaths ~ age:sex + time
    ans_obtained <- mod_binom(formula = formula,
                              data = data,
                              size = popn)
    expect_s3_class(ans_obtained, "bage_mod_binom")
    expect_s3_class(ans_obtained, "bage_mod")
})

test_that("'mod_binom' gives correct error when no size supplied", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- round(data[["popn"]] / 3)
    formula <- deaths ~ age:sex + time
    expect_error(mod_binom(formula = formula,
                           data = data),
                 "Argument `size` is missing, with no default.")
})

test_that("'mod_binom' rejects a formula for size", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["deaths"]] <- round(data[["popn"]] / 3)
    formula <- deaths ~ age:sex + time
    expect_error(mod_binom(formula = formula,
                           data = data,
                           size = ~popn),
                 "`size` not found in `data`")
})


## 'mod_norm' -----------------------------------------------------------------

test_that("'mod_norm' works with valid inputs - with weights", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["income"]] <- rnorm(nrow(data))
    formula <- income ~ age:sex + time
    ans_obtained <- mod_norm(formula = formula,
                             data = data,
                             weights = popn)
    expect_s3_class(ans_obtained, "bage_mod_norm")
    expect_s3_class(ans_obtained, "bage_mod")
    set.seed(0)
    ans_noquote <- mod_norm(formula = formula,
                            data = data,
                            weights = popn)
    set.seed(0)
    ans_withquote <- mod_norm(formula = formula,
                              data = data,
                              weights = "popn")
    expect_identical(ans_noquote, ans_withquote)
})

test_that("'mod_norm' rejects a formula for weights", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["income"]] <- rnorm(nrow(data))
    formula <- income ~ age:sex + time
    expect_error(mod_norm(formula = formula,
                          data = data,
                          weights = ~popn),
                 "`weights` not found in `data`")
})

test_that("'mod_norm' works with valid inputs - no weights", {
  data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
  data[["popn"]] <- seq_len(nrow(data))
  data[["income"]] <- rnorm(nrow(data))
  formula <- income ~ age:sex + time
  ans_obtained <- mod_norm(formula = formula,
                           data = data)
  expect_s3_class(ans_obtained, "bage_mod_norm")
  ans_obtained <- mod_norm(formula = formula,
                           data = data,
                           weights = NULL)
  expect_s3_class(ans_obtained, "bage_mod_norm")
  ans_obtained <- mod_norm(formula = formula,
                           data = data)
  expect_s3_class(ans_obtained, "bage_mod_norm")
})

test_that("'mod_norm' works with valid inputs - no response", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    formula <- income ~ age:sex + time
    ans_obtained <- mod_norm(formula = formula,
                             data = data)
    expect_s3_class(ans_obtained, "bage_mod_norm")
})

test_that("'mod_norm' keeps a constant outcome on the original scale", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["income"]] <- 3
    formula <- income ~ age:sex + time
    ans_obtained <- mod_norm(formula = formula,
                             data = data)
    expect_true(all(ans_obtained[["outcome"]] == 3))
    scale <- make_norm_scale(ans_obtained)
    expect_identical(scale[["outcome_mean"]], 3)
    expect_identical(scale[["outcome_sd"]], 1)
})

test_that("'mod_norm' works with no values for outcome variable", {
    data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
    data[["popn"]] <- seq_len(nrow(data))
    data[["income"]] <- NA
    formula <- income ~ age:sex + time
    ans_obtained <- mod_norm(formula = formula,
                             data = data)
    expect_s3_class(ans_obtained, "bage_mod_norm")
    expect_true(all(is.na(ans_obtained[["outcome"]])))
    scale <- make_norm_scale(ans_obtained)
    expect_identical(scale[["outcome_mean"]], 0)
    expect_identical(scale[["outcome_sd"]], 1)
})


## 'mod_helper' ---------------------------------------------------------------

test_that("'mod_pois' warns when character age labels are out of age order", {
  data <- expand.grid(age = c("0-4", "5-9", "10-14"), time = 2001:2003,
                      stringsAsFactors = FALSE)
  data[["popn"]] <- 10
  data[["deaths"]] <- 1
  expect_no_warning(mod_pois(deaths ~ age + time, data = data, exposure = popn))
  data_sorted <- data[order(data[["age"]]), ]
  expect_warning(mod_pois(deaths ~ age + time, data = data_sorted, exposure = popn),
                 "Age labels in `age` are not in age order\\.")
})

test_that("'mod_pois' orders Date time levels by value, whatever the row order", {
  data <- expand.grid(age = 0:2, time = as.Date(c("2001-01-01", "2002-01-01", "2003-01-01")))
  data[["popn"]] <- 10
  data[["deaths"]] <- 1
  data <- data[c(9:1), ]
  mod <- mod_pois(deaths ~ age + time, data = data, exposure = popn)
  expect_identical(mod[["dimnames_terms"]][["time"]][["time"]],
                   c("2001-01-01", "2002-01-01", "2003-01-01"))
})

test_that("'mod_helper' works with valid inputs", {
  data <- expand.grid(age = 0:2, time = 2000:2001, sex = 1:2)
  data[["popn"]] <- seq_len(nrow(data))
  data[["income"]] <- rnorm(nrow(data))
  formula <- income ~ age:sex + time
  ans <- mod_helper(formula = formula,
                    data = data,
                    n_draw = 5L)
  expect_identical(ans[["n_draw"]], 5L)
  expect_identical(length(names(ans)), length(ans))
  expect_false(any(duplicated(names(ans))))
})
