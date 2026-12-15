
## All priors (but very small datasets)

testthat::skip_on_cran()

# Local data keep age and time lengths unequal without changing other tests.
make_all_priors_mod_pois <- function(use_interaction = FALSE) {
  data <- expand.grid(age = 0:4, time = 2021:2026,
                      KEEP.OUT.ATTRS = FALSE)
  data[["popn"]] <- runif(n = nrow(data), min = 1, max = 100)
  data[["deaths"]] <- 3 * rpois(n = nrow(data), lambda = 0.2 * data[["popn"]])
  formula <- if (use_interaction) deaths ~ age * time else deaths ~ age + time
  mod_pois(formula = formula, data = data, exposure = popn) |>
    set_prior(time ~ RW(s = 0.05))
}

# Check values as well as return types, including every posterior draw.
expect_all_priors_components <- function(mod, comp) {
  expect_true(all(is.finite(as.matrix(comp[[".fitted"]]))))
  for (term in names(mod[["priors"]])) {
    dn <- mod[["dimnames_terms"]][[term]]
    if (length(dn) == 0L)
      next
    prior <- mod[["priors"]][[term]]
    comp_term <- comp[comp[["term"]] == term, ]
    levels <- dimnames_to_levels(dn)
    get_component <- function(component) {
      rows <- comp_term[["component"]] == component
      expect_identical(comp_term[["level"]][rows], levels)
      comp_term[[".fitted"]][rows]
    }
    effect <- get_component("effect")
    values <- list(effect = effect)
    # SVD trend/error components describe coefficients, rather than effects.
    if (!startsWith(class(prior)[[1L]], "bage_prior_svd")) {
      parts <- intersect(c("trend", "season", "error"), comp_term[["component"]])
      if (length(parts) > 0L) {
        values_parts <- lapply(parts, get_component)
        names(values_parts) <- parts
        expect_equal(Reduce(`+`, values_parts), effect)
        values <- c(values, values_parts)
      }
    }
    if (identical(prior[["specific"]][["con"]], "by")) {
      i_along <- make_i_along(prior, dn, mod[["var_time"]], mod[["var_age"]])
      grid <- expand.grid(dn, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
      for (i_by in setdiff(seq_along(dn), i_along)) {
        group <- interaction(grid[-i_by], drop = TRUE)
        for (value in values) {
          totals <- rowsum(as.matrix(value), group)
          expect_equal(unname(totals), matrix(0, nrow(totals), ncol(totals)),
                       tolerance = 1e-8)
        }
      }
    }
  }
}

testthat::test_that("'ar main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ AR()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'ar interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ AR()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'ar interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ AR(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'ar1 main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ AR1()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'ar1 interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ AR1()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'ar1 interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ AR1(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwrandom main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwrandom interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwrandom interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwzero main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwzero interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwzero interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW(sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2random main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW2()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2random interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW2()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2random interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW2(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2zero main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW2(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2zero interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW2(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2zero interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW2(sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwrandom main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["term"]] == "time" & comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drwzero interaction, df, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW(sd = 0, con = "by", df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["term"]] == "age:time" & comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2random interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ DRW2(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["term"]] == "age:time" & comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'drw2zero main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ DRW2(sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["term"]] == "time" & comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'known main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ Known(c(0.1, 0, 0.1, 0, 0.1, 0))) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'known interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Known(values = rnorm(30))) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'lin main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ Lin()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'lin interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'lin interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linar main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ Lin_AR()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linar interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin_AR()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linar interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin_AR(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linex main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ Lin(s = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linex interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin(s = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'linex interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Lin(s = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'norm main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ N()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'norm interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ N()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'normfixed main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ NFix()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'normfixed interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ NFix()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandom main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandom interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandom interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandom main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandom interaction, df, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW(df = 4, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzero main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW(sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzero interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW(sd = 0, df = Inf)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasfix main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 0, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasvary interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 1, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasfix interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 0, sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasvary main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 1, sd = 0, df = Inf)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasfix main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 0, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasvary interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 1, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasfix interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 0, sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasvary main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 1, sd = 0, df = Inf)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  expect_true(any(comp[["component"]] == "season"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasfix main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasfix interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasfix interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasvary main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasvary interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwrandomseasvary interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(n_seas = 3, s_seas = 1, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzero main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzero interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzero interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW(sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasfix main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasfix interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasfix interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasvary main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasvary interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rwzeroseasvary interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW_Seas(sd = 0, n_seas = 3, s_seas = 1, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2infant main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(age ~ RW2_Infant(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["term"]] == "age" & comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2infant interaction, df, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Infant(con = "by", df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2infant main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(age ~ RW2_Infant()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2infant interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Infant()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2infant interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Infant(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2random main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2random interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2random interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2random main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2random interaction, df, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2(df = 4, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zero main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2(sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zero interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2(sd = 0, df = Inf)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomar main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_AR1(df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale_rw"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomar interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR(df = 4, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale_rw"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroar main effect, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_AR1(sd = 0, df = 2)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale_rw"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroar interaction, df", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR(sd = 0, df = Inf)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale_rw"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomar main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_AR1()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomar interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomar interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasfix main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasfix interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasfix interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasvary main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasvary interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 1)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2randomseasvary interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 1, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zero main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zero interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zero interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2(sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroar main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_AR1(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroar interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR(sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroar interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_AR(sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasfix main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasfix interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 0, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasfix interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 0, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasvary main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(time ~ RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasvary interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 1, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'rw2zeroseasvary interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ RW2_Seas(n_seas = 3, s_seas = 1, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'spline main effect", {
  set.seed(0)
  mod <- make_all_priors_mod_pois() |>
    set_prior(age ~ Sp()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'spline interaction", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Sp()) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'spline interaction, con = by", {
  set.seed(0)
  mod <- make_all_priors_mod_pois(use_interaction = TRUE) |>
    set_prior(age:time ~ Sp(con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_pois")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd main effect", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age ~ SVD(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd interaction", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_ar", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_AR(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_ar, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_AR(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwrandom", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwrandom, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwzero", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwzero, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2random", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2random, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2zero", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2zero, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwrandom, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drwzero, df, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW(CSA, sd = 0, con = "by", df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2random, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_drw2zero, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_DRW2(CSA, sd = 0, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_lin", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_Lin(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_lin, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_Lin(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_linex", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_Lin(CSA, s = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_linex, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_Lin(CSA, s = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwrandom", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwrandom, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwrandom, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwzero, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA, sd = 0, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwzero", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rwzero, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW(CSA, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2random", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2random, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2random, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2zero, df", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA, sd = 0, df = 4)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  expect_true(any(comp[["component"]] == "hyper" & comp[["level"]] == "scale"))
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2zero", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA, sd = 0)) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})

testthat::test_that("'svd_rw2zero, con = by", {
  set.seed(0)
  data <- expand.grid(age = 5:14, sex = c("Female", "Male"), time = 2020:2026)
  data[["popn"]] <- rpois(n = nrow(data), lambda = 100) + 10
  data[["attendance"]] <- rbinom(n = nrow(data), size = data[["popn"]], prob = 0.8)
  mod <- mod_binom(attendance ~ age * time + sex,
                   data = data,
                   size = popn) |>
    set_prior(age:time ~ SVD_RW2(CSA, sd = 0, con = "by")) |>
    fit()
  expect_s3_class(mod, "bage_mod_binom")
  comp <- components(mod)
  expect_s3_class(comp, "tbl_df")
  expect_all_priors_components(mod, comp)
  fc <- forecast(mod, labels = 2027:2028)
  expect_s3_class(fc, "tbl_df")
  expect_true(all(is.finite(as.matrix(fc[[".fitted"]]))))
  rep <- replicate_data(mod, n = 2)
  expect_s3_class(rep, "tbl_df")
})
