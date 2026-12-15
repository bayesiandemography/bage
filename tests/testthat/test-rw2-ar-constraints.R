test_that("RW2 AR priors index free effects along the requested dimension", {
  layouts <- list(list(time = 1:6),
                  list(age = 1:3, time = 1:6),
                  list(region = 1:3, year = 1:6, sex = 1:2))
  for (constructor in list(RW2_AR, RW2_AR1)) {
    for (sd in c(0, 1)) {
      for (con in c("none", "by")) {
        for (dn in layouts) {
          along <- if ("year" %in% names(dn)) "year" else "time"
          prior <- constructor(sd = sd, con = con, along = along)
          i_along <- match(along, names(dn))
          dim_free <- lengths(dn)
          if (con == "by")
            dim_free[-i_along] <- dim_free[-i_along] - 1L
          indices <- array(seq_len(prod(dim_free)) - 1L, dim = dim_free)
          expected <- aperm(indices, c(i_along, seq_along(dn)[-i_along]))
          dim(expected) <- c(6L, prod(dim_free[-i_along]))
          obtained <- make_matrix_along_by_effectfree(prior, dn, "time", "age", "sex")
          expect_identical(obtained, expected)
          n_ar <- if (sd == 0) 5L * ncol(expected) else length(expected)
          expect_identical(length_hyperrandfree(prior, dn, "time", "age", "sex"),
                           n_ar)
        }
      }
    }
  }
})

test_that("RW2 AR trends and errors reconstruct constrained effects", {
  set.seed(1)
  dn <- list(age = 1:3, time = 1:6, sex = 1:2)
  for (constructor in list(RW2_AR, RW2_AR1)) {
    for (sd in c(0, 1)) {
      for (con in c("none", "by")) {
        prior <- constructor(sd = sd, con = con)
        transform <- make_matrix_effectfree_effect(prior, dn, "time", "age", "sex")
        effectfree <- rvec::rnorm_rvec(n = ncol(transform), n_draw = 3)
        n_ar <- if (con == "by") 12L else 36L
        if (sd == 0)
          n_ar <- (n_ar %/% 6L) * 5L
        hyperrandfree <- rvec::rnorm_rvec(n = n_ar, n_draw = 3)
        components <- make_hyperrand_one(prior, hyperrandfree, effectfree,
                                         dn, "time", "age", "sex")
        expect_length(components, 72L)
        if (length(components) != 72L)
          next
        trend <- components[1:36]
        error <- components[37:72]
        expect_equal(trend + error, transform %*% effectfree)
        for (i_draw in 1:3) {
          a_trend <- array(as.matrix(trend)[, i_draw], dim = lengths(dn))
          a_error <- array(as.matrix(error)[, i_draw], dim = lengths(dn))
          if (sd == 0)
            expect_equal(as.numeric(a_trend[, 1, ]), rep(0, 6))
          if (con == "by") {
            for (margin in list(c(2, 3), c(1, 2))) {
              expect_equal(as.numeric(apply(a_trend, margin, sum)),
                           rep(0, prod(lengths(dn)[margin])))
              expect_equal(as.numeric(apply(a_error, margin, sum)),
                           rep(0, prod(lengths(dn)[margin])))
            }
          }
        }
      }
    }
  }
})

test_that("RW2 AR priors give finite TMB objectives with interaction constraints", {
  set.seed(2)
  data <- expand.grid(age = 1:3, time = 1:6)
  data[["popn"]] <- rep(100, nrow(data))
  data[["deaths"]] <- rpois(nrow(data), 10)
  mod <- mod_pois(deaths ~ age * time, data = data, exposure = popn)
  for (formula in list(age:time ~ RW2_AR(),
                        age:time ~ RW2_AR(con = "by"),
                        age:time ~ RW2_AR(sd = 0),
                        age:time ~ RW2_AR(sd = 0, con = "by"),
                        age:time ~ RW2_AR1(),
                        age:time ~ RW2_AR1(con = "by"),
                        age:time ~ RW2_AR1(sd = 0),
                        age:time ~ RW2_AR1(sd = 0, con = "by"))) {
    mod_prior <- set_prior(mod, formula)
    f <- TMB::MakeADFun(data = make_fit_data(mod_prior, aggregate = FALSE),
                        parameters = make_fit_parameters(mod_prior),
                        map = make_fit_map(mod_prior),
                        DLL = "bage",
                        random = make_fit_random(mod_prior),
                        silent = TRUE)
    tryCatch({
      expect_true(is.finite(f[["fn"]]()))
      expect_true(all(is.finite(f[["gr"]]())))
    }, finally = TMB::FreeADFun(f))
  }
})
