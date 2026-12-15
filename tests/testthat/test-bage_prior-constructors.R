
## User-visible constructors --------------------------------------------------

test_that("'AR' works with valid inputs", {
  expect_identical(AR(n_coef = 3),
                   new_bage_prior_ar(n_coef = 3L,
                                     shape1 = 5,
                                     shape2 = 5,
                                     min = -1,
                                     max = 1,
                                     scale = 1,
                                     along = NULL,
                                     con = "none",
                                     nm = "AR"))
  expect_identical(AR(n_coef = 1, s = 0.01, shape1 = 2, shape2 = 3,
                      along = "age", con = "by"),
                   new_bage_prior_ar(n_coef = 1L,
                                     shape1 = 2,
                                     shape2 = 3,
                                     min = -1,
                                     max = 1,
                                     scale = 0.01,
                                     along = "age",
                                     con = "by",
                                     nm = "AR"))
})

test_that("'AR1' works with valid inputs", {
  expect_identical(AR1(),
                   new_bage_prior_ar(n_coef = 1L,
                                     shape1 = 5,
                                     shape2 = 5,
                                     min = 0.8,
                                     max = 0.98,
                                     scale = 1,
                                     along = NULL,
                                     con = "none",
                                     nm = "AR1"))
})

test_that("'AR1' throws current error when min >= max", {
    expect_error(AR1(min = 0.8, max = 0.8),
                 "`max` is less than or equal to `min`")
})

test_that("'AR1' allows bounds of -1 and 1 and rejects values outside", {
    expect_s3_class(AR1(min = -1, max = 0.9), "bage_prior_ar")
    expect_s3_class(AR1(min = 0, max = 1), "bage_prior_ar")
    expect_s3_class(AR1(min = -1, max = 1), "bage_prior_ar")
    expect_error(AR1(min = -1.00001, max = 0.9),
                 "`min` is less than -1.")
    expect_error(AR1(min = 0, max = 1.00001),
                 "`max` is greater than 1.")
    expect_s3_class(AR1(min = -0.5, max = 0.5), "bage_prior_ar")
})


test_that("'DRW' works with valid inputs", {
  expect_identical(DRW(),
                   new_bage_prior_drwrandom(scale = 1,
                                            sd = 1,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = 0.8,
                                            max = 0.98,
                                            along = NULL,
                                            con = "none",
                                            df = NULL))
  expect_identical(DRW(s = 0.3,
                       sd = 0.2,
                       min = 0,
                       con = "by",
                       along = "reg"),
                   new_bage_prior_drwrandom(scale = 0.3,
                                            sd = 0.2,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = 0,
                                            max = 0.98,
                                            along = "reg",
                                            con = "by",
                                            df = NULL))
  expect_identical(DRW(sd = 0),
                   new_bage_prior_drwzero(scale = 1,
                                          shape1 = 5,
                                          shape2 = 5,
                                          min = 0.8,
                                          max = 0.98,
                                          along = NULL,
                                          con = "none",
                                          df = NULL))
  expect_identical(DRW(s = 0.3,
                       sd = 0,
                       min = 0,
                       con = "by",
                       along = "reg"),
                   new_bage_prior_drwzero(scale = 0.3,
                                          shape1 = 5,
                                          shape2 = 5,
                                          min = 0,
                                          max = 0.98,
                                          along = "reg",
                                          con = "by",
                                          df = NULL))
})

test_that("'DRW2' works with valid inputs", {
  expect_identical(DRW2(),
                   new_bage_prior_drw2random(scale = 1,
                                             sd = 1,
                                             sd_slope = 1,
                                             shape1 = 5,
                                             shape2 = 5,
                                             min = 0.8,
                                             max = 0.98,
                                             along = NULL,
                                             con = "none",
                                             df = NULL))
  expect_identical(DRW2(s = 0.3,
                        sd = 0.2,
                        min = 0,
                        con = "by",
                        along = "reg"),
                   new_bage_prior_drw2random(scale = 0.3,
                                             sd = 0.2,
                                             sd_slope = 1,
                                             shape1 = 5,
                                             shape2 = 5,
                                             min = 0,
                                             max = 0.98,
                                             along = "reg",
                                             con = "by",
                                             df = NULL))
  expect_identical(DRW2(sd = 0),
                   new_bage_prior_drw2zero(scale = 1,
                                           sd_slope = 1,
                                           shape1 = 5,
                                           shape2 = 5,
                                           min = 0.8,
                                           max = 0.98,
                                           along = NULL,
                                           con = "none",
                                           df = NULL))
  expect_identical(DRW2(s = 0.3,
                        sd = 0,
                        min = 0,
                        con = "by",
                        along = "reg"),
                   new_bage_prior_drw2zero(scale = 0.3,
                                           sd_slope = 1,
                                           shape1 = 5,
                                           shape2 = 5,
                                           min = 0,
                                           max = 0.98,
                                           along = "reg",
                                           con = "by",
                                           df = NULL))
})

test_that("'DRW' and 'DRW2' allow bounds of -1 and 1 and reject values outside", {
  expect_s3_class(DRW(min = -1, max = 0.9), "bage_prior_drwrandom")
  expect_s3_class(DRW(min = 0, max = 1), "bage_prior_drwrandom")
  expect_s3_class(DRW2(min = -1, max = 0.9), "bage_prior_drw2random")
  expect_s3_class(DRW2(sd = 0, min = 0, max = 1), "bage_prior_drw2zero")
  expect_error(DRW(min = -1.00001, max = 0.9),
               "`min` is less than -1.")
  expect_error(DRW2(max = 1.00001),
               "`max` is greater than 1.")
})

test_that("'Known' works with valid inputs", {
    expect_identical(Known(values = 1:3),
                     new_bage_prior_known(values = as.double(1:3)))
})

test_that("'Known' throws correct error with invalid inputs", {
  expect_error(Known("a"),
               "`values` is non-numeric.")
  expect_error(Known(numeric()),
               "`values` has length 0.")
  expect_error(Known(c(1, NA)),
               "`values` has NA.")
  expect_error(Known(c(1, Inf)),
               "`values` has non-finite value.")
})

test_that("'Lin' works with valid inputs", {
  expect_identical(Lin(),
                   new_bage_prior_lin(scale = 1,
                                      mean_slope = 0,
                                      sd_slope = 1,
                                      along = NULL,
                                      con = "none"))
  expect_identical(Lin(s = 0.3,
                       sd_slope = 0.1,
                       mean = 0.2,
                       along = "reg",
                       con = "by"),
                   new_bage_prior_lin(scale = 0.3,
                                      mean_slope = 0.2,
                                      sd_slope = 0.1,
                                      along = "reg",
                                      con = "by"))
})

test_that("'Lin' works with s = 0", {
  expect_identical(Lin(s = 0),
                   new_bage_prior_linex(mean_slope = 0,
                                        sd_slope = 1,
                                        along = NULL,
                                        con = "none"))
  expect_identical(Lin(s = 0,
                       sd_slope = 0.1,
                       mean = 0.2,
                       along = "reg",
                       con = "by"),
                   new_bage_prior_linex(mean_slope = 0.2,
                                        sd_slope = 0.1,
                                        along = "reg",
                                        con = "by"))
})

test_that("'Lin_AR' works with valid inputs", {
  expect_identical(Lin_AR(),
                   new_bage_prior_linar(n_coef = 2L,
                                        mean_slope = 0,
                                        sd_slope = 1,
                                        shape1 = 5,
                                        shape2 = 5,
                                        min = -1,
                                        max = 1,
                                        scale = 1,
                                        along = NULL,
                                        con = "none",
                                        nm = "Lin_AR"))
  expect_identical(Lin_AR(s = 0.3, shape2 = 2, mean_slope = -0.02, con = "by", sd_slope = 0.1),
                   new_bage_prior_linar(n_coef = 2L,
                                        mean_slope = -0.02,
                                        sd_slope = 0.1,
                                        shape1 = 5,
                                        shape2 = 2,
                                        min = -1,
                                        max = 1,
                                        scale = 0.3,
                                        along = NULL,
                                        con = "by",
                                        nm = "Lin_AR"))
})

test_that("'Lin_AR1' allows bounds of -1 and 1 and rejects values outside", {
  expect_s3_class(Lin_AR1(min = -1, max = 0.9), "bage_prior_linar")
  expect_s3_class(Lin_AR1(min = 0, max = 1), "bage_prior_linar")
  expect_error(Lin_AR1(min = -1.00001, max = 0.9),
               "`min` is less than -1.")
  expect_error(Lin_AR1(max = 1.00001),
               "`max` is greater than 1.")
  expect_s3_class(Lin_AR1(min = -0.5, max = 0.5), "bage_prior_linar")
})

test_that("'Lin_AR1' works with valid inputs", {
  expect_identical(Lin_AR1(),
                   new_bage_prior_linar(n_coef = 1L,
                                        mean_slope = 0,
                                        sd_slope = 1,
                                        shape1 = 5,
                                        shape2 = 5,
                                        min = 0.8,
                                        max = 0.98,
                                        scale = 1,
                                        along = NULL,
                                        con = "none",
                                        nm = "Lin_AR1"))
  expect_identical(Lin_AR1(s = 0.3, sd_slope = 0.1, con = "by", mean_slope = 2L),
                   new_bage_prior_linar(n_coef = 1L,
                                        mean_slope = 2,
                                        sd_slope = 0.1,
                                        shape1 = 5,
                                        shape2 = 5,
                                        min = 0.8,
                                        max = 0.98,
                                        scale = 0.3,
                                        along = NULL,
                                        con = "by",
                                        nm = "Lin_AR1"))
})

test_that("'N' works with valid inputs", {
    expect_identical(N(), new_bage_prior_norm(scale = 1))
})

test_that("'NFix' works with valid inputs", {
    expect_identical(NFix(), new_bage_prior_normfixed(sd = 1))
})

test_that("'RW' works with valid inputs", {
  expect_identical(RW(),
                   new_bage_prior_rwrandom(scale = 1,
                                           sd = 1,
                                           along = NULL,
                                           con = "none",
                                           df = NULL))
  expect_identical(RW(s = 0.3,
                      sd = 0.2,
                      con = "by",
                      along = "reg"),
                   new_bage_prior_rwrandom(scale = 0.3,
                                           sd = 0.2,
                                           along = "reg",
                                           con = "by",
                                           df = NULL))
  expect_identical(RW(sd = 0),
                   new_bage_prior_rwzero(scale = 1, along = NULL, con = "none", df = NULL))
  expect_identical(RW(s = 0.3,
                      sd = 0,
                      con = "by",
                      along = "reg"),
                   new_bage_prior_rwzero(scale = 0.3,
                                         along = "reg",
                                         con = "by",
                                         df = NULL))
})


test_that("'RW' works with valid inputs - df", {
  expect_identical(RW(df = 4L),
                   new_bage_prior_rwrandom(scale = 1,
                                           sd = 1,
                                           along = NULL,
                                           con = "none",
                                           df = 4))
  expect_identical(RW(sd = 0, df = Inf),
                   new_bage_prior_rwzero(scale = 1,
                                         along = NULL,
                                         con = "none",
                                         df = Inf))
})

test_that("'RW' throws expected error with invalid df", {
  expect_error(RW(df = 0),
               "`df` is 0.")
  expect_error(RW(df = "a"),
               "`df` has class <character>.")
})

test_that("'SVD_RW' works with valid inputs - df", {
  expect_identical(SVD_RW(HMD, df = 3),
                   new_bage_prior_svd_rwrandom(HMD,
                                               v = NULL,
                                               nm_ssvd = "HMD",
                                               n_comp = 3L,
                                               indep = TRUE,
                                               scale = 1,
                                               sd = 1,
                                               con = "none",
                                               df = 3))
  expect_identical(SVD_RW(HMD, sd = 0, df = 3),
                   new_bage_prior_svd_rwzero(HMD,
                                             v = NULL,
                                             nm_ssvd = "HMD",
                                             n_comp = 3L,
                                             indep = TRUE,
                                             scale = 1,
                                             con = "none",
                                             df = 3))
  expect_error(SVD_RW(HMD, df = -1),
               "`df` is -1.")
})


test_that("'RW2' works with valid inputs - df", {
  expect_identical(RW2(df = 4L),
                   new_bage_prior_rw2random(scale = 1,
                                            sd = 1,
                                            sd_slope = 1,
                                            along = NULL,
                                            con = "none",
                                            df = 4))
  expect_identical(RW2(sd = 0, df = Inf),
                   new_bage_prior_rw2zero(scale = 1,
                                          sd_slope = 1,
                                          along = NULL,
                                          con = "none",
                                          df = Inf))
  expect_error(RW2(df = NA_real_),
               "`df` is NA.")
})

test_that("'SVD_RW2' works with valid inputs - df", {
  expect_identical(SVD_RW2(HMD, df = 3),
                   new_bage_prior_svd_rw2random(HMD,
                                                v = NULL,
                                                nm_ssvd = "HMD",
                                                n_comp = 3L,
                                                indep = TRUE,
                                                scale = 1,
                                                sd = 1,
                                                sd_slope = 1,
                                                con = "none",
                                                df = 3))
  expect_identical(SVD_RW2(HMD, sd = 0, df = 3),
                   new_bage_prior_svd_rw2zero(HMD,
                                              v = NULL,
                                              nm_ssvd = "HMD",
                                              n_comp = 3L,
                                              indep = TRUE,
                                              scale = 1,
                                              sd_slope = 1,
                                              con = "none",
                                              df = 3))
  expect_error(SVD_RW2(HMD, df = 1:2),
               "`df` has length 2.")
})

test_that("'RW_Seas' works with valid inputs", {
  expect_identical(RW_Seas(n_seas = 2, s_seas = 0),
                   new_bage_prior_rwrandomseasfix(n_seas = 2L,
                                                  sd_seas = 1,
                                                  scale = 1,
                                                  sd = 1,
                                                  along = NULL,
                                                  con = "none",
                                                  df = NULL))
  expect_identical(RW_Seas(s = 0.3, sd_seas = 0.15, n_seas = 12, s_seas = 0.1, along = "reg",
                           con = "by", sd = 0.4),
                   new_bage_prior_rwrandomseasvary(n_seas = 12L,
                                                   scale_seas = 0.1,
                                                   sd_seas = 0.15,
                                                   scale = 0.3,
                                                   sd = 0.4,
                                                   along = "reg",
                                                   con = "by",
                                                   df = NULL))
  expect_identical(RW_Seas(n_seas = 2, s_seas = 0, sd = 0),
                   new_bage_prior_rwzeroseasfix(n_seas = 2L,
                                                sd_seas = 1,
                                                scale = 1,
                                                along = NULL,
                                                con = "none",
                                                df = NULL))
  expect_identical(RW_Seas(s = 0.3, sd_seas = 0.15, n_seas = 12, s_seas = 0.1, along = "reg",
                           con = "by", sd = 0),
                   new_bage_prior_rwzeroseasvary(n_seas = 12L,
                                                 scale_seas = 0.1,
                                                 sd_seas = 0.15,
                                                 scale = 0.3,
                                                 along = "reg",
                                                 con = "by",
                                                 df = NULL))
})

test_that("'RW2' works with valid inputs", {
  expect_identical(RW2(),
                   new_bage_prior_rw2random(scale = 1,
                                            sd = 1,
                                            sd_slope = 1,
                                            along = NULL,
                                            con = "none",
                                            df = NULL))
  expect_identical(RW2(sd_slope = 0.1, s = 0.3, sd = 0.5, along = "reg", con = "by"),
                   new_bage_prior_rw2random(scale = 0.3,
                                            sd = 0.5,
                                            sd_slope = 0.1,
                                            along = "reg",
                                            con = "by",
                                            df = NULL))
  expect_identical(RW2(sd = 0),
                   new_bage_prior_rw2zero(scale = 1,
                                          sd_slope = 1,
                                          along = NULL,
                                          con = "none",
                                          df = NULL))
  expect_identical(RW2(sd_slope = 0.1, s = 0.3, sd = 0, along = "reg", con = "by"),
                   new_bage_prior_rw2zero(scale = 0.3,
                                          sd_slope = 0.1,
                                          along = "reg",
                                          con = "by",
                                          df = NULL))
})

test_that("'RW2_Infant' works with valid inputs", {
  expect_identical(RW2_Infant(),
                   new_bage_prior_rw2infant(scale = 1,
                                            sd_slope = 1,
                                            con = "none",
                                            df = NULL))
  expect_identical(RW2_Infant(sd_slope = 0.1, s = 0.3, con = "by"),
                   new_bage_prior_rw2infant(scale = 0.3,
                                            sd_slope = 0.1,
                                            con = "by",
                                            df = NULL))
  expect_identical(RW2_Infant(df = 4L),
                   new_bage_prior_rw2infant(scale = 1,
                                            sd_slope = 1,
                                            con = "none",
                                            df = 4))
  expect_error(RW2_Infant(df = 0), "`df` is 0.")
})

test_that("'RW2_AR' works with valid inputs", {
  expect_identical(RW2_AR(),
                   new_bage_prior_rw2randomar(scale_rw = 1,
                                              sd = 1,
                                              sd_slope = 1,
                                              n_coef = 2L,
                                              shape1 = 5,
                                              shape2 = 5,
                                              min = -1,
                                              max = 1,
                                              scale_ar = 1,
                                              along = NULL,
                                              con = "none",
                                              nm = "RW2_AR",
                                              df = NULL))
  expect_identical(RW2_AR(sd_slope = 0.1,
                          s_rw = 0.3,
                          sd = 0.5,
                          shape2 = 3,
                          s_ar = 0.5,
                          n_coef = 3,
                          along = "reg",
                          con = "by"),
                   new_bage_prior_rw2randomar(scale_rw = 0.3,
                                              sd = 0.5,
                                              sd_slope = 0.1,
                                              n_coef = 3L,
                                              shape1 = 5,
                                              shape2 = 3,
                                              min = -1,
                                              max = 1,
                                              scale_ar = 0.5,
                                              along = "reg",
                                              con = "by",
                                              nm = "RW2_AR",
                                              df = NULL))
  expect_identical(RW2_AR1(sd_slope = 0.1,
                           s_rw = 0.3,
                           sd = 0.5,
                           shape2 = 3,
                           s_ar = 0.5,
                           along = "reg",
                           con = "by"),
                   new_bage_prior_rw2randomar(scale_rw = 0.3,
                                              sd = 0.5,
                                              sd_slope = 0.1,
                                              n_coef = 1L,
                                              shape1 = 5,
                                              shape2 = 3,
                                              min = 0.8,
                                              max = 0.98,
                                              scale_ar = 0.5,
                                              along = "reg",
                                              con = "by",
                                              nm = "RW2_AR1",
                                              df = NULL))
  expect_identical(RW2_AR(sd = 0),
                   new_bage_prior_rw2zeroar(scale_rw = 1,
                                            sd_slope = 1,
                                            n_coef = 2L,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = -1,
                                            max = 1,
                                            scale_ar = 1,
                                            along = NULL,
                                            con = "none",
                                            nm = "RW2_AR",
                                            df = NULL))
  expect_identical(RW2_AR(sd_slope = 0.1,
                          s_rw = 0.3,
                          sd = 0,
                          along = "reg",
                          con = "by"),
                   new_bage_prior_rw2zeroar(scale_rw = 0.3,
                                            sd_slope = 0.1,
                                            n_coef = 2L,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = -1,
                                            max = 1,
                                            scale_ar = 1,
                                            along = "reg",
                                            con = "by",
                                            nm = "RW2_AR",
                                            df = NULL))
})


test_that("'RW2_Seas' works with valid inputs", {
  expect_identical(RW2_Seas(n_seas = 2, s_seas = 0),
                   new_bage_prior_rw2randomseasfix(n_seas = 2L,
                                                   sd_seas = 1,
                                                   scale = 1,
                                                   sd = 1,
                                                   sd_slope = 1,
                                                   along = NULL,
                                                   con = "none",
                                                   df = NULL))
  expect_identical(RW2_Seas(s = 0.3, n_seas = 12, sd_seas = 0.5,
                            s_seas = 0.1, along = "reg", sd_slope = 0.2,
                            con = "by", sd = 0.4),
                   new_bage_prior_rw2randomseasvary(n_seas = 12L,
                                                    scale_seas = 0.1,
                                                    sd_seas = 0.5,
                                                    scale = 0.3,
                                                    sd = 0.4,
                                                    sd_slope = 0.2,
                                                    along = "reg",
                                                    con = "by",
                                                    df = NULL))
  expect_identical(RW2_Seas(n_seas = 2, s_seas = 0, sd = 0),
                   new_bage_prior_rw2zeroseasfix(n_seas = 2L,
                                                   sd_seas = 1,
                                                   scale = 1,
                                                   sd_slope = 1,
                                                   along = NULL,
                                                   con = "none",
                                                   df = NULL))
  expect_identical(RW2_Seas(s = 0.3, n_seas = 12, sd_seas = 0.5,
                            s_seas = 0.1, along = "reg", sd_slope = 0.2,
                            con = "by", sd = 0),
                   new_bage_prior_rw2zeroseasvary(n_seas = 12L,
                                                    scale_seas = 0.1,
                                                    sd_seas = 0.5,
                                                    scale = 0.3,
                                                    sd_slope = 0.2,
                                                    along = "reg",
                                                    con = "by",
                                                    df = NULL))
})

test_that("'Sp' works with valid inputs", {
  expect_identical(Sp(),
                   new_bage_prior_spline(n_comp = NULL,
                                         scale = 1,
                                         sd = 1,
                                         sd_slope = 1,
                                         along = NULL,
                                         con = "none"))
  expect_identical(Sp(n_comp = 6,
                      sd = 0.2,
                      sd_slope = 0.3,
                      s = 3,
                      along = "time",
                      con = "by"),
                   new_bage_prior_spline(n_comp = 6L,
                                         scale = 3,
                                         sd = 0.2,
                                         sd_slope = 0.3,
                                         along = "time",
                                         con = "by"))
})

test_that("'SVD' works with valid inputs", {
    expect_identical(SVD(HMD),
                     new_bage_prior_svd(HMD,
                                        v = NULL,
                                        nm_ssvd = "HMD",
                                        indep = TRUE,
                                        n_comp = 3L))
    expect_identical(SVD(HMD, n_comp = 2, v = "v2025"),
                     new_bage_prior_svd(HMD,
                                        v = "v2025",
                                        nm_ssvd = "HMD",
                                        indep = TRUE,
                                        n_comp = 2L))
    expect_identical(SVD(HMD, n_comp = 4, indep = FALSE),
                     new_bage_prior_svd(HMD,
                                        v = NULL,
                                        nm_ssvd = "HMD",
                                        indep = FALSE,
                                        n_comp = 4L))
})

test_that("'SVD' throws correct error when n_comp is too high", {
  expect_error(SVD(HMD, n_comp = 11),
               "`n_comp` larger than number of components of `ssvd`.")
})

test_that("'SVD_AR' works with valid inputs", {
  expect_identical(SVD_AR(HMD, n_coef = 3),
                   new_bage_prior_svd_ar(HMD,
                                         v = NULL,
                                         nm_ssvd = "HMD",
                                         n_comp = 3L,
                                         indep = TRUE,
                                         n_coef = 3L,
                                         scale = 1,
                                         min = -1,
                                         max = 1,
                                         shape1 = 5,
                                         shape2 = 5,
                                         con = "none",
                                         nm = "SVD_AR"))
  expect_identical(SVD_AR(LFP, n_comp = 2, indep = FALSE, n_coef = 1, s = 0.01,
                          con = "by", v = "v2025",
                          shape1 = 3),
                   new_bage_prior_svd_ar(LFP,
                                         v = "v2025",
                                         nm_ssvd = "LFP",
                                         n_comp = 2L,
                                         indep = FALSE,
                                         n_coef = 1L,
                                         min = -1,
                                         max = 1,
                                         shape1 = 3,
                                         shape2 = 5,
                                         scale = 0.01,
                                         con = "by",
                                         nm = "SVD_AR"))
})

test_that("'SVD_AR1' works with valid inputs", {
  expect_identical(SVD_AR1(HMD),
                   new_bage_prior_svd_ar(HMD,
                                         v = NULL,
                                         nm_ssvd = "HMD",
                                         n_comp = 3L,
                                         indep = TRUE,
                                         n_coef = 1L,
                                         scale = 1,
                                         shape1 = 5,
                                         shape2 = 5,
                                         min = 0.8,
                                         max = 0.98,
                                         con = "none",
                                         nm = "SVD_AR1"))
  expect_identical(SVD_AR1(LFP, n_comp = 2, max = 0.9, s = 0.01, 
                           con = "by"),
                   new_bage_prior_svd_ar(LFP,
                                         v = NULL,
                                         nm_ssvd = "LFP",
                                         n_comp = 2L,
                                         indep = TRUE,
                                         n_coef = 1L,
                                         shape1 = 5,
                                         shape2 = 5,
                                         min = 0.8,
                                         max = 0.9,
                                         scale = 0.01,
                                         con = "by",
                                         nm = "SVD_AR1"))
})

test_that("'SVD_DRW' works with valid inputs - random", {
  expect_identical(SVD_DRW(HMD),
                   new_bage_prior_svd_drwrandom(HMD,
                                               v = NULL,
                                               nm_ssvd = "HMD",
                                               n_comp = 3L,
                                               indep = TRUE,
                                               scale = 1,
                                               sd = 1,
                                               shape1 = 5,
                                               shape2 = 5,
                                               min = 0.8,
                                               max = 0.98,
                                               con = "none",
                                               df = NULL))
  expect_identical(SVD_DRW(LFP, v = "v2025",
                           n_comp = 2, sd = 0.3, s = 0.01, indep = F,
                           con = "by", shape2 = 2, min = 0.9),
                   new_bage_prior_svd_drwrandom(LFP,
                                               v = "v2025",
                                               nm_ssvd = "LFP",
                                               n_comp = 2L,
                                               indep = FALSE,
                                               scale = 0.01,
                                               sd = 0.3,
                                               shape1 = 5,
                                               shape2 = 2,
                                               min = 0.9,
                                               max = 0.98,
                                               con = "by",
                                               df = NULL))
})

test_that("'SVD_DRW' works with valid inputs - zero", {
  expect_identical(SVD_DRW(HMD, sd = 0),
                   new_bage_prior_svd_drwzero(HMD,
                                              v = NULL,
                                              nm_ssvd = "HMD",
                                              n_comp = 3L,
                                              indep = TRUE,
                                              scale = 1,
                                              shape1 = 5,
                                              shape2 = 5,
                                              min = 0.8,
                                              max = 0.98,
                                              con = "none",
                                              df = NULL))
  expect_identical(SVD_DRW(LFP, v = "v2025",
                           n_comp = 2, sd = 0, s = 0.01, indep = F,
                           con = "by", shape2 = 2, min = 0.9),
                   new_bage_prior_svd_drwzero(LFP,
                                              v = "v2025",
                                              nm_ssvd = "LFP",
                                              n_comp = 2L,
                                              indep = FALSE,
                                              scale = 0.01,
                                              shape1 = 5,
                                              shape2 = 2,
                                              min = 0.9,
                                              max = 0.98,
                                              con = "by",
                                              df = NULL))
})

test_that("'SVD_DRW2' works with valid inputs - random", {
  expect_identical(SVD_DRW2(HMD),
                   new_bage_prior_svd_drw2random(HMD,
                                                 v = NULL,
                                                 nm_ssvd = "HMD",
                                                 n_comp = 3L,
                                                 indep = TRUE,
                                                 scale = 1,
                                                 sd = 1,
                                                 sd_slope = 1,
                                                 shape1 = 5,
                                                 shape2 = 5,
                                                 min = 0.8,
                                                 max = 0.98,
                                                 con = "none",
                                                 df = NULL))
  expect_identical(SVD_DRW2(LFP, v = "v2025",
                            n_comp = 2, sd = 0.3, s = 0.01, indep = F,
                            con = "by", shape2 = 2, min = 0.9,
                            sd_slope = 0.1),
                   new_bage_prior_svd_drw2random(LFP,
                                                 v = "v2025",
                                                 nm_ssvd = "LFP",
                                                 n_comp = 2L,
                                                 indep = FALSE,
                                                 scale = 0.01,
                                                 sd = 0.3,
                                                 sd_slope = 0.1,
                                                 shape1 = 5,
                                                 shape2 = 2,
                                                 min = 0.9,
                                                 max = 0.98,
                                                 con = "by",
                                                 df = NULL))
})

test_that("'SVD_DRW2' works with valid inputs - zero", {
  expect_identical(SVD_DRW2(HMD, sd = 0),
                   new_bage_prior_svd_drw2zero(HMD,
                                               v = NULL,
                                               nm_ssvd = "HMD",
                                               n_comp = 3L,
                                               indep = TRUE,
                                               scale = 1,
                                               sd_slope = 1,
                                               shape1 = 5,
                                               shape2 = 5,
                                               min = 0.8,
                                               max = 0.98,
                                               con = "none",
                                               df = NULL))
  expect_identical(SVD_DRW2(LFP, v = "v2025",
                            n_comp = 2, sd = 0, s = 0.01, indep = F,
                            con = "by", shape2 = 2, sd_slope = 0.5,
                            min = 0.9),
                   new_bage_prior_svd_drw2zero(LFP,
                                               v = "v2025",
                                               nm_ssvd = "LFP",
                                               n_comp = 2L,
                                               indep = FALSE,
                                               scale = 0.01,
                                               sd_slope = 0.5,
                                               shape1 = 5,
                                               shape2 = 2,
                                               min = 0.9,
                                               max = 0.98,
                                               con = "by",
                                               df = NULL))
})

test_that("'DRW' and 'DRW2' work with valid inputs - df", {
  expect_identical(DRW(df = 4L),
                   new_bage_prior_drwrandom(scale = 1,
                                            sd = 1,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = 0.8,
                                            max = 0.98,
                                            along = NULL,
                                            con = "none",
                                            df = 4))
  expect_identical(DRW(sd = 0, df = Inf),
                   new_bage_prior_drwzero(scale = 1,
                                          shape1 = 5,
                                          shape2 = 5,
                                          min = 0.8,
                                          max = 0.98,
                                          along = NULL,
                                          con = "none",
                                          df = Inf))
  expect_identical(DRW2(df = 1),
                   new_bage_prior_drw2random(scale = 1,
                                             sd = 1,
                                             sd_slope = 1,
                                             shape1 = 5,
                                             shape2 = 5,
                                             min = 0.8,
                                             max = 0.98,
                                             along = NULL,
                                             con = "none",
                                             df = 1))
  expect_identical(DRW2(sd = 0, df = 3),
                   new_bage_prior_drw2zero(scale = 1,
                                           sd_slope = 1,
                                           shape1 = 5,
                                           shape2 = 5,
                                           min = 0.8,
                                           max = 0.98,
                                           along = NULL,
                                           con = "none",
                                           df = 3))
  expect_error(DRW(df = 0), "`df` is 0.")
  expect_error(DRW2(df = NA_real_), "`df` is NA.")
})

test_that("'SVD_DRW' and 'SVD_DRW2' work with valid inputs - df", {
  expect_identical(SVD_DRW(HMD, df = 3),
                   new_bage_prior_svd_drwrandom(HMD,
                                                v = NULL,
                                                nm_ssvd = "HMD",
                                                n_comp = 3L,
                                                indep = TRUE,
                                                scale = 1,
                                                sd = 1,
                                                shape1 = 5,
                                                shape2 = 5,
                                                min = 0.8,
                                                max = 0.98,
                                                con = "none",
                                                df = 3))
  expect_identical(SVD_DRW(HMD, sd = 0, df = Inf),
                   new_bage_prior_svd_drwzero(HMD,
                                              v = NULL,
                                              nm_ssvd = "HMD",
                                              n_comp = 3L,
                                              indep = TRUE,
                                              scale = 1,
                                              shape1 = 5,
                                              shape2 = 5,
                                              min = 0.8,
                                              max = 0.98,
                                              con = "none",
                                              df = Inf))
  expect_identical(SVD_DRW2(HMD, df = 4L),
                   new_bage_prior_svd_drw2random(HMD,
                                                 v = NULL,
                                                 nm_ssvd = "HMD",
                                                 n_comp = 3L,
                                                 indep = TRUE,
                                                 scale = 1,
                                                 sd = 1,
                                                 sd_slope = 1,
                                                 shape1 = 5,
                                                 shape2 = 5,
                                                 min = 0.8,
                                                 max = 0.98,
                                                 con = "none",
                                                 df = 4))
  expect_identical(SVD_DRW2(HMD, sd = 0, df = 2),
                   new_bage_prior_svd_drw2zero(HMD,
                                               v = NULL,
                                               nm_ssvd = "HMD",
                                               n_comp = 3L,
                                               indep = TRUE,
                                               scale = 1,
                                               sd_slope = 1,
                                               shape1 = 5,
                                               shape2 = 5,
                                               min = 0.8,
                                               max = 0.98,
                                               con = "none",
                                               df = 2))
  expect_error(SVD_DRW(HMD, df = -1), "`df` is -1.")
  expect_error(SVD_DRW2(HMD, df = 1:2), "`df` has length 2.")
})

test_that("'SVD_AR1', 'SVD_DRW', and 'SVD_DRW2' allow bounds of -1 and 1 and reject values outside", {
  expect_s3_class(SVD_AR1(HMD, min = -1, max = 0.9), "bage_prior_svd_ar")
  expect_s3_class(SVD_AR1(HMD, min = 0, max = 1), "bage_prior_svd_ar")
  expect_s3_class(SVD_DRW(HMD, min = -1, max = 0.9), "bage_prior_svd_drwrandom")
  expect_s3_class(SVD_DRW(HMD, min = 0, max = 1), "bage_prior_svd_drwrandom")
  expect_s3_class(SVD_DRW(HMD, sd = 0, min = -1, max = 0.9), "bage_prior_svd_drwzero")
  expect_s3_class(SVD_DRW2(HMD, min = -1, max = 0.9), "bage_prior_svd_drw2random")
  expect_s3_class(SVD_DRW2(HMD, sd = 0, min = 0, max = 1), "bage_prior_svd_drw2zero")
  expect_error(SVD_AR1(HMD, min = -1.00001),
               "`min` is less than -1.")
  expect_error(SVD_DRW2(HMD, max = 1.00001),
               "`max` is greater than 1.")
  expect_s3_class(SVD_AR1(HMD, min = -0.5, max = 0.5), "bage_prior_svd_ar")
  expect_s3_class(SVD_DRW(HMD, min = -0.5, max = 0.5), "bage_prior_svd_drwrandom")
  expect_s3_class(SVD_DRW(HMD, sd = 0, min = -0.5, max = 0.5), "bage_prior_svd_drwzero")
  expect_s3_class(SVD_DRW2(HMD, min = -0.5, max = 0.5), "bage_prior_svd_drw2random")
  expect_s3_class(SVD_DRW2(HMD, sd = 0, min = -0.5, max = 0.5), "bage_prior_svd_drw2zero")
})

test_that("'SVD_Lin' works with valid inputs - s > 0", {
  expect_identical(SVD_Lin(HMD),
                   new_bage_prior_svd_lin(HMD,
                                          v = NULL,
                                          nm_ssvd = "HMD",
                                          n_comp = 3L,
                                          indep = TRUE,
                                          scale = 1,
                                          mean_slope = 0,
                                          sd_slope = 1,
                                          con = "none"))
  expect_identical(SVD_Lin(LFP, v = "v2025",
                           n_comp = 2, sd_slope = 0.3,
                           s = 0.01, mean_slope = -1,
                           indep = F, con = "by"),
                   new_bage_prior_svd_lin(LFP,
                                          v = "v2025",
                                          nm_ssvd = "LFP",
                                          n_comp = 2L,
                                          indep = FALSE,
                                          scale = 0.01,
                                          mean_slope = -1,
                                          sd_slope = 0.3,
                                          con = "by"))
})

test_that("'SVD_Lin' works with valid inputs - s = 0", {
  expect_identical(SVD_Lin(HMD, s = 0),
                   new_bage_prior_svd_linex(HMD,
                                            v = NULL,
                                            nm_ssvd = "HMD",
                                            n_comp = 3L,
                                            indep = TRUE,
                                            mean_slope = 0,
                                            sd_slope = 1,
                                            con = "none"))
  expect_identical(SVD_Lin(LFP, v = "v2025",
                           n_comp = 2, sd_slope = 0.3,
                           s = 0, mean_slope = -1,
                           indep = F, con = "by"),
                   new_bage_prior_svd_linex(LFP,
                                            v = "v2025",
                                            nm_ssvd = "LFP",
                                            n_comp = 2L,
                                            indep = FALSE,
                                            mean_slope = -1,
                                            sd_slope = 0.3,
                                            con = "by"))
})

test_that("'SVD_RW' works with valid inputs - random", {
  expect_identical(SVD_RW(HMD),
                   new_bage_prior_svd_rwrandom(HMD,
                                               v = NULL,
                                               nm_ssvd = "HMD",
                                               n_comp = 3L,
                                               indep = TRUE,
                                               scale = 1,
                                               sd = 1,
                                               con = "none",
                                               df = NULL))
  expect_identical(SVD_RW(LFP, v = "v2025",
                          n_comp = 2, sd = 0.3, s = 0.01, indep = F, con = "by"),
                   new_bage_prior_svd_rwrandom(LFP,
                                               v = "v2025",
                                               nm_ssvd = "LFP",
                                               n_comp = 2L,
                                               indep = FALSE,
                                               scale = 0.01,
                                               sd = 0.3,
                                               con = "by",
                                               df = NULL))
})

test_that("'SVD_RW' works with valid inputs - zero", {
  expect_identical(SVD_RW(HMD, sd = 0),
                   new_bage_prior_svd_rwzero(HMD,
                                             v = NULL,
                                             nm_ssvd = "HMD",
                                             n_comp = 3L,
                                             indep = TRUE,
                                             scale = 1,
                                             con = "none",
                                             df = NULL))
  expect_identical(SVD_RW(LFP, v = "v2025",
                          n_comp = 2, sd = 0, s = 0.01, indep = F, con = "by"),
                   new_bage_prior_svd_rwzero(LFP,
                                             v = "v2025",
                                             nm_ssvd = "LFP",
                                             n_comp = 2L,
                                             indep = FALSE,
                                             scale = 0.01,
                                             con = "by",
                                             df = NULL))
})

test_that("'SVD_RW2' works with valid inputs - random", {
  expect_identical(SVD_RW2(HMD),
                   new_bage_prior_svd_rw2random(HMD,
                                                v = NULL,
                                                nm_ssvd = "HMD",
                                                n_comp = 3L,
                                                indep = TRUE,
                                                scale = 1,
                                                sd = 1,
                                                sd_slope = 1,
                                                con = "none",
                                                df = NULL))
  expect_identical(SVD_RW2(LFP, v = "v2025",
                           n_comp = 2, sd_slope = 0.2, sd = 0.4, s = 0.01, con = "by"),
                   new_bage_prior_svd_rw2random(LFP,
                                                v = "v2025",
                                                nm_ssvd = "LFP",
                                                n_comp = 2L,
                                                indep = TRUE,
                                                scale = 0.01,
                                                sd = 0.4,
                                                sd_slope = 0.2,
                                                con = "by",
                                                df = NULL))
})

test_that("'SVD_RW2' works with valid inputs - zero", {
  expect_identical(SVD_RW2(HMD, sd = 0),
                   new_bage_prior_svd_rw2zero(HMD,
                                              v = NULL,
                                              nm_ssvd = "HMD",
                                              n_comp = 3L,
                                              indep = TRUE,
                                              scale = 1,
                                              sd_slope = 1,
                                              con = "none",
                                              df = NULL))
  expect_identical(SVD_RW2(LFP, v = "v2025",
                           n_comp = 2, sd_slope = 0.2, s = 0.01, sd = 0,
                           con = "by"),
                   new_bage_prior_svd_rw2zero(LFP,
                                              v = "v2025",
                                              nm_ssvd = "LFP",
                                              n_comp = 2L,
                                              indep = TRUE,
                                              scale = 0.01,
                                              sd_slope = 0.2,
                                              con = "by",
                                              df = NULL))
})


## Internal constructors ------------------------------------------------------

test_that("'new_bage_prior_ar' works - AR interface", {
  obj <- new_bage_prior_ar(n_coef = 2L,
                           shape1 = 5,
                           shape2 = 5,
                           min = -1,
                           max = 1,
                           scale = 1.0,
                           along = NULL,
                           con = "by",
                           nm = "AR")
  expect_s3_class(obj, "bage_prior_ar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 1L)
  expect_identical(obj[["const"]],
                   c(shape1 = 5, shape2 = 5, min = -1, max = 1, scale = 1))
  expect_identical(obj[["specific"]], list(n_coef = 2L,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = -1,
                                      max = 1,
                                      scale = 1,
                                      along = NULL,
                                      con = "by",
                                      nm = "AR"))
})

test_that("'new_bage_prior_ar' works - AR1 interface", {
  obj <- new_bage_prior_ar(n_coef = 1L,
                           shape1 = 5,
                           shape2 = 5,
                           min = 0.8,
                           max = 0.98,
                           scale = 1.0,
                           along = NULL,
                           con = "none",
                           nm = "AR1")
  expect_s3_class(obj, "bage_prior_ar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 1L)
  expect_identical(obj[["const"]],
                   c(shape1 = 5,
                     shape2 = 5,
                     min = 0.8,
                     max = 0.98,
                     scale = 1))
  expect_identical(obj[["specific"]],
                   list(n_coef = 1L,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        nm = "AR1"))
})

test_that("'new_bage_prior_drwzero' works", {
  obj <- new_bage_prior_drwzero(scale = 1,
                                shape1 = 5,
                                shape2 = 5,
                                min = 0.8,
                                max = 0.98,
                                along = NULL,
                                con = "none",
                                df = NULL)
  expect_s3_class(obj, "bage_prior_drwzero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 27L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_drwrandom' works", {
  obj <- new_bage_prior_drwrandom(scale = 1,
                                  sd = 1,
                                  shape1 = 5,
                                  shape2 = 5,
                                  min = 0.8,
                                  max = 0.98,
                                  along = NULL,
                                  con = "none",
                                  df = NULL)
  expect_s3_class(obj, "bage_prior_drwrandom")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 28L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      sd = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_drw2zero' works", {
  obj <- new_bage_prior_drw2zero(scale = 1,
                                 sd_slope = 1,
                                 shape1 = 5,
                                 shape2 = 5,
                                 min = 0.8,
                                 max = 0.98,
                                 along = NULL,
                                 con = "none",
                                 df = NULL)
  expect_s3_class(obj, "bage_prior_drw2zero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 29L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      sd_slope = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_drw2random' works", {
  obj <- new_bage_prior_drw2random(scale = 1,
                                   sd = 1,
                                   sd_slope = 1,
                                   shape1 = 5,
                                   shape2 = 5,
                                   min = 0.8,
                                   max = 0.98,
                                   along = NULL,
                                   con = "none",
                                   df = NULL)
  expect_s3_class(obj, "bage_prior_drw2random")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 30L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      sd = 1,
                                      sd_slope = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_known' works", {
    obj <- new_bage_prior_known(values = 1.0)
    expect_s3_class(obj, "bage_prior_known")
    expect_s3_class(obj, "bage_prior")
    expect_identical(obj[["i_prior"]], 0L)
    expect_identical(obj[["const"]], 0)
    expect_identical(obj[["specific"]], list(values = 1.0))
})

test_that("'new_bage_prior_lin' works", {
  obj <- new_bage_prior_lin(scale = 1,
                            mean_slope = 0,
                            sd_slope = 1,
                            along = NULL,
                            con = "none")
  expect_s3_class(obj, "bage_prior_lin")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 2L)
  expect_identical(obj[["const"]], c(scale = 1, mean_slope = 0, sd_slope = 1))
  expect_identical(obj[["specific"]], list(scale = 1, mean_slope = 0, sd_slope = 1,
                                      along = NULL, con = "none"))
})

test_that("'new_bage_prior_linar' works - AR interface", {
  obj <- new_bage_prior_linar(n_coef = 2L,
                              mean_slope = 0,
                              sd_slope = 1,
                              shape1 = 5,
                              shape2 = 5,
                              min = -1,
                              max = 1,
                              scale = 1,
                              along = NULL,
                              con = "none",
                              nm = "Lin_AR")
  expect_s3_class(obj, "bage_prior_linar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 3L)
  expect_identical(obj[["const"]],
                   c(mean_slope = 0,
                     sd_slope = 1,
                     shape1 = 5,
                     shape2 = 5,
                     min = -1,
                     max = 1,
                     scale = 1))
  expect_identical(obj[["specific"]],
                   list(n_coef = 2L,
                        mean_slope = 0,
                        sd_slope = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = -1,
                        max = 1,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        nm = "Lin_AR"))
})

test_that("'new_bage_prior_linar' works - AR1 interface", {
  obj <- new_bage_prior_linar(n_coef = 1L,
                              mean_slope = 0,
                              sd_slope = 1,
                              shape1 = 5,
                              shape2 = 5,
                              min = 0.8,
                              max = 0.98,
                              scale = 1,
                              along = NULL,
                              con = "none",
                              nm = "Lin_AR1")
  expect_s3_class(obj, "bage_prior_linar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 3L)
  expect_identical(obj[["const"]], c(mean_slope = 0,
                                sd_slope = 1,
                                shape1 = 5,
                                shape2 = 5,
                                min = 0.8,
                                max = 0.98,
                                scale = 1))
  expect_identical(obj[["specific"]],
                   list(n_coef = 1L,
                        mean_slope = 0,
                        sd_slope = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        nm = "Lin_AR1"))
})

test_that("'new_bage_prior_linex' works", {
  obj <- new_bage_prior_linex(mean_slope = 0,
                              sd_slope = 1,
                              along = NULL,
                              con = "none")
  expect_s3_class(obj, "bage_prior_linex")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 17L)
  expect_identical(obj[["const"]], c(mean_slope = 0, sd_slope = 1))
  expect_identical(obj[["specific"]], list(mean_slope = 0, sd_slope = 1,
                                      along = NULL, con = "none"))
})

test_that("'new_bage_prior_norm' works", {
    obj <- new_bage_prior_norm(scale = 1)
    expect_s3_class(obj, "bage_prior_norm")
    expect_s3_class(obj, "bage_prior")
    expect_identical(obj[["i_prior"]], 4L)
    expect_identical(obj[["const"]], c(scale = 1.0))
    expect_identical(obj[["specific"]], list(scale = 1))
})

test_that("'new_bage_prior_normfixed' works", {
    obj <- new_bage_prior_normfixed(sd = 1)
    expect_s3_class(obj, "bage_prior_normfixed")
    expect_s3_class(obj, "bage_prior")
    expect_identical(obj[["i_prior"]], 5L)
    expect_identical(obj[["const"]], c(sd = 1.0))
    expect_identical(obj[["specific"]], list(sd = 1))
})

test_that("'RW_Seas' and 'RW2_Seas' work with valid inputs - df", {
  expect_identical(RW_Seas(n_seas = 2, s_seas = 0, df = 4L),
                   new_bage_prior_rwrandomseasfix(n_seas = 2L,
                                                  sd_seas = 1,
                                                  scale = 1,
                                                  sd = 1,
                                                  along = NULL,
                                                  con = "none",
                                                  df = 4))
  expect_identical(RW2_Seas(n_seas = 2, s_seas = 1, sd = 0, df = Inf),
                   new_bage_prior_rw2zeroseasvary(n_seas = 2L,
                                                  scale_seas = 1,
                                                  sd_seas = 1,
                                                  scale = 1,
                                                  sd_slope = 1,
                                                  along = NULL,
                                                  con = "none",
                                                  df = Inf))
  expect_error(RW_Seas(n_seas = 2, s_seas = 0, df = 0),
               "`df` is 0.")
  expect_error(RW2_Seas(n_seas = 2, s_seas = 0, df = "a"),
               "`df` has class")
})

test_that("'new_bage_prior_rwrandom' works", {
  obj <- new_bage_prior_rwrandom(scale = 1, sd = 1, along = NULL, con = "none", df = NULL)
  expect_s3_class(obj, "bage_prior_rwrandom")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 19L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      sd = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rwrandomseasfix' works", {
  obj <- new_bage_prior_rwrandomseasfix(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL)
  expect_s3_class(obj, "bage_prior_rwrandomseasfix")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 20L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rwrandomseasvary' works", {
  obj <- new_bage_prior_rwrandomseasvary(n_seas = 4,
                                         scale_seas = 1,
                                         sd_seas = 1,
                                         scale = 1,
                                         sd = 1,
                                         along = NULL,
                                         con = "none",
                                         df = NULL)
  expect_s3_class(obj, "bage_prior_rwrandomseasvary")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 21L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(n_seas = 4,
                        scale_seas = 1,
                        sd_seas = 1,
                        scale = 1,
                        sd = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_rwzero' works", {
  obj <- new_bage_prior_rwzero(scale = 1, along = NULL, con = "none", df = NULL)
  expect_s3_class(obj, "bage_prior_rwzero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 6L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(scale = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rwzeroseasfix' works", {
  obj <- new_bage_prior_rwzeroseasfix(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL)
  expect_s3_class(obj, "bage_prior_rwzeroseasfix")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 10L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rwzeroseasvary' works", {
  obj <- new_bage_prior_rwzeroseasvary(n_seas = 4,
                                   scale_seas = 1,
                                   sd_seas = 1,
                                   scale = 1,
                                   along = NULL,
                                   con = "none",
                                   df = NULL)
  expect_s3_class(obj, "bage_prior_rwzeroseasvary")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 11L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(n_seas = 4,
                        scale_seas = 1,
                        sd_seas = 1,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_rw2infant' works", {
  obj <- new_bage_prior_rw2infant(scale = 1,
                                  sd_slope = 1,
                                  con = "none",
                                  df = NULL)
  expect_s3_class(obj, "bage_prior_rw2infant")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 18L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(scale = 1,
                        sd_slope = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_rw2random' works", {
  obj <- new_bage_prior_rw2random(scale = 1, sd = 1, sd_slope = 1, along = NULL, con = "none", df = NULL)
  expect_s3_class(obj, "bage_prior_rw2random")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 22L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(scale = 1,
                        sd = 1,
                        sd_slope = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'RW2_AR' and 'RW2_AR1' work with valid inputs - df", {
  expect_identical(RW2_AR(df = 4L),
                   new_bage_prior_rw2randomar(scale_rw = 1,
                                              sd = 1,
                                              sd_slope = 1,
                                              n_coef = 2L,
                                              shape1 = 5,
                                              shape2 = 5,
                                              min = -1,
                                              max = 1,
                                              scale_ar = 1,
                                              along = NULL,
                                              con = "none",
                                              nm = "RW2_AR",
                                              df = 4))
  expect_identical(RW2_AR1(sd = 0, df = Inf),
                   new_bage_prior_rw2zeroar(scale_rw = 1,
                                            sd_slope = 1,
                                            n_coef = 1L,
                                            shape1 = 5,
                                            shape2 = 5,
                                            min = 0.8,
                                            max = 0.98,
                                            scale_ar = 1,
                                            along = NULL,
                                            con = "none",
                                            nm = "RW2_AR1",
                                            df = Inf))
  expect_error(RW2_AR(df = -1), "`df` is -1.")
  expect_error(RW2_AR1(df = NA_real_), "`df` is NA.")
})

test_that("'RW2_AR1' allows bounds of -1 and 1 and rejects values outside", {
  expect_s3_class(RW2_AR1(min = -1, max = 0.9), "bage_prior_rw2randomar")
  expect_s3_class(RW2_AR1(min = 0, max = 1), "bage_prior_rw2randomar")
  expect_s3_class(RW2_AR1(sd = 0, min = -1, max = 0.9), "bage_prior_rw2zeroar")
  expect_s3_class(RW2_AR1(sd = 0, min = 0, max = 1), "bage_prior_rw2zeroar")
  expect_error(RW2_AR1(min = -1.00001),
               "`min` is less than -1.")
  expect_error(RW2_AR1(sd = 0, max = 1.00001),
               "`max` is greater than 1.")
  expect_s3_class(RW2_AR1(min = -0.5, max = 0.5), "bage_prior_rw2randomar")
  expect_s3_class(RW2_AR1(sd = 0, min = -0.5, max = 0.5), "bage_prior_rw2zeroar")
})

test_that("'new_bage_prior_rw2randomar' works", {
  obj <- new_bage_prior_rw2randomar(scale_rw = 1,
                                    sd = 1,
                                    sd_slope = 1,
                                    n_coef = 2L,
                                    shape1 = 5,
                                    shape2 = 5,
                                    min = -1,
                                    max = 1,
                                    scale_ar = 1,
                                    along = NULL,
                                    con = "none",
                                    nm = "RW2_AR",
                                    df = NULL)
  expect_s3_class(obj, "bage_prior_rw2randomar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 37L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(scale_rw = 1,
                        sd = 1,
                        sd_slope = 1,
                        n_coef = 2L,
                        shape1 = 5,
                        shape2 = 5,
                        min = -1,
                        max = 1,
                        scale_ar = 1,
                        along = NULL,
                        con = "none",
                        nm = "RW2_AR",
                        df = NULL))
})

test_that("'new_bage_prior_rw2randomseasfix' works", {
  obj <- new_bage_prior_rw2randomseasfix(n_seas = 4,
                                         sd_seas = 1,
                                         scale = 1,
                                         sd = 1,
                                         sd_slope = 1,
                                         along = NULL,
                                         con = "none",
                                         df = NULL)
  expect_s3_class(obj, "bage_prior_rw2randomseasfix")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 23L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd = 1,
                                      sd_slope = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rw2randomseasvary' works", {
  obj <- new_bage_prior_rw2randomseasvary(n_seas = 4,
                                          scale = 1,
                                          sd = 1,
                                          sd_slope = 1,
                                          scale_seas = 1,
                                          sd_seas = 1,
                                          along = NULL,
                                          con = "none",
                                          df = NULL)
  expect_s3_class(obj, "bage_prior_rw2randomseasvary")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 24L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      scale_seas = 1,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd = 1,
                                      sd_slope = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rw2zero' works", {
  obj <- new_bage_prior_rw2zero(scale = 1, sd_slope = 1, along = NULL, con = "none", df = NULL)
  expect_s3_class(obj, "bage_prior_rw2zero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 7L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(scale = 1,
                        sd_slope = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_rw2zeroar' works", {
  obj <- new_bage_prior_rw2zeroar(scale_rw = 1,
                                  sd_slope = 1,
                                  n_coef = 2L,
                                  shape1 = 5,
                                  shape2 = 5,
                                  min = -1,
                                  max = 1,
                                  scale_ar = 1,
                                  along = NULL,
                                  con = "none",
                                  nm = "RW2_AR",
                                  df = NULL)
  expect_s3_class(obj, "bage_prior_rw2zeroar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 38L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(scale_rw = 1,
                        sd_slope = 1,
                        n_coef = 2L,
                        shape1 = 5,
                        shape2 = 5,
                        min = -1,
                        max = 1,
                        scale_ar = 1,
                        along = NULL,
                        con = "none",
                        nm = "RW2_AR",
                        df = NULL))
})

test_that("'new_bage_prior_rw2zeroseasfix' works", {
  obj <- new_bage_prior_rw2zeroseasfix(n_seas = 4,
                                       sd_seas = 1,
                                       scale = 1,
                                       sd_slope = 1,
                                       along = NULL,
                                       con = "none",
                                       df = NULL)
  expect_s3_class(obj, "bage_prior_rw2zeroseasfix")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 12L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd_slope = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_rw2zeroseasvary' works", {
  obj <- new_bage_prior_rw2zeroseasvary(n_seas = 4,
                                        scale_seas = 1,
                                        sd_seas = 1,
                                        scale = 1,
                                        sd_slope = 1,
                                        along = NULL,
                                        con = "none",
                                        df = NULL)
  expect_s3_class(obj, "bage_prior_rw2zeroseasvary")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 13L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]], list(n_seas = 4,
                                      scale_seas = 1,
                                      sd_seas = 1,
                                      scale = 1,
                                      sd_slope = 1,
                                      along = NULL,
                                      con = "none",
                                      df = NULL))
})

test_that("'new_bage_prior_spline' works", {
  obj <- new_bage_prior_spline(n_comp = 10L,
                               scale = 1,
                               sd = 0.1,
                               sd_slope = 0.2,
                               along = NULL,
                               con = "none")
  expect_s3_class(obj, "bage_prior_spline")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 8L)
  expect_identical(obj[["const"]], c(scale = 1, sd = 0.1, sd_slope = 0.2))
  expect_identical(obj[["specific"]],
                   list(n_comp = 10L, scale = 1, sd = 0.1, sd_slope = 0.2,
                        along = NULL, con = "none"))
})

test_that("'new_bage_prior_svd' works", {
  obj <- new_bage_prior_svd(HMD,
                            v = NULL,
                            nm_ssvd = "HMD",
                            n_comp = 3L,
                            indep = TRUE)
  expect_s3_class(obj, "bage_prior_svd")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 9L)
  expect_identical(obj[["const"]], 0)
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = NULL,
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE))
  obj <- new_bage_prior_svd(HMD,
                            v = "v2025",
                            nm_ssvd = "HMD",
                            n_comp = 3L,
                            indep = FALSE)
  expect_s3_class(obj, "bage_prior_svd")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 9L)
  expect_identical(obj[["const"]], 0)
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = FALSE))
})

test_that("'new_bage_prior_svd_ar' works", {
  obj <- new_bage_prior_svd_ar(HMD,
                               v = NULL,
                               nm_ssvd = "HMD",
                               n_comp = 3L,
                               indep = TRUE,
                               n_coef = 2L,
                               scale = 1,
                               shape1 = 5,
                               shape2 = 5,
                               min = -1,
                               max = 1,
                               con = "none",
                               nm = "SVD_AR")
  expect_s3_class(obj, "bage_prior_svd_ar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 14L)
  expect_identical(obj[["const"]],
                   c(shape1 = 5,
                     shape2 = 5,
                     min = -1,
                     max = 1,
                     scale = 1))
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = NULL,
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        n_coef = 2L,
                        shape1 = 5,
                        shape2 = 5,
                        min = -1,
                        max = 1,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        nm = "SVD_AR"))
  obj <- new_bage_prior_svd_ar(HMD,
                               v = "v2025",
                               nm_ssvd = "HMD",
                               n_comp = 5L,
                               indep = FALSE,
                               n_coef = 1L,
                               scale = 0.5,
                               shape1 = 5,
                               shape2 = 5,
                               min = 0.8,
                               max = 0.98,
                               con = "none",
                               nm = "SVD_AR1")
  expect_s3_class(obj, "bage_prior_svd_ar")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 14L)
  expect_identical(obj[["const"]],
                   c(shape1 = 5,
                     shape2 = 5,
                     min = 0.8,
                     max = 0.98,
                     scale = 0.5))
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 5L,
                        indep = FALSE,
                        n_coef = 1L,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        scale = 0.5,
                        along = NULL,
                        con = "none",
                        nm = "SVD_AR1"))
})

test_that("'new_bage_prior_svd_drwrandom' works", {
  obj <- new_bage_prior_svd_drwrandom(HMD,
                                      v = "v2025",
                                      nm_ssvd = "HMD",
                                      n_comp = 3L,
                                      indep = TRUE,
                                      scale = 1,
                                      sd = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      con = "none",
                                      df = NULL)
  expect_s3_class(obj, "bage_prior_svd_drwrandom")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 33L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_drwzero' works", {
  obj <- new_bage_prior_svd_drwzero(HMD,
                                      v = "v2025",
                                      nm_ssvd = "HMD",
                                      n_comp = 3L,
                                      indep = TRUE,
                                      scale = 1,
                                      shape1 = 5,
                                      shape2 = 5,
                                      min = 0.8,
                                      max = 0.98,
                                      con = "none",
                                      df = NULL)
  expect_s3_class(obj, "bage_prior_svd_drwzero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 31L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_drw2random' works", {
  obj <- new_bage_prior_svd_drw2random(HMD,
                                       v = "v2025",
                                       nm_ssvd = "HMD",
                                       n_comp = 3L,
                                       indep = TRUE,
                                       scale = 1,
                                       sd = 1,
                                       sd_slope = 1,
                                       shape1 = 5,
                                       shape2 = 5,
                                       min = 0.8,
                                       max = 0.98,
                                       con = "none",
                                       df = NULL)
  expect_s3_class(obj, "bage_prior_svd_drw2random")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 34L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd = 1,
                        sd_slope = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_drw2zero' works", {
  obj <- new_bage_prior_svd_drw2zero(HMD,
                                     v = "v2025",
                                     nm_ssvd = "HMD",
                                     n_comp = 3L,
                                     indep = TRUE,
                                     scale = 1,
                                     sd_slope = 1,
                                     shape1 = 5,
                                     shape2 = 5,
                                     min = 0.8,
                                     max = 0.98,
                                     con = "none",
                                     df = NULL)
  expect_s3_class(obj, "bage_prior_svd_drw2zero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 32L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd_slope = 1,
                        shape1 = 5,
                        shape2 = 5,
                        min = 0.8,
                        max = 0.98,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_lin' works", {
  obj <- new_bage_prior_svd_lin(HMD,
                                v = "v2025",
                                nm_ssvd = "HMD",
                                n_comp = 3L,
                                indep = TRUE,
                                scale = 1,
                                mean_slope = 0,
                                sd_slope = 1,
                                con = "none")
  expect_s3_class(obj, "bage_prior_svd_lin")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 36L)
  expect_identical(obj[["const"]],
                   c(scale = 1,
                     mean_slope = 0,
                     sd_slope = 1))
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        mean_slope = 0,
                        sd_slope = 1,
                        along = NULL,
                        con = "none"))
})

test_that("'new_bage_prior_svd_linex' works", {
  obj <- new_bage_prior_svd_linex(HMD,
                                  v = "v2025",
                                  nm_ssvd = "HMD",
                                  n_comp = 3L,
                                  indep = TRUE,
                                  mean_slope = 0,
                                  sd_slope = 1,
                                  con = "none")
  expect_s3_class(obj, "bage_prior_svd_linex")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 35L)
  expect_identical(obj[["const"]],
                   c(mean_slope = 0,
                     sd_slope = 1))
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        mean_slope = 0,
                        sd_slope = 1,
                        along = NULL,
                        con = "none"))
})

test_that("'new_bage_prior_svd_rwrandom' works", {
  obj <- new_bage_prior_svd_rwrandom(HMD,
                                     v = "v2025",
                                     nm_ssvd = "HMD",
                                     n_comp = 3L,
                                     indep = TRUE,
                                     scale = 1,
                                     sd = 1,
                                     con = "none",
                                     df = NULL)
  expect_s3_class(obj, "bage_prior_svd_rwrandom")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 25L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_rwzero' works", {
  obj <- new_bage_prior_svd_rwzero(HMD,
                                   v = NULL,
                                   nm_ssvd = "HMD",
                                   n_comp = 3L,
                                   indep = TRUE,
                                   scale = 1,
                                   con = "none",
                                   df = NULL)
  expect_s3_class(obj, "bage_prior_svd_rwzero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 15L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = NULL,
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_rw2random' works", {
  obj <- new_bage_prior_svd_rw2random(HMD,
                                      v = NULL,
                                      nm_ssvd = "HMD",
                                      n_comp = 3L,
                                      indep = TRUE,
                                      scale = 1,
                                      sd = 1,
                                      sd_slope = 1,
                                      con = "none",
                                      df = NULL)
  expect_s3_class(obj, "bage_prior_svd_rw2random")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 26L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = NULL,
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd = 1,
                        sd_slope = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'new_bage_prior_svd_rw2zero' works", {
  obj <- new_bage_prior_svd_rw2zero(HMD,
                                    v = "v2025",
                                    nm_ssvd = "HMD",
                                    n_comp = 3L,
                                    indep = TRUE,
                                    scale = 1,
                                    sd_slope = 1,
                                    con = "none",
                                    df = NULL)
  expect_s3_class(obj, "bage_prior_svd_rw2zero")
  expect_s3_class(obj, "bage_prior")
  expect_identical(obj[["i_prior"]], 16L)
  expect_null(obj[["const"]])
  expect_identical(obj[["specific"]],
                   list(ssvd = HMD,
                        v = "v2025",
                        nm_ssvd = "HMD",
                        n_comp = 3L,
                        indep = TRUE,
                        scale = 1,
                        sd_slope = 1,
                        along = NULL,
                        con = "none",
                        df = NULL))
})

test_that("'RW2_AR' and 'RW2_AR1' name 's_ar' in errors about 's_ar'", {
  expect_error(RW2_AR(s_ar = 0), "`s_ar`")
  expect_error(RW2_AR1(s_ar = -1), "`s_ar`")
})

test_that("'SVD_DRW2' names 'sd' in errors about 'sd'", {
  expect_error(SVD_DRW2(HMD, sd = -1), "`sd`")
})
