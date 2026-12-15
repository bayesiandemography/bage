
## Note that methods require an '@export' tag,
## even when the generic function is not exported
## https://github.com/r-lib/devtools/issues/2293


## 'comp_hyperrand' -----------------------------------------------------------

#' Type of Hyper-Parameter
#'
#' Names for type of hyper-parameter represented by
#' hyperrand. Choices include "hyper", "trend", "season", "error".
#' Used for creating output for 'components' function.
#' 
#' @param prior An object of class 'bage_prior'.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A character vector.
#'
#' @noRd
comp_hyperrand <- function(prior,
                           dimnames_term,
                           var_age,
                           var_time,
                           var_sexgender) {
  UseMethod("comp_hyperrand")
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior <- function(prior,
                                      dimnames_term,
                                      var_age,
                                      var_time,
                                      var_sexgender) {
  character()
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_lin <- function(prior,
                                          dimnames_term,
                                          var_age,
                                          var_time,
                                          var_sexgender) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_by <- prod(lengths(dimnames_term[-i_along]))
  n_effect <- prod(lengths(dimnames_term))
  rep(c("hyper", "trend", "error"), times = c(n_by, n_effect, n_effect))
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_linar <- function(prior,
                                            dimnames_term,
                                            var_age,
                                            var_time,
                                            var_sexgender) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_by <- prod(lengths(dimnames_term[-i_along]))
  n_effect <- prod(lengths(dimnames_term))
  rep(c("hyper", "trend", "error"), times = c(n_by, n_effect, n_effect))
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rwrandomseasfix <- function(prior,
                                                      dimnames_term,
                                                      var_age,
                                                      var_time,
                                                      var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rwrandomseasvary <- function(prior,
                                                       dimnames_term,
                                                       var_age,
                                                       var_time,
                                                       var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rwzeroseasfix <- function(prior,
                                                    dimnames_term,
                                                    var_age,
                                                    var_time,
                                                    var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rwzeroseasvary <- function(prior,
                                                     dimnames_term,
                                                     var_age,
                                                     var_time,
                                                     var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2randomar <- function(prior,
                                                  dimnames_term,
                                                  var_age,
                                                  var_time,
                                                  var_sexgender) {
  n_effect <- prod(lengths(dimnames_term))
  rep(c("trend", "error"), each =  n_effect)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2randomseasfix <- function(prior,
                                                       dimnames_term,
                                                       var_age,
                                                       var_time,
                                                       var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2randomseasvary <- function(prior,
                                                        dimnames_term,
                                                        var_age,
                                                        var_time,
                                                        var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2zeroar <- function(prior,
                                                dimnames_term,
                                                var_age,
                                                var_time,
                                                var_sexgender) {
  n_effect <- prod(lengths(dimnames_term))
  rep(c("trend", "error"), each =  n_effect)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2zeroseasfix <- function(prior,
                                                     dimnames_term,
                                                     var_age,
                                                     var_time,
                                                     var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_rw2zeroseasvary <- function(prior,
                                                      dimnames_term,
                                                      var_age,
                                                      var_time,
                                                      var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep(c("trend", "season"), each = n)
}

## HAS_TESTS
#' @export
comp_hyperrand.bage_prior_svd_lin <- function(prior,
                                              dimnames_term,
                                              var_age,
                                              var_time,
                                              var_sexgender) {
  n_comp <- prior[["specific"]][["n_comp"]]
  indep <- prior[["specific"]][["indep"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  nm_split <- dimnames_to_nm_split(dimnames_term)
  i_age <- match(var_age, nm_split)
  i_time <- match(var_time, nm_split)
  if (is.null(var_sexgender))
    i_sex <- 0L
  else
    i_sex <- match(var_sexgender, nm_split, nomatch = 0L)
  has_sex <- i_sex > 0L
  n_agesex <- if (has_sex && indep) 2L * n_comp else n_comp
  n_time <- length(dimnames_term[[i_time]])
  n_non <- prod(lengths(dimnames_term[-c(i_age, i_time, i_sex)]))
  n_by <- n_agesex * n_non
  n_svd <- n_time * n_by
  rep(c("hyper", "trend", "error"), times = c(n_by, n_svd, n_svd))
}


## 'const' -------------------------------------------------------------------

#' Extract Constants from Prior Spec
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns A named numeric vector.
#'
#' @noRd
const <- function(prior) {
  UseMethod("const")
}

## HAS_TESTS
#' @export
const.bage_prior <- function(prior) prior[["const"]]

## HAS_TESTS
#' @export
const.bage_prior_drwrandom <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_drwzero <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_drw2random <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd", "sd_slope", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_drw2zero <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd_slope", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_rwrandom <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd"))

## HAS_TESTS
#' @export
const.bage_prior_rwrandomseasfix <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "sd_seas", "scale", "df", "sd"))

## HAS_TESTS
#' @export
const.bage_prior_rwrandomseasvary <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "scale_seas", "sd_seas", "scale", "df", "sd"))

## HAS_TESTS
#' @export
const.bage_prior_rwzero <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df"))

## HAS_TESTS
#' @export
const.bage_prior_rwzeroseasfix <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "sd_seas", "scale", "df"))

## HAS_TESTS
#' @export
const.bage_prior_rwzeroseasvary <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "scale_seas", "sd_seas", "scale", "df"))

## HAS_TESTS
#' @export
const.bage_prior_rw2randomar <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale_rw", "df", "sd", "sd_slope",
                        "shape1", "shape2", "min", "max", "scale_ar"))

## HAS_TESTS
#' @export
const.bage_prior_rw2infant <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2random <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2randomseasfix <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "sd_seas", "scale", "df", "sd", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2randomseasvary <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "scale_seas", "sd_seas", "scale", "df", "sd", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2zeroar <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale_rw", "df", "sd_slope",
                        "shape1", "shape2", "min", "max", "scale_ar"))

## HAS_TESTS
#' @export
const.bage_prior_rw2zero <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2zeroseasfix <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "sd_seas", "scale", "df", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_rw2zeroseasvary <- function(prior)
  make_const_rw(prior = prior, nms = c("n_seas", "scale_seas", "sd_seas", "scale", "df", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_svd_drwrandom <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_svd_drwzero <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_svd_drw2random <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd", "sd_slope", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_svd_drw2zero <- function(prior)
  make_const_rw(prior = prior,
                nms = c("scale", "df", "sd_slope", "shape1", "shape2", "min", "max"))

## HAS_TESTS
#' @export
const.bage_prior_svd_rwrandom <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd"))

## HAS_TESTS
#' @export
const.bage_prior_svd_rwzero <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df"))

## HAS_TESTS
#' @export
const.bage_prior_svd_rw2random <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd", "sd_slope"))

## HAS_TESTS
#' @export
const.bage_prior_svd_rw2zero <- function(prior)
  make_const_rw(prior = prior, nms = c("scale", "df", "sd_slope"))


## 'draw_vals_effect' ---------------------------------------------------------

#' Draw Values for Main Effect or Interactions
#'
#' Effect is centered, unless it has a Known or SVD prior.
#' 
#' @param prior Object of class 'bage_prior'
#' @param vals_hyper Named list with values of ordinary hyper-parameters
#' @param vals_hyperrand Named list with values of hyper-parameters
#' that can be treated as random effects
#' @param vals_spline Named list of values for free parameters
#' for spline-based priors
#' @param vals_svd Named list of values for free parameters
#' for SVD-based priors
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param n_sim Number of draws
#'
#' @returns A named list.
#'
#' @noRd
draw_vals_effect <- function(prior,
                             vals_hyper,
                             vals_hyperrand,
                             vals_spline,
                             vals_svd,
                             dimnames_term,
                             var_time,
                             var_age,
                             var_sexgender,
                             n_sim) {
  UseMethod("draw_vals_effect")
}


## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_ar <- function(prior,
                                           vals_hyper,
                                           vals_hyperrand,
                                           vals_spline,
                                           vals_svd,
                                           dimnames_term,
                                           var_time,
                                           var_age,
                                           var_sexgender,
                                           n_sim) {
  con <- prior[["specific"]][["con"]]
  coef <- vals_hyper[["coef"]]
  sd <- vals_hyper[["sd"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_ar_con_by(coef = coef,
                               sd = sd,
                               i_along = i_along,
                               dim = dim,
                               levels_effect = levels_effect)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_ar(coef = coef,
                        sd = sd,
                        matrix_along_by = matrix_along_by_effect,
                        levels_effect = levels_effect)
  }
  ans
}


## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_drwrandom <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  sd_init <- prior[["specific"]][["sd"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_drw_con_by(sd = sd,
                                sd_init = sd_init,
                                coef = coef,
                                i_along = i_along,
                                dim = dim,
                                levels_effect = levels_effect,
                                df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_drw(sd = sd,
                         sd_init = sd_init,
                         coef = coef,
                         matrix_along_by = matrix_along_by_effect,
                         levels_effect = levels_effect,
                         df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_drwzero <- function(prior,
                                                vals_hyper,
                                                vals_hyperrand,
                                                vals_spline,
                                                vals_svd,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                n_sim) {
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_drw_con_by(sd = sd,
                                sd_init = 0,
                                coef = coef,
                                i_along = i_along,
                                dim = dim,
                                levels_effect = levels_effect,
                                df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_drw(sd = sd,
                         sd_init = 0,
                         coef = coef,
                         matrix_along_by = matrix_along_by_effect,
                         levels_effect = levels_effect,
                         df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_drw2random <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   vals_spline,
                                                   vals_svd,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_drw2_con_by(sd = sd,
                                 sd_init = sd_init,
                                 sd_slope = sd_slope,
                                 coef = coef,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = levels_effect,
                                 df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_drw2(sd = sd,
                          sd_init = sd_init,
                          sd_slope = sd_slope,
                          coef = coef,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = levels_effect,
                          df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_drw2zero <- function(prior,
                                                 vals_hyper,
                                                 vals_hyperrand,
                                                 vals_spline,
                                                 vals_svd,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 n_sim) {
  sd_slope <- prior[["specific"]][["sd_slope"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_drw2_con_by(sd = sd,
                                 sd_init = 0,
                                 sd_slope = sd_slope,
                                 coef = coef,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = levels_effect,
                                 df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_drw2(sd = sd,
                          sd_init = 0,
                          sd_slope = sd_slope,
                          coef = coef,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = levels_effect,
                          df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_known <- function(prior,
                                              vals_hyper,
                                              vals_hyperrand,
                                              vals_spline,
                                              vals_svd,
                                              dimnames_term,
                                              var_time,
                                              var_age,
                                              var_sexgender,
                                              n_sim) {
  values <- prior[["specific"]][["values"]]
  levels_effect <- dimnames_to_levels(dimnames_term)
  n_effect <- length(levels_effect)
  matrix(values,
         nrow = n_effect,
         ncol = n_sim,
         dimnames = list(levels_effect, NULL))
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_lin <- function(prior,
                                            vals_hyper,
                                            vals_hyperrand,
                                            vals_spline,
                                            vals_svd,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            n_sim) {
  trend <- vals_hyperrand[["trend"]]
  error <- vals_hyperrand[["error"]]
  trend + error
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_linar <- function(prior,
                                              vals_hyper,
                                              vals_hyperrand,
                                              vals_spline,
                                              vals_svd,
                                              dimnames_term,
                                              var_time,
                                              var_age,
                                              var_sexgender,
                                              n_sim) {
  trend <- vals_hyperrand[["trend"]]
  error <- vals_hyperrand[["error"]]
  trend + error
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_linex <- function(prior,
                                              vals_hyper,
                                              vals_hyperrand,
                                              vals_spline,
                                              vals_svd,
                                              dimnames_term,
                                              var_time,
                                              var_age,
                                              var_sexgender,
                                              n_sim) {
  con <- prior[["specific"]][["con"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  mean_slope <- prior[["specific"]][["mean_slope"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_linex_con_by(mean_slope = mean_slope,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = levels_effect,
                                  n_sim = n_sim)
  else {
    matrix_along_by <- make_matrix_along_by(i_along = i_along,
                                            dim = dim,
                                            dimnames = dimnames_term)
    slope <- draw_vals_slope(mean_slope = mean_slope,
                             sd_slope = sd_slope,
                             matrix_along_by = matrix_along_by,
                             n_sim = n_sim)
    ans <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = levels_effect)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_norm <- function(prior,
                                             vals_hyper,
                                             vals_hyperrand,
                                             vals_spline,
                                             vals_svd,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             n_sim) {
  sd <- vals_hyper[["sd"]]
  levels_effect <- dimnames_to_levels(dimnames_term)
  draw_vals_norm(sd = sd, labels = levels_effect)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_normfixed <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  sd <- prior[["specific"]][["sd"]]
  levels_effect <- dimnames_to_levels(dimnames_term)
  n_effect <- length(levels_effect)
  n <- n_effect * n_sim
  ans <- stats::rnorm(n = n, sd = sd)
  ans <- matrix(ans,
                nrow = n_effect,
                ncol = n_sim,
                dimnames = list(levels_effect, NULL))
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwrandom <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  sd_init <- prior[["specific"]][["sd"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_rw_con_by(sd = sd,
                               sd_init = sd_init,
                               i_along = i_along,
                               dim = dim,
                               levels_effect = levels_effect,
                               df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_rw(sd = sd,
                        sd_init = sd_init,
                        matrix_along_by = matrix_along_by_effect,
                        levels_effect = levels_effect,
                        df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwrandomseasfix <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwrandomseasvary <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   vals_spline,
                                                   vals_svd,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}


## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwzero <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_rw_con_by(sd = sd,
                               sd_init = 0,
                               i_along = i_along,
                               dim = dim,
                               levels_effect = levels_effect,
                               df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_rw(sd = sd,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by_effect,
                        levels_effect = levels_effect,
                        df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwzeroseasfix <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rwzeroseasvary <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   vals_spline,
                                                   vals_svd,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}


## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2infant <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  con <- prior[["specific"]][["con"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_rw2infant_con_by(sd = sd,
                                      sd_slope = sd_slope,
                                      i_along = i_along,
                                      dim = dim,
                                      levels_effect = levels_effect,
                                      df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by_effect,
                         levels_effect = levels_effect,
                         df = df)
    i_infant <- matrix_along_by_effect[1L, ] + 1L
    ans <- insert_rw2infant_vals(ans = ans,
                                 i_infant = i_infant)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2random <- function(prior,
                                                vals_hyper,
                                                vals_hyperrand,
                                                vals_spline,
                                                vals_svd,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                n_sim) {
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_rw2_con_by(sd = sd,
                                sd_init = sd_init,
                                sd_slope = sd_slope,
                                i_along = i_along,
                                dim = dim,
                                levels_effect = levels_effect,
                                df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by_effect,
                         levels_effect = levels_effect,
                         df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2randomar <- function(prior,
                                                    vals_hyper,
                                                    vals_hyperrand,
                                                    vals_spline,
                                                    vals_svd,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    n_sim) {
  trend <- vals_hyperrand[["trend"]]
  error <- vals_hyperrand[["error"]]
  trend + error
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2randomseasfix <- function(prior,
                                                       vals_hyper,
                                                       vals_hyperrand,
                                                       vals_spline,
                                                       vals_svd,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender,
                                                       n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2randomseasvary <- function(prior,
                                                          vals_hyper,
                                                          vals_hyperrand,
                                                          vals_spline,
                                                          vals_svd,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender,
                                                          n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2zero <- function(prior,
                                                vals_hyper,
                                                vals_hyperrand,
                                                vals_spline,
                                                vals_svd,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                n_sim) {
  sd_slope <- prior[["specific"]][["sd_slope"]]
  con <- prior[["specific"]][["con"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by")
    ans <- draw_vals_rw2_con_by(sd = sd,
                                sd_init = 0,
                                sd_slope = sd_slope,
                                i_along = i_along,
                                dim = dim,
                                levels_effect = levels_effect,
                                df = df)
  else {
    matrix_along_by_effect <- make_matrix_along_by_inner(i_along = i_along,
                                                         dim = dim)
    ans <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by_effect,
                         levels_effect = levels_effect,
                         df = df)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2zeroar <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  trend <- vals_hyperrand[["trend"]]
  error <- vals_hyperrand[["error"]]
  trend + error
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2zeroseasfix <- function(prior,
                                                       vals_hyper,
                                                       vals_hyperrand,
                                                       vals_spline,
                                                       vals_svd,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender,
                                                       n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_rw2zeroseasvary <- function(prior,
                                                        vals_hyper,
                                                        vals_hyperrand,
                                                        vals_spline,
                                                        vals_svd,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender,
                                                        n_sim) {
  trend <- vals_hyperrand[["trend"]]
  season <- vals_hyperrand[["season"]]
  trend + season
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_spline <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  m <- make_matrix_effectfree_effect(prior = prior,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  ans <- m %*% vals_spline
  ans <- Matrix::as.matrix(ans)
  rownames(ans) <- dimnames_to_levels(dimnames_term)
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd <- function(prior,
                                            vals_hyper,
                                            vals_hyperrand,
                                            vals_spline,
                                            vals_svd,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            n_sim) {
  matrix <- make_matrix_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_term,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  offset <- make_offset_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_term,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  ans <- matrix %*% vals_svd + offset
  ans <- Matrix::as.matrix(ans)
  rownames(ans) <- dimnames_to_levels(dimnames_term)
  ans
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_ar <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_drwrandom <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_drwzero <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   vals_spline,
                                                   vals_svd,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_drw2random <- function(prior,
                                                      vals_hyper,
                                                      vals_hyperrand,
                                                      vals_spline,
                                                      vals_svd,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_drw2zero <- function(prior,
                                                    vals_hyper,
                                                    vals_hyperrand,
                                                    vals_spline,
                                                    vals_svd,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_lin <- function(prior,
                                                vals_hyper,
                                                vals_hyperrand,
                                                vals_spline,
                                                vals_svd,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_linex <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  vals_spline,
                                                  vals_svd,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_rwrandom <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               vals_spline,
                                               vals_svd,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_rwzero <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   vals_spline,
                                                   vals_svd,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_rw2random <- function(prior,
                                                      vals_hyper,
                                                      vals_hyperrand,
                                                      vals_spline,
                                                      vals_svd,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
draw_vals_effect.bage_prior_svd_rw2zero <- function(prior,
                                                    vals_hyper,
                                                    vals_hyperrand,
                                                    vals_spline,
                                                    vals_svd,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    n_sim) {
  draw_vals_effect_svd_dynamic(prior = prior,
                               vals_svd = vals_svd,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}


## 'draw_vals_hyper' ----------------------------------------------------------

#' Draw values for hyper-parameters
#'
#' @param prior Object of class 'bage_prior'
#' @param n_sim Number of simulation draws
#'
#' @returns A named list.
#'
#' @noRd
draw_vals_hyper <- function(prior, n_sim) {
  UseMethod("draw_vals_hyper")
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_ar <- function(prior, n_sim) {
  coef <- draw_vals_coef(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(coef = coef,
       sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_drwrandom <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_drwzero <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_drw2random <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_drw2zero <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_known <- function(prior, n_sim)
  list()

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_lin <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_linar <- function(prior, n_sim) {
  coef <- draw_vals_coef(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(coef = coef,
       sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_linex <- function(prior, n_sim) {
  list()
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_norm <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_normfixed <- function(prior, n_sim)
  list()

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwrandom <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwrandomseasfix <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwrandomseasvary <- function(prior, n_sim) {
  sd_seas <- draw_vals_sd_seas(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd_seas, sd)
  names(ans) <- c("sd_seas", nm_sd_innov(prior))
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwzero <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwzeroseasfix <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rwzeroseasvary <- function(prior, n_sim) {
  sd_seas <- draw_vals_sd_seas(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd_seas, sd)
  names(ans) <- c("sd_seas", nm_sd_innov(prior))
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2infant <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2random <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2randomar <- function(prior, n_sim) {
  sd_rw <- draw_vals_sd_rw(prior = prior, n_sim = n_sim)
  coef <- draw_vals_coef(prior = prior, n_sim = n_sim)
  sd_ar <- draw_vals_sd_ar(prior = prior, n_sim = n_sim)
  ans <- list(sd_rw, coef, sd_ar)
  names(ans) <- c(nm_sd_innov_rw(prior), "coef", "sd_ar")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2randomseasfix <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2randomseasvary <- function(prior, n_sim) {
  sd_seas <- draw_vals_sd_seas(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd_seas, sd)
  names(ans) <- c("sd_seas", nm_sd_innov(prior))
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2zero <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2zeroar <- function(prior, n_sim) {
  sd_rw <- draw_vals_sd_rw(prior = prior, n_sim = n_sim)
  coef <- draw_vals_coef(prior = prior, n_sim = n_sim)
  sd_ar <- draw_vals_sd_ar(prior = prior, n_sim = n_sim)
  ans <- list(sd_rw, coef, sd_ar)
  names(ans) <- c(nm_sd_innov_rw(prior), "coef", "sd_ar")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2zeroseasfix <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_rw2zeroseasvary <- function(prior, n_sim) {
  sd_seas <- draw_vals_sd_seas(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd_seas, sd)
  names(ans) <- c("sd_seas", nm_sd_innov(prior))
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_spline <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd <- function(prior, n_sim)
  list()

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_ar <- function(prior, n_sim) {
  coef <- draw_vals_coef(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(coef = coef,
       sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_drwrandom <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_drwzero <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_drw2random <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_drw2zero <- function(prior, n_sim) {
  coef <- draw_vals_coef_drw(prior = prior, n_sim = n_sim)
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd, coef)
  names(ans) <- c(nm_sd_innov(prior), "coef")
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_lin <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  list(sd = sd)
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_linex <- function(prior, n_sim) {
  list()
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_rwrandom <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_rwzero <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_rw2random <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyper.bage_prior_svd_rw2zero <- function(prior, n_sim) {
  sd <- draw_vals_sd(prior = prior, n_sim = n_sim)
  ans <- list(sd)
  names(ans) <- nm_sd_innov(prior)
  ans
}


## 'draw_vals_hyperrand' ------------------------------------------------------

#' Draw Values for Hyper-Parameters that can be Treated as Random Effects
#'
#' @param prior Object of class 'bage_prior'
#' @param vals_hyper Named list with values of ordinary hyper-parameters
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param n_sim Number of simulation draws
#'
#' @returns A named list.
#'
#' @noRd
draw_vals_hyperrand <- function(prior,
                                vals_hyper,
                                dimnames_term,
                                var_time,
                                var_age,
                                var_sexgender,
                                n_sim) {
  UseMethod("draw_vals_hyperrand")
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior <- function(prior,
                                           vals_hyper,
                                           dimnames_term,
                                           var_time,
                                           var_age,
                                           var_sexgender,
                                           n_sim) {
  list()
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_lin <- function(prior,
                                               vals_hyper,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               n_sim) {
  con <- prior[["specific"]][["con"]]
  mean_slope <- prior[["const"]][["mean_slope"]]
  sd_slope <- prior[["const"]][["sd_slope"]]
  sd <- vals_hyper[["sd"]]
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    ans <- draw_vals_lin_con_by(mean_slope = mean_slope,
                                sd_slope = sd_slope,
                                sd = sd,
                                i_along = i_along,
                                dim = dim,
                                levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    slope <- draw_vals_slope(mean_slope = mean_slope,
                             sd_slope = sd_slope,
                             matrix_along_by = matrix_along_by_effect,
                             n_sim = n_sim)
    trend <- draw_vals_lintrend(slope = slope,
                                matrix_along_by = matrix_along_by_effect,
                                labels = labels)
    error <- draw_vals_norm(sd = sd,
                            labels = labels)
    ans <- list(slope = slope,
                trend = trend,
                error = error)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_linar <- function(prior,
                                                 vals_hyper,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 n_sim) {
  con <- prior[["specific"]][["con"]]
  coef <- vals_hyper[["coef"]]
  sd <- vals_hyper[["sd"]]
  mean_slope <- prior[["const"]][["mean_slope"]]
  sd_slope <- prior[["const"]][["sd_slope"]]
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    ans <- draw_vals_linar_con_by(mean_slope = mean_slope,
                                  sd_slope = sd_slope,
                                  coef = coef,
                                  sd = sd,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    slope <- draw_vals_slope(mean_slope = mean_slope,
                             sd_slope = sd_slope,
                             matrix_along_by = matrix_along_by_effect,
                             n_sim = n_sim)
    trend <- draw_vals_lintrend(slope = slope,
                                matrix_along_by = matrix_along_by_effect,
                                labels = labels)
    error <- draw_vals_ar(coef = coef,
                          sd = sd,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = labels)
    ans <- list(slope = slope,
                trend = trend,
                error = error)
  }
  ans
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rwrandomseasfix <- function(prior,
                                                           vals_hyper,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender,
                                                           n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw_con_by(sd = sd,
                                 sd_init = sd_init,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = labels,
                                 df = df)
    season <- draw_vals_seasfix_con_by(n_seas = n_seas,
                                       sd_init = sd_init_seas,
                                       i_along = i_along,
                                       dim = dim,
                                       levels_effect = labels,
                                       n_sim = n_sim)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw(sd = sd,
                          sd_init = sd_init,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = labels,
                          df = df)
    season <- draw_vals_seasfix(n_seas = n_seas,
                                sd_init = sd_init_seas,
                                matrix_along_by = matrix_along_by_effect,
                                n_sim = n_sim)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rwrandomseasvary <- function(prior,
                                                            vals_hyper,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender,
                                                            n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd_innov_seas <- vals_hyper[["sd_seas"]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw_con_by(sd = sd,
                                 sd_init = sd_init,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = labels,
                                 df = df)
    season <- draw_vals_seasvary_con_by(n_seas = n_seas,
                                        sd_init = sd_init_seas,
                                        sd_innov = sd_innov_seas,
                                        i_along = i_along,
                                        dim = dim,
                                        levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw(sd = sd,
                          sd_init = sd_init,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = labels,
                          df = df)
    season <- draw_vals_seasvary(n_seas = n_seas,
                                 sd_init = sd_init_seas,
                                 sd_innov = sd_innov_seas,
                                 matrix_along_by = matrix_along_by_effect)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rwzeroseasfix <- function(prior,
                                                         vals_hyper,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw_con_by(sd = sd,
                                 sd_init = 0,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = labels,
                                 df = df)
    season <- draw_vals_seasfix_con_by(n_seas = n_seas,
                                       sd_init = sd_init_seas,
                                       i_along = i_along,
                                       dim = dim,
                                       levels_effect = labels,
                                       n_sim = n_sim)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw(sd = sd,
                          sd_init = 0,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = labels,
                          df = df)
    season <- draw_vals_seasfix(n_seas = n_seas,
                                sd_init = sd_init_seas,
                                matrix_along_by = matrix_along_by_effect,
                                n_sim = n_sim)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rwzeroseasvary <- function(prior,
                                                          vals_hyper,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender,
                                                          n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd_innov_seas <- vals_hyper[["sd_seas"]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw_con_by(sd = sd,
                                 sd_init = 0,
                                 i_along = i_along,
                                 dim = dim,
                                 levels_effect = labels,
                                 df = df)
    season <- draw_vals_seasvary_con_by(n_seas = n_seas,
                                        sd_init = sd_init_seas,
                                        sd_innov = sd_innov_seas,
                                        i_along = i_along,
                                        dim = dim,
                                        levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw(sd = sd,
                          sd_init = 0,
                          matrix_along_by = matrix_along_by_effect,
                          levels_effect = labels,
                          df = df)
    season <- draw_vals_seasvary(n_seas = n_seas,
                                 sd_init = sd_init_seas,
                                 sd_innov = sd_innov_seas,
                                 matrix_along_by = matrix_along_by_effect)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2randomar <- function(prior,
                                                       vals_hyper,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender,
                                                       n_sim) {
  con <- prior[["specific"]][["con"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_rw <- vals_hyper[[nm_sd_innov_rw(prior)]]
  df <- df_innov(prior)
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd_rw,
                                  sd_init = sd_init,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = levels_effect,
                                  df = df)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd_rw,
                           sd_init = sd_init,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = levels_effect,
                           df = df)
  }
  error <- draw_vals_hyperrand_ar(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_age = var_age,
                                  var_time = var_time)
  list(trend = trend,
       error = error)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2randomseasfix <- function(prior,
                                                            vals_hyper,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender,
                                                            n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd,
                                  sd_init = sd_init,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = labels,
                                  df = df)
    season <- draw_vals_seasfix_con_by(n_seas = n_seas,
                                       sd_init = sd_init_seas,
                                       i_along = i_along,
                                       dim = dim,
                                       levels_effect = labels,
                                       n_sim = n_sim)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd,
                           sd_init = sd_init,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = labels,
                           df = df)
    season <- draw_vals_seasfix(n_seas = n_seas,
                                sd_init = sd_init_seas,
                                matrix_along_by = matrix_along_by_effect,
                                n_sim = n_sim)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2randomseasvary <- function(prior,
                                                             vals_hyper,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender,
                                                             n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd_innov_seas <- vals_hyper[["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd,
                                  sd_init = sd_init,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = labels,
                                  df = df)
    season <- draw_vals_seasvary_con_by(n_seas = n_seas,
                                        sd_init = sd_init_seas,
                                        sd_innov = sd_innov_seas,
                                        i_along = i_along,
                                        dim = dim,
                                        levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd,
                           sd_init = sd_init,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = labels,
                           df = df)
    season <- draw_vals_seasvary(n_seas = n_seas,
                                 sd_init = sd_init_seas,
                                 sd_innov = sd_innov_seas,
                                 matrix_along_by = matrix_along_by_effect)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2zeroar <- function(prior,
                                                     vals_hyper,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender,
                                                     n_sim) {
  con <- prior[["specific"]][["con"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_rw <- vals_hyper[[nm_sd_innov_rw(prior)]]
  df <- df_innov(prior)
  sd_init <- 0
  levels_effect <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd_rw,
                                  sd_init = sd_init,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = levels_effect,
                                  df = df)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd_rw,
                           sd_init = sd_init,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = levels_effect,
                           df = df)
  }
  error <- draw_vals_hyperrand_ar(prior = prior,
                                  vals_hyper = vals_hyper,
                                  dimnames_term = dimnames_term,
                                  var_age = var_age,
                                  var_time = var_time)
  list(trend = trend,
       error = error)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2zeroseasfix <- function(prior,
                                                          vals_hyper,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender,
                                                          n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd,
                                  sd_init = 0,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = labels,
                                  df = df)
    season <- draw_vals_seasfix_con_by(n_seas = n_seas,
                                       sd_init = sd_init_seas,
                                       i_along = i_along,
                                       dim = dim,
                                       levels_effect = labels,
                                       n_sim = n_sim)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd,
                           sd_init = 0,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = labels,
                           df = df)
    season <- draw_vals_seasfix(n_seas = n_seas,
                                sd_init = sd_init_seas,
                                matrix_along_by = matrix_along_by_effect,
                                n_sim = n_sim)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_rw2zeroseasvary <- function(prior,
                                                           vals_hyper,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender,
                                                           n_sim) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd_init_seas <- prior[["specific"]][["sd_seas"]]
  sd_innov_seas <- vals_hyper[["sd_seas"]]
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  df <- df_innov(prior)
  labels <- dimnames_to_levels(dimnames_term)
  if (con == "by") {
    i_along <- make_i_along(prior = prior,
                            dimnames_term = dimnames_term,
                            var_time = var_time,
                            var_age = var_age)
    dim <- lengths(dimnames_term)
    trend <- draw_vals_rw2_con_by(sd = sd,
                                  sd_init = 0,
                                  sd_slope = sd_slope,
                                  i_along = i_along,
                                  dim = dim,
                                  levels_effect = labels,
                                  df = df)
    season <- draw_vals_seasvary_con_by(n_seas = n_seas,
                                        sd_init = sd_init_seas,
                                        sd_innov = sd_innov_seas,
                                        i_along = i_along,
                                        dim = dim,
                                        levels_effect = labels)
  }
  else {
    matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                          dimnames_term = dimnames_term,
                                                          var_time = var_time,
                                                          var_age = var_age)
    trend <- draw_vals_rw2(sd = sd,
                           sd_init = 0,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by_effect,
                           levels_effect = labels,
                           df = df)
    season <- draw_vals_seasvary(n_seas = n_seas,
                                 sd_init = sd_init_seas,
                                 sd_innov = sd_innov_seas,
                                 matrix_along_by = matrix_along_by_effect)
  }
  list(trend = trend,
       season = season)
}

## HAS_TESTS
#' @export
draw_vals_hyperrand.bage_prior_svd_lin <- function(prior,
                                                   vals_hyper,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   n_sim) {
  mean_slope <- prior[["const"]][["mean_slope"]]
  sd_slope <- prior[["const"]][["sd_slope"]]
  sd <- vals_hyper[["sd"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  colnames(matrix_along_by) <- make_levels_svd_by(prior = prior,
                                                  dimnames_term = dimnames_term,
                                                  var_time = var_time,
                                                  var_age = var_age,
                                                  var_sexgender = var_sexgender)
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           n_sim = n_sim)
  labels <- make_levels_svd_term(prior = prior,
                                 dimnames_term = dimnames_term,
                                 var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender)
  trend <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = labels)
  error <- draw_vals_norm(sd = sd,
                          labels = labels)
  list(slope = slope,
       trend = trend,
       error = error)
}



## 'draw_vals_spline' ---------------------------------------------------------

#' Draw Subspace Coefficients for Spline Priors
#'
#' If return value is matrix, the matrix
#' has 'n_effectfree' rows
#' and 'n_sim' columns.
#' 
#' @param prior Object of class 'bage_prior'
#' @param vals_hyper Named list with values of ordinary hyper-parameters
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param levels_spline Labels for spline coefficients
#' @param n_sim Number of simulation draws
#'
#' @returns A matrix or NULL
#'
#' @noRd
draw_vals_spline <- function(prior,
                             vals_hyper,
                             dimnames_term,
                             var_time,
                             var_age,
                             levels_spline,
                             n_sim) {
  UseMethod("draw_vals_spline")
}

## HAS_TESTS
#' @export
draw_vals_spline.bage_prior <- function(prior,
                                        vals_hyper,
                                        dimnames_term,
                                        var_time,
                                        var_age,
                                        levels_spline,
                                        n_sim) {
  NULL
}

## HAS_TESTS
#' @export
draw_vals_spline.bage_prior_spline <- function(prior,
                                               vals_hyper,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               levels_spline,
                                               n_sim) {
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  sd <- vals_hyper[["sd"]]
  con <- prior[["specific"]][["con"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  if (con == "by")
    dim[-i_along] <- dim[-i_along] - 1L
  n_along <- dim[[i_along]]
  n_comp <- get_n_comp_spline(prior = prior,
                              n_along = n_along)
  dim[[i_along]] <- n_comp
  matrix_along_by <- make_matrix_along_by_inner(i_along = i_along,
                                                dim = dim)
  draw_vals_rw2(sd = sd,
                sd_init = sd_init,
                sd_slope = sd_slope,
                matrix_along_by = matrix_along_by,
                levels_effect = levels_spline,
                df = df_innov(prior))
}


## 'draw_vals_svd' -----------------------------------------------------------

#' Draw Values in Subspace for SVD-Based Priors
#'
#' If return value is matrix, the matrix
#' has 'n_effectfree' rows
#' and 'n_sim' columns.
#' 
#' @param prior Object of class 'bage_prior'
#' @param vals_hyper Named list with values of ordinary hyper-parameters
#' @param vals_hyperrand Named list with values of hyper-parameters
#' that can be treated as random effects. Used by priors, such as
#' 'SVD_Lin()', whose SVD coefficients are built from these values.
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable, or NULL
#' @param levels_svd Labels for spline coefficients
#' @param n_sim Number of simulation draws
#'
#' @returns A matrix or NULL
#'
#' @noRd
draw_vals_svd <- function(prior,
                          vals_hyper,
                          vals_hyperrand,
                          dimnames_term,
                          var_time,
                          var_age,
                          var_sexgender,
                          levels_svd,
                          n_sim) {
  UseMethod("draw_vals_svd")
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior <- function(prior,
                                     vals_hyper,
                                     vals_hyperrand,
                                     dimnames_term,
                                     var_time,
                                     var_age,
                                     var_sexgender,
                                     levels_svd,
                                     n_sim) {
  NULL
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd <- function(prior,
                                         vals_hyper,
                                         vals_hyperrand,
                                         dimnames_term,
                                         var_time,
                                         var_age,
                                         var_sexgender,
                                         levels_svd,
                                         n_sim) {
  n_svd <- length(levels_svd)
  matrix(stats::rnorm(n = n_svd * n_sim),
         nrow = n_svd,
         ncol = n_sim,
         dimnames = list(levels_svd, NULL))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_ar <- function(prior,
                                            vals_hyper,
                                            vals_hyperrand,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            levels_svd,
                                            n_sim) {
  coef <- vals_hyper[["coef"]]
  sd <- vals_hyper[["sd"]]
  matrix_along_by <- make_matrix_along_by_effectfree(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age,
                                                     var_sexgender = var_sexgender)
  draw_vals_ar(coef = coef,
               sd = sd,
               matrix_along_by = matrix_along_by,
               levels_effect = levels_svd)
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_drwrandom <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   levels_svd,
                                                   n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  sd_init <- prior[["specific"]][["sd"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_drw(sd = sd,
                sd_init = sd_init,
                coef = coef,
                matrix_along_by = matrix_along_by,
                levels_effect = levels_svd,
                df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_drwzero <- function(prior,
                                                 vals_hyper,
                                                 vals_hyperrand,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 levels_svd,
                                                 n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_drw(sd = sd,
                sd_init = 0,
                coef = coef,
                matrix_along_by = matrix_along_by,
                levels_effect = levels_svd,
                df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_drw2random <- function(prior,
                                                    vals_hyper,
                                                    vals_hyperrand,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    levels_svd,
                                                    n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_drw2(sd = sd,
                 sd_init = sd_init,
                 sd_slope = sd_slope,
                 coef = coef,
                 matrix_along_by = matrix_along_by,
                 levels_effect = levels_svd,
                 df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_drw2zero <- function(prior,
                                                  vals_hyper,
                                                  vals_hyperrand,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender,
                                                  levels_svd,
                                                  n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  coef <- vals_hyper[["coef"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_drw2(sd = sd,
                 sd_init = 0,
                 sd_slope = sd_slope,
                 coef = coef,
                 matrix_along_by = matrix_along_by,
                 levels_effect = levels_svd,
                 df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_lin <- function(prior,
                                             vals_hyper,
                                             vals_hyperrand,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             levels_svd,
                                             n_sim) {
  ## SVD coefficients are trend plus error, using the values
  ## reported as hyper-parameters, so that they are consistent
  trend <- vals_hyperrand[["trend"]]
  error <- vals_hyperrand[["error"]]
  ans <- trend + error
  dimnames(ans) <- list(levels_svd, NULL)
  ans
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_linex <- function(prior,
                                               vals_hyper,
                                               vals_hyperrand,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               levels_svd,
                                               n_sim) {
  sd <- vals_hyper[["sd"]]
  mean_slope <- prior[["specific"]][["mean_slope"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           n_sim = n_sim)
  draw_vals_lintrend(slope = slope,
                     matrix_along_by = matrix_along_by,
                     labels = levels_svd)
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_rwrandom <- function(prior,
                                            vals_hyper,
                                            vals_hyperrand,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            levels_svd,
                                            n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  sd_init <- prior[["specific"]][["sd"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_rw(sd = sd,
               sd_init = sd_init,
               matrix_along_by = matrix_along_by,
               levels_effect = levels_svd,
               df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_rwzero <- function(prior,
                                            vals_hyper,
                                            vals_hyperrand,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            levels_svd,
                                            n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_rw(sd = sd,
               sd_init = 0,
               matrix_along_by = matrix_along_by,
               levels_effect = levels_svd,
               df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_rw2random <- function(prior,
                                                   vals_hyper,
                                                   vals_hyperrand,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   levels_svd,
                                                   n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  sd_init <- prior[["specific"]][["sd"]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_rw2(sd = sd,
                sd_init = sd_init,
                sd_slope = sd_slope,
                matrix_along_by = matrix_along_by,
                levels_effect = levels_svd,
                df = df_innov(prior))
}

## HAS_TESTS
#' @export
draw_vals_svd.bage_prior_svd_rw2zero <- function(prior,
                                                 vals_hyper,
                                                 vals_hyperrand,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 levels_svd,
                                                 n_sim) {
  sd <- vals_hyper[[nm_sd_innov(prior)]]
  sd_slope <- prior[["specific"]][["sd_slope"]]
  matrix_along_by <- make_matrix_along_by_effectfree_inner(prior = prior,
                                                           dimnames_term = dimnames_term,
                                                           var_time = var_time,
                                                           var_age = var_age,
                                                           var_sexgender = var_sexgender,
                                                           append_zero = FALSE)
  draw_vals_rw2(sd = sd,
                sd_init = 0,
                sd_slope = sd_slope,
                matrix_along_by = matrix_along_by,
                levels_effect = levels_svd,
                df = df_innov(prior))
}


## 'forecast_term' ------------------------------------------------------------

#' Forecast a Main Effect or Interaction
#'
#' Forecast values for a main effect or interaction,
#' given values for hyper-parameters. If the term
#' is an interaction and contains an "along"
#' dimension, then that dimension is guaranteed
#' to be time (checked via function
#' 'check_along_is_time'.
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
forecast_term <- function(prior,
                          dimnames_term,
                          var_time,
                          var_age,
                          var_sexgender,
                          components,
                          labels_forecast) {
  UseMethod("forecast_term")
}

## HAS_TESTS
#' @export
forecast_term.bage_prior <- function(prior,
                                     dimnames_term,
                                     var_time,
                                     var_age,
                                     var_sexgender,
                                     components,
                                     labels_forecast) {
  nm <- dimnames_to_nm(dimnames_term)
  abort_msg(c("Can't forecast term {.val {nm}}.",
              i = "Term {.val {nm}} has a {.val {str_nm_prior(prior)}} prior.",
              i = "Terms with a {.val {str_nm_prior(prior)}} prior cannot be forecasted.",
              i = "For a list of priors that can be forecasted, see {.topic bage::priors}."),
            call = user_frame())
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_ar <- function(prior,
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
  ar_est <- get_from_comp_effect(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  if (con == "by")
    .fitted <- forecast_ar_con_by(prior = prior,
                                  ar_est = ar_est,
                                  coef = coef,
                                  sd = sd,
                                  matrix_along_by_est = matrix_along_by_est,
                                  matrix_along_by_forecast = matrix_along_by_forecast,
                                  dimnames_term = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age)
  else
    .fitted <- forecast_ar(ar_est = ar_est,
                           coef = coef,
                           sd = sd,
                           matrix_along_by_est = matrix_along_by_est,
                           matrix_along_by_forecast = matrix_along_by_forecast)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_drwrandom <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               components,
                                               labels_forecast) {
  forecast_term_drw(prior = prior,
                    dimnames_term = dimnames_term,
                    var_time = var_time,
                    var_age = var_age,
                    var_sexgender = var_sexgender,
                    components = components,
                    labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_drwzero <- function(prior,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             components,
                                             labels_forecast) {
  forecast_term_drw(prior = prior,
                    dimnames_term = dimnames_term,
                    var_time = var_time,
                    var_age = var_age,
                    var_sexgender = var_sexgender,
                    components = components,
                    labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_drw2random <- function(prior,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                components,
                                                labels_forecast) {
  forecast_term_drw2(prior = prior,
                     dimnames_term = dimnames_term,
                     var_time = var_time,
                     var_age = var_age,
                     var_sexgender = var_sexgender,
                     components = components,
                     labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_drw2zero <- function(prior,
                                              dimnames_term,
                                              var_time,
                                              var_age,
                                              var_sexgender,
                                              components,
                                              labels_forecast) {
  forecast_term_drw2(prior = prior,
                     dimnames_term = dimnames_term,
                     var_time = var_time,
                     var_age = var_age,
                     var_sexgender = var_sexgender,
                     components = components,
                     labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_lin <- function(prior,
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
  slope <- get_from_comp_slope(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  .fitted <- forecast_lin(slope = slope,
                          sd = sd,
                          matrix_along_by_est = matrix_along_by_est,
                          matrix_along_by_forecast = matrix_along_by_forecast)
  if (con == "by")
    .fitted <- con_by_fitted(prior = prior,
                               fitted = .fitted,
                               dimnames_term = dimnames_forecast,
                               var_time = var_time,
                               var_age = var_age)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_linar <- function(prior,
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
  effect_est <- get_from_comp_effect(components = components, term = term)
  coef <- get_from_comp_coef(components = components, term = term)
  slope <- get_from_comp_slope(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  trend_est <- make_lin_trend(slope = slope,
                              matrix_along_by = matrix_along_by_est)
  trend_forecast <- forecast_lin_trend(slope = slope,
                                       matrix_along_by_est = matrix_along_by_est,
                                       matrix_along_by_forecast = matrix_along_by_forecast)
  error_est <- effect_est - trend_est
  if (con == "by")
    error_forecast <- forecast_ar_con_by(prior = prior,
                                         ar_est = error_est,
                                         coef = coef,
                                         sd = sd,
                                         matrix_along_by_est = matrix_along_by_est,
                                         matrix_along_by_forecast = matrix_along_by_forecast,
                                         dimnames_term = dimnames_forecast,
                                         var_time = var_time,
                                         var_age = var_age)
  else
    error_forecast <- forecast_ar(ar_est = error_est,
                                  coef = coef,
                                  sd = sd,
                                  matrix_along_by_est = matrix_along_by_est,
                                  matrix_along_by_forecast = matrix_along_by_forecast)
  effect_forecast <- trend_forecast + error_forecast
  component <- rep(c("effect", "trend", "error"), each = length(effect_forecast))
  level <- rep(levels_forecast, times = 3L)
  .fitted <- c(effect_forecast, trend_forecast, error_forecast)
  tibble::tibble(term = term,
                 component = component,
                 level = level,
                 .fitted = .fitted)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_linex <- function(prior,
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
  slope <- get_from_comp_slope(components = components, term = term)
  effect <- get_from_comp_effect(components = components, term = term)
  .fitted <- forecast_lin_trend(slope = slope,
                                matrix_along_by_est = matrix_along_by_est,
                                matrix_along_by_forecast = matrix_along_by_forecast)
  if (con == "by")
    .fitted <- con_by_fitted(prior = prior,
                             fitted = .fitted,
                             dimnames_term = dimnames_forecast,
                             var_time = var_time,
                             var_age = var_age)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_norm <- function(prior,
                                        dimnames_term,
                                        var_time,
                                        var_age,
                                        var_sexgender,
                                        components,
                                        labels_forecast) {
  term <- dimnames_to_nm(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  levels_forecast <- dimnames_to_levels(dimnames_forecast)
  n_forecast <- length(levels_forecast)
  sd <- get_from_comp_sd(components = components, term = term)
  .fitted <- rvec::rnorm_rvec(n = n_forecast, sd = sd)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_normfixed <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               components,
                                               labels_forecast) {
  term <- dimnames_to_nm(dimnames_term)
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  levels_forecast <- dimnames_to_levels(dimnames_forecast)
  n_forecast <- length(levels_forecast)
  sd <- prior[["specific"]][["sd"]]
  n_draw <- rvec::n_draw(components[[".fitted"]][[1L]])
  .fitted <- rvec::rnorm_rvec(n = n_forecast,
                              sd = sd,
                              n_draw = n_draw)
  tibble::tibble(term = term,
                 component = "effect",
                 level = levels_forecast,
                 .fitted = .fitted)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rwrandom <- function(prior,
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
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_rw_con_by(prior = prior,
                                  rw_est = rw_est,
                                  sd = sd,
                                  matrix_along_by_est = matrix_along_by_est,
                                  matrix_along_by_forecast = matrix_along_by_forecast,
                                  dimnames_term = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  df = df)
  else
    .fitted <- forecast_rw(rw_est = rw_est,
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
#' @export
forecast_term.bage_prior_rwrandomseasfix <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   components,
                                                   labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw_forecast <- forecast_rw_con_by(prior = prior,
                                      rw_est = rw_est,
                                      sd = sd,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast,
                                      dimnames_term = dimnames_forecast,
                                      var_time = var_time,
                                      var_age = var_age,
                                      df = df)
    seas_forecast <- forecast_seasfix_con_by(prior = prior,
                                             n_seas = n_seas,
                                             seas_est = seas_est,
                                             matrix_along_by_est = matrix_along_by_est,
                                             matrix_along_by_forecast = matrix_along_by_forecast,
                                             dimnames_term = dimnames_forecast,
                                             var_time = var_time,
                                             var_age = var_age)
  }
  else {
    rw_forecast <- forecast_rw(rw_est = rw_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = df)
    seas_forecast <- forecast_seasfix(n_seas = n_seas,
                                      seas_est = seas_est,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rwrandomseasvary <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      components,
                                                      labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd_seas <- get_from_comp_sd_seas(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw_forecast <- forecast_rw_con_by(prior = prior,
                                      rw_est = rw_est,
                                      sd = sd,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast,
                                      dimnames_term = dimnames_forecast,
                                      var_time = var_time,
                                      var_age = var_age,
                                      df = df)
    seas_forecast <- forecast_seasvary_con_by(prior = prior,
                                              n_seas = n_seas,
                                              seas_est = seas_est,
                                              sd = sd_seas,
                                              matrix_along_by_est = matrix_along_by_est,
                                              matrix_along_by_forecast = matrix_along_by_forecast,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age)
  }
  else {
    rw_forecast <- forecast_rw(rw_est = rw_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = df)
    seas_forecast <- forecast_seasvary(n_seas = n_seas,
                                       seas_est = seas_est,
                                       sd = sd_seas,
                                       matrix_along_by_est = matrix_along_by_est,
                                       matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw_forecast, seas_forecast))
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_rwzero <- function(prior,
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
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_rw_con_by(prior = prior,
                                  rw_est = rw_est,
                                  sd = sd,
                                  matrix_along_by_est = matrix_along_by_est,
                                  matrix_along_by_forecast = matrix_along_by_forecast,
                                  dimnames_term = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  df = df)
  else
    .fitted <- forecast_rw(rw_est = rw_est,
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
#' @export
forecast_term.bage_prior_rwzeroseasfix <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   components,
                                                   labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw_forecast <- forecast_rw_con_by(prior = prior,
                                      rw_est = rw_est,
                                      sd = sd,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast,
                                      dimnames_term = dimnames_forecast,
                                      var_time = var_time,
                                      var_age = var_age,
                                      df = df)
    seas_forecast <- forecast_seasfix_con_by(prior = prior,
                                             n_seas = n_seas,
                                             seas_est = seas_est,
                                             matrix_along_by_est = matrix_along_by_est,
                                             matrix_along_by_forecast = matrix_along_by_forecast,
                                             dimnames_term = dimnames_forecast,
                                             var_time = var_time,
                                             var_age = var_age)
  }
  else {
    rw_forecast <- forecast_rw(rw_est = rw_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = df)
    seas_forecast <- forecast_seasfix(n_seas = n_seas,
                                      seas_est = seas_est,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rwzeroseasvary <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    components,
                                                    labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd_seas <- get_from_comp_sd_seas(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw_forecast <- forecast_rw_con_by(prior = prior,
                                      rw_est = rw_est,
                                      sd = sd,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast,
                                      dimnames_term = dimnames_forecast,
                                      var_time = var_time,
                                      var_age = var_age,
                                      df = df)
    seas_forecast <- forecast_seasvary_con_by(prior = prior,
                                              n_seas = n_seas,
                                              seas_est = seas_est,
                                              sd = sd_seas,
                                              matrix_along_by_est = matrix_along_by_est,
                                              matrix_along_by_forecast = matrix_along_by_forecast,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age)
  }
  else {
    rw_forecast <- forecast_rw(rw_est = rw_est,
                               sd = sd,
                               matrix_along_by_est = matrix_along_by_est,
                               matrix_along_by_forecast = matrix_along_by_forecast,
                               df = df)
    seas_forecast <- forecast_seasvary(n_seas = n_seas,
                                       seas_est = seas_est,
                                       sd = sd_seas,
                                       matrix_along_by_est = matrix_along_by_est,
                                       matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw_forecast, seas_forecast))
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2random <- function(prior,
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
  rw2_est <- get_from_comp_effect(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_rw2_con_by(prior = prior,
                                   rw2_est = rw2_est,
                                   sd = sd,
                                   matrix_along_by_est = matrix_along_by_est,
                                   matrix_along_by_forecast = matrix_along_by_forecast,
                                   dimnames_term = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   df = df)
  else
    .fitted <- forecast_rw2(rw2_est = rw2_est,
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
#' @export
forecast_term.bage_prior_rw2randomar <- function(prior,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 components,
                                                 labels_forecast) {
  forecast_rw2_ar(prior = prior,
                  dimnames_term = dimnames_term,
                  var_time = var_time,
                  var_age = var_age,
                  components = components,
                  labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2randomseasfix <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      components,
                                                      labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw2_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw2_forecast <- forecast_rw2_con_by(prior = prior,
                                        rw2_est = rw2_est,
                                        sd = sd,
                                        matrix_along_by_est = matrix_along_by_est,
                                        matrix_along_by_forecast = matrix_along_by_forecast,
                                        dimnames_term = dimnames_forecast,
                                        var_time = var_time,
                                        var_age = var_age,
                                        df = df)
    seas_forecast <- forecast_seasfix_con_by(prior = prior,
                                             n_seas = n_seas,
                                             seas_est = seas_est,
                                             matrix_along_by_est = matrix_along_by_est,
                                             matrix_along_by_forecast = matrix_along_by_forecast,
                                             dimnames_term = dimnames_forecast,
                                             var_time = var_time,
                                             var_age = var_age)
  }
  else {
    rw2_forecast <- forecast_rw2(rw2_est = rw2_est,
                                 sd = sd,
                                 matrix_along_by_est = matrix_along_by_est,
                                 matrix_along_by_forecast = matrix_along_by_forecast,
                                 df = df)
    seas_forecast <- forecast_seasfix(n_seas = n_seas,
                                      seas_est = seas_est,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw2_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw2_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2randomseasvary <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender,
                                                       components,
                                                       labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw2_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd_seas <- get_from_comp_sd_seas(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw2_forecast <- forecast_rw2_con_by(prior = prior,
                                        rw2_est = rw2_est,
                                        sd = sd,
                                        matrix_along_by_est = matrix_along_by_est,
                                        matrix_along_by_forecast = matrix_along_by_forecast,
                                        dimnames_term = dimnames_forecast,
                                        var_time = var_time,
                                        var_age = var_age,
                                        df = df)
    seas_forecast <- forecast_seasvary_con_by(prior = prior,
                                              n_seas = n_seas,
                                              seas_est = seas_est,
                                              sd = sd_seas,
                                              matrix_along_by_est = matrix_along_by_est,
                                              matrix_along_by_forecast = matrix_along_by_forecast,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age)
  }
  else {
    rw2_forecast <- forecast_rw2(rw2_est = rw2_est,
                                 sd = sd,
                                 matrix_along_by_est = matrix_along_by_est,
                                 matrix_along_by_forecast = matrix_along_by_forecast,
                                 df = df)
    seas_forecast <- forecast_seasvary(n_seas = n_seas,
                                       seas_est = seas_est,
                                       sd = sd_seas,
                                       matrix_along_by_est = matrix_along_by_est,
                                       matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw2_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw2_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2zero <- function(prior,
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
  rw2_est <- get_from_comp_effect(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by")
    .fitted <- forecast_rw2_con_by(prior = prior,
                                   rw2_est = rw2_est,
                                   sd = sd,
                                   matrix_along_by_est = matrix_along_by_est,
                                   matrix_along_by_forecast = matrix_along_by_forecast,
                                   dimnames_term = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   df = df)
  else
    .fitted <- forecast_rw2(rw2_est = rw2_est,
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
#' @export
forecast_term.bage_prior_rw2zeroar <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               components,
                                               labels_forecast) {
  forecast_rw2_ar(prior = prior,
                  dimnames_term = dimnames_term,
                  var_time = var_time,
                  var_age = var_age,
                  components = components,
                  labels_forecast = labels_forecast)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2zeroseasfix <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender,
                                                    components,
                                                    labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw2_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw2_forecast <- forecast_rw2_con_by(prior = prior,
                                        rw2_est = rw2_est,
                                        sd = sd,
                                        matrix_along_by_est = matrix_along_by_est,
                                        matrix_along_by_forecast = matrix_along_by_forecast,
                                        dimnames_term = dimnames_forecast,
                                        var_time = var_time,
                                        var_age = var_age,
                                        df = df)
    seas_forecast <- forecast_seasfix_con_by(prior = prior,
                                             n_seas = n_seas,
                                             seas_est = seas_est,
                                             matrix_along_by_est = matrix_along_by_est,
                                             matrix_along_by_forecast = matrix_along_by_forecast,
                                             dimnames_term = dimnames_forecast,
                                             var_time = var_time,
                                             var_age = var_age)
  }
  else {
    rw2_forecast <- forecast_rw2(rw2_est = rw2_est,
                                 sd = sd,
                                 matrix_along_by_est = matrix_along_by_est,
                                 matrix_along_by_forecast = matrix_along_by_forecast,
                                 df = df)
    seas_forecast <- forecast_seasfix(n_seas = n_seas,
                                      seas_est = seas_est,
                                      matrix_along_by_est = matrix_along_by_est,
                                      matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw2_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw2_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_rw2zeroseasvary <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender,
                                                     components,
                                                     labels_forecast) {
  con <- prior[["specific"]][["con"]]
  n_seas <- prior[["specific"]][["n_seas"]]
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
  rw2_est <- get_from_comp_trend(components = components, term = term)
  seas_est <- get_from_comp_season(components = components, term = term)
  sd_seas <- get_from_comp_sd_seas(components = components, term = term)
  sd <- get_from_comp_sd(components = components, term = term)
  df <- df_innov(prior)
  if (con == "by") {
    rw2_forecast <- forecast_rw2_con_by(prior = prior,
                                        rw2_est = rw2_est,
                                        sd = sd,
                                        matrix_along_by_est = matrix_along_by_est,
                                        matrix_along_by_forecast = matrix_along_by_forecast,
                                        dimnames_term = dimnames_forecast,
                                        var_time = var_time,
                                        var_age = var_age,
                                        df = df)
    seas_forecast <- forecast_seasvary_con_by(prior = prior,
                                              n_seas = n_seas,
                                              seas_est = seas_est,
                                              sd = sd_seas,
                                              matrix_along_by_est = matrix_along_by_est,
                                              matrix_along_by_forecast = matrix_along_by_forecast,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age)
  }
  else {
    rw2_forecast <- forecast_rw2(rw2_est = rw2_est,
                                 sd = sd,
                                 matrix_along_by_est = matrix_along_by_est,
                                 matrix_along_by_forecast = matrix_along_by_forecast,
                                 df = df)
    seas_forecast <- forecast_seasvary(n_seas = n_seas,
                                       seas_est = seas_est,
                                       sd = sd_seas,
                                       matrix_along_by_est = matrix_along_by_est,
                                       matrix_along_by_forecast = matrix_along_by_forecast)
  }
  effect_forecast <- rw2_forecast + seas_forecast
  n_level <- length(effect_forecast)
  tibble::tibble(term = term,
                 component = rep(c("effect", "trend", "season"), each = n_level),
                 level = rep(levels_forecast, times = 3L),
                 .fitted = c(effect_forecast, rw2_forecast, seas_forecast))
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_ar <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            components,
                                            labels_forecast) {
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_ar_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast)
  matrix <- make_matrix_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_forecast,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  offset <- make_offset_effectfree_effect(prior = prior,
                                          dimnames_term = dimnames_forecast,
                                          var_time = var_time,
                                          var_age = var_age,
                                          var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_drwrandom <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            components,
                                            labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_drw_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_drwzero <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            components,
                                            labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_drw_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_drw2random <- function(prior,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             components,
                                             labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_drw2_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_drw2zero <- function(prior,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 components,
                                                 labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_drw2_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_lin <- function(prior,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             components,
                                             labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_lin_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_linex <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender,
                                               components,
                                               labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_lin_trend_svd(prior = prior,
                                         dimnames_term = dimnames_term,
                                         dimnames_forecast = dimnames_forecast,
                                         var_time = var_time,
                                         var_age = var_age,
                                         var_sexgender = var_sexgender,
                                         components = components,
                                         labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_rwrandom <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            components,
                                            labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_rw_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_rwzero <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            components,
                                            labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_rw_svd(prior = prior,
                                  dimnames_term = dimnames_term,
                                  dimnames_forecast = dimnames_forecast,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  components = components,
                                  labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}


## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_rw2random <- function(prior,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender,
                                             components,
                                             labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_rw2_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}

## HAS_TESTS
#' @export
forecast_term.bage_prior_svd_rw2zero <- function(prior,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender,
                                                 components,
                                                 labels_forecast) {
  con <- prior[["specific"]][["con"]]
  dimnames_forecast <- replace(dimnames_term, var_time, list(labels_forecast))
  svd_forecast <- forecast_rw2_svd(prior = prior,
                                   dimnames_term = dimnames_term,
                                   dimnames_forecast = dimnames_forecast,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender,
                                   components = components,
                                   labels_forecast)
  matrix <- make_matrix_effectfree_effect_inner(prior = prior,
                                                dimnames_term = dimnames_forecast,
                                                var_time = var_time,
                                                var_age = var_age,
                                                var_sexgender = var_sexgender,
                                                append_zero = FALSE,
                                                con = con)
  offset <- make_offset_effectfree_effect_svd(prior = prior,
                                              dimnames_term = dimnames_forecast,
                                              var_time = var_time,
                                              var_age = var_age,
                                              var_sexgender = var_sexgender)
  effect_forecast <- matrix %*% svd_forecast + offset
  nm <- dimnames_to_nm(dimnames_term)
  levels_effect <- dimnames_to_levels(dimnames_forecast)
  levels_svd <- make_levels_svd_term(prior = prior,
                                     dimnames_term = dimnames_forecast,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender)
  svd <- tibble::tibble(term = nm,
                        component = "svd",
                        level = levels_svd,
                        .fitted = svd_forecast)
  effect <- tibble::tibble(term = nm,
                           component = "effect",
                           level = levels_effect,
                           .fitted = effect_forecast)
  vctrs::vec_rbind(effect, svd)
}


## 'generate_prior_helper' ----------------------------------------------------

## HAS_TESTS
#' Helper Function for 'generate' Methods for 'bage_prior'
#'
#' @param x Object of class 'bage_prior'
#' @param n_element Total number of elements
#' @param n_along Number of elements of 'along' variable
#' @param n_by Number of combinations of 'by' variables
#' @param n_draw Number of draws
#'
#' @returns A named list
#'
#' @noRd
generate_prior_helper <- function(x, n_element, n_along, n_by, n_draw) {
  UseMethod("generate_prior_helper")
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior <- function(x, n_element, n_along, n_by, n_draw) {
  uses_along_by <- missing(n_element)
  if (uses_along_by) {
    check_n(n = n_along, nm_n = "n_along")
    check_n(n = n_by, nm_n = "n_by")
  }
  else
    check_n(n = n_element, nm_n = "n_element")
  check_n(n = n_draw, nm_n = "n_draw")
  if (uses_along_by) {
    ans <- vctrs::vec_expand_grid(draw = paste("Draw", seq_len(n_draw)),
                                  by = paste("By", seq_len(n_by)),
                                  along = seq_len(n_along))
    ans[["draw"]] <- factor(ans[["draw"]], levels = unique(ans[["draw"]]))
    ans[["by"]] <- factor(ans[["by"]], levels = unique(ans[["by"]]))
    matrix_along_by <- matrix(seq_len(n_along * n_by) - 1L,
                              nrow = n_along,
                              ncol = n_by,
                              dimnames = list(seq_len(n_along), seq_len(n_by)))
    levels_effect <- paste(rep(seq_len(n_by), each = n_along), seq_len(n_along), sep = ".")
  }
  else {
    ans <- vctrs::vec_expand_grid(draw = paste("Draw", seq_len(n_draw)),
                                  element = seq_len(n_element))
    ans[["draw"]] <- factor(ans[["draw"]], levels = unique(ans[["draw"]]))
    matrix_along_by <- matrix(seq_len(n_element) - 1L,
                              nrow = n_element,
                              ncol = 1L,
                              dimnames = list(seq_len(n_element), NULL))
    levels_effect <- seq_len(n_element)
  }
  ans <- tibble::tibble(ans)
  list(ans = ans,
       matrix_along_by = matrix_along_by,
       levels_effect = levels_effect)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_ar <- function(x,
                                                n_element,
                                                n_along,
                                                n_by,
                                                n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_lin <- function(x,
                                                 n_element,
                                                 n_along,
                                                 n_by,
                                                 n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_linex <- function(x,
                                                   n_element,
                                                   n_along,
                                                   n_by,
                                                   n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_linar <- function(x,
                                                   n_element,
                                                   n_along,
                                                   n_by,
                                                   n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwrandom <- function(x,
                                                      n_element,
                                                      n_along,
                                                      n_by,
                                                      n_draw) {
  ans <- generate_prior_helper.bage_prior(x = x,
                                          n_element = n_element,
                                          n_along = n_along,
                                          n_by = n_by,
                                          n_draw = n_draw)
  if (identical(x[["specific"]][["con"]], "by")) {
    n_by_free <- n_by - 1L
    ans[["matrix_along_by"]] <- matrix(seq_len(n_along * n_by_free) - 1L,
                                  nrow = n_along,
                                  ncol = n_by_free,
                                  dimnames = list(seq_len(n_along),
                                                  seq_len(n_by_free)))
    ans[["levels_effect"]] <- seq_len(n_along * n_by_free)
  }
  ans
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwzero <- function(x,
                                                    n_element,
                                                    n_along,
                                                    n_by,
                                                    n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwrandomseasfix <- function(x,
                                                             n_element,
                                                             n_along,
                                                             n_by,
                                                             n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwrandomseasvary <- function(x,
                                                              n_element,
                                                              n_along,
                                                              n_by,
                                                              n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwzeroseasfix <- function(x,
                                                           n_element,
                                                           n_along,
                                                           n_by,
                                                           n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rwzeroseasvary <- function(x,
                                                            n_element,
                                                            n_along,
                                                            n_by,
                                                            n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2infant <- function(x,
                                                        n_element,
                                                        n_along,
                                                        n_by,
                                                        n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2random <- function(x,
                                                       n_element,
                                                       n_along,
                                                       n_by,
                                                       n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2zero <- function(x,
                                                     n_element,
                                                     n_along,
                                                     n_by,
                                                     n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2randomar <- function(x,
                                                         n_element,
                                                         n_along,
                                                         n_by,
                                                         n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2zeroar <- function(x,
                                                       n_element,
                                                       n_along,
                                                       n_by,
                                                       n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2randomseasfix <- function(x,
                                                              n_element,
                                                              n_along,
                                                              n_by,
                                                              n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2randomseasvary <- function(x,
                                                               n_element,
                                                               n_along,
                                                               n_by,
                                                               n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2zeroseasfix <- function(x,
                                                            n_element,
                                                            n_along,
                                                            n_by,
                                                            n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_rw2zeroseasvary <- function(x,
                                                             n_element,
                                                             n_along,
                                                             n_by,
                                                             n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_drwrandom <- function(x,
                                                       n_element,
                                                       n_along,
                                                       n_by,
                                                       n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_drwzero <- function(x,
                                                     n_element,
                                                     n_along,
                                                     n_by,
                                                     n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_drw2random <- function(x,
                                                        n_element,
                                                        n_along,
                                                        n_by,
                                                        n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}

## HAS_TESTS
#' @export
generate_prior_helper.bage_prior_drw2zero <- function(x,
                                                      n_element,
                                                      n_along,
                                                      n_by,
                                                      n_draw) {
  generate_prior_helper.bage_prior_rwrandom(x = x,
                                            n_element = n_element,
                                            n_along = n_along,
                                            n_by = n_by,
                                            n_draw = n_draw)
}


## 'generate' -----------------------------------------------------------------

#' @importFrom generics generate
#' @export
generics::generate

## HAS_TESTS
#' Generate Values from Priors
#'
#' Generate draws from priors for model terms.
#'
#' Some priors distinguish between 'along' and 'by'
#' dimensions, while others do not: see [priors]
#' for a complete list. Arguments `n_along` and `n_by`
#' are used with priors that make the distinction,
#' and argument `n_element` is used with priors that do not.
#'
#' @param x Object of class `"bage_prior"`
#' @param n_element Number of elements in term,
#' in priors that do not distinguish
#' 'along' and 'by' dimensions.
#' Default is `20`.
#' @param n_along Number of elements of
#' 'along' dimension. Default is `20`.
#' @param n_by Number of combinations of
#' 'by' variables. Default is `1`.
#' @param n_draw Number of draws. Default
#' is `25`.
#' @param ... Unused. Included for generic consistency only.
#'
#' @returns A [tibble][tibble::tibble()]
#'
#' @seealso
#' - [priors] Overview of priors implemented in **bage**
#'
#' @examples
#' ## prior that distinguishes 'along' and 'by'
#' x <- RW()
#' generate(x, n_along = 10, n_by = 2)
#'
#' ## prior that does not distinguish
#' x <- N()
#' generate(x, n_element = 20)
#'
#' ## SVD_AR(), SVD_RW(), and SVD_RW2()
#' ## distinguish 'along' and 'by'
#' x <- SVD_AR(HFD)
#' generate(x, n_along = 5, n_by = 2)
#'
#' ## SVD() does not
#' x <- SVD(HFD)
#' generate(x, n_element = 10)
#' @export
generate.bage_prior_ar <- function(x,
                                   n_along = 20,
                                   n_by = 1,
                                   n_draw = 25,
                                   ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_ar(coef = coef,
                        sd = sd,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  ans[["value"]] <- as.double(value)
  ans
}


## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_drwrandom <- function(x,
                                          n_along = 20,
                                          n_by = 1,
                                          n_draw = 25,
                                          ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
  value <- draw_vals_drw(sd = sd,
                         sd_init = sd_init,
                         coef = coef,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_drwzero <- function(x,
                                        n_along = 20,
                                        n_by = 1,
                                        n_draw = 25,
                                        ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
  value <- draw_vals_drw(sd = sd,
                         sd_init = 0,
                         coef = coef,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_drw2random <- function(x,
                                           n_along = 20,
                                           n_by = 1,
                                           n_draw = 25,
                                           ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
  value <- draw_vals_drw2(sd = sd,
                          sd_init = sd_init,
                          sd_slope = sd_slope,
                          coef = coef,
                          matrix_along_by = matrix_along_by,
                          levels_effect = levels_effect,
                          df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_drw2zero <- function(x,
                                        n_along = 20,
                                        n_by = 1,
                                        n_draw = 25,
                                        ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]  
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  coef <- draw_vals_coef_drw(prior = x, n_sim = n_draw)
  value <- draw_vals_drw2(sd = sd,
                          sd_init = 0,
                          sd_slope = sd_slope,
                          coef = coef,
                          matrix_along_by = matrix_along_by,
                          levels_effect = levels_effect,
                          df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}


## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_known <- function(x,
                                      n_element = 20,
                                      n_draw = 25,
                                      ...) {
  if (!isTRUE(all.equal(n_element, 20))) {
    str <- str_nm_prior(x)
    cli::cli_alert("Non-default value of {.arg n_element} ignored with {.val {str}} prior.")
  }
  check_has_no_dots(...)
  value <- x[["specific"]][["values"]]
  n_element <- length(value)
  l <- generate_prior_helper(x = x,
                             n_element = n_element,
                             n_draw = n_draw)
  value <- rep(value, times = n_draw)
  ans <- l[["ans"]]
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_lin <- function(x,
                                    n_along = 20,
                                    n_by = 1,
                                    n_draw = 25,
                                    ...) {
  check_has_no_dots(...)
  mean_slope <- x[["specific"]][["mean_slope"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           n_sim = n_draw)
  sd <- draw_vals_sd(prior = x,
                     n_sim = n_draw)
  value <- draw_vals_lin(slope = slope,
                         sd = sd,
                         matrix_along_by = matrix_along_by,
                         labels = levels_effect)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  ans[["value"]] <- as.double(value)
  ans
}


## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_linar <- function(x,
                                      n_along = 20,
                                      n_by = 1,
                                      n_draw = 25,
                                      ...) {
  check_has_no_dots(...)
  mean_slope <- x[["specific"]][["mean_slope"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           n_sim = n_draw)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  value <- draw_vals_linar(slope = slope,
                           sd = sd,
                           coef = coef,
                           matrix_along_by = matrix_along_by,
                           labels = levels_effect)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  ans[["value"]] <- as.double(value)
  ans
}


## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_linex <- function(x,
                                      n_along = 20,
                                      n_by = 1,
                                      n_draw = 25,
                                      ...) {
  check_has_no_dots(...)
  mean_slope <- x[["specific"]][["mean_slope"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  slope <- draw_vals_slope(mean_slope = mean_slope,
                           sd_slope = sd_slope,
                           matrix_along_by = matrix_along_by,
                           n_sim = n_draw)
  value <- draw_vals_lintrend(slope = slope,
                              matrix_along_by = matrix_along_by,
                              labels = levels_effect)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_norm <- function(x,
                                     n_element = 20,
                                     n_draw = 25,
                                     ...) {
  check_has_no_dots(...)
  l <- generate_prior_helper(x = x,
                             n_element = n_element,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  sd <- rep(sd, each = n_element)
  value <- stats::rnorm(n = n_element * n_draw, sd = sd)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_normfixed <- function(x,
                                          n_element = 20,
                                          n_draw = 25,
                                          ...) {
  check_has_no_dots(...)
  l <- generate_prior_helper(x = x,
                             n_element = n_element,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  sd <- x[["specific"]][["sd"]]
  value <- stats::rnorm(n = n_element * n_draw, sd = sd)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwrandom <- function(x,
                                         n_along = 20,
                                         n_by = 1,
                                         n_draw = 25,
                                         ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_rw(sd = sd_innov,
                        sd_init = sd_init,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwrandomseasfix <- function(x,
                                                n_along = 20,
                                                n_by = 1,
                                                n_draw = 25,
                                                ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw(sd = sd_innov,
                        sd_init = sd_init,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df_innov(x))
  seas <- draw_vals_seasfix(n_seas = n_seas,
                            sd_init = sd_init_seas,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwrandomseasvary <- function(x,
                                                 n_along = 20,
                                                 n_by = 1,
                                                 n_draw = 25,
                                                 ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  sd_innov_seas <- draw_vals_sd_seas(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw(sd = sd_innov,
                        sd_init = sd_init,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df_innov(x))
  seas <- draw_vals_seasvary(n_seas = n_seas,
                             sd_init = sd_init_seas,
                             sd_innov = sd_innov_seas,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwzero <- function(x,
                                       n_along = 20,
                                       n_by = 1,
                                       n_draw = 25,
                                       ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_rw(sd = sd_innov,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df_innov(x))
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwzeroseasfix <- function(x,
                                              n_along = 20,
                                              n_by = 1,
                                              n_draw = 25,
                                              ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw(sd = sd_innov,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df_innov(x))
  seas <- draw_vals_seasfix(n_seas = n_seas,
                            sd_init = sd_init,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rwzeroseasvary <- function(x,
                                               n_along = 20,
                                               n_by = 1,
                                               n_draw = 25,
                                               ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  sd_innov_seas <- draw_vals_sd_seas(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw(sd = sd_innov,
                        sd_init = 0,
                        matrix_along_by = matrix_along_by,
                        levels_effect = levels_effect,
                        df = df_innov(x))
  seas <- draw_vals_seasvary(n_seas = n_seas,
                             sd_init = sd_init_seas,
                             sd_innov = sd_innov_seas,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2infant <- function(x,
                                         n_along = 20,
                                         n_by = 1,
                                         n_draw = 25,
                                         ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df)
  i_infant <- matrix_along_by[1L, ] + 1L
  value <- insert_rw2infant_vals(ans = value,
                                 i_infant = i_infant)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2random <- function(x,
                                          n_along = 20,
                                          n_by = 1,
                                          n_draw = 25,
                                          ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2randomar <- function(x,
                                            n_along = 20,
                                            n_by = 1,
                                            n_draw = 25,
                                            ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_rw <- draw_vals_sd_rw(prior = x, n_sim = n_draw)
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = sd_init,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix_along_by,
                      levels_effect = levels_effect,
                      df = df_innov(x))
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(prior = x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect)
  value <- rw + ar
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}



## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2randomseasfix <- function(x,
                                                 n_along = 20,
                                                 n_by = 1,
                                                 n_draw = 25,
                                                 ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw2(sd = sd_innov,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df_innov(x))
  seas <- draw_vals_seasfix(n_seas = n_seas,
                            sd_init = sd_init_seas,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2randomseasvary <- function(x,
                                                  n_along = 20,
                                                  n_by = 1,
                                                  n_draw = 25,
                                                  ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  sd_innov_seas <- draw_vals_sd_seas(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw2(sd = sd_innov,
                         sd_init = sd_init,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df_innov(x))
  seas <- draw_vals_seasvary(n_seas = n_seas,
                             sd_init = sd_init_seas,
                             sd_innov = sd_innov_seas,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2zero <- function(x,
                                        n_along = 20,
                                        n_by = 1,
                                        n_draw = 25,
                                        ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  df <- df_innov(x)
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  value <- draw_vals_rw2(sd = sd,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df)
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2zeroar <- function(x,
                                          n_along = 20,
                                          n_by = 1,
                                          n_draw = 25,
                                          ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_rw <- draw_vals_sd_rw(prior = x, n_sim = n_draw)
  rw <- draw_vals_rw2(sd = sd_rw,
                      sd_init = 0,
                      sd_slope = sd_slope,
                      matrix_along_by = matrix_along_by,
                      levels_effect = levels_effect,
                      df = df_innov(x))
  coef <- draw_vals_coef(prior = x, n_sim = n_draw)
  sd_ar <- draw_vals_sd_ar(prior = x, n_sim = n_draw)
  ar <- draw_vals_ar(coef = coef,
                     sd = sd_ar,
                     matrix_along_by = matrix_along_by,
                     levels_effect = levels_effect)
  value <- rw + ar
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2zeroseasfix <- function(x,
                                               n_along = 20,
                                               n_by = 1,
                                               n_draw = 25,
                                               ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw2(sd = sd_innov,
                         sd_init = 0,
                         sd_slope = sd_slope,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df_innov(x))
  seas <- draw_vals_seasfix(n_seas = n_seas,
                            sd_init = sd_init_seas,
                            matrix_along_by = matrix_along_by,
                            n_sim = n_draw)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_rw2zeroseasvary <- function(x,
                                                n_along = 20,
                                                n_by = 1,
                                                n_draw = 25,
                                                ...) {
  check_has_no_dots(...)
  n_seas <- x[["specific"]][["n_seas"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  sd_init_seas <- x[["specific"]][["sd_seas"]]
  con <- x[["specific"]][["con"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  matrix_along_by <- l[["matrix_along_by"]]
  levels_effect <- l[["levels_effect"]]
  sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
  sd_innov_seas <- draw_vals_sd_seas(prior = x, n_sim = n_draw)
  alpha <- draw_vals_rw2(sd = sd_innov,
                         sd_slope = sd_slope,
                         sd_init = 0,
                         matrix_along_by = matrix_along_by,
                         levels_effect = levels_effect,
                         df = df_innov(x))
  seas <- draw_vals_seasvary(n_seas = n_seas,
                             sd_init = sd_init_seas,
                             sd_innov = sd_innov_seas,
                             matrix_along_by = matrix_along_by)
  value <- alpha + seas
  if (con == "by") {
    m <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_spline <- function(x,
                                       n_along = 20,
                                       n_by = 1,
                                       n_draw = 25,
                                       ...) {
  check_has_no_dots(...)
  con <- x[["specific"]][["con"]]
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  l <- generate_prior_helper(x = x,
                             n_along = n_along,
                             n_by = n_by,
                             n_draw = n_draw)
  ans <- l[["ans"]]
  sd <- draw_vals_sd(prior = x, n_sim = n_draw)
  n_comp <- get_n_comp_spline(prior = x, n_along = n_along)
  n_by_coef <- n_by
  if (con == "by")
    n_by_coef <- n_by - 1L
  matrix_along_by <- matrix(seq_len(n_comp * n_by_coef) - 1L,
                            nrow = n_comp,
                            ncol = n_by_coef)
  levels_spline <- seq_len(n_comp * n_by_coef)
  rw2 <- draw_vals_rw2(sd = sd,
                       sd_init = sd_init,
                       sd_slope = sd_slope,
                       matrix_along_by = matrix_along_by,
                       levels_effect = levels_spline,
                       df = df_innov(x))
  rw2 <- matrix(rw2, nrow = n_comp, ncol = n_by_coef * n_draw)
  m_spline <- make_matrix_spline(n_along = n_along,
                                 n_comp = n_comp)
  value <- m_spline %*% rw2
  if (con == "by") {
    value <- matrix(value, nrow = n_along * n_by_coef, ncol = n_draw)
    m_z <- make_matrix_unconstr_constr_along(dim_after = c(n_along, n_by))
    value <- m_z %*% value
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd <- function(x,
                                    n_element = 1,
                                    n_draw = 25,
                                    ...) {
  check_has_no_dots(...)
  l <- generate_prior_svd_helper(x = x,
                                 n_element = n_element,
                                 n_draw = n_draw)
  ans <- l[["ans"]]
  matrix <- l[["matrix"]]
  offset <- l[["offset"]]
  sd <- rep(1, times = n_draw)
  labels <- seq_len(ncol(matrix))
  alpha <- draw_vals_norm(sd = sd, labels = labels)
  value <- matrix %*% alpha + offset
  ans[["value"]] <- as.double(value)
  ans
}


## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_ar <- function(x,
                                       n_along = 5,
                                       n_by = 1,
                                       n_draw = 25,
                                       ...) {
  check_has_no_dots(...)
  draw_alpha <- function(matrix_along_by) {
    coef <- draw_vals_coef(prior = x, n_sim = n_draw)
    sd <- draw_vals_sd(prior = x, n_sim = n_draw)
    n_level_svd <- length(matrix_along_by)
    levels_effect_svd <- seq_len(n_level_svd)
    draw_vals_ar(coef = coef,
                 sd = sd,
                 matrix_along_by = matrix_along_by,
                 levels_effect = levels_effect_svd)
  }
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_drwrandom <- function(x,
                                              n_along = 5,
                                              n_by = 1,
                                              n_draw = 25,
                                              ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_drwzero <- function(x,
                                            n_along = 5,
                                            n_by = 1,
                                            n_draw = 25,
                                            ...) {
  check_has_no_dots(...)
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_drw2random <- function(x,
                                               n_along = 5,
                                               n_by = 1,
                                               n_draw = 25,
                                               ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_drw2zero <- function(x,
                                             n_along = 5,
                                             n_by = 1,
                                             n_draw = 25,
                                             ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_lin <- function(x,
                                        n_along = 5,
                                        n_by = 1,
                                        n_draw = 25,
                                        ...) {
  check_has_no_dots(...)
  mean_slope <- x[["specific"]][["mean_slope"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_linex <- function(x,
                                          n_along = 5,
                                          n_by = 1,
                                          n_draw = 25,
                                          ...) {
  check_has_no_dots(...)
  mean_slope <- x[["specific"]][["mean_slope"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}


## HAS_TESTS
#' Generate a Dynamic SVD Series
#'
#' With `con` equal to `"by"`, draw the free coefficient series
#' used in estimation and map them with the estimation matrix.
#'
#' @param x A dynamic SVD prior.
#' @param n_along Number of elements of the time dimension.
#' @param n_by Number of combinations of 'by' variables.
#' @param n_draw Number of draws.
#' @param draw_alpha Function of one argument, `matrix_along_by`,
#' returning the coefficient series.
#'
#' @returns A tibble.
#'
#' @noRd
generate_svd_dynamic <- function(x, n_along, n_by, n_draw, draw_alpha) {
  con <- x[["specific"]][["con"]]
  l <- generate_prior_svd_helper(x = x,
                                 n_along = n_along,
                                 n_by = n_by,
                                 n_draw = n_draw)
  ans <- l[["ans"]]
  if (con == "by") {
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
                                                  con = con)
    offset <- make_offset_effectfree_effect_svd(prior = x,
                                                dimnames_term = dimnames_term,
                                                var_time = "time",
                                                var_age = "age",
                                                var_sexgender = var_sexgender)
    value <- matrix %*% alpha + offset
  }
  else {
    matrix_along_by <- l[["matrix_along_by"]]
    alpha <- draw_alpha(matrix_along_by)
    matrix <- l[["matrix"]]
    offset <- l[["offset"]]
    value <- matrix %*% alpha + offset
  }
  value <- as.double(value)
  ans[["value"]] <- value
  ans
}

## HAS_TESTS
#' Generate an SVD Random Walk
#'
#' With `con` equal to `"by"`, draw the free coefficient walks
#' used in estimation and map them with the estimation matrix.
#'
#' @param x Object of class `"bage_prior_svd_rwrandom"`
#' or `"bage_prior_svd_rwzero"`.
#' @param n_along Number of elements of the time dimension.
#' @param n_by Number of combinations of 'by' variables.
#' @param n_draw Number of draws.
#' @param sd_init Standard deviation of the initial coefficient.
#'
#' @returns A tibble.
#'
#' @noRd
generate_svd_rw <- function(x, n_along, n_by, n_draw, sd_init) {
  draw_alpha <- function(matrix_along_by) {
    sd_innov <- draw_vals_sd(prior = x, n_sim = n_draw)
    df <- df_innov(x)
    n_level_svd <- length(matrix_along_by)
    levels_effect_svd <- seq_len(n_level_svd)
    draw_vals_rw(sd = sd_innov,
                 sd_init = sd_init,
                 matrix_along_by = matrix_along_by,
                 levels_effect = levels_effect_svd,
                 df = df)
  }
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_rwrandom <- function(x,
                                             n_along = 5,
                                             n_by = 1,
                                             n_draw = 25,
                                             ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  generate_svd_rw(x = x,
                  n_along = n_along,
                  n_by = n_by,
                  n_draw = n_draw,
                  sd_init = sd_init)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_rwzero <- function(x,
                                           n_along = 5,
                                           n_by = 1,
                                           n_draw = 25,
                                           ...) {
  check_has_no_dots(...)
  generate_svd_rw(x = x,
                  n_along = n_along,
                  n_by = n_by,
                  n_draw = n_draw,
                  sd_init = 0)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_rw2random <- function(x,
                                              n_along = 5,
                                              n_by = 1,
                                              n_draw = 25,
                                              ...) {
  check_has_no_dots(...)
  sd_init <- x[["specific"]][["sd"]]
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}

## HAS_TESTS
#' @rdname generate.bage_prior_ar
#' @export
generate.bage_prior_svd_rw2zero <- function(x,
                                            n_along = 5,
                                            n_by = 1,
                                            n_draw = 25,
                                            ...) {
  check_has_no_dots(...)
  sd_slope <- x[["specific"]][["sd_slope"]]
  draw_alpha <- function(matrix_along_by) {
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
  generate_svd_dynamic(x = x,
                       n_along = n_along,
                       n_by = n_by,
                       n_draw = n_draw,
                       draw_alpha = draw_alpha)
}


## 'has_hyperrandfree' --------------------------------------------------------

#' Has Hyper-Parameters that can be Treated as Random Effects
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE or FALSE.
#'
#' @noRd
has_hyperrandfree <- function(prior) {
  UseMethod("has_hyperrandfree")
}

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior <- function(prior) FALSE


## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_linar <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rwrandomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rwrandomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rwzeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rwzeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2randomar <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2randomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2randomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2zeroar <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2zeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_rw2zeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
has_hyperrandfree.bage_prior_svd_lin <- function(prior) TRUE


## 'is_known' -----------------------------------------------------------------

#' Test whether a prior treats an intercept,
#' main effect, or interaction as known and fixed
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns TRUE or FALSE
#'
#' @noRd
is_known <- function(prior) {
  UseMethod("is_known")
}

## HAS_TESTS
#' @export
is_known.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
is_known.bage_prior_known <- function(prior) TRUE


## 'is_prior_ok_for_term' -----------------------------------------------------

#' Test whether a prior can be used with
#' a particular effect or interaction
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns TRUE or raises an error
#'
#' @noRd
is_prior_ok_for_term <- function(prior,
                                 dimnames_term,
                                 var_time,
                                 var_age,
                                 var_sexgender) {
  UseMethod("is_prior_ok_for_term")
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_ar <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender) {
  n_coef <- prior[["specific"]][["n_coef"]]
  min_length_along <- n_coef + 1L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_drwrandom <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_drwzero <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_drw2random <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_drw2zero <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_known <- function(prior,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender) {
  values <- prior[["specific"]][["values"]]
  nm <- dimnames_to_nm(dimnames_term)
  n_values <- length(values)
  length_effect <- prod(lengths(dimnames_term))
  if (n_values != length_effect) {
    str <- str_call_prior(prior)
    abort_msg(c("{.var {str}} prior for {.var {nm}} term invalid.",
                i = "Prior specifies {n_values} element{?s}.",
                i = "{.var {nm}} has {length_effect} element{?s}."),
              call = user_frame())
  }
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_lin <- function(prior,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_linar <- function(prior,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender) {
  n_coef <- prior[["specific"]][["n_coef"]]
  min_length_along <- n_coef + 1L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_linex <- function(prior,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_norm <- function(prior,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  length_effect <- prod(lengths(dimnames_term))
  check_length_effect_ge(length_effect = length_effect,
                         min = 1L,
                         nm = nm,
                         prior = prior)
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_normfixed <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  length_effect <- prod(lengths(dimnames_term))
  check_length_effect_ge(length_effect = length_effect,
                         min = 1L,
                         nm = nm,
                         prior = prior)
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwrandom <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwrandomseasfix <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 2L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwrandomseasvary <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 2L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwzero <- function(prior,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender) {
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwzeroseasfix <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 2L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rwzeroseasvary <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 2L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2infant <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2random <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2randomar <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  n_coef <- prior[["specific"]][["n_coef"]]
  min_length_along <- max(3L, n_coef + 1L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2randomseasfix <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 3L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2randomseasvary <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 3L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2zero <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}


## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2zeroar <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  n_coef <- prior[["specific"]][["n_coef"]]
  min_length_along <- max(3L, n_coef + 1L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}



## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2zeroseasfix <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 3L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_rw2zeroseasvary <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  min_length_along <- max(n_seas, 3L)
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_spline <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender) {
  min_length_along <- 4L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd <- function(prior,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_ar <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                 nm = nm,
                 var_time = var_time)
  n_coef <- prior[["specific"]][["n_coef"]]
  min_length_along <- n_coef + 1L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_drwrandom <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}


## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_drwzero <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_drw2random <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_drw2zero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_lin <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_linex <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_rwrandom <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}


## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_rwzero <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 2L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
  invisible(TRUE)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_rw2random <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
is_prior_ok_for_term.bage_prior_svd_rw2zero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  nm <- dimnames_to_nm(dimnames_term)
  agesex <- make_agesex(nm = nm,
                        var_age = var_age,
                        var_sexgender = var_sexgender)
  check_svd_agesex(prior = prior,
                   nm = nm,
                   var_age = var_age,
                   agesex = agesex)
  check_prior_time(prior = prior,
                   nm = nm,
                   var_time = var_time)
  min_length_along <- 3L
  is_prior_ok_for_term_along(prior = prior,
                             min_length_along = min_length_along,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)
}


## 'is_spline' ----------------------------------------------------------------

#' Test Whether Prior is Spline Prior
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns TRUE or FALSE
#'
#' @noRd
is_spline <- function(prior) {
  UseMethod("is_spline")
}

## HAS_TESTS
#' @export
is_spline.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
is_spline.bage_prior_spline <- function(prior) TRUE


## 'is_svd' -------------------------------------------------------------------

#' Test Whether Prior is SVD Prior
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns TRUE or FALSE
#'
#' @noRd
is_svd <- function(prior) {
  UseMethod("is_svd")
}

## HAS_TESTS
#' @export
is_svd.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
is_svd.bage_prior_svd_rw2zero <- function(prior) TRUE


## 'length_hyperrandfree' -----------------------------------------------------

#' Lengths of Hyper-Parameters that Can Be Treated as Random Effects
#'
#' Most priors don't have hyper-parameters that can be treated
#' as random effects, so default value 0
#' 
#' @param prior An object of class 'bage_prior'.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A character vector.
#'
#' @noRd
length_hyperrandfree <- function(prior,
                                 dimnames_term,
                                 var_time,
                                 var_age,
                                 var_sexgender) {
  UseMethod("length_hyperrandfree")
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender) {
  0L
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_lin <- function(prior,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender) {
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  ncol(matrix_along_by_effectfree)
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_linar <- function(prior,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender) {
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  ncol(matrix_along_by_effectfree)
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rwrandomseasfix <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_by <- ncol(matrix_along_by_effectfree)
  (n_seas - 1L) * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rwrandomseasvary <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                 var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  s <- seq_len(n_along) - 1L
  is_last_season <- (s %% n_seas) == n_seas - 1L
  n_seas_free <- sum(!is_last_season)
  n_seas_free * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rwzeroseasfix <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_by <- ncol(matrix_along_by_effectfree)
  (n_seas - 2L) * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rwzeroseasvary <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                 var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  s <- seq_len(n_along) - 1L
  is_first_period <- s == 0L
  is_last_season <- (s %% n_seas) == n_seas - 1L
  n_seas_free <- sum(!is_first_period & !is_last_season)
  n_seas_free * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2randomar <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  matrix_along_by <- make_matrix_along_by_effectfree(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age,
                                                     var_sexgender = var_sexgender)
  length(matrix_along_by)
}


## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2randomseasfix <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_by <- ncol(matrix_along_by_effectfree)
  (n_seas - 1L) * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2randomseasvary <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  s <- seq_len(n_along) - 1L
  is_last_season <- (s %% n_seas) == n_seas - 1L
  n_seas_free <- sum(!is_last_season)
  n_seas_free * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2zeroar <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  matrix_along_by <- make_matrix_along_by_effectfree(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age,
                                                     var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  (n_along - 1L) * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2zeroseasfix <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_by <- ncol(matrix_along_by_effectfree)
  (n_seas - 2L) * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_rw2zeroseasvary <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  n_seas <- prior[["specific"]][["n_seas"]]
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  s <- seq_len(n_along) - 1L
  is_first_period <- s == 0L
  is_last_season <- (s %% n_seas) == n_seas - 1L
  n_seas_free <- sum(!is_first_period & !is_last_season)
  n_seas_free * n_by
}

## HAS_TESTS
#' @export
length_hyperrandfree.bage_prior_svd_lin <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender) {
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  ncol(matrix_along_by_effectfree)
}


## 'levels_hyper' -------------------------------------------------------------

#' Names of hyper-parameters
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns A character vector.
#'
#' @noRd
levels_hyper <- function(prior) {
  UseMethod("levels_hyper")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_ar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  if (n_coef == 1L)
    coef <- "coef"
  else
    coef <- paste0("coef", seq_len(n_coef))
  c(coef, "sd")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_drwrandom <- function(prior) {
  c(nm_sd_innov(prior), "coef")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_drwzero <- function(prior) {
  c(nm_sd_innov(prior), "coef")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_drw2random <- function(prior) {
  c(nm_sd_innov(prior), "coef")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_drw2zero <- function(prior) {
  c(nm_sd_innov(prior), "coef")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_known <- function(prior)
  character()

## HAS_TESTS
#' @export
levels_hyper.bage_prior_lin <- function(prior) {
  "sd"
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_linar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  if (n_coef == 1L)
    coef <- "coef"
  else
    coef <- paste0("coef", seq_len(n_coef))
  c(coef, "sd")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_linex <- function(prior) {
  character()
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_norm <- function(prior)
  "sd"

## HAS_TESTS
#' @export
levels_hyper.bage_prior_normfixed <- function(prior)
  character()

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwrandom <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwrandomseasfix <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwrandomseasvary <- function(prior)
  c("sd_seas", nm_sd_innov(prior))

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwzero <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwzeroseasfix <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rwzeroseasvary <- function(prior)
  c("sd_seas", nm_sd_innov(prior))

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2infant <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2random <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2randomar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  if (n_coef == 1L)
    coef <- "coef"
  else
    coef <- paste0("coef", seq_len(n_coef))
  c(nm_sd_innov_rw(prior), coef, "sd_ar")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2randomseasfix <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2randomseasvary <- function(prior)
  c("sd_seas", nm_sd_innov(prior))

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2zero <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2zeroar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  if (n_coef == 1L)
    coef <- "coef"
  else
    coef <- paste0("coef", seq_len(n_coef))
  c(nm_sd_innov_rw(prior), coef, "sd_ar")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2zeroseasfix <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_rw2zeroseasvary <- function(prior)
  c("sd_seas", nm_sd_innov(prior))

## HAS_TESTS
#' @export
levels_hyper.bage_prior_spline <- function(prior)
  "sd"

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd <- function(prior)
  character()

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_ar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  if (n_coef == 1L)
    coef <- "coef"
  else
    coef <- paste0("coef", seq_len(n_coef))
  c(coef, "sd")
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_drwrandom <- function(prior)
  c(nm_sd_innov(prior), "coef")

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_drwzero <- function(prior)
  c(nm_sd_innov(prior), "coef")

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_drw2random <- function(prior)
  c(nm_sd_innov(prior), "coef")

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_drw2zero <- function(prior)
  c(nm_sd_innov(prior), "coef")

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_lin <- function(prior) {
  "sd"
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_linex <- function(prior) {
  character()
}

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_rwrandom <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_rwzero <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_rw2random <- function(prior)
  nm_sd_innov(prior)

## HAS_TESTS
#' @export
levels_hyper.bage_prior_svd_rw2zero <- function(prior)
  nm_sd_innov(prior)


## 'levels_hyperrand' ---------------------------------------------------------

#' Names of Hyper-Parameters that Can Be Treated as Random Effects
#'
#' Most priors don't have hyper-parameters that can be treated
#' as random effects, so default value is a character vector
#' of length 0.
#' 
#' @param prior An object of class 'bage_prior'.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sexgender variable
#'
#' @returns A character vector.
#'
#' @noRd
levels_hyperrand <- function(prior,
                             dimnames_term,
                             var_age,
                             var_time,
                             var_sexgender) {
  UseMethod("levels_hyperrand")
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior <- function(prior,
                                        dimnames_term,
                                        var_age,
                                        var_time,
                                        var_sexgender) {
  character()
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_lin <- function(prior,
                                            dimnames_term,
                                            var_age,
                                            var_time,
                                            var_sexgender) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  if (length(dimnames_term) > 1L) {
    levels_by <- dimnames_to_levels(dimnames_term[-i_along])
    slope <- paste("slope", levels_by, sep = ".")
  }
  else
    slope <- "slope"
  levels <- dimnames_to_levels(dimnames_term)
  c(slope, levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_linar <- function(prior,
                                              dimnames_term,
                                              var_age,
                                              var_time,
                                              var_sexgender) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  if (length(dimnames_term) > 1L) {
    levels_by <- dimnames_to_levels(dimnames_term[-i_along])
    slope <- paste("slope", levels_by, sep = ".")
  }
  else
    slope <- "slope"
  levels <- dimnames_to_levels(dimnames_term)
  c(slope, levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rwrandomseasfix <- function(prior,
                                                        dimnames_term,
                                                        var_age,
                                                        var_time,
                                                        var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rwrandomseasvary <- function(prior,
                                                         dimnames_term,
                                                         var_age,
                                                         var_time,
                                                         var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rwzeroseasfix <- function(prior,
                                                      dimnames_term,
                                                      var_age,
                                                      var_time,
                                                      var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rwzeroseasvary <- function(prior,
                                                       dimnames_term,
                                                       var_age,
                                                       var_time,
                                                       var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2randomar <- function(prior,
                                                    dimnames_term,
                                                    var_age,
                                                    var_time,
                                                    var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2randomseasfix <- function(prior,
                                                         dimnames_term,
                                                         var_age,
                                                         var_time,
                                                         var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2randomseasvary <- function(prior,
                                                          dimnames_term,
                                                          var_age,
                                                          var_time,
                                                          var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2zeroar <- function(prior,
                                                  dimnames_term,
                                                  var_age,
                                                  var_time,
                                                  var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2zeroseasfix <- function(prior,
                                                       dimnames_term,
                                                       var_age,
                                                       var_time,
                                                       var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_rw2zeroseasvary <- function(prior,
                                                        dimnames_term,
                                                        var_age,
                                                        var_time,
                                                        var_sexgender) {
  levels <- dimnames_to_levels(dimnames_term)
  c(levels, levels)
}

## HAS_TESTS
#' @export
levels_hyperrand.bage_prior_svd_lin <- function(prior,
                                                dimnames_term,
                                                var_age,
                                                var_time,
                                                var_sexgender) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  levels_by <- make_levels_svd_term(prior = prior,
                                    dimnames_term = dimnames_term[-i_along],
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  slope <- paste("slope", levels_by, sep = ".")
  levels <- make_levels_svd_term(prior = prior,
                                 dimnames_term = dimnames_term,
                                 var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender)
  c(slope, levels, levels)
}


## 'make_hyperrand_one' -------------------------------------------------------

#' Derive Values For Hyper-Parameters Treated as Random Effects
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec or NULL
#'
#' @noRd
make_hyperrand_one <- function(prior,
                               hyperrandfree,
                               effectfree,
                               dimnames_term,
                               var_time,
                               var_age,
                               var_sexgender) {
  UseMethod("make_hyperrand_one")
}

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior <- function(prior,
                                          hyperrandfree,
                                          effectfree,
                                          dimnames_term,
                                          var_time,
                                          var_age,
                                          var_sexgender)
  NULL

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_lin <- function(prior,
                                              hyperrandfree,
                                              effectfree,
                                              dimnames_term,
                                              var_time,
                                              var_age,
                                              var_sexgender)
  make_hyperrand_lin(prior = prior,
                     hyperrandfree = hyperrandfree,
                     effectfree = effectfree,
                     dimnames_term = dimnames_term,
                     var_time = var_time,
                     var_age = var_age,
                     var_sexgender = var_sexgender)


## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_linar <- function(prior,
                                                hyperrandfree,
                                                effectfree,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender)
  make_hyperrand_lin(prior = prior,
                     hyperrandfree = hyperrandfree,
                     effectfree = effectfree,
                     dimnames_term = dimnames_term,
                     var_time = var_time,
                     var_age = var_age,
                     var_sexgender = var_sexgender)
  

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rwrandomseasfix <- function(prior,
                                                          hyperrandfree,
                                                          effectfree,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender)
  make_hyperrand_randomseasfix(prior = prior,
                               hyperrandfree = hyperrandfree,
                               effectfree = effectfree,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rwrandomseasvary <- function(prior,
                                                           hyperrandfree,
                                                           effectfree,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender)
  make_hyperrand_randomseasvary(prior = prior,
                                hyperrandfree = hyperrandfree,
                                effectfree = effectfree,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rwzeroseasfix <- function(prior,
                                                        hyperrandfree,
                                                        effectfree,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender)
  make_hyperrand_zeroseasfix(prior = prior,
                             hyperrandfree = hyperrandfree,
                             effectfree = effectfree,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rwzeroseasvary <- function(prior,
                                                         hyperrandfree,
                                                         effectfree,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender)
  make_hyperrand_zeroseasvary(prior = prior,
                              hyperrandfree = hyperrandfree,
                              effectfree = effectfree,
                              dimnames_term = dimnames_term,
                              var_time = var_time,
                              var_age = var_age,
                              var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2randomar <- function(prior,
                                                      hyperrandfree,
                                                      effectfree,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender) {
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  trend <- effectfree - hyperrandfree
  trend <- matrix_effectfree_effect %*% trend
  error <- matrix_effectfree_effect %*% hyperrandfree
  vctrs::vec_c(trend, error)
}

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2randomseasfix <- function(prior,
                                                           hyperrandfree,
                                                           effectfree,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender)
  make_hyperrand_randomseasfix(prior = prior,
                               hyperrandfree = hyperrandfree,
                               effectfree = effectfree,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2randomseasvary <- function(prior,
                                                            hyperrandfree,
                                                            effectfree,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender)
  make_hyperrand_randomseasvary(prior = prior,
                                hyperrandfree = hyperrandfree,
                                effectfree = effectfree,
                                dimnames_term = dimnames_term,
                                var_time = var_time,
                                var_age = var_age,
                                var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2zeroar <- function(prior,
                                                    hyperrandfree,
                                                    effectfree,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender) {
  matrix_along_by <- make_matrix_along_by_effectfree(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age,
                                                     var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  n_draw <- rvec::n_draw(effectfree)
  trend <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  error <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  i_hyperrandfree <- 1L
  for (i_by in seq_len(n_by)) {
    for (i_along in seq_len(n_along)) {
      i <- matrix_along_by[i_along, i_by] + 1L
      if (i_along == 1L) {
        trend[[i]] <- 0
        error[[i]] <- effectfree[[i]]
      }
      else {
        error[[i]] <- hyperrandfree[[i_hyperrandfree]]
        i_hyperrandfree <- i_hyperrandfree + 1L
        trend[[i]] <- effectfree[[i]] - error[[i]]
      }
    }
  }
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  trend <- matrix_effectfree_effect %*% trend
  error <- matrix_effectfree_effect %*% error
  vctrs::vec_c(trend, error)
}

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2zeroseasfix <- function(prior,
                                                         hyperrandfree,
                                                         effectfree,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender)
  make_hyperrand_zeroseasfix(prior = prior,
                             hyperrandfree = hyperrandfree,
                             effectfree = effectfree,
                             dimnames_term = dimnames_term,
                             var_time = var_time,
                             var_age = var_age,
                             var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_rw2zeroseasvary <- function(prior,
                                                          hyperrandfree,
                                                          effectfree,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender)
  make_hyperrand_zeroseasvary(prior = prior,
                              hyperrandfree = hyperrandfree,
                              effectfree = effectfree,
                              dimnames_term = dimnames_term,
                              var_time = var_time,
                              var_age = var_age,
                              var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_hyperrand_one.bage_prior_svd_lin <- function(prior,
                                                  hyperrandfree, ## slope
                                                  effectfree,
                                                  dimnames_term,
                                                  var_time,
                                                  var_age,
                                                  var_sexgender) {
  matrix_along_by <- make_matrix_along_by_effectfree(prior = prior,
                                                     dimnames_term = dimnames_term,
                                                     var_time = var_time,
                                                     var_age = var_age,
                                                     var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  v <- seq_len(n_along) - 0.5 * (n_along + 1)
  n_draw <- rvec::n_draw(hyperrandfree)
  trend <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i_along <- matrix_along_by[, i_by] + 1L
    trend[i_along] <- hyperrandfree[[i_by]] * v
  }
  error <- effectfree - trend
  vctrs::vec_c(hyperrandfree, trend, error)
}


## 'make_i_along' -------------------------------------------------------------

## HAS_TESTS
#' Find the Index of the Along Dimension,
#' Throwing an Error If Cannot be Found
#'
#' If 'along' is non-NULL, look for a dimension
#' with that name. Otherwise, use the dimension
#' identified by 'var_time', or by 'var_age'.
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of the time dimension, or NULL
#' @param var_age Name of the age dimension, or NULL
#'
#' @returns An integer
#'
#' @noRd
make_i_along <- function(prior, dimnames_term, var_time, var_age) {
  UseMethod("make_i_along")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior <- function(prior, dimnames_term, var_time, var_age) {
  has_along <- "along" %in% names(prior[["specific"]])
  if (has_along)
    make_i_along_has_along(prior = prior,
                           dimnames_term = dimnames_term,
                           var_time = var_time,
                           var_age = var_age)
  else
    1L
}


## HAS_TESTS
#' @export
make_i_along.bage_prior_rw2infant <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "age")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_ar <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_drwrandom <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_drwzero <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_drw2random <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_drw2zero <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_lin <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_linex <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_rwrandom <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_rwzero <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_rw2random <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}

## HAS_TESTS
#' @export
make_i_along.bage_prior_svd_rw2zero <- function(prior, dimnames_term, var_time, var_age) {
  make_i_along_agetime(prior = prior,
                       dimnames_term = dimnames_term,
                       var_time = var_time,
                       var_age = var_age,
                       agetime = "time")
}


## 'make_implied_comp' --------------------------------------------------------

#' Construct Elements of 'components' that are Implied
#' by Existing Elements
#'
#' Needed for priors such as 'bage_prior_linex' that
#' have non-standard stuctures
#'
#' @param prior Object of class 'bage_prior'
#' @param components Tibble with estimates of hyper-parameters
#' @param dimnames_term Dimnames of array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A tibble with same columns as 'components'
#'
#' @noRd
make_implied_comp <- function(prior,
                              components,
                              dimnames_term,
                              var_time,
                              var_age,
                              var_sexgender) {
  UseMethod("make_implied_comp")
}

## HAS_TESTS
#' @export
make_implied_comp.bage_prior <- function(prior,
                                         components,
                                         dimnames_term,
                                         var_time,
                                         var_age,
                                         var_sexgender) {
  NULL
}

## HAS_TESTS
#' @export
make_implied_comp.bage_prior_linex <- function(prior,
                                               components,
                                               dimnames_term,
                                               var_time,
                                               var_age,
                                               var_sexgender) {
  term <- dimnames_to_nm(dimnames_term)
  effect <- get_from_comp_effect(components = components,
                                 term = term)
  matrix_along_by <- make_matrix_along_by_effect(prior = prior,
                                                 dimnames_term = dimnames_term,
                                                 var_time = var_time,
                                                 var_age = var_age)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_by <- ncol(matrix_along_by)
  slope_term <- rep(term, times = n_by)
  slope_comp <- rep("hyper", times = n_by)
  slope_level <- dimnames_to_levels(dimnames_term[-i_along])
  slope_level <- paste("slope", slope_level, sep = ".")
  n_draw <- rvec::n_draw(effect)
  slope_fitted <- rvec::new_rvec_dbl(length = n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i1 <- matrix_along_by[1L, i_by] + 1L
    i2 <- matrix_along_by[2L, i_by] + 1L
    slope_fitted[[i_by]] <- effect[[i2]] - effect[[i1]]
  }
  tibble::tibble(term = slope_term,
                 component = slope_comp,
                 level = slope_level,
                 .fitted = slope_fitted)
}

## HAS_TESTS
#' @export
make_implied_comp.bage_prior_svd_linex <- function(prior,
                                                   components,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender) {
  con <- prior[["specific"]][["con"]]
  term <- dimnames_to_nm(dimnames_term)
  svd <- get_from_comp_svd(components = components,
                           term = term)
  i_along_term <- make_i_along(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age)
  dim <- lengths(dimnames_term)
  if (con == "by") {
    dim[-i_along_term] <- dim[-i_along_term] - 1L
  }
  matrix_along_by_svd <- make_matrix_along_by_svddynamic(prior = prior,
                                                         dimnames_term = dimnames_term,
                                                         var_time = var_time,
                                                         var_age = var_age,
                                                         var_sexgender = var_sexgender,
                                                         dim = dim)
  i_along_svd <- make_i_time_svddynamic(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  n_by <- ncol(matrix_along_by_svd)
  slope_term <- rep(term, times = n_by)
  slope_comp <- rep("hyper", times = n_by)
  slope_level <- make_levels_svd_by(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
  slope_level <- paste("slope", slope_level, sep = ".")
  n_draw <- rvec::n_draw(svd)
  slope_fitted <- rvec::new_rvec_dbl(length = n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i1 <- matrix_along_by_svd[1L, i_by] + 1L
    i2 <- matrix_along_by_svd[2L, i_by] + 1L
    slope_fitted[[i_by]] <- svd[[i2]] - svd[[i1]]
  }
  tibble::tibble(term = slope_term,
                 component = slope_comp,
                 level = slope_level,
                 .fitted = slope_fitted)
}


## 'make_matrix_along_by_effectfree' ------------------------------------------

#' Make a 'matrix_along_by' Matrix for Free Parameters for One Term
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sexgender variable, or NULL
#'
#' @returns A matrix.
#'
#' @noRd
make_matrix_along_by_effectfree <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender) {
  UseMethod("make_matrix_along_by_effectfree")
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  n_dim <- length(dimnames_term)
  if (n_dim == 0L) {
    matrix(0L, nrow = 1L)
  }
  else {
    dim <- lengths(dimnames_term)
    make_matrix_along_by_inner(i_along = 1L,
                               dim = dim)
  }
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_ar <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}


## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_drwrandom <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_drwzero <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)  
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_drw2random <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_drw2zero <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_lin <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_linar <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_linex <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwrandom <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwrandomseasfix <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwrandomseasvary <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}


## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwzero <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwzeroseasfix <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rwzeroseasvary <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2infant <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2random <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2randomar <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2randomseasfix <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2randomseasvary <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2zero <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2zeroar <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2zeroseasfix <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_rw2zeroseasvary <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_spline <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd <- function(prior,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender) {
  dim <- lengths(dimnames_term)
  make_matrix_along_by_effectfree_innermost(prior = prior,
                                            dimnames_term = dimnames_term,
                                            var_time = var_time,
                                            var_age = var_age,
                                            var_sexgender = var_sexgender,
                                            dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_ar <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_drwrandom <- function(prior,
                                                                     dimnames_term,
                                                                     var_time,
                                                                     var_age,
                                                                     var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_drwzero <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_drw2random <- function(prior,
                                                                      dimnames_term,
                                                                      var_time,
                                                                      var_age,
                                                                      var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_drw2zero <- function(prior,
                                                                    dimnames_term,
                                                                    var_time,
                                                                    var_age,
                                                                    var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_lin <- function(prior,
                                                                    dimnames_term,
                                                                    var_time,
                                                                    var_age,
                                                                    var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_linex <- function(prior,
                                                                    dimnames_term,
                                                                    var_time,
                                                                    var_age,
                                                                    var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_rwrandom <- function(prior,
                                                                    dimnames_term,
                                                                    var_time,
                                                                    var_age,
                                                                    var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_rwzero <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_rw2random <- function(prior,
                                                                     dimnames_term,
                                                                     var_time,
                                                                     var_age,
                                                                     var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree.bage_prior_svd_rw2zero <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender) {
  make_matrix_along_by_effectfree_inner(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender,
                                        append_zero = TRUE)
}


## 'make_matrix_along_by_effectfree_innermost' --------------------------------

#' Helper function for 'make_matrix_along_by_effectfree'
#'
#' Called by (ordinary, non-method) helper function
#' 'make_matrix_along_by_effectfree_inner'.
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sexgender variable, or NULL
#' @param dim Dimension of the term, once arguments
#' such as 'con' and 'append_zero' have been applied.
#'
#' @returns A matrix.
#'
#' @noRd
make_matrix_along_by_effectfree_innermost <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      dim) {
  UseMethod("make_matrix_along_by_effectfree_innermost")
}


## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender,
                                                                 dim) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  make_matrix_along_by_inner(i_along = i_along,
                             dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_spline <- function(prior,
                                                                        dimnames_term,
                                                                        var_time,
                                                                        var_age,
                                                                        var_sexgender,
                                                                        dim) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_along <- dim[[i_along]]
  n_comp <- get_n_comp_spline(prior = prior,
                              n_along = n_along)
  dim[[i_along]] <- n_comp
  make_matrix_along_by_inner(i_along = i_along,
                             dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd <- function(prior, 
                                                                     dimnames_term,
                                                                     var_time,
                                                                     var_age,
                                                                     var_sexgender,
                                                                     dim) {
  dim <- make_dim_svd(prior = prior,
                      dimnames_term = dimnames_term,
                      var_time = var_time,
                      var_age = var_age,
                      var_sexgender = var_sexgender)
  make_matrix_along_by_inner(i_along = 1L,
                             dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_ar <- function(prior, 
                                                                        dimnames_term,
                                                                        var_time,
                                                                        var_age,
                                                                        var_sexgender,
                                                                        dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_drwrandom <- function(prior, 
                                                                               dimnames_term,
                                                                               var_time,
                                                                               var_age,
                                                                               var_sexgender,
                                                                               dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_drwzero <- function(prior, 
                                                                             dimnames_term,
                                                                             var_time,
                                                                             var_age,
                                                                             var_sexgender,
                                                                             dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_drw2random <- function(prior, 
                                                                                dimnames_term,
                                                                                var_time,
                                                                                var_age,
                                                                                var_sexgender,
                                                                                dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_drw2zero <- function(prior, 
                                                                              dimnames_term,
                                                                              var_time,
                                                                              var_age,
                                                                              var_sexgender,
                                                                              dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_lin <- function(prior, 
                                                                         dimnames_term,
                                                                         var_time,
                                                                         var_age,
                                                                         var_sexgender,
                                                                         dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_linex <- function(prior, 
                                                                           dimnames_term,
                                                                           var_time,
                                                                           var_age,
                                                                           var_sexgender,
                                                                           dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_rwrandom <- function(prior, 
                                                                              dimnames_term,
                                                                              var_time,
                                                                              var_age,
                                                                              var_sexgender,
                                                                              dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_rwzero <- function(prior, 
                                                                            dimnames_term,
                                                                            var_time,
                                                                            var_age,
                                                                            var_sexgender,
                                                                            dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_rw2random <- function(prior, 
                                                                               dimnames_term,
                                                                               var_time,
                                                                               var_age,
                                                                               var_sexgender,
                                                                               dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}

## HAS_TESTS
#' @export
make_matrix_along_by_effectfree_innermost.bage_prior_svd_rw2zero <- function(prior, 
                                                                             dimnames_term,
                                                                             var_time,
                                                                             var_age,
                                                                             var_sexgender,
                                                                             dim) {
  make_matrix_along_by_svddynamic(prior = prior,
                                  dimnames_term = dimnames_term,
                                  var_time = var_time,
                                  var_age = var_age,
                                  var_sexgender = var_sexgender,
                                  dim = dim)
}


## 'make_matrix_draws_svd' ----------------------------------------------------

#' Make Matrix to Transform Draws for SVD
#'
#' Return NULL with non-SVD priors
#' 
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array
#' representing term
#' @param var_time Name of time variable, or NULL
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sexgender variable, or NULL
#'
#' @returns A sparse matrix
#'
#' @noRd
make_matrix_draws_svd <- function(prior,
                                  dimnames_term,
                                  var_time,
                                  var_age,
                                  var_sexgender) {
  UseMethod("make_matrix_draws_svd")
}

#' @export
make_matrix_draws_svd.bage_prior <- function(prior,
                                             dimnames_term,
                                             var_time,
                                             var_age,
                                             var_sexgender) {
  NULL
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd <- function(prior,
                                                 dimnames_term,
                                                 var_time,
                                                 var_age,
                                                 var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_ar <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_drwrandom <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_drwzero <- function(prior,
                                                    dimnames_term,
                                                    var_time,
                                                    var_age,
                                                    var_sexgender) {
  make_matrix_draws_svd_appendzero(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_drw2random <- function(prior,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_drw2zero <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  make_matrix_draws_svd_appendzero(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_lin <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_linex <- function(prior,
                                                       dimnames_term,
                                                       var_time,
                                                       var_age,
                                                       var_sexgender) {
  nm_split <- dimnames_to_nm_split(dimnames_term)
  i_along_term <- match(var_time, nm_split) 
  i_along_svd <- make_i_time_svddynamic(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  dim_svd <- make_dim_svd(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age,
                          var_sexgender)
  n_along <- dim_svd[[i_along_svd]]
  ## make ans assuming time is first variable
  ans <- matrix(seq_len(n_along) - 0.5 * (n_along + 1),
                nrow = n_along,
                ncol = 1L)
  I <- Matrix::.sparseDiagonal(prod(dim_svd) / n_along)
  ans <- Matrix::kronecker(I, ans)
  ## then permute
  m_perm <- make_matrix_perm_along_from_front(i_along = i_along_svd,
                                              dim_after = dim_svd)
  ans <- m_perm %*% ans
  ans
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_rwrandom <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_rwzero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_draws_svd_appendzero(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_rw2random <- function(prior,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender) {
  make_matrix_draws_svd_nozero(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_matrix_draws_svd.bage_prior_svd_rw2zero <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender) {
  make_matrix_draws_svd_appendzero(prior = prior,
                                   dimnames_term = dimnames_term,
                                   var_time = var_time,
                                   var_age = var_age,
                                   var_sexgender = var_sexgender)
}


## 'make_matrix_effectfree_effect' --------------------------------------------

#' Make matrix mapping effectfree to effect
#'
#' Make matrices mapping free parameters
#' for main effects or interactions to
#' full parameter vectors
#' 
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames of array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A sparse matrix.
#'
#' @noRd
make_matrix_effectfree_effect <- function(prior,
                                          dimnames_term,
                                          var_time,
                                          var_age,
                                          var_sexgender) {
  UseMethod("make_matrix_effectfree_effect")
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  n <- prod(lengths(dimnames_term))
  Matrix::.sparseDiagonal(n)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_ar <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_drwrandom <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_drwzero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_drw2random <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_drw2zero <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_lin <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_linar <- function(prior,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_linex <- function(prior,
                                                           dimnames_term,
                                                           var_time,
                                                           var_age,
                                                           var_sexgender) {
  con <- prior[["specific"]][["con"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  is_along_first <- i_along == 1L
  dim <- lengths(dimnames_term)
  s <- seq_along(dim)
  n_along <- dim[[i_along]]
  ans <- matrix(seq_len(n_along) - 0.5 * (n_along + 1),
                nrow = n_along,
                ncol = 1L)
  if (con == "by") {
    I <- Matrix::.sparseDiagonal(prod(dim[-i_along] - 1L))
    ans <- Matrix::kronecker(I, ans)
    dim_after <- dim[c(i_along, s[-i_along])]
    m_zero <- make_matrix_unconstr_constr_along(dim_after)
    ans <- m_zero %*% ans
    if (!is_along_first) {
      m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                                  dim_after = dim)
      ans <- m_from %*% ans
    }
  }
  else {
    I <- Matrix::.sparseDiagonal(prod(dim[-i_along]))
    ans <- Matrix::kronecker(I, ans)
    if (!is_along_first) {
      m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                                  dim_after = dim)
      ans <- m_from %*% ans
    }
  }
  ans
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwrandom <- function(prior,
                                                              dimnames_term,
                                                              var_time,
                                                              var_age,
                                                              var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwrandomseasfix <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwrandomseasvary <- function(prior,
                                                                      dimnames_term,
                                                                      var_time,
                                                                      var_age,
                                                                      var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwzero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwzeroseasfix <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rwzeroseasvary <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2infant <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2random <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2randomar <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2randomseasfix <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2randomseasvary <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2zero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2zeroar <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2zeroseasfix <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_rw2zeroseasvary <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_spline <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_ar <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_drwrandom <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_drwzero <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_drw2random <- function(prior,
                                                                    dimnames_term,
                                                                    var_time,
                                                                    var_age,
                                                                    var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_drw2zero <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_lin <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_linex <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender) {
  con <- prior[["specific"]][["con"]]
  dim <- lengths(dimnames_term)
  s <- seq_along(dim)
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_along <- dim[[i_along]]
  ans <- vector(mode = "list", length = 5L)
  ## transform from along-first to original order
  ans[[1L]] <- make_matrix_perm_along_from_front(i_along = i_along, dim_after = dim)
  s_along_first <- c(i_along, s[-i_along])
  dim <- dim[s_along_first]
  ## transform from unconstrained space to constrained space
  if (con == "by") {
    ans[[2L]] <- make_matrix_unconstr_constr_along(dim)
    dim[-1L] <- dim[-1L] - 1L
  }
  ## transform from original order to along-first
  ans[[3L]] <- make_matrix_perm_along_to_front(i_along = i_along, dim_after = dim)
  dim <- dim[match(s, s_along_first)]
  ## transform from SVD space to original space
  m_sub_orig <- make_matrix_sub_orig(prior = prior,
                                     dimnames_term = dimnames_term,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender,
                                     dim_after = dim)
  ans[[4L]] <- m_sub_orig
  dim <- make_dim_svd(prior = prior,
                      dimnames_term = dimnames_term,
                      var_time = var_time,
                      var_age = var_age,
                      var_sexgender = var_sexgender)
  ## transform from slopes to SVD space
  m_slope_to_svd <- matrix(seq_len(n_along) - 0.5 * (n_along + 1),
                           nrow = n_along,
                           ncol = 1L)
  I <- Matrix::.sparseDiagonal(ncol(m_sub_orig) / n_along)
  m_slope_to_svd <- Matrix::kronecker(I, m_slope_to_svd)
  i_along_svd <- make_i_time_svddynamic(prior = prior,
                                        dimnames_term = dimnames_term,
                                        var_time = var_time,
                                        var_age = var_age,
                                        var_sexgender = var_sexgender)
  m_from <- make_matrix_perm_along_from_front(i_along = i_along_svd,
                                              dim_after = dim)
  m_slope_to_svd <- m_from %*% m_slope_to_svd
  ans[[5]] <- m_slope_to_svd
  ## combine
  ans <- Filter(Negate(is.null), ans)
  ans <- Reduce('%*%', ans)
  ans
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_rwrandom <- function(prior,
                                                                  dimnames_term,
                                                                  var_time,
                                                                  var_age,
                                                                  var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_rwzero <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_rw2random <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = FALSE)
}

## HAS_TESTS
#' @export
make_matrix_effectfree_effect.bage_prior_svd_rw2zero <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender) {
  make_matrix_effectfree_effect_inner(prior = prior,
                                      dimnames_term = dimnames_term,
                                      var_time = var_time,
                                      var_age = var_age,
                                      var_sexgender = var_sexgender,
                                      append_zero = TRUE)
}


## 'make_matrix_sub_orig' -----------------------------------------------------

#' Make Matrix from Subspace to Original Space
#'
#' Used with spline and SVD priors
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames of array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#' @param dim_after Dimension after applying the
#' transform (which is not necessarily the same as the dimension
#' implied by 'dimnames_term')
#'
#' @returns A sparse matrix or NULL
#'
#' @noRd
make_matrix_sub_orig <- function(prior,
                                 dimnames_term,
                                 var_time,
                                 var_age,
                                 var_sexgender,
                                 dim_after) {
  UseMethod("make_matrix_sub_orig")
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior <- function(prior,
                                            dimnames_term,
                                            var_time,
                                            var_age,
                                            var_sexgender,
                                            dim_after) {
  NULL
}

## HAS_TESTS
## Note that the spline is always along the "along"
## dimension, so is never subject to the "by" constraint
#' @export
make_matrix_sub_orig.bage_prior_spline <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   dim_after) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_along <- dim_after[[i_along]]
  n_by <- prod(dim_after[-i_along])
  n_comp <- get_n_comp_spline(prior = prior, n_along = n_along)
  ans <- make_matrix_spline(n_comp = n_comp, n_along = n_along)
  I <- Matrix::.sparseDiagonal(n_by)
  ans <- Matrix::kronecker(I, ans)
  is_along_first <- i_along == 1L
  if (!is_along_first) {
    m_from <- make_matrix_perm_along_from_front(i_along = i_along,
                                                dim_after = dim_after)
    dim_after <- c(n_comp, dim_after[-i_along])
    m_to <- make_matrix_perm_along_to_front(i_along = i_along,
                                            dim_after = dim_after)
    ans <- m_from %*% ans %*% m_to
  }
  ans
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd <- function(prior,
                                                dimnames_term,
                                                var_time,
                                                var_age,
                                                var_sexgender,
                                                dim_after) {
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = "none")
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_ar <- function(prior,
                                                   dimnames_term,
                                                   var_time,
                                                   var_age,
                                                   var_sexgender,
                                                   dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_drwrandom <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_drwzero <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_drw2random <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender,
                                                          dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_drw2zero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender,
                                                        dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_lin <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_linex <- function(prior,
                                                      dimnames_term,
                                                      var_time,
                                                      var_age,
                                                      var_sexgender,
                                                      dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_rwrandom <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_rwzero <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender,
                                                         dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_rw2random <- function(prior,
                                                          dimnames_term,
                                                          var_time,
                                                          var_age,
                                                          var_sexgender,
                                                          dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}

## HAS_TESTS
#' @export
make_matrix_sub_orig.bage_prior_svd_rw2zero <- function(prior,
                                                        dimnames_term,
                                                        var_time,
                                                        var_age,
                                                        var_sexgender,
                                                        dim_after) {
  con <- prior[["specific"]][["con"]]
  make_matrix_sub_orig_svd(prior = prior,
                           dimnames_term = dimnames_term,
                           var_age = var_age,
                           var_sexgender = var_sexgender,
                           dim_after = dim_after,
                           con = con)
}



## 'make_offset_effectfree_effect' ---------------------------------------------

#' Make offset used in converting effectfree to effect
#'
#' Make offset used in converting
#' free parameters
#' for main effects or interactions to
#' full parameter vectors
#' 
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames of array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A named numeric vector.
#'
#' @noRd
make_offset_effectfree_effect <- function(prior,
                                          dimnames_term,
                                          var_time,
                                          var_age,
                                          var_sexgender) {
  UseMethod("make_offset_effectfree_effect")
}

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior <- function(prior,
                                                     dimnames_term,
                                                     var_time,
                                                     var_age,
                                                     var_sexgender) {
  n <- prod(lengths(dimnames_term))
  rep.int(0, times = n)
}

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd <- function(prior,
                                                         dimnames_term,
                                                         var_time,
                                                         var_age,
                                                         var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)


## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_ar <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender) {
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)
}

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_drwrandom <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_drwzero <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_drw2random <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_drw2zero <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_lin <- function(prior,
                                                             dimnames_term,
                                                             var_time,
                                                             var_age,
                                                             var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_linex <- function(prior,
                                                               dimnames_term,
                                                               var_time,
                                                               var_age,
                                                               var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_rwrandom <- function(prior,
                                                            dimnames_term,
                                                            var_time,
                                                            var_age,
                                                            var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_rwzero <- function(prior,
                                                                dimnames_term,
                                                                var_time,
                                                                var_age,
                                                                var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_rw2random <- function(prior,
                                                                   dimnames_term,
                                                                   var_time,
                                                                   var_age,
                                                                   var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)

## HAS_TESTS
#' @export
make_offset_effectfree_effect.bage_prior_svd_rw2zero <- function(prior,
                                                                 dimnames_term,
                                                                 var_time,
                                                                 var_age,
                                                                 var_sexgender)
  make_offset_effectfree_effect_svd(prior = prior,
                                    dimnames_term = dimnames_term,
                                    var_time = var_time,
                                    var_age = var_age,
                                    var_sexgender = var_sexgender)



## 'make_param_hyper' ---------------------------------------------------------

#' Make Initial Values for Hyper-Parameters
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns A character vector.
#'
#' @noRd
make_param_hyper <- function(prior) {
  UseMethod("make_param_hyper")
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_ar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  rep(c(0, init_val_sd()), times = c(n_coef, 1L))
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_drwrandom <- function(prior) {
  c(init_val_sd(), 0)
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_drwzero <- function(prior) {
  c(init_val_sd(), 0)
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_drw2random <- function(prior) {
  c(init_val_sd(), 0)
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_drw2zero <- function(prior) {
  c(init_val_sd(), 0)
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_known <- function(prior)
  numeric()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_lin <- function(prior) {
  init_val_sd()
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_linar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  rep(c(0, init_val_sd()), times = c(n_coef, 1L))
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_linex <- function(prior) {
  numeric()
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_norm <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_normfixed <- function(prior)
  numeric()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwrandom <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwrandomseasfix <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwrandomseasvary <- function(prior)
  rep(init_val_sd(), times = 2L)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwzero <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwzeroseasfix <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rwzeroseasvary <- function(prior)
  rep(init_val_sd(), times = 2L)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2infant <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2random <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2randomar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  rep(c(init_val_sd(), 0, init_val_sd()),
      times = c(1L, n_coef, 1L))
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2randomseasfix <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2randomseasvary <- function(prior)
  rep(init_val_sd(), times = 2L)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2zero <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2zeroar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  rep(c(init_val_sd(), 0, init_val_sd()),
      times = c(1L, n_coef, 1L))
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2zeroseasfix <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_rw2zeroseasvary <- function(prior)
  rep(init_val_sd(), times = 2L)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_spline <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd <- function(prior)
  numeric()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_ar <- function(prior) {
  n_coef <- prior[["specific"]][["n_coef"]]
  rep(c(0, init_val_sd()), times = c(n_coef, 1L))
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_drwrandom <- function(prior)
  c(init_val_sd(), 0)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_drwzero <- function(prior)
  c(init_val_sd(), 0)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_drw2random <- function(prior)
  c(init_val_sd(), 0)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_drw2zero <- function(prior)
  c(init_val_sd(), 0)

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_lin <- function(prior) {
  init_val_sd()
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_linex <- function(prior) {
  numeric()
}

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_rwrandom <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_rwzero <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_rw2random <- function(prior)
  init_val_sd()

## HAS_TESTS
#' @export
make_param_hyper.bage_prior_svd_rw2zero <- function(prior)
  init_val_sd()


## 'print' --------------------------------------------------------------------

## HAS_TESTS
#' @export
print.bage_prior_ar <- function(x, ...) {
  is_ar1 <- is_ar1(x)
  if (is_ar1) {
    nms <- c("s", "shape1", "shape2", "min", "max", "along", "con")
    slots <- c("scale", "shape1", "shape2", "min", "max", "along", "con")
  }
  else {
    nms <- c("n_coef", "s", "shape1", "shape2", "along", "con")
    slots <- c("n_coef", "scale", "shape1", "shape2", "along", "con")
  }
  print_prior(x, nms = nms, slots = slots)
}

## HAS_TESTS
#' @export
print.bage_prior_drwrandom <- function(x, ...) {
  nms <- c("s", "sd",
           "shape1", "shape2", "min", "max",
           "along", "con")
  slots <- replace(nms, 1L, "scale")
  print_prior(x, nms = nms, slots = slots)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_drwzero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  for (nm in c("shape1", "shape2", "min", "max", "along", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_drw2random <- function(x, ...) {
  nms <- c("s", "sd", "sd_slope",
           "shape1", "shape2", "min", "max",
           "along", "con")
  slots <- replace(nms, 1L, "scale")
  print_prior(x, nms = nms, slots = slots)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_drw2zero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  for (nm in c("sd_slope", "shape1", "shape2", "min", "max", "along", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_known <- function(x, ...) {
  cat(str_call_prior(x), "\n")
}

## HAS_TESTS
#' @export
print.bage_prior_lin <- function(x, ...) {
  print_prior(x,
              nms = c("s", "mean_slope", "sd_slope", "along", "con"),
              slots = c("scale", "mean_slope", "sd_slope", "along", "con"))
}

## HAS_TESTS
#' @export
print.bage_prior_linar <- function(x, ...) {
  is_ar1 <- is_ar1(x)
  if (is_ar1) {
    nms <- c("s", "shape1", "shape2", "min", "max",
             "mean_slope", "sd_slope",
             "along", "con")
    slots <- c("scale", "shape1", "shape2", "min", "max",
               "mean_slope", "sd_slope",
               "along", "con")
  }
  else {
    nms <- c("n_coef", "s", "shape1", "shape2", 
             "mean_slope", "sd_slope",
             "along", "con")
    slots <- c("n_coef", "scale", "shape1", "shape2", 
               "mean_slope", "sd_slope",
               "along", "con")
  }
  print_prior(x, nms = nms, slots = slots)
}


## HAS_TESTS
#' @export
print.bage_prior_linex <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  cat(sprintf("% *s: %s\n", n_offset, "s", 0))
  print_prior_slot(prior = x, nm = "mean_slope", slot = "mean_slope")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  invisible(x)
}


## HAS_TESTS
#' @export
print.bage_prior_norm <- function(x, ...) {
  print_prior(x,
              nms = "s",
              slots = "scale")
}

## HAS_TESTS
#' @export
print.bage_prior_normfixed <- function(x, ...) {
  print_prior(x,
              nms = "sd",
              slots = "sd")
}

## HAS_TESTS
#' @export
print.bage_prior_rwrandom <- function(x, ...) {
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rwrandomseasfix <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  cat(sprintf("% *s: %s\n", n_offset, "s_seas", 0))
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rwrandomseasvary <- function(x, ...) {
  print_prior(x,
              nms = c("n_seas", "s_seas", "s", "sd", "sd_seas", "along", "con"),
              slots = c("n_seas", "scale_seas", "scale", "sd", "sd_seas", "along", "con"))
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rwzero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rwzeroseasfix <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  cat(sprintf("% *s: %s\n", n_offset, "s_seas", 0))
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rwzeroseasvary <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  print_prior_slot(prior = x, nm = "s_seas", slot = "scale_seas")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2infant <- function(x, ...) {
  print_prior(x,
              nms = c("s", "sd_slope", "con"),
              slots = c("scale", "sd_slope", "con"))
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2random <- function(x, ...) {
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_ar <- function(x, ...) {
  is_ar1 <- is_ar1(x)
  if (is_ar1) {
    nms <- c("s", "shape1", "shape2", "min", "max", "along", "con")
    slots <- c("scale", "shape1", "shape2", "min", "max", "along", "con")
  }
  else {
    nms <- c("n_coef", "s", "shape1", "shape2", "along", "con")
    slots <- c("n_coef", "scale", "shape1", "shape2", "along", "con")
  }
  print_prior(x, nms = nms, slots = slots)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2randomar <- function(x, ...) {
  is_ar1 <- is_ar1(x)
  if (is_ar1) {
    nms <- c("s_rw", "sd", "sd_slope",
             "s_ar", "shape1", "shape2", "min", "max",
             "along", "con")
    slots <- c("scale_rw", "sd", "sd_slope",
               "scale_ar", "shape1", "shape2", "min", "max",
               "along", "con")
  }
  else {
    nms <- c("s_rw", "sd", "sd_slope",
             "n_coef", "s_ar", "shape1", "shape2",
             "along", "con")
    slots <- c("scale_rw", "sd", "sd_slope",
               "n_coef", "scale_ar", "shape1", "shape2",
               "along", "con")
  }    
  print_prior(prior = x, nms = nms, slots = slots)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2randomseasfix <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  cat(sprintf("% *s: %s\n", n_offset, "s_seas", 0))
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2randomseasvary <- function(x, ...) {
  print_prior(x,
              nms = c("n_seas",
                      "s_seas",
                      "s", "sd", "sd_slope",
                      "sd_seas",
                      "along", "con"),
              slots = c("n_seas",
                        "scale_seas",
                        "scale", "sd", "sd_slope",
                        "sd_seas",
                        "along", "con"))
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2zero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2zeroar <- function(x, ...) {
  is_ar1 <- is_ar1(x)
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "s_rw", slot = "scale_rw")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  if (!is_ar1)
    print_prior_slot(prior = x, nm = "n_coef", slot = "n_coef")
  print_prior_slot(prior = x, nm = "s_ar", slot = "scale_ar")
  print_prior_slot(prior = x, nm = "shape1", slot = "shape1")
  print_prior_slot(prior = x, nm = "shape2", slot = "shape2")
  if (is_ar1) {
    print_prior_slot(prior = x, nm = "min", slot = "min")
    print_prior_slot(prior = x, nm = "max", slot = "max")
  }
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}


## HAS_TESTS
#' @export
print.bage_prior_rw2zeroseasfix <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  cat(sprintf("% *s: %s\n", n_offset, "s_seas", 0))
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_rw2zeroseasvary <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "n_seas", slot = "n_seas")
  print_prior_slot(prior = x, nm = "s_seas", slot = "scale_seas")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "sd_seas", slot = "sd_seas")
  print_prior_slot(prior = x, nm = "along", slot = "along")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_spline <- function(x, ...) {
  print_prior(x,
              nms = c("n_comp", "s", "sd", "sd_slope", "along", "con"),
              slots = c("n_comp", "scale", "sd", "sd_slope", "along", "con"))
}

## HAS_TESTS
#' @export
print.bage_prior_svd <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_ar <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  nm <- x[["specific"]][["nm"]]
  is_ar <- identical(sub("^(.*)_(.*)$", "\\2", nm), "AR")
  if (is_ar)
    print_prior_slot(prior = x, nm = "n_coef", slot = "n_coef")
  print_prior_slot(prior = x, nm = "min", slot = "min")
  print_prior_slot(prior = x, nm = "max", slot = "max")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_drwrandom <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  for (nm in c("sd", "shape1", "shape2", "min", "max", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_drwzero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  for (nm in c("shape1", "shape2", "min", "max", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_drw2random <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  for (nm in c("sd", "sd_slope", "shape1", "shape2", "min", "max", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_drw2zero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  for (nm in c("sd_slope", "shape1", "shape2", "min", "max", "con"))
    print_prior_slot(prior = x, nm = nm, slot = nm)
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_lin <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "mean_slope", slot = "mean_slope")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_linex <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  cat(sprintf("% *s: %s\n", n_offset, "s", 0))
  print_prior_slot(prior = x, nm = "mean_slope", slot = "mean_slope")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_rwrandom <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_rwzero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_rw2random <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  print_prior_slot(prior = x, nm = "sd", slot = "sd")
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}

## HAS_TESTS
#' @export
print.bage_prior_svd_rw2zero <- function(x, ...) {
  n_offset <- get_print_prior_n_offset()
  print_prior_header(x)
  print_prior_slot(prior = x, nm = "ssvd", slot = "nm_ssvd")
  print_prior_slot(prior = x, nm = "n_comp", slot = "n_comp")
  indep <- x[["specific"]][["indep"]]
  if (!indep)
    print_prior_slot(prior = x, nm = "indep", slot = "indep")
  print_prior_slot(prior = x, nm = "s", slot = "scale")
  cat(sprintf("% *s: %s\n", n_offset, "sd", 0))
  print_prior_slot(prior = x, nm = "sd_slope", slot = "sd_slope")
  print_prior_slot(prior = x, nm = "con", slot = "con")
  print_prior_slot_df(x)
  invisible(x)
}


## 'str_call_prior' -----------------------------------------------------------

#' Create string describing prior
#'
#' Creates string describing prior that
#' (inspired by printing of objects in Python)
#' looks like a call to the constructor function
#'
#' @param prior An object of class "bage_prior"
#'
#' @returns A string
#'
#' @noRd
str_call_prior <- function(prior) {
  UseMethod("str_call_prior")
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_ar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  args_ar <- str_call_args_ar(prior, suffix = NULL)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_ar, args_along, args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("%s(%s)", nm, args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_drwrandom <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale, args_sd, args_coef, args_along, args_con, args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("DRW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_drwzero <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_coef <- str_call_args_coef_drw(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale, args_sd, args_coef, args_along, args_con, args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("DRW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_drw2random <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale, args_sd, args_sd_slope, args_coef, args_along, args_con, args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("DRW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_drw2zero <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale, args_sd, args_sd_slope, args_coef, args_along, args_con, args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("DRW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_known <- function(prior) {
  values <- values_known(prior)
  n <- length(values)
  if (n == 1L)
    inner <- sprintf("%s", values)
  else if (n <= 5)
    inner <- sprintf("c(%s)", paste(values, collapse = ","))
  else
    inner <- sprintf("c(%s,...,%s)", values[[1L]], values[[n]])
  sprintf("Known(%s)", inner)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_lin <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_lin <- str_call_args_lin(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_scale,
            args_lin,
            args_along,
            args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("Lin(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_linar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  args_ar <- str_call_args_ar(prior, suffix = NULL)
  args_lin <- str_call_args_lin(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_ar, args_lin, args_along, args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("%s(%s)", nm, args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_linex <- function(prior) {
  args_scale <- "s=0"
  args_lin <- str_call_args_lin(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_scale, args_lin, args_along, args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("Lin(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_norm <- function(prior) {
  args <- str_call_args_scale(prior)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("N(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_normfixed <- function(prior) {
  arg <- str_call_args_sd(prior)
  sprintf("NFix(%s)", arg)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwrandom <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale, args_sd, args_along, args_con, args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwrandomseasfix <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- "s_seas=0"
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwrandomseasvary <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- str_call_args_s_seas(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwzero <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale,
            args_sd,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwzeroseasfix <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- "s_seas=0"
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rwzeroseasvary <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- str_call_args_s_seas(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2infant <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale,
            args_sd_slope,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2_Infant(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2random <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale,
            args_sd,
            args_sd_slope,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2randomar <- function(prior) {
  is_ar1 <- is_ar1(prior)
  args_scale_rw <- str_call_args_scale_rw(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_ar <- str_call_args_ar(prior, suffix = "ar")
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale_rw,
            args_sd,
            args_sd_slope,
            args_ar,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("%s(%s)", prior[["specific"]][["nm"]], args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2randomseasfix <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- "s_seas=0"
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_slope,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2randomseasvary <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- str_call_args_s_seas(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_slope,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2zero <- function(prior) {
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale,
            args_sd,
            args_sd_slope,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2zeroar <- function(prior) {
  is_ar1 <- is_ar1(prior)
  args_scale_rw <- str_call_args_scale_rw(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_ar <- str_call_args_ar(prior, suffix = "ar")
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_scale_rw,
            args_sd,
            args_sd_slope,
            args_ar,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("%s(%s)", prior[["specific"]][["nm"]], args)
}


## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2zeroseasfix <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- "s_seas=0"
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_slope,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_rw2zeroseasvary <- function(prior) {
  args_n_seas <- str_call_args_n_seas(prior)
  args_s_seas <- str_call_args_s_seas(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_sd_seas <- str_call_args_sd_seas(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_n_seas,
            args_s_seas,
            args_scale,
            args_sd,
            args_sd_slope,
            args_sd_seas,
            args_along,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("RW2_Seas(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_spline <- function(prior) {
  args_n_comp <- str_call_args_n_comp(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_along <- str_call_args_along(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_n_comp,
            args_scale,
            args_sd,
            args_sd_slope,
            args_along,
            args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("Sp(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd <- function(prior) {
  args <- str_call_args_svd(prior)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_ar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  args_svd <- str_call_args_svd(prior)
  args_ar <- str_call_args_ar(prior, suffix = NULL)
  args_con <- str_call_args_con(prior)
  args <- c(args_svd,
            args_ar,
            args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("%s(%s)", nm, args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_drwrandom <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_coef,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_DRW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_drwzero <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_coef <- str_call_args_coef_drw(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_coef,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_DRW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_drw2random <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_sd_slope,
            args_coef,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_DRW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_drw2zero <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_coef <- str_call_args_coef_drw(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_sd_slope,
            args_coef,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_DRW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_lin <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_lin <- str_call_args_lin(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_svd,
            args_scale,
            args_lin,
            args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_Lin(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_linex <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- "s=0"
  args_lin <- str_call_args_lin(prior)
  args_con <- str_call_args_con(prior)
  args <- c(args_svd,
            args_scale,
            args_lin,
            args_con)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_Lin(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_rwrandom <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_RW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_rwzero <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_RW(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_rw2random <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- str_call_args_sd(prior)
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_sd_slope,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_RW2(%s)", args)
}

## HAS_TESTS
#' @export
str_call_prior.bage_prior_svd_rw2zero <- function(prior) {
  args_svd <- str_call_args_svd(prior)
  args_scale <- str_call_args_scale(prior)
  args_sd <- "sd=0"
  args_sd_slope <- str_call_args_sd_slope(prior)
  args_con <- str_call_args_con(prior)
  args_df <- str_call_args_df(prior)
  args <- c(args_svd,
            args_scale,
            args_sd,
            args_sd_slope,
            args_con,
            args_df)
  args <- args[nzchar(args)]
  args <- paste(args, collapse = ",")
  sprintf("SVD_RW2(%s)", args)
}


## 'str_nm_prior' -----------------------------------------------------------

#' Create Function Call Describing Prior
#'
#' Creates string describing prior that
#' looks like the constructor function
#'
#' @param prior An object of class "bage_prior"
#'
#' @returns A string
#'
#' @noRd
str_nm_prior <- function(prior) {
  UseMethod("str_nm_prior")
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_ar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  sprintf("%s()", nm)
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_drwrandom <- function(prior) {
  "DRW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_drwzero <- function(prior) {
  "DRW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_drw2random <- function(prior) {
  "DRW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_drw2zero <- function(prior) {
  "DRW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_known <- function(prior) {
  "Known()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_lin <- function(prior) {
  "Lin()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_linar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  sprintf("%s()", nm)
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_linex <- function(prior) {
  "Lin()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_norm <- function(prior) {
  "N()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_normfixed <- function(prior) {
  "NFix()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwrandom <- function(prior) {
  "RW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwrandomseasfix <- function(prior) {
  "RW_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwrandomseasvary <- function(prior) {
  "RW_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwzero <- function(prior) {
  "RW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwzeroseasfix <- function(prior) {
  "RW_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rwzeroseasvary <- function(prior) {
  "RW_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2infant <- function(prior) {
  "RW2_Infant()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2random <- function(prior) {
  "RW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2randomar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  sprintf("%s()", nm)
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2randomseasfix <- function(prior) {
  "RW2_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2randomseasvary <- function(prior) {
  "RW2_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2zero <- function(prior) {
  "RW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2zeroar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  sprintf("%s()", nm)
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2zeroseasfix <- function(prior) {
  "RW2_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_rw2zeroseasvary <- function(prior) {
  "RW2_Seas()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_spline <- function(prior) {
  "Sp()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd <- function(prior) {
  "SVD()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_ar <- function(prior) {
  nm <- prior[["specific"]][["nm"]]
  sprintf("%s()", nm)
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_drwrandom <- function(prior) {
  "SVD_DRW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_drwzero <- function(prior) {
  "SVD_DRW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_drw2random <- function(prior) {
  "SVD_DRW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_drw2zero <- function(prior) {
  "SVD_DRW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_lin <- function(prior) {
  "SVD_Lin()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_linex <- function(prior) {
  "SVD_Lin()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_rwrandom <- function(prior) {
  "SVD_RW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_rwzero <- function(prior) {
  "SVD_RW()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_rw2random <- function(prior) {
  "SVD_RW2()"
}

## HAS_TESTS
#' @export
str_nm_prior.bage_prior_svd_rw2zero <- function(prior) {
  "SVD_RW2()"
}


## 'transform_hyper' ----------------------------------------------------------

#' Transform to convert working TMB version
#' of parameter back to original units
#'
#' @param prior An object of class 'bage_prior'.
#'
#' @returns A list of functions.
#'
#' @noRd
transform_hyper <- function(prior) {
  UseMethod("transform_hyper")
}

## HAS_TESTS
#' @export
transform_hyper.bage_prior_ar <- function(prior)
  transform_hyper_ar(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_drwrandom <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_drwzero <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_drw2random <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_drw2zero <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_known <- function(prior)
  list()

## HAS_TESTS
#' @export
transform_hyper.bage_prior_lin <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_linar <- function(prior)
  transform_hyper_ar(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_linex <- function(prior)
  list()

## HAS_TESTS
#' @export
transform_hyper.bage_prior_norm <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_normfixed <- function(prior)
  list()

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwrandom <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwrandomseasfix <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwrandomseasvary <- function(prior)
  list(sd_seas = exp,
       sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwzero <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwzeroseasfix <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rwzeroseasvary <- function(prior)
  list(sd_seas = exp,
       sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2infant <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2random <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2randomar <- function(prior)
  transform_hyper_rw_ar(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2randomseasfix <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2randomseasvary <- function(prior)
  list(sd_seas = exp,
       sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2zero <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2zeroar <- function(prior)
  transform_hyper_rw_ar(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2zeroseasfix <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_rw2zeroseasvary <- function(prior)
  list(sd_seas = exp,
       sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_spline <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd <- function(prior)
  list()

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_ar <- function(prior)
  transform_hyper_ar(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_drwrandom <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_drwzero <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_drw2random <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_drw2zero <- function(prior)
  transform_hyper_drw(prior)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_lin <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_linex <- function(prior)
  list()

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_rwrandom <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_rwzero <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_rw2random <- function(prior)
  list(sd = exp)

## HAS_TESTS
#' @export
transform_hyper.bage_prior_svd_rw2zero <- function(prior)
  list(sd = exp)


## 'transform_hyper_draws' ----------------------------------------------------

#' Convert Draws of Hyper-Parameters for a Prior
#' from TMB Working Values to Original Units
#'
#' The default method applies the functions
#' returned by 'transform_hyper()' row by row.
#' Methods for priors with AR coefficients
#' also convert partial autocorrelations
#' to AR coefficients, which requires all
#' coefficients for a draw at once.
#'
#' @param prior An object of class 'bage_prior'.
#' @param x A matrix with one row per
#' hyper-parameter for 'prior', and one
#' column per draw.
#'
#' @returns A matrix with the same dimensions as 'x'.
#'
#' @noRd
transform_hyper_draws <- function(prior, x) {
  UseMethod("transform_hyper_draws")
}

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior <- function(prior, x) {
  transforms <- transform_hyper(prior)
  transform_rows(x = x, transforms = transforms)
}

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior_ar <- function(prior, x)
  transform_hyper_draws_ar(prior = prior, x = x)

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior_linar <- function(prior, x)
  transform_hyper_draws_ar(prior = prior, x = x)

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior_rw2randomar <- function(prior, x)
  transform_hyper_draws_ar(prior = prior, x = x)

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior_rw2zeroar <- function(prior, x)
  transform_hyper_draws_ar(prior = prior, x = x)

## HAS_TESTS
#' @export
transform_hyper_draws.bage_prior_svd_ar <- function(prior, x)
  transform_hyper_draws_ar(prior = prior, x = x)


## 'uses_along' ---------------------------------------------------------------

#' Whether Prior uses an 'along' Dimension
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE or FALSE.
#'
#' @noRd
uses_along <- function(prior) {
  UseMethod("uses_along")
}


## HAS_TESTS
#' @export
uses_along.bage_prior_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_known <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_along.bage_prior_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_linar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_norm <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_along.bage_prior_normfixed <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwrandomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwrandomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwzeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rwzeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2infant <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2randomar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2randomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2randomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2zeroar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2zeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_rw2zeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_spline <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_along.bage_prior_svd_rw2zero <- function(prior) TRUE


## 'uses_hyperrandfree' -------------------------------------------------------

#' Whether Prior Uses Hyper-Paremters that
#' Can Be Treated As Random Effects
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE or FALSE.
#'
#' @noRd
uses_hyperrandfree <- function(prior) {
  UseMethod("uses_hyperrandfree")
}

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_linar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rwrandomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rwrandomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rwzeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rwzeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2randomar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2randomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2randomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2zeroar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2zeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_rw2zeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_hyperrandfree.bage_prior_svd_lin <- function(prior) TRUE


## 'uses_matrix_effectfree_effect' --------------------------------------------

#' Whether prior uses matrix to convert effectfree to effect
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE or FALSE.
#'
#' @noRd
uses_matrix_effectfree_effect <- function(prior) {
  UseMethod("uses_matrix_effectfree_effect")
}

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_lin <- function(prior) {
  con <- prior[["specific"]][["con"]]
  identical(con, "by")
}

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_linar <- function(prior) {
  con <- prior[["specific"]][["con"]]
  identical(con, "by")
}

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwrandomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwrandomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwzeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rwzeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2infant <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2randomar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2randomseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2randomseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2zeroar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2zeroseasfix <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_rw2zeroseasvary <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_spline <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_matrix_effectfree_effect.bage_prior_svd_rw2zero <- function(prior) TRUE


## 'uses_offset_effectfree_effect' --------------------------------------------

#' Whether prior uses offset to convert effectfree to effect
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE or FALSE.
#'
#' @noRd
uses_offset_effectfree_effect <- function(prior) {
  UseMethod("uses_offset_effectfree_effect")
}

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior <- function(prior) FALSE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_ar <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_drwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_drwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_drw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_drw2zero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_lin <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_linex <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_rwrandom <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_rwzero <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_rw2random <- function(prior) TRUE

## HAS_TESTS
#' @export
uses_offset_effectfree_effect.bage_prior_svd_rw2zero <- function(prior) TRUE


## 'values_known' -------------------------------------------------------------

#' Given a prior that treats a term as known,
#' extract the known values
#'
#' @param An object of class 'bage_prior'
#'
#' @returns A vector of doubles.
#'
#' @noRd
values_known <- function(prior) {
  UseMethod("values_known")
}

## HAS_TESTS
#' @export
values_known.bage_prior_known <- function(prior) prior[["specific"]][["values"]]
