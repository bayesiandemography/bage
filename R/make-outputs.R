
#' Construct Elements of 'components' that are Implied
#' by Existing Elements
#'
#' Needed for priors such as 'bage_prior_linex' that
#' have non-standard stuctures
#'
#' @param components Tibble with estimates of hyper-parameters
#' @param mod Object of class 'bage_mod'
#'
#' @returns Modified version of 'components'
#'
#' @noRd
append_implied_comp <- function(components, mod) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  implied <- .mapply(make_implied_comp,
                     dots = list(prior = priors,
                                 dimnames_term = dimnames_terms),
                     MoreArgs = list(components = components,
                                     var_time = var_time,
                                     var_age = var_age,
                                     var_sexgender = var_sexgender))
  implied <- vctrs::vec_rbind(!!!implied)
  vctrs::vec_rbind(components, implied)
}



## HAS_TESTS
#' Combined Stored Draws and Point Estimates
#' from Inner and Outer Models
#'
#' Term used from inner model if 'use_term' is TRUE; otherwise
#' from outer model.
#'
#' Dispersion ignored.
#'
#' Covariates always taken from outer model.
#'
#' Data model parameters ignored.
#'
#' @param mod Model receiving the draws
#' @param mod_inner Model for which use_term is TRUE
#' @param mod_outer Model for which use_term is FALSE
#' @param use_term Logical vector
#'
#' @returns Modified version of 'mod'
#' 
#' @noRd
combine_stored_draws_point_inner_outer <- function(mod, mod_inner, mod_outer, use_term) { 
  priors <- mod[["priors"]]
  n_term <- length(priors)
  nms_term <- names(priors)
  terms_effectfree_inner <- make_terms_effectfree(mod_inner)
  terms_effectfree_outer <- make_terms_effectfree(mod_outer)
  terms_hyper_inner <- make_terms_hyper(mod_inner)
  terms_hyper_outer <- make_terms_hyper(mod_outer)
  terms_hyperrandfree_inner <- make_terms_hyperrandfree(mod_inner)
  terms_hyperrandfree_outer <- make_terms_hyperrandfree(mod_outer)
  draws_effectfree_inner <- mod_inner[["draws_effectfree"]]
  draws_effectfree_outer <- mod_outer[["draws_effectfree"]]
  draws_hyper_inner <- mod_inner[["draws_hyper"]]
  draws_hyper_outer <- mod_outer[["draws_hyper"]]
  draws_hyperrandfree_inner <- mod_inner[["draws_hyperrandfree"]]
  draws_hyperrandfree_outer <- mod_outer[["draws_hyperrandfree"]]
  point_effectfree_inner <- mod_inner[["point_effectfree"]]
  point_effectfree_outer <- mod_outer[["point_effectfree"]]
  point_hyper_inner <- mod_inner[["point_hyper"]]
  point_hyper_outer <- mod_outer[["point_hyper"]]
  point_hyperrandfree_inner <- mod_inner[["point_hyperrandfree"]]
  point_hyperrandfree_outer <- mod_outer[["point_hyperrandfree"]]
  draws_effectfree <- vector(mode = "list", length = n_term)
  draws_hyper <- vector(mode = "list", length = n_term)
  draws_hyperrandfree <- vector(mode = "list", length = n_term)
  point_effectfree <- double()
  point_hyper <- double()
  point_hyperrandfree <- double()
  for (i_term in seq_len(n_term)) {
    nm_term <- nms_term[[i_term]]
    use_inner <- use_term[[i_term]]
    if (use_inner) {
      is_term_effectfree <- terms_effectfree_inner == nm_term
      draws_effectfree[[i_term]] <- draws_effectfree_inner[is_term_effectfree, , drop = FALSE]
      point_effectfree <- c(point_effectfree, point_effectfree_inner[is_term_effectfree])
      is_term_hyper <- terms_hyper_inner == nm_term
      draws_hyper[[i_term]] <- draws_hyper_inner[is_term_hyper, , drop = FALSE]
      point_hyper <- c(point_hyper, point_hyper_inner[is_term_hyper])
      is_term_hyperrandfree <- terms_hyperrandfree_inner == nm_term
      draws_hyperrandfree[[i_term]] <- draws_hyperrandfree_inner[is_term_hyperrandfree, , drop = FALSE]
      point_hyperrandfree <- c(point_hyperrandfree, point_hyperrandfree_inner[is_term_hyperrandfree])
    }
    else {
      is_term_effectfree <- terms_effectfree_outer == nm_term
      draws_effectfree[[i_term]] <- draws_effectfree_outer[is_term_effectfree, , drop = FALSE]
      point_effectfree <- c(point_effectfree, point_effectfree_outer[is_term_effectfree])
      is_term_hyper <- terms_hyper_outer == nm_term
      draws_hyper[[i_term]] <- draws_hyper_outer[is_term_hyper, , drop = FALSE]
      point_hyper <- c(point_hyper, point_hyper_outer[is_term_hyper])
      is_term_hyperrandfree <- terms_hyperrandfree_outer == nm_term
      draws_hyperrandfree[[i_term]] <- draws_hyperrandfree_outer[is_term_hyperrandfree, , drop = FALSE]
      point_hyperrandfree <- c(point_hyperrandfree, point_hyperrandfree_outer[is_term_hyperrandfree])
    }
  }
  draws_coef_covariates <- mod_outer[["draws_coef_covariates"]]
  point_coef_covariates <- mod_outer[["point_coef_covariates"]]
  draws_effectfree <- do.call(rbind, draws_effectfree)
  draws_hyper <- do.call(rbind, draws_hyper)
  draws_hyperrandfree <- do.call(rbind, draws_hyperrandfree)
  mod[["draws_effectfree"]] <- draws_effectfree
  mod[["draws_hyper"]] <- draws_hyper
  mod[["draws_hyperrandfree"]] <- draws_hyperrandfree
  mod[["draws_coef_covariates"]] <- draws_coef_covariates
  mod[["point_effectfree"]] <- point_effectfree
  mod[["point_hyper"]] <- point_hyper
  mod[["point_hyperrandfree"]] <- point_hyperrandfree
  mod[["point_coef_covariates"]] <- point_coef_covariates
  mod
}


## HAS_TESTS
#' Standardize 'fitted' So It Conforms to 'con == "by"' Constraints
#'
#' @param prior Object of class 'bage_prior'
#' @param fitted A vector, possibly an rvec
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time dimension
#' @param var_age Name of age dimension
#'
#' @returns A standardized version of 'fitted'
#'
#' @noRd
con_by_fitted <- function(prior,
                          fitted,
                          dimnames_term,
                          var_time,
                          var_age) {
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  dim <- lengths(dimnames_term)
  m <- make_matrix_con_by(i_along = i_along,
                          dim = dim)
  fitted <- m %*% fitted
}


## HAS_TESTS
#' Return Values for Higher-Level Parameters from Fitted Model
#'
#' @param mod A fitted object of class 'bage_mod'
#' estimates
#'
#' @returns A tibble
#'
#' @noRd
draw_vals_components_fitted <- function(mod) {
  term <- make_term_components(mod)
  comp <- make_comp_components(mod)
  level <- make_level_components(mod)
  draws <- make_draws_components(mod)
  tibble::tibble(term = term,
                 component = comp,
                 level = level,
                 .fitted = draws)
}


## HAS_TESTS
#' Helper Function for 'generate' Methods for 'bage_prior' that
#' Uses SVD
#'
#' @param x Object of class 'bage_prior' that uses SVD
#' @param n_elements Number of element
#' @param n_along Number of element in 'along' dimension
#' @param n_by Number of combinations of categories for 'by' variables
#' @param n_draw Number of draws
#'
#' @returns A named list
#'
#' @noRd
generate_prior_svd_helper <- function(x, n_element, n_along, n_by, n_draw) {
  uses_along_by <- missing(n_element)
  ssvd <- x[["specific"]][["ssvd"]]
  v <- x[["specific"]][["v"]]
  nm_ssvd <- x[["specific"]][["nm_ssvd"]]
  n_comp <- x[["specific"]][["n_comp"]]
  indep <- x[["specific"]][["indep"]]
  if (isTRUE(indep) && !has_sexgender(ssvd))
    indep <- NULL
  if (uses_along_by)
    generate_ssvd_helper(ssvd = ssvd,
                         v = v,
                         nm_ssvd = nm_ssvd,
                         n_along = n_along,
                         n_by = n_by,
                         n_draw = n_draw,
                         n_comp = n_comp,
                         indep = indep,
                         age_labels = NULL)
  else
    generate_ssvd_helper(ssvd = ssvd,
                         v = v,
                         nm_ssvd = nm_ssvd,
                         n_element = n_element,
                         n_draw = n_draw,
                         n_comp = n_comp,
                         indep = indep,
                         age_labels = NULL)
}


## HAS_TESTS
#' Generate Values for Scaled SVD
#'
#' Used by 'generate' method for "bage_ssvd" and 'generate'
#' method for "bage_prior" (after minor rearrangement
#' by function 'generate_prior_svd_helper').
#'
#' @param svd An object of class `"bage_ssvd"`.
#' @param v Version of data.
#' @param n_along Number of element in 'along' dimension (always 1 for SVD() prior)
#' @param n_by Number of combinations of categories for 'by' variables
#' @param n_comp Number of SVD components to be used
#' @param indep Whether to use independent SVDs for sexes/genders
#' @param n_draw Number of random draws to generate.
#' @param age_labels Vector of age labels
#'
#' @returns A named list
#'
#' @noRd
generate_ssvd_helper <- function(ssvd,
                                 v,
                                 nm_ssvd,
                                 n_element,
                                 n_along,
                                 n_by,
                                 n_comp,
                                 indep,
                                 n_draw,
                                 age_labels) {
  data <- ssvd[["data"]]
  version <- data[["version"]]
  versions <- unique(version)
  if (is.null(v)) {
    v <- versions[[1L]]
  }
  else {
    if (!(v %in% versions)) {
      n_version <- length(versions)
      if (n_version > 1L)
        msg_valid <- "Valid values for {.var v} with {.arg {nm_ssvd}} are: {.val {versions}}."
      else
        msg_valid <- "Only valid value for {.var v} with {.arg {nm_ssvd}} is {.val {versions}}."
      abort_msg(c("Invalid value for version parameter {.var v}.",
                  i = msg_valid),
                call = user_frame())
    }
  }
  uses_along_by <- missing(n_element)
  if (uses_along_by) {
    check_n(n = n_along, nm_n = "n_along")
    check_n(n = n_by, nm_n = "n_by")
    n_element <- n_by * n_along
  }
  else
    check_n(n = n_element, nm_n = "n_element")
  check_n(n = n_draw, nm_n = "n_draw")
  n_comp_ssvd <- get_n_comp(ssvd)
  if (is.null(n_comp))
    n_comp <- ceiling(n_comp_ssvd / 2)
  else {
    check_n(n = n_comp, nm_n = "n_comp")
    if (n_comp > n_comp_ssvd)
      abort_msg(c("{.arg n_comp} larger than number of components of {.arg x}.",
                  i = "{.arg n_comp}: {.val {n_comp}}.",
                  i = "Number of components: {.val {n_comp_ssvd}}."),
                call = user_frame())
  }
  n_comp <- as.integer(n_comp)
  has_indep_arg <- !is.null(indep)
  if (has_indep_arg) {
    if (identical(length(indep), 1L) && is.na(indep)) {
      has_total <- "total" %in% data[["type"]]
      if (has_total)
        type <- "total"
      else
        abort_msg(paste("{.arg indep} is {.val {NA}} but {.arg x}",
                        "does not have results for total population."),
                  call = user_frame())
    }
    else {
      check_flag(x = indep, nm_x = "indep")
      if (!has_sexgender(ssvd))
        abort_msg(paste("Value supplied for {.arg indep}, but {.arg x}",
                        "does not have a sex/gender dimension."),
                  call = user_frame())
      type <- if (indep) "indep" else "joint"
    }
  }
  else {
    has_indep <- "indep" %in% data[["type"]]
    if (has_indep)
      type <- "indep"
    else
      type <- "total"
  }
  has_age <- !is.null(age_labels)
  if (has_age) {
    age_labels <- tryCatch(poputils::reformat_age(age_labels, factor = FALSE),
                           error = function(e) e)
    if (inherits(age_labels, "error"))
      abort_msg(c("Problem with {.arg age_labels}.",
                  i = age_labels[["message"]]),
                call = user_frame())
  }
  is_type <- data[["type"]] == type
  is_version <- data[["version"]] == v
  data_type_version <- data[is_type & is_version, , drop = FALSE]
  if (has_age) {
    is_matched <- vapply(data_type_version[["labels_age"]], setequal, TRUE, y = age_labels)
    if (!any(is_matched))
      abort_msg("Can't find labels from {.arg age_labels} in {.arg x}.",
                call = user_frame())
    i_matched <- which(is_matched)
  }
  else {
    lengths_labels <- lengths(data_type_version[["labels_age"]])
    i_matched <- which.max(lengths_labels)
  }
  levels_age <- data_type_version[["labels_age"]][[i_matched]]
  levels_sexgender <- data_type_version[["labels_sexgender"]][[i_matched]]
  levels_age <- unique(levels_age)
  levels_sexgender <- unique(levels_sexgender)
  n_sexgender <- length(levels_sexgender)
  is_total <- type == "total"
  agesex <- if (is_total) "age" else "age:sex"
  joint <- type == "joint"
  matrix <- get_matrix_or_offset_svd(ssvd = ssvd,
                                     v = v,
                                     nm_ssvd = nm_ssvd,
                                     levels_age = levels_age,
                                     levels_sexgender = levels_sexgender,
                                     joint = joint,
                                     agesex = agesex,
                                     get_matrix = TRUE,
                                     n_comp = n_comp)
  offset <- get_matrix_or_offset_svd(ssvd = ssvd,
                                     v = v,
                                     nm_ssvd = nm_ssvd,
                                     levels_age = levels_age,
                                     levels_sexgender = levels_sexgender,
                                     joint = joint,
                                     agesex = agesex,
                                     get_matrix = FALSE,
                                     n_comp = n_comp)
  n_svd <- ncol(matrix)
  I <- Matrix::.sparseDiagonal(n_element)
  ones <- Matrix::sparseMatrix(i = seq_len(n_element),
                               j = rep(1L, times = n_element),
                               x = rep(1, times = n_element))
  matrix <- Matrix::kronecker(I, matrix)
  offset <- Matrix::kronecker(ones, offset)
  offset <- as.double(offset)
  if (uses_along_by) {
    dim <- c(n_svd, n_by, n_along)
    matrix_along_by <- make_matrix_along_by_inner(i_along = 3L, dim = dim)
  }
  else {
    dim <- c(n_svd, n_element)
    matrix_along_by <- make_matrix_along_by_inner(i_along = 1L, dim = dim)
  }    
  if (uses_along_by) {
    if (is_total)
      levels <- list(by = seq_len(n_by),
                     along = seq_len(n_along),
                     age = levels_age)
    else
      levels <- list(by = seq_len(n_by),
                     along = seq_len(n_along),
                     sex = levels_sexgender,
                     age = levels_age)
  }
  else {
    if (is_total)
      levels <- list(element = seq_len(n_element),
                     age = levels_age)
    else 
      levels <- list(element = seq_len(n_element),
                     sex = levels_sexgender,
                     age = levels_age)
  }
  levels_draw <- list(draw = seq_len(n_draw))
  levels <- c(levels_draw, levels)
  ans <- vctrs::vec_expand_grid(!!!levels)
  ans[["draw"]] <- paste("Draw", ans[["draw"]])
  ans[["draw"]] <- factor(ans[["draw"]], levels = unique(ans[["draw"]]))
  if (uses_along_by) {
    ans[["by"]] <- paste("By", ans[["by"]])
    ans[["by"]] <- factor(ans[["by"]], levels = unique(ans[["by"]]))
  }
  if (!is_total)
    ans[["sex"]] <- poputils::reformat_sex(ans[["sex"]])
  ans[["age"]] <- poputils::reformat_age(ans[["age"]])
  ans <- tibble::tibble(ans)
  list(ans = ans,
       matrix = matrix,
       offset = offset,
       matrix_along_by = matrix_along_by)
}


## HAS_TESTS
#' Get Values for 'disp' for a Data Model
#'
#' @param datamod Objoect of class "bage_datamod"
#'
#' @returns A numeric vector, the same length as 'outcome'
#'
#' @noRd
get_datamod_disp <- function(datamod) {
  disp <- datamod[["disp"]]
  disp_matrix_outcome <- datamod[["disp_matrix_outcome"]]
  disp <- disp_matrix_outcome %*% disp
  disp <- as.numeric(disp)
  disp
}


## HAS_TESTS
#' Get Values for 'prob' for a Data Model
#'
#' @param datamod Object of class "bage_datamod"
#' @param components Data frame with estimate of 'prob'
#'
#' @returns An rvec, the same length as 'outcome'
#'
#' @noRd
get_datamod_prob <- function(datamod, components) {
  prob_matrix_outcome <- datamod[["prob_matrix_outcome"]]
  is_prob <- (components[["term"]] == "datamod"
    & components[["component"]] == "prob")
  prob <- components[[".fitted"]][is_prob]
  prob <- prob_matrix_outcome %*% prob
  prob
}


## HAS_TESTS
#' Get Values for 'rate' for a Data Model
#'
#' @param datamod Object of class "bage_datamod"
#' @param components Data frame with estimate of 'rate'
#'
#' @returns An rvec, the same length as 'outcome'
#'
#' @noRd
get_datamod_rate <- function(datamod, components) {
  rate_matrix_outcome <- datamod[["rate_matrix_outcome"]]
  is_rate <- (components[["term"]] == "datamod"
    & components[["component"]] == "rate")
  rate <- components[[".fitted"]][is_rate]
  rate <- rate_matrix_outcome %*% rate
  rate
}


## HAS_TESTS
#' Subset the Rows of a Data Model's Outcome Matrices
#'
#' Data models map their parameters to rows of 'data'
#' through matrices named '<param>_matrix_outcome', which have
#' one row per row of 'data'. When 'augment()' works with a
#' subset of rows, these matrices must be subset in the
#' same way, so that values such as 'prob' or 'sd' line up
#' with the outcome and offset.
#'
#' @param datamod Object of class "bage_datamod", or NULL
#' @param rows Index vector for rows of 'data', or NULL
#'
#' @returns A modified version of 'datamod'
#'
#' @noRd
subset_datamod_rows <- function(datamod, rows) {
  if (is.null(datamod) || is.null(rows))
    return(datamod)
  nms <- grep("_matrix_outcome$", names(datamod), value = TRUE)
  for (nm in nms)
    datamod[[nm]] <- datamod[[nm]][rows, , drop = FALSE]
  datamod
}


## HAS_TESTS
#' Get Values for 'sd' for a Data Model
#'
#' @param datamod Object of class "bage_datamod"
#' that has a 'sd' parameter
#'
#' @returns A numeric vector, the same length as 'outcome'
#'
#' @noRd
get_datamod_sd <- function(datamod) {
  sd_sd <- datamod[["sd_sd"]]
  sd_matrix_outcome <- datamod[["sd_matrix_outcome"]]
  sd <- sd_matrix_outcome %*% sd_sd
  sd <- as.numeric(sd)
  sd
}


## HAS_TESTS
#' Extract Values for Dispersion
#'
#' Works with fitted or unfitted models
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A tibble
#'
#' @noRd
get_disp <- function(mod) {
  if (has_disp(mod)) {
    if (is_fitted(mod)) {
      ans <- mod[["draws_disp"]]
      ans <- matrix(ans, nrow = 1L)
      ans <- rvec::rvec_dbl(ans)
    }
    else {
      n_draw <- mod[["n_draw"]]
      ans <- draw_vals_disp(mod, n_sim = n_draw)
    }
  }
  else
    ans <- NULL
  ans
}


## HAS_TESTS
#' Get the Name of the Term(s) for Element(s) in the 'est'
#' Object Returned by TMB
#'
#' @param est Named list
#' @param index_term Integer vector with indices of
#' elements within unlisted version of 'est'
#'
#' @returns A character vector
#'
#' @noRd
get_term_from_est <- function(est, index_term) {
  nm_term <- lapply(est, names)
  nm_term <- unlist(nm_term, use.names = FALSE)
  ans <- nm_term[index_term]
  ans <- unique(ans)
  ans
}


## HAS_TESTS
#' Impute Missing Values for True Outcome
#'
#' Should only be called when 'outcome'
#' has missing values (since it converts
#' 'outcome' to an rvec.)
#'
#' In "norm" case, assume that 'offset',
#' 'expected', and 'disp' are all on the original
#' scale.
#'
#' Imputation not done for cells where
#' 'offset' is NA.
#' 
#' @param nm_distn Name of distribution:
#' "pois", "binom", or "norm"
#' @param outcome Values for true outcome,
#' which must contain NAs. Numeric or rvec.
#' @param offset Exposure/trials/weights.
#' Numeric or rvec.
#' @param expected Expected values
#' for rate/prob/mean. An rvec.
#' @param disp Dispersion. An rvec or NULL.
#'
#' @returns An rvec
#'
#' @noRd
impute_outcome_true <- function(nm_distn,
                                outcome,
                                offset,
                                expected,
                                disp) {
  n_draw <- rvec::n_draw(expected)
  n_val <- length(expected)
  has_disp <- !is.null(disp)
  if (rvec::is_rvec(outcome))
    outcome <- as.numeric(outcome)
  else
    outcome <- rep(outcome, times = n_draw)
  if (rvec::is_rvec(offset))
    offset <- as.numeric(offset)
  else
    offset <- rep(offset, times = n_draw)
  expected <- as.numeric(expected)
  if (has_disp) {
    disp <- as.numeric(disp)
    disp <- rep(disp, each = n_val)
  }
  is_impute <- is.na(outcome) & !is.na(offset) & !is.na(expected)
  if (nm_distn == "norm")
    is_impute <- is_impute & (offset > 0) ## weight of 0 means no information
  n_impute <- sum(is_impute)
  ans <- outcome
  if (n_impute > 0L) {
    if (nm_distn == "pois") {
      if (has_disp) {
        shape <- 1 / disp[is_impute]
        scale <- expected[is_impute] * offset[is_impute] * disp[is_impute]
        lambda <- stats::rgamma(n = n_impute,
                                shape = shape,
                                scale = scale)
      }
      else 
        lambda <- expected[is_impute] * offset[is_impute]
      ans_impute <- rpois_guarded(lambda)
    }
    else if (nm_distn == "binom") {
      if (has_disp) {
        shape1 <- expected[is_impute] / disp[is_impute]
        shape2 <- (1 - expected[is_impute]) / disp[is_impute]
        prob <- stats::rbeta(n = n_impute,
                             shape1 = shape1,
                             shape2 = shape2)
      }
      else
        prob <- expected[is_impute]
      size <- offset[is_impute]
      ans_impute <- rbinom_guarded(size = size, prob = prob)
    }
    else if (nm_distn == "norm") {
      mean <- expected[is_impute]
      sd <- disp[is_impute] / sqrt(offset[is_impute])
      ans_impute <- stats::rnorm(n = n_impute, mean = mean, sd = sd)
    }
    else
      abort_msg("Invalid value for {.var nm_distn}.", .internal = TRUE)
    ans[is_impute] <- ans_impute
  }
  ans <- matrix(ans, nrow = n_val, ncol = n_draw)
  ans <- rvec::rvec_dbl(ans)
  ans
}



## HAS_TESTS
#' Derive the Name of the 'along' Dimension for Terms in Model
#'
#' Returns NA for terms that do not have an "along" dimension
#' 
#' @param mod An object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_along_mod <- function(mod) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  n_term <- length(priors)
  ans <- character(length = n_term)
  nms <- names(priors)
  names(ans) <- nms
  for (i_term in seq_len(n_term)) {
    prior <- priors[[i_term]]
    dimnames_term <- dimnames_terms[[i_term]]
    if (uses_along(prior)) {
      i_along <- make_i_along(prior = prior,
                              dimnames_term = dimnames_term,
                              var_time = var_time,
                              var_age = var_age)
      nm_split <- dimnames_to_nm_split(dimnames_term)
      ans[[i_term]] <- nm_split[[i_along]]
    }
    else
      ans[[i_term]] <- NA_character_
  }
  ans
}


## HAS_TESTS
#' Make variable identifying component in 'components'
#'
#' Helper function for function 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_comp_components <- function(mod) {
  dimnames_terms <- mod[["dimnames_terms"]]
  terms_effects <- make_terms_effects(dimnames_terms)
  hyper <- make_hyper(mod)
  term_spline <- make_term_spline(mod)
  term_svd <- make_term_svd(mod)
  has_disp <- has_disp(mod)
  effect <- rep("effect", times = length(terms_effects))
  hyper <- rep("hyper", times = length(hyper))
  hyperrand <- make_comp_hyperrand(mod)
  spline <- rep("spline", times = length(term_spline))
  svd <- rep("svd", times = length(term_svd))
  covariates <- make_comp_covariates(mod)
  disp <- rep("disp", times = has_disp)
  datamod <- make_comp_datamod(mod)
  ans <- c(effect,
           hyper,
           hyperrand,
           spline,
           svd,
           covariates,
           disp,
           datamod)
  ans
}


## HAS_TESTS
#' Make Variable Identifying Component in
#' Covariates Part of 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_comp_covariates <- function(mod) {
  if (!has_covariates(mod))
    return(character())
  covariates_nms <- mod[["covariates_nms"]]
  n_covariates <- length(covariates_nms)
  rep("coef", times = n_covariates)
}


## HAS_TESTS
#' Make Character Vector with Component for Data Model
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_comp_datamod <- function(mod) {
  if (has_datamod_param(mod)) {
    datamod <- mod[["datamod"]]
    make_datamod_comp(datamod)
  }
  else
    character()
}


## HAS_TESTS
#' Make Variable Identifying Component in 'components' - Hyperrand Only
#'
#' Helper function for function 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_comp_hyperrand <- function(mod) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- .mapply(comp_hyperrand,
                 dots = list(prior = priors,
                             dimnames_term = dimnames_terms),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender))
  ans <- unlist(ans)
  ans
}


## HAS_TESTS
#' Make copies of the original data to use
#' for replicate data
#'
#' @param data Original data supplied to model. A tibble.
#' @param n Number of replicates
#'
#' @returns A tibble
#'
#' @noRd
make_copies_repdata <- function(data, n) {
  n_row_data <- nrow(data)
  .replicate <- make_levels_replicate(n = n, n_row_data = n_row_data)
  .replicate <- tibble::tibble(.replicate = .replicate)
  data <- rep(list(data), times = n + 1L) # n replicates, plus original
  data <- vctrs::vec_rbind(!!!data)
  vctrs::vec_cbind(.replicate, data)
}


## HAS_TESTS
#' Make Draws from Coefficients for Covariates
#'
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A matrix
#' 
#' @noRd
make_draws_coef_covariates <- function(est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  n_hyper <- length(est[["hyper"]])
  n_hyperrandfree <- length(est[["hyperrandfree"]])
  n_disp <- length(est[["log_disp"]])
  n_coef_covariates <- length(est[["coef_covariates"]])
  n_from <- n_effectfree + n_hyper + n_hyperrandfree + n_disp + 1L
  i_coef_covariates <- seq.int(from = n_from, length.out = n_coef_covariates)
  draws_post[i_coef_covariates, , drop = FALSE]
}


## HAS_TESTS
#' Make draws from posterior distribution of
#' all parameters other than lowest-level
#' rates/probs/means
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A matrix
#'
#' @noRd
make_draws_components <- function(mod) {
  ## effects
  effectfree <- mod[["draws_effectfree"]]
  ans_effects <- make_effects(mod = mod, effectfree = effectfree)
  ans_effects <- do.call(rbind, ans_effects)
  ans_effects <- rvec::rvec_dbl(ans_effects)
  ## hyper
  hyper <- mod[["draws_hyper"]]
  ans_hyper <- rvec::rvec_dbl(hyper)
  ## hyperrand
  ans_hyperrand <- make_hyperrand(mod)    
  ## spline
  ans_spline <- make_spline(mod = mod, effectfree = effectfree)
  ans_spline <- rvec::rvec_dbl(ans_spline)
  ## svd
  ans_svd <- make_svd(mod = mod, effectfree = effectfree)
  ans_svd <- rvec::rvec_dbl(ans_svd)
  ## combine
  ans <- c(ans_effects, ans_hyper, ans_hyperrand, ans_spline, ans_svd)
  ## covariates
  if (has_covariates(mod)) {
    ans_coef_covariates <- mod[["draws_coef_covariates"]]
    ans_coef_covariates <- rvec::rvec_dbl(ans_coef_covariates)
    ans <- c(ans, ans_coef_covariates)
  }
  ## disp
  if (has_disp(mod)) {
    ans_disp <- get_disp(mod)
    ans <- c(ans, ans_disp)
  }
  if (has_datamod_param(mod)) {
    datamod <- mod[["datamod"]]
    transform_param <- get_datamod_transform_param(datamod)
    ans_datamod <- mod[["draws_datamod_param"]]
    ans_datamod <- rvec::rvec_dbl(ans_datamod)
    ans_datamod <- transform_param(ans_datamod)
    ans <- c(ans, ans_datamod)
  }
  ## return
  ans <- unname(ans)
  ans
}


## HAS_TESTS
#' Make Draws from Datamod Parameters
#'
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A matrix
#' 
#' @noRd
make_draws_datamod_param <- function(est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  n_hyper <- length(est[["hyper"]])
  n_hyperrandfree <- length(est[["hyperrandfree"]])
  n_disp <- length(est[["log_disp"]])
  n_coef_covariates <- length(est[["coef_covariates"]])
  n_datamod_param <- length(est[["datamod_param"]])
  n_from <- (n_effectfree
    + n_hyper
    + n_hyperrandfree
    + n_disp
    + n_coef_covariates
    + 1L)
  i_datamod_param <- seq.int(from = n_from, length.out = n_datamod_param)
  draws_post[i_datamod_param, , drop = FALSE]
}



## HAS_TESTS
#' Make Draws for Dispersion Parameter
#'
#' Includes transforming back to natural units.
#'
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A numeric vector.
#' 
#' @noRd
make_draws_disp <- function(est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  n_hyper <- length(est[["hyper"]])
  n_hyperrandfree <- length(est[["hyperrandfree"]])
  i_disp <- n_effectfree + n_hyper + n_hyperrandfree + 1L
  ans <- draws_post[i_disp, ]
  ans <- exp(ans)
  ans
}


## HAS_TESTS
#' Make Draws from Free Effect Parameters
#'
#' Make draws from 'effectfree' (as opposed
#' to 'effect', the values that users see.)
#
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A matrix
#' 
#' @noRd
make_draws_effectfree <- function(est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  i_effectfree <- seq_len(n_effectfree)
  draws_post[i_effectfree, , drop = FALSE]
}


## HAS_TESTS
#' Make Draws from Hyper-Parameters
#'
#' Does not include hyperrand or disp.
#' Includes transforming back to natural units.
#'
#' @param mod Object of class 'bage_mod'
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A matrix
#' 
#' @noRd
make_draws_hyper <- function(mod, est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  n_hyper <- length(est[["hyper"]])
  i_hyper <- seq.int(from = n_effectfree + 1L, length.out = n_hyper)
  ans <- draws_post[i_hyper, , drop = FALSE]
  transform_hyper_all(mod = mod, x = ans)
}


## HAS_TESTS
#' Make Draws from Hyper-Parameters that can be
#' Treated as Random Effects
#'
#' @param est Named list. Output from TMB.
#' @param draws_post Posterior draws for all parameters
#' estimated in TMB. Output from 'make_draws_post'.
#'
#' @returns A matrix
#' 
#' @noRd
make_draws_hyperrandfree <- function(est, draws_post) {
  n_effectfree <- length(est[["effectfree"]])
  n_hyper <- length(est[["hyper"]])
  n_hyperrandfree <- length(est[["hyperrandfree"]])
  i_hyperrandfree <- seq.int(from = n_effectfree + n_hyper + 1L,
                             length.out = n_hyperrandfree)
  draws_post[i_hyperrandfree, , drop = FALSE]
}


## HAS_TESTS
#' Make Initial Draws from Posterior Distribution
#'
#' Make draws of variables included in 'prec'
#' matrix of TMB model output.
#'
#' If the Cholesky decomposition of
#' 'prec' is successful, then use that.
#' Otherwise, use the eigen decomposition.
#' Insert values for parameters that were
#' fixed via the 'map' function
#'
#' @param est Named list with estimates returned by TMB
#' @param prec Precision matrix returned by TMB
#' @param map 'map' argument to TMB
#' @param n_draw Number of posterior draws
#' @param max_jitter Maximum amount added to matrix
#' to enable Cholesky factorization
#' 
#' @returns A matrix
#'
#' @noRd
make_draws_post <- function(est, prec, map, n_draw, max_jitter) {
  is_fixed <- make_is_fixed(est = est, map = map)
  est_unlist <- unlist(est)
  mu <- est_unlist[!is_fixed]
  CH <- safe_chol_prec(Q = prec, max_jitter = max_jitter)
  is_sparse <- methods::is(CH, "CHMfactor")
  if (is_sparse) {
    draws_nonfixed <- rmvn_from_sparse_CH(CH = CH,
                                          mu = mu,
                                          n_draw = n_draw,
                                          prec = prec)
  }
  else {
    draws_nonfixed <- rmvnorm_chol(n = n_draw,
                                   mean = mu,
                                   CH = CH)
  }
  ans <- matrix(NA_real_, nrow = length(is_fixed), ncol = n_draw)
  ans[!is_fixed, ] <- draws_nonfixed
  ans[is_fixed, ] <- est_unlist[is_fixed]
  ans
}


## HAS_TESTS
#' Construct Estimates of Effects from Estimates of Free Parameters
#'
#' @param mod A fitted object of class "bage_mod"
#' @param effectfree Posterior draws for free parameters
#'
#' @returns A matrix
#' 
#' @noRd
make_effects <- function(mod, effectfree) {
  matrices <- make_matrices_effectfree_effect(mod)
  offsets <- make_offsets_effectfree_effect(mod)
  lengths_effectfree <- vapply(matrices, ncol, 1L)
  is_draws <- is.matrix(effectfree)
  if (is_draws) {
    effectfree_split <- split_matrix_rows(m = effectfree,
                                          nrows = lengths_effectfree)
  }
  else
    effectfree_split <- split_vector_lengths(v = effectfree,
                                             lengths = lengths_effectfree)
  ans <- .mapply(function(m, x, o) Matrix::as.matrix(m %*% x + o),
                 dots = list(m = matrices,
                             x = effectfree_split,
                             o = offsets),
                 MoreArgs = list())
  names(ans) <- names(matrices)
  ans
}


## HAS_TESTS
#' Make Values for Hyperrand
#'
#' Includes converting from unconstrained to constrained where necessary
#'
#' @param mod Fitted object of class 'bage_mod'
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand <- function(mod) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  n_draw <- mod[["n_draw"]]
  hyperrandfree <- mod[["draws_hyperrandfree"]]
  effectfree <- mod[["draws_effectfree"]]
  terms_hyperrandfree <- make_terms_hyperrandfree(mod)
  terms_effectfree <- make_terms_effectfree(mod)
  hyperrandfree <- split(hyperrandfree, terms_hyperrandfree)
  effectfree <- split(effectfree, terms_effectfree)
  hyperrandfree <- lapply(hyperrandfree, matrix, ncol = n_draw)
  effectfree <- lapply(effectfree, matrix, ncol = n_draw)
  hyperrandfree <- lapply(hyperrandfree, rvec::rvec_dbl)
  effectfree <- lapply(effectfree, rvec::rvec_dbl)
  ans <- .mapply(make_hyperrand_one,
                 dots = list(prior = priors,
                             hyperrandfree = hyperrandfree,
                             effectfree = effectfree,
                             dimnames_term = dimnames_terms),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender))
  vctrs::vec_c(!!!ans)
}


## HAS_TESTS
#' Derive Values for Hyper-Paramers Involving Lines
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand_lin <- function(prior,
                               hyperrandfree,
                               effectfree,
                               dimnames_term,
                               var_time,
                               var_age,
                               var_sexgender) {
  matrix_along_by_effectfree <- make_matrix_along_by_effectfree(prior = prior,
                                                                dimnames_term = dimnames_term,
                                                                var_time = var_time,
                                                                var_age = var_age,
                                                                var_sexgender = var_sexgender)
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  matrix_along_by_effect <- make_matrix_along_by_effect(prior = prior,
                                                        dimnames_term = dimnames_term,
                                                        var_time = var_time,
                                                        var_age = var_age)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  v <- seq_len(n_along) - 0.5 * (n_along + 1)
  n_draw <- rvec::n_draw(hyperrandfree)
  trend <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i_along <- matrix_along_by_effectfree[, i_by] + 1L
    trend[i_along] <- hyperrandfree[[i_by]] * v
  }
  error <- effectfree - trend
  trend <- matrix_effectfree_effect %*% trend
  error <- matrix_effectfree_effect %*% error
  ## calculate slope on constrained space
  n_by_constr <- ncol(matrix_along_by_effect)
  slope <- rvec::new_rvec_dbl(length = n_by_constr, n_draw = n_draw)
  for (i_by in seq_len(n_by_constr)) {
    i_1 <- matrix_along_by_effect[1L, i_by] + 1L
    i_2 <- matrix_along_by_effect[2L, i_by] + 1L
    slope[[i_by]] <- trend[[i_2]] - trend[[i_1]]
  }
  vctrs::vec_c(slope, trend, error)
}


## HAS_TESTS
#' Derive Values for Hyper-Parameters Involving Fixed Seasonal Effects and
#' Random Initial Value Random Walk
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand_randomseasfix <- function(prior,
                                         hyperrandfree,
                                         effectfree,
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
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  n_draw <- rvec::n_draw(hyperrandfree)
  season <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    sum_seas <- 0
    for (i_along in seq_len(n_along)) {
      i_season <- matrix_along_by_effectfree[i_along, i_by] + 1L
      index_seas <- (i_along - 1L) %% n_seas
      is_final_seas <- index_seas == n_seas - 1L
      if (!is_final_seas) {
        i_hyper <- index_seas + (i_by - 1L) * (n_seas - 1L) + 1L
        season[[i_season]] <- hyperrandfree[[i_hyper]]
        sum_seas <- sum_seas + hyperrandfree[[i_hyper]]
      }
      else {
        season[[i_season]] <- -sum_seas
        sum_seas <- 0
      }
    }
  }
  trend <- effectfree - season
  trend <- matrix_effectfree_effect %*% trend
  season <- matrix_effectfree_effect %*% season
  vctrs::vec_c(trend, season)
}


## HAS_TESTS
#' Derive Values for Hyper-Parameters Involving Varying Seasonal Effects
#' and Random Initial Value Random Walk
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand_randomseasvary <- function(prior,
                                          hyperrandfree,
                                          effectfree,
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
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  n_along_hyper <- length(hyperrandfree) %/% n_by
  n_draw <- rvec::n_draw(hyperrandfree)
  season <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i_along_hyper <- 1L
    sum_seas <- 0
    for (i_along in seq_len(n_along)) {
      index_seas <- (i_along - 1L) %% n_seas
      is_last_seas <- index_seas == n_seas - 1L
      i_season <- matrix_along_by_effectfree[i_along, i_by] + 1L
      if (!is_last_seas) {
        i_hyper <- i_along_hyper + (i_by - 1L) * n_along_hyper
        i_along_hyper <- i_along_hyper + 1L
        season[[i_season]] <- hyperrandfree[[i_hyper]]
        sum_seas <- sum_seas + hyperrandfree[[i_hyper]]
      }
      if (is_last_seas) {
        season[[i_season]] <- -sum_seas
        sum_seas <- 0
      }
    }
  }
  trend <- effectfree - season
  trend <- matrix_effectfree_effect %*% trend
  season <- matrix_effectfree_effect %*% season
  vctrs::vec_c(trend, season)
}


## HAS_TESTS
#' Derive Values for Hyper-Parameters Involving Fixed Seasonal Effects and
#' Zero Initial Value Random Walk
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand_zeroseasfix <- function(prior,
                                       hyperrandfree,
                                       effectfree,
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
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  n_draw <- rvec::n_draw(hyperrandfree)
  season <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    sum_seas <- 0
    for (i_along in seq_len(n_along)) {
      i_season <- matrix_along_by_effectfree[i_along, i_by] + 1L
      if (i_along == 1L) {
        effectfree_first <- effectfree[[i_season]]
        season[[i_season]] <- effectfree_first
      }
      else if (i_along < n_seas) {
        i_hyper <- i_along - 1L + (i_by - 1L) * (n_seas - 2L)
        season[[i_season]] <- effectfree_first + hyperrandfree[[i_hyper]]
        sum_seas <- sum_seas + hyperrandfree[[i_hyper]]
      }
      else if (i_along == n_seas) {
        season[[i_season]] <- -sum_seas - (n_seas - 1) * effectfree_first
      }
      else {
        i_season_prev <- matrix_along_by_effectfree[i_along - n_seas, i_by] + 1L
        season[[i_season]] <- season[[i_season_prev]]
      }
    }
  }
  trend <- effectfree - season
  trend <- matrix_effectfree_effect %*% trend
  season <- matrix_effectfree_effect %*% season
  vctrs::vec_c(trend, season)
}


## HAS_TESTS
#' Derive Values for Hyper-Parameters Involving Varying Seasonal Effects
#' and Zero Initial Value Random Walk
#'
#' @param prior Object of class 'bage_prior'.
#' @param hyperrandfree Values for unconstrained hyper-parameters. An rvec.
#' @param effectfree Values for unconstrained effect. An rvec.
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns An rvec
#'
#' @noRd
make_hyperrand_zeroseasvary <- function(prior,
                                        hyperrandfree,
                                        effectfree,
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
  matrix_effectfree_effect <- make_matrix_effectfree_effect(prior = prior,
                                                            dimnames_term = dimnames_term,
                                                            var_time = var_time,
                                                            var_age = var_age,
                                                            var_sexgender = var_sexgender)
  n_along <- nrow(matrix_along_by_effectfree)
  n_by <- ncol(matrix_along_by_effectfree)
  n_along_hyper <- length(hyperrandfree) %/% n_by
  n_draw <- rvec::n_draw(hyperrandfree)
  season <- rvec::new_rvec_dbl(length = n_along * n_by, n_draw = n_draw)
  for (i_by in seq_len(n_by)) {
    i_effectfree_first <- matrix_along_by_effectfree[1L, i_by] + 1L
    effectfree_first <- effectfree[[i_effectfree_first]]
    i_along_hyper <- 1L
    sum_seas <- 0
    for (i_along in seq_len(n_along)) {
      is_first_element <- i_along == 1L
      index_seas <- (i_along - 1L) %% n_seas
      is_last_seas <- index_seas == n_seas - 1L
      i_season <- matrix_along_by_effectfree[i_along, i_by] + 1L
      if (is_first_element)
        season[[i_season]] <- effectfree_first
      if (!is_first_element && !is_last_seas) {
        i_hyper <- i_along_hyper + (i_by - 1L) * n_along_hyper
        i_along_hyper <- i_along_hyper + 1L
        season[[i_season]] <- hyperrandfree[[i_hyper]] + effectfree_first
        sum_seas <- sum_seas + hyperrandfree[[i_hyper]]
      }
      if (is_last_seas) {
        season[[i_season]] <- -sum_seas - (n_seas - 1) * effectfree_first
        sum_seas <- 0
      }
    }
  }
  trend <- effectfree - season
  trend <- matrix_effectfree_effect %*% trend
  season <- matrix_effectfree_effect %*% season
  vctrs::vec_c(trend, season)
}


## HAS_TESTS
#' Make logical vector indicating whether
#' an element of 'est' is fixed
#'
#' @param est Mean values for posterior.
#' Returned by TMB function 'sdreport()'.
#' @param Named list or NULL. Argument to
#' TMB function 'MakeADFun()'.
#'
#' @returns A logical vector
#' 
#' @noRd
make_is_fixed <- function(est, map) {
  if (is.null(map)) {
    n <- length(unlist(est))
    ans <- rep(FALSE, times = n)
  }
  else {
    ans <- est
    nms_est <- names(est)
    nms_map <- names(map)
    for (nm in nms_est) {
      if (nm %in% nms_map)
        ans[[nm]] <- is.na(map[[nm]])
      else
        ans[[nm]] <- rep(FALSE, times = length(ans[[nm]]))
    }
    ans <- unlist(ans)
  }
  ans
}


## HAS_TESTS
#' Make variable identifying level within each component
#' of 'components'
#'
#' Helper function for function 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_level_components <- function(mod) {
  dimnames_terms <- mod[["dimnames_terms"]]
  effect <- make_levels_effects(dimnames_terms)
  hyper <- make_levels_hyper(mod)
  hyperrand <- make_levels_hyperrand(mod, unlist = TRUE)
  spline <- make_levels_spline(mod, unlist = TRUE)
  svd <- make_levels_svd(mod, unlist = TRUE)
  effect <- as.character(effect)
  hyper <- as.character(hyper)
  hyperrand <- as.character(hyperrand)
  spline <- as.character(spline)
  svd <- as.character(svd)
  ans <- c(effect, hyper, hyperrand, spline, svd)
  if (has_covariates(mod)) {
    covariates <- make_level_covariates(mod)
    ans <- c(ans, covariates)
  }
  if (has_disp(mod))
    ans <- c(ans, "disp")
  if (has_datamod_param(mod)) {
    dm <- mod[["datamod"]]
    datamod <- make_level_datamod(dm)
    ans <- c(ans, datamod)
  }
  ans
}


## HAS_TESTS
#' Make variable identifying level within each component
#' of 'components'
#'
#' Helper function for function 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_level_covariates <- function(mod) {
  if (!has_covariates(mod))
    return(character())
  covariates_nms <- mod[["covariates_nms"]]
  covariates_nms
}


## HAS_TESTS
#' Make levels associated with each element of 'hyper'
#'
#' Make levels for hyperparameters for each term
#'
#' @param mod A fitted object of class 'bage_mod'.
#'
#' @returns A character vector.
#'
#' @noRd
make_levels_hyper <- function(mod) {
  priors <- mod[["priors"]]
  ans <- lapply(priors, levels_hyper)
  ans <- unlist(ans)
  ans
}


## HAS_TESTS
#' Make Levels Associated with Each Element of 'hyperrand'
#'
#' Make levels for hyperparameters for each term
#'
#' @param mod An object of class 'bage_mod'.
#' @param unlist Whether to return as list or vector.
#'
#' @returns A character vector.
#'
#' @noRd
make_levels_hyperrand <- function(mod, unlist) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  ans <- .mapply(levels_hyperrand,
                 dots = list(prior = priors,
                             dimnames_term = dimnames_terms),
                 MoreArgs = list(var_time = var_time,
                                 var_age = var_age,
                                 var_sexgender = var_sexgender))
  if (unlist)
    ans <- unlist(ans)
  ans
}


## HAS_TEST
#' Make labels for replicate datasets
#'
#' @param n Number of replicate datasets
#' @param n_row_data Number of rows in a single
#' replicate dataset
#'
#' @returns A character vector with length n x n_row_dataset
#'
#' @noRd
make_levels_replicate <- function(n, n_row_data) {
  ans <- paste("Replicate", seq_len(n))
  ans <- c("Original", ans)
  ans <- factor(rep(ans, each = n_row_data),
                levels = ans)
  ans
}


## HAS_TESTS
#' Make Levels for 'spline' Coefficients
#'
#' @param mod An object of class 'bage_mod'.
#' @param unlist Whether to return a charcter vector
#'
#' @returns A named list or a character vector
#'
#' @noRd
make_levels_spline <- function(mod, unlist) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  ans <- vector(mode = "list", length = length(priors))
  for (i in seq_along(priors)) {
    prior <- priors[[i]]
    if (is_spline(prior)) {
      dimnames_term <- dimnames_terms[[i]]
      ans[[i]] <- make_levels_spline_term(prior = prior,
                                          dimnames_term = dimnames_term,
                                          var_time = var_time,
                                          var_age = var_age)
    }
  }
  if (unlist)
    ans <- unlist(ans, use.names = FALSE)
  else
    names(ans) <- names(priors)
  ans
}


## HAS_TESTS
#' Make Levels for Spline
#'
#' @param prior Object of class 'bage_prior_spline'
#' @param dimnames_term Dimnames for array representation
#' of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#'
#' @returns A character vector
#'
#' @noRd
make_levels_spline_term <- function(prior,
                                    dimnames_term,
                                    var_time,
                                    var_age) {
  con <- prior[["specific"]][["con"]]
  i_along <- make_i_along(prior = prior,
                          dimnames_term = dimnames_term,
                          var_time = var_time,
                          var_age = var_age)
  n_along <- length(dimnames_term[[i_along]])
  n_comp <- get_n_comp_spline(prior = prior,
                              n_along = n_along)
  levels_along <- paste0("comp", seq_len(n_comp))
  dimnames_term[[i_along]] <- levels_along
  if (con == "by") {
    dimnames_term[-i_along] <- make_unconstr_dimnames_by(i_along = i_along,
                                                         dimnames_term = dimnames_term)
  }
  dimnames_to_levels(dimnames_term)
}


## HAS_TESTS
#' Make Levels for 'svd' Coefficients
#'
#' @param mod An object of class 'bage_mod'.
#'
#' @returns A named list.
#'
#' @noRd
make_levels_svd <- function(mod, unlist) {
  priors <- mod[["priors"]]
  nms_priors <- names(priors)
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  ans <- vector(mode = "list", length = length(priors))
  for (i in seq_along(priors)) {
    prior <- priors[[i]]
    if (is_svd(prior)) {
      dimnames_term <- dimnames_terms[[i]]
      ans[[i]] <- make_levels_svd_term(prior = prior,
                                       dimnames_term = dimnames_term,
                                       var_time = var_time,
                                       var_age = var_age,
                                       var_sexgender = var_sexgender)
    }
  }
  if (unlist)
    ans <- unlist(ans, use.names = FALSE)
  else
    names(ans) <- names(priors)
  ans
}

#' Make Labels for 'By' Variables in SVD 'effectfree'
#'
#' Can only be used with priors with 'along' dimension.
#' Allows for possibility of con = 'by'
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array representation of term
#' @param var_time Name of time variable
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A character vector
#' 
#' @noRd
make_levels_svd_by <- function(prior,
                               dimnames_term,
                               var_time,
                               var_age,
                               var_sexgender) {
  if (!uses_along(prior))
    abort_msg("Prior does not have 'along' dimension.", .internal = TRUE)
  con <- prior[["specific"]][["con"]]
  labels_svd <- get_labels_svd(prior = prior,
                               dimnames_term = dimnames_term,
                               var_sexgender = var_sexgender)
  i_agesex <- match(c(var_age, var_sexgender),
                    names(dimnames_term),
                    nomatch = 0L)
  dimnames_noagesex <- dimnames_term[-i_agesex]
  if (con == "by") {
    i_along <- match(var_time, names(dimnames_noagesex))
    dimnames_noagesextime <- make_unconstr_dimnames_by(i_along = i_along,
                                                       dimnames_term = dimnames_noagesex)
  }
  else {
    i_time <- match(var_time, names(dimnames_noagesex))
    dimnames_noagesextime <- dimnames_noagesex[-i_time]
  }
  dimnames_by <- c(list(.svd = labels_svd), dimnames_noagesextime)
  dimnames_to_levels(dimnames_by)
}



## HAS_TESTS
#' Make Levels for 'svd' Coefficients for a Single Term
#'
#' Term is assumed to have a SVD-based prior
#'
#' @param prior Object of class 'bage_prior'
#' @param dimnames_term Dimnames for array representation of term
#' @param var_age Name of age variable
#' @param var_sexgender Name of sex/gender variable
#'
#' @returns A character vector.
#'
#' @noRd
make_levels_svd_term <- function(prior,
                                 dimnames_term,
                                 var_time,
                                 var_age,
                                 var_sexgender) {
  labels_svd <- get_labels_svd(prior = prior,
                               dimnames_term = dimnames_term,
                               var_sexgender = var_sexgender)
  nms <- names(dimnames_term)
  nms_noagesex <- setdiff(nms, c(var_age, var_sexgender))
  dimnames_noagesex <- dimnames_term[nms_noagesex]
  if (uses_along(prior)) {
    con <- prior[["specific"]][["con"]]
    if (con == "by") {
      i_along <- match(var_time, names(dimnames_noagesex))
      dimnames_noagesex[-i_along] <- make_unconstr_dimnames_by(i_along = i_along,
                                                               dimnames_term = dimnames_noagesex)
    }
  }
  dimnames_svd <- c(list(.svd = labels_svd), dimnames_noagesex)
  dimnames_to_levels(dimnames_svd)
}


## HAS_TESTS
#' Calculate Trend Values for a Line or Lines
#'
#' @param slope Slope(s) of line(s). An rvec.
#' @param matrix_along_by Matrix mapping
#' along and by dimensions to position in estimates
#'
#' @returns An rvec
#'
#' @noRd
make_lin_trend <- function(slope,
                           matrix_along_by) {
  n_along <- nrow(matrix_along_by)
  n_by <- ncol(matrix_along_by)
  slope <- rep(slope, each = n_along)
  intercept <- -0.5 * (n_along + 1) * slope
  s <- rep(seq_len(n_along), times = n_by)
  ans <- intercept + slope * s
  i <- match(sort(matrix_along_by), matrix_along_by)
  ans[i]
}


## HAS_TESTS
#' Number of Draw Columns to Expand at Once
#'
#' Keeps each temporary near 64 MB of doubles. One column is
#' always allowed, including when that column alone is larger.
#'
#' @param n_row Number of observations
#' @param n_draw Number of draws
#'
#' @returns An integer scalar
#'
#' @noRd
chunk_size_linpred <- function(n_row, n_draw) {
  target_cells <- 8000000L
  n_row <- max(n_row, 1L)
  chunk <- target_cells %/% n_row
  chunk <- max(chunk, 1L)
  chunk <- min(chunk, n_draw)
  as.integer(chunk)
}


## HAS_TESTS
#' Make Linear Predictor from Components
#'
#' The accumulator is one matrix. Each term is expanded and
#' added in blocks of draw columns, so the temporary stays
#' a small fraction of the accumulator. The result is wrapped
#' in an rvec only after the additions are finished.
#'
#' @param mod Object of class 'bage_mod'
#' @param components Data frame with estimates for hyper-parameters
#' @param data Data frame with raw data
#' @param dimnames_terms Dimnames for array representation of terms
#' @param rows Indices of rows from 'data', used for subsetting
#'
#' @returns An rvec
#'
#' @noRd
make_linpred_from_components <- function(mod, components, data, dimnames_terms, rows) {
  key_comp <- with(components, paste(term, component, level))
  fitted <- components[[".fitted"]]
  data_has_intercept <- "(Intercept)" %in% names(data)
  if (!data_has_intercept)
    data[["(Intercept)"]] <- "(Intercept)"
  n_draw <- rvec::n_draw(fitted)
  n_row <- if (is.null(rows)) nrow(data) else length(rows)
  ans <- matrix(0, nrow = n_row, ncol = n_draw)
  if (n_draw > 0L && n_row > 0L) {
    draw_chunk <- chunk_size_linpred(n_row = n_row, n_draw = n_draw)
    for (i_term in seq_along(dimnames_terms)) {
      dimnames_term <- dimnames_terms[[i_term]]
      nm_split <- dimnames_to_nm_split(dimnames_term)
      nm <- dimnames_to_nm(dimnames_term)
      levels_term <- dimnames_to_levels(dimnames_term)
      key_term <- paste(nm, "effect", levels_term)
      indices_comp <- match(key_term, key_comp)
      val_term <- fitted[indices_comp]
      data_term <- data[nm_split]
      if (!is.null(rows))
        data_term <- data_term[rows, , drop = FALSE]
      levels_data <- paste_key(data_term)
      indices_term <- match(levels_data, levels_term)
      draws_term <- vctrs::field(val_term, "data")
      for (start in seq.int(from = 1L, to = n_draw, by = draw_chunk)) {
        end <- min(start + draw_chunk - 1L, n_draw)
        cols <- seq.int(from = start, to = end)
        contrib <- draws_term[indices_term, cols, drop = FALSE]
        dimnames(contrib) <- NULL
        ans[, cols] <- ans[, cols] + contrib
      }
    }
    if (has_covariates(mod)) {
      formula_covariates <- mod[["formula_covariates"]]
      covariates_nms <- mod[["covariates_nms"]]
      key_covariates <- paste("covariates", "coef", covariates_nms)
      indices_covariates <- match(key_covariates, key_comp)
      coef_covariates <- fitted[indices_covariates]
      data_est <- make_data_covariates_est(mod)
      matrix_covariates <- make_matrix_covariates(formula = formula_covariates,
                                                  data = data,
                                                  rows = rows,
                                                  data_est = data_est)
      coef_draws <- vctrs::field(coef_covariates, "data")
      for (start in seq.int(from = 1L, to = n_draw, by = draw_chunk)) {
        end <- min(start + draw_chunk - 1L, n_draw)
        cols <- seq.int(from = start, to = end)
        contrib <- matrix_covariates %*% coef_draws[, cols, drop = FALSE]
        contrib <- as.matrix(contrib)
        dimnames(contrib) <- NULL
        ans[, cols] <- ans[, cols] + contrib
      }
    }
  }
  rvec::rvec_dbl(ans)
}


## HAS_TESTS
#' Make Linear Predictor from 'draws_effectfree'
#'
#' Can only be used with fitted models.
#'
#' @param mod Object of class "bage_mod"
#' @param point Whether to return point estimates
#' or draws from the posterior.
#' @param rows Rows of 'data' to use for calculations
#'
#' @returns An rvec if 'point' is FALSE, otherwise a vector of doubles
#'
#' @noRd
make_linpred_from_stored_draws <- function(mod, point, rows) {
  ans <- make_linpred_from_stored_draws_effects(mod = mod,
                                                point = point,
                                                rows = rows)
  if (has_covariates(mod)) {
    linpred_covariates <- make_linpred_from_stored_draws_covariates(mod = mod,
                                                                    point = point,
                                                                    rows = rows)
    ans <- ans + linpred_covariates
  }
  if (point)
    ans <- as.double(ans)
  else
    ans <- rvec::rvec(ans)
  ans
}


## HAS_TESTS
#' Calculate the Covariates Component of the Linear Predictor
#'
#' @param mod Object of class "bage_mod"
#' @param point Whether to return point estimates
#' or draws from the posterior.
#' @param rows Rows of 'data' to use for calculations
#'
#' @returns An rvec if 'point' is FALSE, otherwise a vector of doubles
#'
#' @noRd
make_linpred_from_stored_draws_covariates <- function(mod, point, rows) {
  formula_covariates <- mod[["formula_covariates"]]
  data <- mod[["data"]]
  data_est <- make_data_covariates_est(mod)
  if (point)
    coef_covariates <- mod[["point_coef_covariates"]]
  else
    coef_covariates <- mod[["draws_coef_covariates"]]
  matrix_covariates <- make_matrix_covariates(formula = formula_covariates,
                                              data = data,
                                              rows = rows,
                                              data_est = data_est)
  ans <- matrix_covariates %*% coef_covariates
  if (point)
    ans <- as.double(ans)
  else
    ans <- rvec::rvec_dbl(ans)
  ans
}


## HAS_TESTS
#' Calculate the Effects Component of the Linear Predictor
#'
#' @param mod Object of class "bage_mod"
#' @param point Whether to return point estimates
#' or draws from the posterior.
#' @param rows Rows of 'data' to use for calculations
#'
#' @returns An rvec if 'point' is FALSE, otherwise a vector of doubles
#'
#' @noRd
make_linpred_from_stored_draws_effects <- function(mod, point, rows) {
  data <- mod[["data"]]
  if (!is.null(rows))
    data <- data[rows, , drop = FALSE]
  dimnames_terms <- mod[["dimnames_terms"]]
  if (point)
    effectfree <- mod[["point_effectfree"]]
  else
    effectfree <- mod[["draws_effectfree"]]
  effects <- make_effects(mod = mod,
                          effectfree = effectfree)
  matrices <- make_matrices_effect_outcome(data = data,
                                           dimnames_terms = dimnames_terms)
  n_effect <- length(effects)
  ans <- matrices[[1L]] %*% effects[[1L]]
  if (n_effect > 1L) {
    for (i_effect in seq.int(from = 2L, to = n_effect)) {
      ans <- ans + matrices[[i_effect]] %*% effects[[i_effect]]
    }
  }
  ans <- rvec::rvec(ans)
  ans
}


## HAS_TESTS
#' Derive Point Estimates for Effects
#'
#' @param mod A fitted object of class 'bage_mod'
#'
#' @returns A named list of numeric vectors
#'
#' @noRd
make_point_est_effects <- function(mod) {
  if (!is_fitted(mod))
    abort_msg("Model not fitted.", .internal = TRUE)
  point_effectfree <- mod[["point_effectfree"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  terms_effects <- make_terms_effects(dimnames_terms)
  ans <- make_effects(mod = mod, effectfree = point_effectfree)
  ans <- lapply(ans, as.double)
  ans
}


## HAS_TESTS
#' Extract Posterior Draws for Free Parameters used in Spline Priors
#'
#' @param mod Fitted object of class 'bage_mod'
#' @param mod effectfree Matrix with posterior draws of free parameters
#'
#' @returns A matrix
#'
#' @noRd
make_spline <- function(mod, effectfree) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  n_term <- length(priors)
  ans <- vector(mode = "list", length = n_term)
  lengths_effectfree <- make_lengths_effectfree(mod)
  to <- 0L
  for (i_term in seq_len(n_term)) {
    length_effectfree <- lengths_effectfree[[i_term]]
    to <- to + length_effectfree
    prior <- priors[[i_term]]
    dimnames_term <- dimnames_terms[[i_term]]
    if (is_spline(prior)) {
      s <- seq.int(to = to, length.out = length_effectfree)
      vals <- effectfree[s, , drop = FALSE]
      ans[[i_term]] <- vals
    }
  }
  ans <- do.call(rbind, ans)
  ans
}


## HAS_TESTS
#' Extract Posterior Draws for Free Parameters used in SVD Priors
#'
#' Where necessary, append zeros to start of time dimension.
#'
#' @param mod Fitted object of class 'bage_mod'
#' @param mod effectfree Matrix with posterior draws of free parameters
#'
#' @returns A matrix
#'
#' @noRd
make_svd <- function(mod, effectfree) {
  priors <- mod[["priors"]]
  dimnames_terms <- mod[["dimnames_terms"]]
  var_time <- mod[["var_time"]]
  var_age <- mod[["var_age"]]
  var_sexgender <- mod[["var_sexgender"]]
  n_term <- length(priors)
  ans <- vector(mode = "list", length = n_term)
  lengths_effectfree <- make_lengths_effectfree(mod)
  to <- 0L
  for (i_term in seq_len(n_term)) {
    length_effectfree <- lengths_effectfree[[i_term]]
    to <- to + length_effectfree
    prior <- priors[[i_term]]
    dimnames_term <- dimnames_terms[[i_term]]
    m <- make_matrix_draws_svd(prior = prior,
                               dimnames_term = dimnames_term,
                               var_time = var_time,
                               var_age = var_age,
                               var_sexgender = var_sexgender)
    if (!is.null(m)) {
      s <- seq.int(to = to, length.out = length_effectfree)
      vals <- effectfree[s, , drop = FALSE]
      vals <- m %*% vals
      vals <- Matrix::as.matrix(vals)
      ans[[i_term]] <- vals
    }
  }
  ans <- do.call(rbind, ans)
  ans
}


## HAS_TESTS
#' Make Factor Identifying Components
#' of Spline Parameter Vector
#'
#' Make factor the same length as
#' the estimates of spline coefficients,
#' giving the name of the term
#' that the each element belongs to.
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A factor.
#'
#' @noRd
make_term_spline <- function(mod) {
  priors <- mod[["priors"]]
  nms_terms <- names(priors)
  is_spline <- vapply(priors, is_spline, FALSE)
  nms_terms_spline <- nms_terms[is_spline]
  levels_spline <- make_levels_spline(mod, unlist = FALSE)
  lengths_spline <- lengths(levels_spline[is_spline])
  ans <- rep(nms_terms_spline, times = lengths_spline)
  ans <- factor(ans, levels = nms_terms_spline)
  ans
}


## HAS_TESTS
#' Make Factor Identifying Components
#' of SVD Parameter Vector
#'
#' Make factor the same length as
#' the estimates of SVD coefficients,
#' giving the name of the term
#' that the each element belongs to.
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A factor.
#'
#' @noRd
make_term_svd <- function(mod) {
  priors <- mod[["priors"]]
  levels <- make_levels_svd(mod, unlist = FALSE)
  lengths_levels <- lengths(levels)
  nms_terms <- names(priors)
  is_svd <- vapply(priors, is_svd, FALSE)
  lengths_svd <- lengths_levels[is_svd]
  nms_svd <- nms_terms[is_svd]
  ans <- rep(nms_svd, times = lengths_svd)
  ans <- factor(ans, levels = nms_svd)
  ans
}


## HAS_TESTS
#' Make factor identifying components of 'hyperrand'
#'
#' @param mod Object of class "bage_mod"
#'
#' @returns A factor, the same length
#' as 'hyper'.
#'
#' @noRd
make_terms_hyperrand <- function(mod) {
  priors <- mod[["priors"]]
  nms_terms <- names(priors)
  levels <- make_levels_hyperrand(mod, unlist = FALSE)
  lengths <- lengths(levels)
  ans <- rep(nms_terms, times = lengths)
  ans <- factor(ans, levels = nms_terms)
  ans
}


## HAS_TESTS
#' Make Dimnames for Unconstrainted Version of By Dimensions
#'
#' @param i_along Index of 'along' dimension
#' @param dimnames_term Dimnames for array representation of term
#'
#' @returns A named list
#'
#' @noRd
make_unconstr_dimnames_by <- function(i_along, dimnames_term) {
  ans <- dimnames_term[-i_along]
  nms <- names(ans)
  for (i in seq_along(ans))
    ans[[i]] <- paste0(nms[[i]], seq_along(ans[[i]][-1L]))
  ans
}


## HAS_TESTS
#' Put Some Elements from 'components' on to
#' Scale of Inputs
#'
#' Only used if 'mod' is 'bage_mod_norm'.
#' Put "effect", "trend", "season", "error", and "disp"
#' on to scale of inputs.
#'
#' @param components A tibble
#' @param mod Object of class 'bage_mod_norm'
#'
#' @returns A modified version of 'components'
#'
#' @noRd
rescale_components <- function(components, mod) {
  comp_rescale <- c("effect",
                    "trend",
                    "season",
                    "error",
                    "disp")
  is_norm <- inherits(mod, "bage_mod_norm")
  if (!is_norm)
    abort_msg("{.arg mod} has class {.cls {class(mod)}}.", .internal = TRUE)
  scale <- make_norm_scale(mod)
  outcome_mean <- scale[["outcome_mean"]]
  outcome_sd <- scale[["outcome_sd"]]
  offset_mean <- scale[["offset_mean"]]
  is_intercept <- components[["term"]] == "(Intercept)"
  is_disp <- components[["term"]] == "disp"
  is_rescale <- (components[["component"]] %in% comp_rescale) & !is_intercept & !is_disp
  intercept <- components[[".fitted"]][is_intercept]
  disp <- components[[".fitted"]][is_disp]
  rescale <- components[[".fitted"]][is_rescale]
  intercept <- outcome_sd * intercept + outcome_mean
  disp <- sqrt(offset_mean) * outcome_sd * disp
  rescale <- outcome_sd * rescale
  components[[".fitted"]][is_intercept] <- intercept
  components[[".fitted"]][is_disp] <- disp
  components[[".fitted"]][is_rescale] <- rescale
  components
}


## HAS_TESTS
#' Make Draws Stored as Part of Model Object
#'
#' Draws created are
#' - 'draws_effectfree',
#' - 'draws_hyper',
#' - 'draws_hyperrandfree', and, optionally,
#' - 'draws_disp',
#' - 'draws_datamod_param'
#'
#' Reproducibility is achieved via 'seed_components'.
#'
#' @param mod A fitted 'bage_mod' object
#' @param est Named list with estimates returned by TMB
#' @param prec Precision matrix returned by TMB
#' @param map 'map' argument to TMB
#' @param n_draw Number of posterior draws
#' @param max_jitter Maximum amount added to matrix
#' to enable Cholesky factorization
#'
#' @returns Modified version of 'mod'
#'
#' @noRd
make_stored_draws <- function(mod, est, prec, map, max_jitter) {
  n_draw <- mod[["n_draw"]]
  seed_components <- mod[["seed_components"]]
  seed_restore <- make_seed() ## create randomly-generated seed
  set.seed(seed_components) ## set pre-determined seed
  draws_post <- make_draws_post(est = est,
                                prec = prec,
                                map = map,
                                n_draw = n_draw,
                                max_jitter = max_jitter)
  set.seed(seed_restore) ## set randomly-generated seed, to restore randomness
  mod[["draws_effectfree"]] <- make_draws_effectfree(est = est,
                                                draws_post = draws_post)
  mod[["draws_hyper"]] <- make_draws_hyper(mod = mod,
                                      est = est,
                                      draws_post = draws_post)
  mod[["draws_hyperrandfree"]] <- make_draws_hyperrandfree(est = est,
                                                      draws_post = draws_post)
  if (has_covariates(mod))
    mod[["draws_coef_covariates"]] <- make_draws_coef_covariates(est = est,
                                                            draws_post = draws_post)
  if (has_disp(mod))
    mod[["draws_disp"]] <- make_draws_disp(est = est,
                                      draws_post = draws_post)
  if (has_datamod_param(mod))
    mod[["draws_datamod_param"]] <- make_draws_datamod_param(est = est,
                                                        draws_post = draws_post)
  mod
}


## HAS_TESTS
#' Make Point Estimates Stored as Part of Model Object
#'
#' Draws created are
#' - 'point_effectfree',
#' - 'point_hyper',
#' - 'point_hyperrandfree', and, optionally,
#' - 'point_disp'
#' - 'point_datamod_param'
#'
#' @param mod A fitted 'bage_mod' object
#' @param est Named list with estimates returned by TMB
#'
#' @returns Modified version of 'mod'
#'
#' @noRd
make_stored_point <- function(mod, est) {
  mod[["point_effectfree"]] <- est[["effectfree"]]
  point_hyper <- est[["hyper"]]
  point_hyper_mat <- matrix(point_hyper, ncol = 1L)
  point_hyper_mat <- transform_hyper_all(mod = mod, x = point_hyper_mat)
  point_hyper[] <- point_hyper_mat[, 1L]
  mod[["point_hyper"]] <- point_hyper
  mod[["point_hyperrandfree"]] <- est[["hyperrandfree"]]
  if (has_covariates(mod))
    mod[["point_coef_covariates"]] <- est[["coef_covariates"]]
  if (has_disp(mod))
    mod[["point_disp"]] <- exp(est[["log_disp"]])
  if (has_datamod_param(mod))
    mod[["point_datamod_param"]] <- est[["datamod_param"]]
  mod
}


## HAS_TESTS
#' Make variable identifying term within each component
#' of 'components'
#'
#' Helper function for function 'components'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_term_components <- function(mod) {
  dimnames_terms <- mod[["dimnames_terms"]]
  effect <- make_terms_effects(dimnames_terms)
  hyper <- make_terms_hyper(mod)
  hyperrand <- make_terms_hyperrand(mod)
  spline <- make_term_spline(mod)
  svd <- make_term_svd(mod)
  effect <- as.character(effect)
  hyper <- as.character(hyper)
  hyperrand <- as.character(hyperrand)
  spline <- as.character(spline)
  svd <- as.character(svd)
  ans <- c(effect, hyper, hyperrand, spline, svd)
  if (has_covariates(mod)) {
    covariates <- make_term_covariates(mod)
    ans <- c(ans, covariates)
  }
  if (has_disp(mod))
    ans <- c(ans, "disp")
  if (has_datamod_param(mod)) {
    datamod <- make_term_datamod(mod)
    ans <- c(ans, datamod)
  }
  ans
}


## HAS_TESTS
#' Make Character Vector with Term for Covariates
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_term_covariates <- function(mod) {
  if (!has_covariates(mod))
    return(character())
  covariates_nms <- mod[["covariates_nms"]]
  n_covariates <- length(covariates_nms)
  rep.int("covariates", times = n_covariates)
}


## HAS_TESTS
#' Make Character Vector with Term for Data Models
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns A character vector
#'
#' @noRd
make_term_datamod <- function(mod) {
  if (!has_datamod_param(mod))
    return(character())
  datamod <- mod[["datamod"]]
  comp_datamod <- make_datamod_comp(datamod)
  n_datamod <- length(comp_datamod)
  rep.int("datamod", times = n_datamod)
}


## HAS_TESTS
#' Order 'components' Data Frame by 'term' and 'component'
#'
#' @param components A tibble - typically the output
#' from function 'components'
#'
#' @returns A reordered version of 'components'
#'
#' @noRd
sort_components <- function(components, mod) {
  levels_component <- c("effect", "coef",
                        "trend", "season", "error",
                        "spline", "svd",
                        "disp",
                        "hyper",
                        "prob", "rate")
  formula <- mod[["formula"]]
  term <- components[["term"]]
  component <- components[["component"]]
  terms_formula <- stats::terms(formula)
  levels_term <- attr(terms_formula, "term.labels")
  if (attr(terms_formula, "intercept"))
    levels_term <- c("(Intercept)", levels_term)
  if (has_covariates(mod))
    levels_term <- c(levels_term, "covariates")
  if (has_disp(mod))
    levels_term <- c(levels_term, "disp")    
  if (has_datamod_param(mod))
    levels_term <- c(levels_term, "datamod")
  i_term <- match(term, levels_term, nomatch = 0L)
  i_invalid_term <- match(0L, i_term, nomatch = 0L)
  if (i_invalid_term > 0L) {
    val <- components[["term"]][[i_invalid_term]]
    abort_msg("{.val {val}} not a valid value for {.var term}.", .internal = TRUE)  ## nocov
  }
  i_comp <- match(components[["component"]], levels_component, nomatch = 0L)
  i_invalid_comp <- match(0L, i_comp, nomatch = 0L)
  if (i_invalid_comp > 0L) {
    val <- components[["component"]][[i_invalid_comp]]
    abort_msg("{.val {val}} not a valid value for {.var component}.", .internal = TRUE)  ## nocov
  }
  ord <- order(i_term, i_comp)
  components[ord, , drop = FALSE]
}


## HAS_TESTS
#' Transfer Draws for Dispersion between Models
#'
#'
#' @param mod Model receiving the draws
#' @param mod_disp Model giving the draws
#'
#' @returns Modified version of 'mod'
#' 
#' @noRd
transfer_draws_disp <- function(mod, mod_disp) { 
  mod[["draws_disp"]] <- mod_disp[["draws_disp"]]
  mod
}


## HAS_TESTS
#' Transfer Intercept and Covariate Coefficients
#' from the Coefficient Step
#'
#' Covariate coefficients are replaced with draws from the
#' coefficient step (Step 3 of the inner-outer method).
#'
#' The intercept keeps its draws from the inner model, shifted
#' so that its point estimate equals the coefficient-step
#' estimate. The coefficient step holds all other terms at
#' their point estimates, so its intercept draws are much
#' narrower than the inner model's, and are independent of
#' the draws for the other terms. In the inner model, the
#' intercept is strongly negatively correlated with terms such
#' as age effects. Replacing the intercept draws would discard
#' that correlation, and greatly inflate the uncertainty in
#' the linear predictor. Shifting keeps it.
#'
#' The intercept has an 'NFix()' or 'Known()' prior,
#' so has no hyper-parameters.
#'
#' @param mod Model receiving the draws.
#' @param mod_coef Fitted coefficient-step model.
#'
#' @returns Modified version of `mod`.
#'
#' @noRd
transfer_draws_coef <- function(mod, mod_coef) {
  term <- "(Intercept)"
  is_effect <- make_terms_effectfree(mod) == term
  is_effect_coef <- make_terms_effectfree(mod_coef) == term
  point_old <- mod[["point_effectfree"]][is_effect]
  point_new <- mod_coef[["point_effectfree"]][is_effect_coef]
  shift <- point_new - point_old
  mod[["draws_effectfree"]][is_effect, ] <- mod[["draws_effectfree"]][is_effect, , drop = FALSE] + shift
  mod[["point_effectfree"]][is_effect] <- point_new
  mod[["draws_coef_covariates"]] <- mod_coef[["draws_coef_covariates"]]
  mod[["point_coef_covariates"]] <- mod_coef[["point_coef_covariates"]]
  mod
}


## HAS_TESTS
#' Convert Draws of Hyper-Parameters for All Priors
#' from TMB Working Values to Original Units
#'
#' Splits rows of 'x' by prior, and applies
#' 'transform_hyper_draws()' to each block.
#' Does not include hyper-parameters
#' that can be treated as random effects
#' ("hyperrand") or dispersion.
#'
#' @param mod Object of class 'bage_mod'
#' @param x Matrix with one row per hyper-parameter
#' (in the order used by TMB) and one column per draw
#'
#' @returns A matrix with the same dimensions as 'x'
#'
#' @noRd
transform_hyper_all <- function(mod, x) {
  priors <- mod[["priors"]]
  terms_hyper <- make_terms_hyper(mod)
  rows <- split(seq_along(terms_hyper), terms_hyper)
  for (nm in names(priors)) {
    i <- rows[[nm]]
    if (length(i) > 0L)
      x[i, ] <- transform_hyper_draws(prior = priors[[nm]],
                                      x = x[i, , drop = FALSE])
  }
  x
}


## HAS_TESTS
#' Create Functions Needed to Transform Hyper-Parameters
#' from AR-Based Prior
#'
#' The functions for "coef" return partial
#' autocorrelations, not AR coefficients.
#' Function 'transform_hyper_draws_ar()' converts
#' these to AR coefficients.
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns A named list
#'
#' @noRd
transform_hyper_ar <- function(prior) {
  specific <- prior[["specific"]]
  n_coef <- specific[["n_coef"]]
  min <- specific[["min"]]
  max <- specific[["max"]]
  shifted_inv_logit <- function(x) {
    ans_raw <- exp(x) / (1 + exp(x))
    ans <- (max - min) * ans_raw + min
    ans
  }
  rep(list(coef = shifted_inv_logit, sd = exp),
      times = c(n_coef, 1L))
}


## HAS_TESTS
#' Convert Draws of Hyper-Parameters from a Prior
#' with AR Coefficients to Original Units
#'
#' Applies the functions from 'transform_hyper()',
#' which give partial autocorrelations for rows
#' named "coef", then converts the partial
#' autocorrelations to AR coefficients.
#'
#' @param prior Object of class 'bage_prior'
#' @param x Matrix with one row per hyper-parameter
#' and one column per draw
#'
#' @returns A matrix with the same dimensions as 'x'
#'
#' @noRd
transform_hyper_draws_ar <- function(prior, x) {
  transforms <- transform_hyper(prior)
  x <- transform_rows(x = x, transforms = transforms)
  is_coef <- names(transforms) == "coef"
  x[is_coef, ] <- pacf_to_ar(x[is_coef, , drop = FALSE])
  x
}


## HAS_TESTS
#' Create Functions Needed to Transform Hyper-Parameters
#' from Damped Random Walk Prior
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns A named list
#'
#' @noRd
transform_hyper_drw <- function(prior) {
  specific <- prior[["specific"]]
  min <- specific[["min"]]
  max <- specific[["max"]]
  shifted_inv_logit <- function(x) {
    ans_raw <- exp(x) / (1 + exp(x))
    ans <- (max - min) * ans_raw + min
    ans
  }
  list(exp, shifted_inv_logit)
}

## HAS_TESTS
#' Create Functions Needed to Transform Hyper-Parameters
#' from Random Walk with AR Errors
#'
#' The functions for "coef" return partial
#' autocorrelations, not AR coefficients.
#' Function 'transform_hyper_draws_ar()' converts
#' these to AR coefficients.
#'
#' @param prior Object of class 'bage_prior'
#'
#' @returns A named list
#' @noRd
transform_hyper_rw_ar <- function(prior) {
  specific <- prior[["specific"]]
  n_coef <- specific[["n_coef"]]
  min <- specific[["min"]]
  max <- specific[["max"]]
  shifted_inv_logit <- function(x) {
    ans_raw <- exp(x) / (1 + exp(x))
    ans <- (max - min) * ans_raw + min
    ans
  }
  ans <- rep(list(exp, shifted_inv_logit, exp),
             times = c(1L, n_coef, 1L))
  names(ans) <- rep(c(nm_sd_innov_rw(prior), "coef", "sd_ar"),
                    times = c(1L, n_coef, 1L))
  ans
}
