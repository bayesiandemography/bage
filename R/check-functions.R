
## HAS_TESTS
#' Check That If a Term Includes Time, Then the Along
#' Dimension for that Term is Time
#'
#' Applied to whole model
#'
#' Assumes that 'var_time' non-NULL
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_along_is_time <- function(mod) {
  priors <- mod[["priors"]]
  var_time <- mod[["var_time"]]
  nms_priors <- names(priors)
  for (i_prior in seq_along(priors)) {
    prior <- priors[[i_prior]]
    uses_along <- uses_along(prior)
    if (!uses_along)
      next
    along <- prior[["specific"]][["along"]]
    has_along <- !is.null(along)
    if (!has_along)
      next
    nm_prior <- nms_priors[[i_prior]]
    nm_prior_split <- strsplit(nm_prior, split = ":")[[1L]]
    has_time <- !is.null(var_time) && (var_time %in% nm_prior_split)
    if (!has_time)
      next
    along_is_time <- identical(along, var_time)
    if (!along_is_time) {
      corrected_prior <- prior
      corrected_prior[["specific"]][["along"]] <- NULL
      str_cor <- sprintf("%s ~ %s",
                         nm_prior,
                         str_call_prior(corrected_prior))
      abort_msg(c("Unable to forecast term {.val {nm_prior}}.",
                  i = paste("{.val {nm_prior}} includes {.val {var_time}},",
                            "but uses {.val {along}} as the \"along\" dimension."),
                  i = "Change specification of prior to {.code {str_cor}}?"),
                call = user_frame())
    }
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that object inherits from class "bage_mod"
#'
#' @param x Object
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_bage_mod <- function(x, nm_x) {
    if (!inherits(x, "bage_mod"))
        abort_msg(c("{.arg {nm_x}} does not have class {.cls bage_mod}.",
                    i = "{.arg {nm_x}} has class {.cls {class(x)}}.",
                    i = paste("{.arg {nm_x}} should be created by a function",
                              "such as {.fun bage::mod_pois}.")),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check that 'con' is Only "by" When 'n_by' is Greater Than 1
#'
#' @param con Constraints
#' @param n_by Number of 'by' dimensions.
#'
#' @returns TRUE, invisibly.
#'
#' @noRd
check_con_n_by <- function(con, n_by, nm) {
  if ((con == "by") && (n_by == 1L))
    abort_msg(c("{.arg con} is {.val {con}} but {.var {nm}} term is a main effect.",
                i = paste("{.arg con} should only equal {.val {con}}",
                          "in a prior for an interaction.")),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that an Intercept Prior is NFix or Known
#'
#' @param prior Object of class 'bage_prior'
#' @param nm Name of the term
#'
#' @returns TRUE, invisibly.
#'
#' @noRd
check_prior_intercept <- function(prior, nm) {
  is_intercept <- identical(nm, "(Intercept)")
  if (!is_intercept)
    return(invisible(TRUE))
  is_ok <- inherits(prior, "bage_prior_normfixed") ||
    inherits(prior, "bage_prior_known")
  if (!is_ok) {
    str <- str_call_prior(prior)
    abort_msg(c("Prior for {.var {nm}} must be {.fun NFix} or {.fun Known}.",
                i = "Prior supplied: {.val {str}}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Warn If Variables in Model Formula Have NAs
#'
#' Rows where a variable on the right-hand side of the
#' formula is NA are left out of the likelihood. An NA in a
#' variable such as age or time is usually a mistake in
#' the data, so warn the user.
#'
#' @param formula Model formula
#' @param data A data frame
#'
#' @returns TRUE, invisibly
#'
#' @noRd
warn_formula_vars_na <- function(formula, data) {
  nms <- intersect(all.vars(formula[-2L]), names(data))
  n_na <- vapply(data[nms], function(x) sum(is.na(x)), 0L)
  nms <- nms[n_na > 0L]
  n_na <- n_na[n_na > 0L]
  n_var <- length(nms)
  if (n_var == 0L)
    return(invisible(TRUE))
  msg_rows <- c("*" = "Rows where a variable in {.arg formula} is NA are left out of the model.")
  if (n_var == 1L) {
    n <- n_na[[1L]]
    nm <- nms[[1L]]
    warn_msg(c("{.var {nm}} has {n} NA{?s}.",
               msg_rows),
             call = user_frame())
  }
  else {
    msg_vars <- vapply(seq_len(n_var),
                       function(i) cli::format_inline("{.var {nms[[i]]}} has {n_na[[i]]} NA{?s}."),
                       "")
    names(msg_vars) <- rep("*", times = n_var)
    warn_msg(c("{.var {nms}} have NAs.",
               msg_vars,
               msg_rows),
             call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Warn If Character Age Labels Are Not in Age Order
#'
#' The levels of a character variable follow the order in which
#' labels first appear in 'data' (see 'to_factor()'). For an age
#' variable, that order may not be age order, eg after the rows
#' of 'data' have been sorted alphabetically. Priors such as
#' 'RW()' would then treat non-adjacent age groups as neighbours.
#' Gives a warning, without changing the order, if the age
#' variable is a character vector, its labels can be parsed
#' as age groups, and their order of first appearance differs
#' from age order.
#'
#' @param data A data frame
#' @param var_age Name of the age variable, or NULL
#'
#' @returns TRUE, invisibly
#'
#' @noRd
warn_age_labels_not_ordered <- function(data, var_age) {
  if (is.null(var_age) || !(var_age %in% names(data)))
    return(invisible(TRUE))
  age <- data[[var_age]]
  if (!is.character(age))
    return(invisible(TRUE))
  labels <- unique(age[!is.na(age)])
  labels_ordered <- order_age_labels(labels)
  if (!is.null(labels_ordered) && !identical(labels, labels_ordered))
    warn_msg(c("Age labels in {.var {var_age}} are not in age order.",
               "*" = paste("{.var {var_age}} is a character vector, so its levels follow",
                           "the order in which labels first appear in {.arg data}:",
                           "{.val {labels}}."),
               "*" = paste("Priors such as {.fun RW} and {.fun AR} treat neighbouring",
                           "levels as neighbouring age groups."),
               "*" = "Convert {.var {var_age}} to a factor with levels in age order?"),
             call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Categorical Covariates Have At Least Two Categories
#'
#' Applies to character variables, factors (including ordered
#' factors), and logical variables used in the covariate formula.
#' A factor's categories are its levels. The categories of a
#' character or logical variable are its distinct non-missing
#' values. A logical variable is always coded with levels 'FALSE'
#' and 'TRUE', so a logical variable that takes only one value
#' would give a column of zeros or a column identical to the
#' intercept.
#'
#' @param formula One-sided formula describing covariates
#' @param data Data frame used to code the covariates
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_covariates_n_category <- function(formula, data) {
  nms <- intersect(all.vars(formula), names(data))
  for (nm in nms) {
    x <- data[[nm]]
    if (is.factor(x))
      categories <- levels(x)
    else if (is.character(x) || is.logical(x))
      categories <- unique(x[!is.na(x)])
    else
      next
    n <- length(categories)
    if (is.logical(x) && n == 1L) {
      abort_msg(c("Covariate {.var {nm}} is always {.val {categories}}.",
                  "*" = "A logical covariate needs both {.val {TRUE}} and {.val {FALSE}} values.",
                  "*" = "Formula: {.code {deparse1(formula)}}.",
                  i = "Remove {.var {nm}} from {.arg formula}?"),
                call = user_frame())
    }
    if (n < 2L) {
      abort_msg(c("Covariate {.var {nm}} has {n} categor{?y/ies}.",
                  "*" = "A categorical covariate needs at least two categories.",
                  "*" = "Formula: {.code {deparse1(formula)}}.",
                  i = "Remove {.var {nm}} from {.arg formula}?"),
                call = user_frame())
    }
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check Formula Used When Creating Covariates
#'
#' @param formula One-sided formula describing covariates
#' @param mod Object of class 'bage_mod'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_covariates_formula <- function(formula, mod) {
  formula_mod <- mod[["formula"]]
  data <- mod[["data"]]
  nm_offset_data <- get_nm_offset_data(mod)
  nm_offset_mod <- get_nm_offset_mod(mod)
  terms_formula_mod <- stats::terms(formula_mod)
  nms_data <- names(data)
  ## 'formula' is formula
  if (!inherits(formula, "formula"))
    abort_msg(c("{.arg formula} is not a formula.",
                i = "{.arg formula} has class {.class {class(formula)}}."),
              call = user_frame())
  ## 'formula' does not include response
  terms_formula <- stats::terms(formula)
  has_response <- attr(terms_formula, "response")
  if (has_response)
    abort_msg(c("{.arg formula} includes a response variable.",
                i = "{.arg formula}: {.code {deparse1(formula)}}."),
              call = user_frame())
  ## 'formula' does not use any variables already used by main model
  nms_vars_formula <- rownames(attr(terms_formula, "factors"))
  nm_response <- rownames(attr(terms_formula_mod, "factors"))[[1L]]
  nms_vars_mod <- rownames(attr(terms_formula_mod, "factors"))[-1L]
  if (nm_response %in% nms_vars_formula)
    abort_msg(c("{.arg formula} includes response from {.arg mod}.",
                i = "{.arg formula}: {deparse(formula)}.",
                i = "response: {.val {nm_response}}."),
              call = user_frame())
  if (any(nms_vars_mod %in% nms_vars_formula)) {
    in_mod <- intersect(nms_vars_formula, nms_vars_mod)
    n <- length(in_mod)
    abort_msg(c("{.arg formula} includes {cli::qty(n)} variable{?s} from {.arg mod}.",
                i = "{.arg formula}: {deparse(formula)}.",
                i = "variable{?s} from {.arg mod}: {.val {in_mod}}."),
              call = user_frame())
  }
  is_offset_specified <- !is.null(nm_offset_data)
  if (is_offset_specified && (nm_offset_data %in% nms_vars_formula))
    abort_msg(c("{.arg formula} includes {nm_offset_mod} from {.arg mod}.",
                i = "{.arg formula}: {deparse(formula)}.",
                i = "{nm_offset_mod}: {.val {nm_offset_data}}."),
              call = user_frame())
  ## all variables used in 'formula' are present in 'data'
  is_in_data <- nms_vars_formula %in% nms_data
  i_not_in_data <- match(FALSE, is_in_data, nomatch = 0L)
  if (i_not_in_data > 0L) {
    nm_not_found <- nms_vars_formula[[i_not_in_data]]
    abort_msg(c("variable {.var {nm_not_found}} from {.arg formula} not found in data.",
                i = "{.arg formula}: {deparse(formula)}.",
                i = "variable{?s} in data: {.val {nms_data}}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that 'by' Variables in Data Frame Holding Values
#' for a Data Model are Valid
#'
#' @param by_val Data frame with 'by' variables
#' @param data Data frame with main data from model
#' @param nm_val Name for data frame with data model values,
#' to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_datamod_by_val <- function(by_val, data, nm_val, nm_data) {
  nms_by <- names(by_val)
  nms_data <- names(data)
  nm_in_data <- nms_by %in% nms_data
  i_not_in_data <- match(FALSE, nm_in_data, nomatch = 0L)
  if (i_not_in_data > 0L) {
    nm_nomatch <- nms_by[[i_not_in_data]]
    abort_msg(paste("Variable {.var {nm_nomatch}} from {.arg {nm_val}}",
                    "not found in {.arg {nm_data}}."),
              call = user_frame())
  }
  key_by <- paste_key(by_val)
  key_data <- paste_key(data[nms_by])
  data_in_by <- key_data %in% key_by
  i_not_in_by <- match(FALSE, data_in_by, nomatch = 0L)
  if (i_not_in_by > 0L) {
    row <- data[i_not_in_by, nms_by, drop = FALSE]
    levels <- sprintf("{.var %s}={.val %s}", names(row), row)
    levels <- paste(levels, collapse = ", ")
    n_by <- length(nms_by)
    if (n_by > 1L)
      abort_msg(c(paste("{.arg {nm_val}} does not include all",
                        "combinations of 'by' variables."),
                  i = paste0("{.arg {nm_data}} has ", levels,
                             ", but {.arg {nm_val}} does not.")),
                call = user_frame())
    else
      abort_msg(c(paste("{.arg {nm_val}} does not include all",
                        "levels of 'by' variable."),
                  i = paste0("{.arg {nm_data}} has ", levels,
                             ", but {.arg {nm_val}} does not.")),
                call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Data Frame Holding Values for a Data Model is Valid
#'
#' @param x Data frame with values
#' @param nm_x Name for 'x' to be used in error messages
#' @param measure_vars Names of measure variables in 'x'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_datamod_val <- function(x, nm_x, measure_vars) {
  check_is_dataframe(x = x, nm_x = nm_x)
  nms <- names(x)
  ## no duplicate variables
  i_dup <- match(TRUE, duplicated(nms), nomatch = 0L)
  if (i_dup > 0L)
    abort_msg(paste("{.arg {nm_x}} has more than one variable",
                    "called {.val {nms[[i_dup]]}}."),
              call = user_frame())
  ## check measure variables
  for (var in measure_vars) {
    i_var <- match(var, nms, nomatch = 0L)
    if (i_var == 0L)
      abort_msg(paste("{.arg {nm_x}} does not have a variable",
                      "called {.val {var}}."),
                call = user_frame())
    if (!is.numeric(x[[i_var]])) {
      cls <- class(x[[i_var]])
      abort_msg(c("Variable {.var {var}} in {.arg {nm_x}} is non-numeric.",
                  i = "{.var {var}} has class {.cls {cls}}."),
                call = user_frame())
    }
    n_na <- sum(is.na(x[[i_var]]))
    if (n_na > 0L)
      abort_msg(paste("Variable {.var {var}} in {.arg {nm_x}}",
                      "has {cli::qty(n_na)} NA{?s}."),
                call = user_frame())
    n_inf <- sum(is.infinite(x[[i_var]]))
    if (n_inf > 0L)
      abort_msg(paste("Variable {.var {var}} in {.arg {nm_x}}",
                      "has {cli::qty(n_na)} non-finite value{?s}."),
                call = user_frame())
  }
  ## check by variables
  nms_by <- setdiff(nms, measure_vars)
  if ((length(nms_by) == 0L) && nrow(x) > 1L)
    abort_msg(paste("{.arg {nm_x}} has more than one row,",
                    "but does not have any 'by' variables."),
              call = user_frame())
  by_val <- x[nms_by]
  i_dup <- match(TRUE, duplicated(by_val), nomatch = 0L)
  if (i_dup > 0L) {
    row <- by_val[i_dup, , drop = FALSE]
    levels <- sprintf("{.var %s}={.val %s}", names(row), row)
    levels <- paste(levels, collapse = ", ")
    n_by <- length(nms_by)
    if (n_by > 1L) {
      abort_msg(c(paste("{.arg {nm_x}} has duplicated combinations",
                        "of 'by' variables."),
                  i = paste0("Two rows with ", levels, ".")),
                call = user_frame())
    }
    else {
      abort_msg(c("{.arg {nm_x}} has duplicated levels for 'by' variable.",
                  i = paste0("Two rows with ", levels, ".")),
                call = user_frame())
    }
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Signal That TMB Returned NA Posterior Means or Variances
#'
#' Called by 'check_est()' and 'check_var_prec()', with
#' 'call = NULL', and by 'fit()', which catches the error
#' (class 'bage_error_posterior_na') and signals it again
#' with 'fit()' as the call.
#'
#' @param what "mean" or "variance"
#' @param nm_term Names of terms with NAs
#' @param call Call to report in the error
#'
#' @returns Does not return
#'
#' @noRd
abort_posterior_na <- function(what, nm_term, call) {
  nm_term <- unique(nm_term)
  if (what == "mean")
    msg <- c("Can't estimate posterior means.",
             "*" = "Estimates for {cli::qty(nm_term)}term{?s} {.val {nm_term}} are NA.")
  else if (what == "variance")
    msg <- c("Can't estimate posterior variances.",
             "*" = "Variances for {cli::qty(nm_term)}term{?s} {.val {nm_term}} are NA.")
  else
    abort_msg("Invalid value for {.arg what}.", .internal = TRUE)
  abort_msg(msg,
            class = "bage_error_posterior_na",
            what = what,
            nm_term = nm_term,
            call = call)
}


## HAS_TESTS
#' Check that 'est' Object Returned by TMB has No NAs
#'
#' @param est Named list
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_est <- function(est) {
  is_na <- is.na(unlist(est, use.names = FALSE))
  if (any(is_na)) {
    index_term <- which(is_na)
    nm_term <- get_term_from_est(est = est, index_term = index_term)
    abort_posterior_na(what = "mean", nm_term = nm_term, call = NULL)
  }
  invisible(TRUE)
}
    
    
## HAS_TESTS
#' Check a Logical Flag
#'
#' @param x TRUE or FALSE
#' @param nm_x Name for 'x' to use in error messages.
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_flag <- function(x, nm_x) {
    if (!identical(length(x), 1L))
        abort_msg(c("{.arg {nm_x}} does not have length {.val {1}}.",
                    i = "{.arg {nm_x}} has length {.val {length(x)}}."),
                  call = user_frame())
    if (!is.logical(x))
        abort_msg(c("{.arg {nm_x}} does not have class {.cls logical}.",
                    i = "{.arg {nm_x}} has class {.cls {class(x)}}"),
                  call = user_frame())
    if (is.na(x))
        abort_msg("{.arg {nm_x}} is {.val {NA}}",
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check that formula for prior meets basic
#' formatting requirements
#'
#' @param A formula
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_format_prior_formula <- function(formula) {
    if (!inherits(formula, "formula")) {
        msg <- "{.arg formula} not a formula."
        if (inherits(formula, "bage_prior"))
            info  <- "{.arg formula} should have format {.code <term> ~ <prior>}."
        else
            info <- "{.arg formula} has class {.cls {class(formula)}}."
        msg <- c(msg, i = info)
        abort_msg(msg,
                  call = user_frame())
    }
    n <- length(formula)
    if (n < 3L)
        abort_msg(c("{.arg formula} has too few elements.",
                    i = "{.arg formula} should have format {.code <term> ~ <prior>}."),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check 'formula' has Intercept
#'
#' @param formula A formula.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_formula_has_intercept <- function(formula) {
    has_intercept <- attr(stats::terms(formula), "intercept")
    if (!has_intercept)
        abort_msg(c("{.arg formula} does not include an intercept.",
                    i = "{.arg formula}: {.code {deparse1(formula)}}."),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check 'formula' has response
#'
#' @param formula A formula.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_formula_has_response <- function(formula) {
    has_response <- attr(stats::terms(formula), "response")
    if (!has_response)
        abort_msg(c("{.arg formula} does not include a response variable.",
                    i = "{.arg formula}: {.code {deparse1(formula)}}."),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check that formula has a variable
#'
#' Check that 'formula' contains the variable 'name'
#' (as a main effect or interaction, or both)
#'
#' @param name A string
#' @param formula A formula
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_formula_has_variable <- function(name, formula) {
  vars <- all.vars(formula[-2L])
  if (!(name %in% vars))
    abort_msg(c("{.arg formula} does not have variable {.val {name}}.",
                i = "{.arg formula}: {deparse1(formula)}"),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check variables used in 'formula'
#' (apart from response) occur in 'data'
#'
#' @param formula A formula.
#' @param data A data frame.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_formula_vnames_in_data <- function(formula, data) {
  terms <- terms(formula)
  terms_no_resp <- stats::delete.response(terms)
  nms_formula_no_resp <- all.vars(terms_no_resp)
  nms_data <- names(data)
  is_in_data <- nms_formula_no_resp %in% nms_data
  i_not_in_data <- match(FALSE, is_in_data, nomatch = 0L)
  if (i_not_in_data > 0L) {
    nm_var <- nms_formula_no_resp[[i_not_in_data]]
    abort_msg(c("Variable {.var {nm_var}} from {.arg formula} not found in {.arg data}.",
                i = "{.arg formula}: {.code {deparse(formula)}}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Given that 'condition_on' argument is "expected", check that
#' the model includes a dispersion term
#'
#' @param x A fitted 'bage_mod' object
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_has_disp_if_condition_on_expected <- function(x) {
    if (!has_disp(x)) {
        val_expected <- "expected"
        val_fitted <- "fitted"
        abort_msg(c(paste("{.arg condition_on} is {.val {val_expected}} but model",
                          "has no dispersion term."),
                    i = "Use {.code condition_on = {.val {val_fitted}}} instead?"),
                  call = user_frame())
    }
    invisible(TRUE)
}


## HAS_TESTS
#' Check That No Arguments Absorbed By Dots in Function
#'
#' @param dots Arguments absorbed
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_has_no_dots <- function(...) {
  dots <- list(...)
  n_dot <- length(dots)
  if (n_dot > 0L) {
    nms <- names(dots)
    if (is.null(nms)) {
      if (n_dot == 1L)
        abort_msg("Invalid unnamed argument.",
                  call = user_frame())
      else
        abort_msg("{n_dot} invalid unnamed arguments.",
                  call = user_frame())
    }
    else {
      i_nonblank <- match(TRUE, nzchar(nms))
      abort_msg("{.arg {nms[i_nonblank]}} is not a valid argument.",
                call = user_frame())
    }
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check if Vector Has Infinite Values
#'
#' @param x Vector
#' @param nm_x Name for 'x' to use in error messages.
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_inf <- function(x, nm_x) {
  n_inf <- sum(is.infinite(x))
  if (n_inf > 0L)
    abort_msg("{.arg {nm_x}} has infinite {cli::qty(n_inf)} value{?s}.",
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that an Object is a Data Frame
#'
#' @param x An object
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_is_dataframe <- function(x, nm_x) {
  if (!is.data.frame(x))
    abort_msg(c("{.arg {nm_x}} is not a data frame.",
                i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that a model has been fitted
#'
#' @param x Object of class 'bage_mod'
#' @param nm_x Name for 'x' to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_is_fitted <- function(x, nm_x) {
    if (!is_fitted(x))
        abort_msg(c("{.arg {nm_x}} has not been fitted.",
                    i = "Call function {.fun bage::fit} on {.arg {nm_x}}?"),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check that an Object is a Formula
#'
#' @param formula An R formula
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_is_formula <- function(formula) {
  if (!inherits(formula, "formula"))
    abort_msg(c("{.arg formula} is not an R formula.",
                i = "{.arg formula} has class {.cls {class(formula)}}."),
              call = user_frame())
  invisible(TRUE)
} 


## HAS_TESTS
#' Check that an Object is a Matrix
#'
#' @param x An object
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_is_matrix <- function(x, nm_x) {
  if (!is.matrix(x))
    abort_msg(c("{.arg {nm_x}} is not a matrix.",
                i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that an Object has Class 'bage_ssvd'
#'
#' @param x An object
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_is_ssvd <- function(x, nm_x) {
  if (!inherits(x, "bage_ssvd"))
    abort_msg(c("{.arg {nm_x}} does not hold scaled SVD values.",
                i = "{.arg {nm_x}} has class {.cls {class(x)}}.",
                i = "{.arg {nm_x}} should have class {.cls bage_ssvd}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that term has has least 'min' elements
#'
#' @param length_effect Number of elements
#' @param min Minimum number of elements
#' @param nm Name of term
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_length_effect_ge <- function(length_effect, min, nm, prior) {
    if (length_effect < min)
        abort_msg(c(paste("{.var {str_call_prior(prior)}} prior cannot be",
                          "used for {.var {nm}} term."),
                    i = paste("{.var {str_call_prior(prior)}} prior can only be",
                              "used with terms that have at least {min} element{?s}."),
                    i = "{.var {nm}} term has {length_effect} element{?s}."),
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check All Elements of Numeric Vector are Less than One
#'
#' @param x A numeric vector
#' @param nm_x Name of 'x' to be used in error messages
#' @param nm_df Name of data frame containing 'x',
#' to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_lt_one <- function(x, nm_x, nm_df) {
  n_ge_one <- sum(!is.na(x) & (x >= 1))
  if (n_ge_one > 0L)
    abort_msg(paste("Variable {.var {nm_x}} in {.arg {nm_df}}",
                    "has {cli::qty(n_ge_one)} value{?s}",
                    "greater than or equal to 1."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that 'min' and 'max' Arguments for AR Valid
#'
#' The arguments may equal -1 and 1. The coefficient itself
#' lies strictly between them.
#'
#' @param min Minimum value for the coefficient.
#' @param max Maximum value for the coefficient.
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_min_max_ar <- function(min, max) {
  for (nm in c("min", "max")) {
    val <- get(nm)
    if (!is.numeric(val))
      abort_msg(c("{.arg {nm}} is non-numeric.",
                  i = "{.arg {nm}} has class {.cls {class(val)}}."),
                call = user_frame())
    if (length(val) != 1L)
      abort_msg(c("{.arg {nm}} does not have length 1.",
                  i = "{.arg {nm}} has length {.val {length(val)}}."),
                call = user_frame())
    if (is.na(val))
      abort_msg("{.arg {nm}} is {.val {NA}}.",
                call = user_frame())
    if (val < -1)
      abort_msg(c("{.arg {nm}} is less than -1.",
                  i = "{.arg {nm}} should be between -1 and 1.",
                  i = "{.arg {nm}}: {.val {val}}"),
                call = user_frame())
    if (val > 1)
      abort_msg(c("{.arg {nm}} is greater than 1.",
                  i = "{.arg {nm}} should be between -1 and 1.",
                  i = "{.arg {nm}}: {.val {val}}"),
                call = user_frame())
  }
  if (max <= min)
    abort_msg(c("{.arg max} is less than or equal to {.arg min}.",
                i = "{.arg min}: {.val {min}}",
                i = "{.arg max}: {.val {max}}"),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that 'mod_est' and 'mod_sim' meet minimum
#' requirements for 'report_sim'
#'
#' @param mod_est,mod_sim Object of class 'bage_mod'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_mod_est_sim_compatible <- function(mod_est, mod_sim) {
    ## same class
    if (!is_same_class(x = mod_est, y = mod_sim))
        abort_msg(c("{.arg mod_est} and {.arg mod_sim} have different classes.",
                    i = "{.arg mod_est} has class {.cls {class(mod_est)}}.",
                    i = "{.arg mod_sim} has class {.cls {class(mod_sim)}}."),
                  call = user_frame())
    ## outcome variables are same
    nm_outcome_data_sim <- get_nm_outcome_data(mod_est)
    nm_outcome_data_est <- get_nm_outcome_data(mod_sim)
    if (!identical(nm_outcome_data_sim, nm_outcome_data_est))
        abort_msg(c("{.arg mod_est} and {.arg mod_sim} have different outcome variables.",
                    i = "Outcome variable for {.arg mod_est}: {.val {nm_outcome_data_sim}}.",
                    i = "Outcome variable for {.arg mod_sim}: {.val {nm_outcome_data_est}}."),
                  call = user_frame())
    ## apart from outcome variable, data are the same
    data_sim <- mod_est[["data"]]
    data_est <- mod_sim[["data"]]
    nms_sim <- names(data_sim)
    nms_est <- names(data_est)
    if (!identical(sort(nms_sim), sort(nms_est)))
        abort_msg(c(paste("Data for {.arg mod_est} and {.arg mod_sim} have",
                          "different variables."),
                    i = "Data for {.arg mod_est} has variables {.val {nms_sim}}.",
                    i = "Data for {.arg mod_sim} has variables {.val {nms_est}}."),
                  call = user_frame())
    for (nm in setdiff(nms_sim, nm_outcome_data_sim)) {
        var_sim <- data_sim[[nm]]
        var_est <- data_est[[nm]]
        is_same <- var_sim == var_est
        i_not_same <- match(FALSE, is_same, nomatch = 0L)
        if (i_not_same > 0L) {
            val_sim <- var_sim[[i_not_same]]
            val_est <- var_est[[i_not_same]]
            abort_msg(c("{.arg mod_est} and {.arg mod_sim} have different data.",
                        i = paste("In row {i_not_same} of data for {.arg mod_est},",
                                  "variable {.var {nm}} has value {.val {val_sim}}."),
                        i = paste("In row {i_not_same} of data for {.arg mod_sim},",
                                  "variable {.var {nm}} has value {.val {val_est}}.")),
                      call = user_frame())
        }
    }
    invisible(TRUE)
}


## HAS_TESTS
#' Check that Model Data Includes at Least One Valid Observation
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns TRUE, invisbly
#'
#' @noRd
check_mod_has_obs <- function(mod) {
  is_in_lik <- get_is_in_lik(mod)
  if (!any(is_in_lik)) {
    msg <- "No data for fitting model."
    if (length(is_in_lik) == 0L)
      abort_msg(msg,
                call = user_frame())
    is_in_lik_effects <- get_is_in_lik_effects(mod)
    is_in_lik_offset <- get_is_in_lik_offset(mod)
    is_in_lik_outcome <- get_is_in_lik_outcome(mod)
    n_na_effects <- sum(!is_in_lik_effects)
    if (n_na_effects > 0L)
      msg <- c(msg, i = "Number of rows where predictor is {.val {NA}}: {.val {n_na_effects}}.")
    nm_offset_data <- get_nm_offset_data(mod)
    user_specified_offset <- user_specified_offset(mod)
    if (user_specified_offset) {
      nm_offset_mod <- get_nm_offset_mod(mod)
      n_na_offset <- sum(!is_in_lik_offset)
      if (n_na_offset > 0L)
        msg <- c(msg, i = "Number of rows where {nm_offset_mod} is {.val {NA}}: {.val {n_na_offset}}.")
    }
    n_na_outcome <- sum(!is_in_lik_outcome)
    if (n_na_outcome > 0L)
      msg <- c(msg, i = "Number of rows where outcome is {.val {NA}}: {.val {n_na_outcome}}.")
    abort_msg(msg,
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that 'mult_high_rate' Argument for Detecting Suspicious Rates Valid
#'
#' OK for 'mult_high_rate' to be NULL or Inf
#' (in which case test for suspicious rates
#' not done.)
#' 
#' @param mult_high_rate Non-negative
#'
#' @returns TRUE invisibly
#'
#' @noRd
check_mult_high_rate <- function(mult_high_rate) {
  if (is.null(mult_high_rate))
    return(invisible(TRUE))
  if (identical(mult_high_rate, Inf))
    return(invisible(TRUE))
  if (!is.numeric(mult_high_rate))
    abort_msg(c("{.arg mult_high_rate} not NULL or numeric.",
                i = paste("{.arg mult_high_rate} has class",
                          "{.cls {class(mult_high_rate)}}.")),
              call = user_frame())
  if (length(mult_high_rate) != 1L)
    abort_msg(c("{.arg mult_high_rate} has length {.val {length(mult_high_rate)}}.",
                i = "Should have length {.val {1}}."),
              call = user_frame())
  if (is.na(mult_high_rate))
    abort_msg("{.arg mult_high_rate} is {.val {NA}}.",
              call = user_frame())
  if (mult_high_rate <= 0)
    abort_msg(c("{.arg mult_high_rate} non-positive.",
                "{.arg mult_high_rate} is {.val {mult_high_rate}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check a Whole-Number Count
#'
#' @param n A finite numeric scalar equal to a whole number.
#' @param nm_n Name of the argument, for error messages.
#' @param min Minimum permitted value. Defaults to 1.
#'
#' @returns TRUE, invisibly.
#'
#' @noRd
check_n <- function(n, nm_n, min = 1L) {
  # Adapted from the validation in poputils::check_n().
  if (rvec::is_rvec(n))
    abort_msg("{.arg {nm_n}} is an rvec.",
              call = user_frame())
  if (!is.numeric(n))
    abort_msg(c("{.arg {nm_n}} is non-numeric.",
                i = "{.arg {nm_n}} has class {.cls {class(n)}}."),
              call = user_frame())
  if (length(n) != 1L)
    abort_msg(c("{.arg {nm_n}} does not have length 1.",
                i = "{.arg {nm_n}} has length {length(n)}."),
              call = user_frame())
  if (is.na(n))
    abort_msg("{.arg {nm_n}} is {.val {NA}}.",
              call = user_frame())
  if (is.infinite(n))
    abort_msg("{.arg {nm_n}} is {.val {Inf}}.",
              call = user_frame())
  if (n != round(n))
    abort_msg(c("{.arg {nm_n}} is not an integer.",
                i = "{.arg {nm_n}} is {.val {n}}."),
              call = user_frame())
  if (n < min)
    abort_msg(c("{.arg {nm_n}} is less than {min}.",
                i = "{.arg {nm_n}} is {.val {n}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Along Dimension of Interaction has at Least 'min' Elements
#'
#' @param n_along Number of elements
#' @param min Minimum number of elements
#' @param nm Name of term
#' @param prior Object of class 'bage_prior'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_n_along_ge <- function(n_along, min, nm, prior) {
  if (n_along < min)
    abort_msg(c(paste("{.var {str_call_prior(prior)}} prior cannot be",
                      "used for {.var {nm}} term."),
                i = paste("{.var {str_call_prior(prior)}} prior can only be",
                          "used with interactions where the 'along' dimension has at least {min} element{?s}."),
                i = "The 'along' dimension of {.var {nm}} has {n_along} element{?s}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check 'n_comp' Argument for SVD Prior
#'
#' @param n_comp Value provided by user
#' @param ssvd Object of class "bage_ssvd"
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_n_comp_svd <- function(n_comp, ssvd) {
  n_comp_ssvd <- get_n_comp(ssvd)
  check_n(n = n_comp, nm_n = "n_comp")
  if (n_comp > n_comp_ssvd)
    abort_msg(c("{.arg n_comp} larger than number of components of {.arg ssvd}.",
                i = "{.arg n_comp}: {.val {n_comp}}.",
                i = "Number of components: {.val {n_comp_ssvd}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check if Vector Has NA
#'
#' @param x Vector
#' @param nm_x Name for 'x' to use in error messages.
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_na <- function(x, nm_x) {
  if (anyNA(x))
    abort_msg("{.arg {nm_x}} has {.val {NA}}.",
              call = user_frame())
  invisible(TRUE)
}

## HAS_TESTS
#' Check if Vector Has NaNs
#'
#' @param x Vector
#' @param nm_x Name for 'x' to use in error messages.
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_nan <- function(x, nm_x) {
  if (any(is.nan(x)))
    abort_msg("{.arg {nm_x}} has {.val {NaN}}.",
              call = user_frame())
  invisible(TRUE)
}

## HAS_TESTS
#' Check that 'new_seeds' is List of Numeric Scalars with Correct Names
#'
#' @param new_seeds A named list of numeric scalars.
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_new_seeds <- function(new_seeds) {
  if (!is.null(new_seeds)) {
    nms_expected <- c("seed_components",
                      "seed_augment",
                      "seed_forecast_components",
                      "seed_forecast_augment")
    if (!is.list(new_seeds))
      abort_msg(c("{.arg new_seeds} is not a list.",
                  i = "{.arg new_seeds} has class {.cls {class(new_seeds)}}."),
                call = user_frame())
    if (!identical(length(new_seeds), length(nms_expected)))
      abort_msg(c("{.arg new_seeds} does not have {length(nms_expected)} elements.",
                  i = "{.arg new_seeds} has {length(new_seeds)} element{?s}."),
                call = user_frame())
    nms_seeds <- names(new_seeds)
    if (is.null(nms_seeds))
      abort_msg("{.arg new_seeds} does not have names.",
                call = user_frame())
    if (!setequal(nms_seeds, nms_expected))
      abort_msg(c("{.arg new_seeds} does not have expected names.",
                  i = "Names supplied: {.val {nms_seeds}}.",
                  i = "Names expected: {.val {nms_expected}}."),
                call = user_frame())
    is_numeric <- vapply(new_seeds, is.numeric, TRUE)
    i_not_numeric <- match(FALSE, is_numeric, nomatch = 0L)
    if (i_not_numeric > 0L)
      abort_msg(c("{.arg new_seeds} has non-numeric element.",
                  i = paste("Element {.val {nms_seeds[[i_not_numeric]]}} has class",
                            "{.cls {class(new_seeds[[i_not_numeric]])}}.")),
                call = user_frame())
    is_length_1 <- lengths(new_seeds) == 1L
    i_not_length_1 <- match(FALSE, is_length_1, nomatch = 0L)
    if (i_not_length_1 > 0L)
      abort_msg(c("{.arg new_seeds} has element not of length 1.",
                  i = paste("Element {.val {nms_seeds[[i_not_length_1]]}} has length",
                            "{length(new_seeds[[i_not_length_1]])}.")),
                call = user_frame())
  }
  invisible(TRUE)
}
 


## HAS_TESTS
#' Check that Object is Numeric, Length 1, Non-NA, Finite
#'
#' @param x An object
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_number <- function(x, nm_x) {
  if (!is.numeric(x))
    abort_msg(c("{.arg {nm_x}} is non-numeric.",
                i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
              call = user_frame())
  if (length(x) != 1L)
    abort_msg(c("{.arg {nm_x}} has length {.val {length(x)}}.",
                i = "Should have length {.val {1}}."),
              call = user_frame())
  if (is.na(x))
    abort_msg("{.arg {nm_x}} is {.val {NA}}.",
              call = user_frame())
  if (any(is.infinite(x)))
    abort_msg("{.arg {nm_x}} is non-finite.",
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Vector is Numeric, Non-NA, Finite, Non-Zero Length
#'
#' @param x A vector
#' @param nm_x Name to be used in error messages
#'
#' @returns TRUE, invisibly
#' 
#' @noRd
check_numeric <- function(x, nm_x) {
  if (!is.numeric(x))
    abort_msg(c("{.arg {nm_x}} is non-numeric.",
                i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
              call = user_frame())
  if (length(x) == 0L)
    abort_msg("{.arg {nm_x}} has length {.val {0}}.",
              call = user_frame())
  if (anyNA(x))
    abort_msg("{.arg {nm_x}} has {.val {NA}}.",
              call = user_frame())
  if (any(is.infinite(x)))
    abort_msg("{.arg {nm_x}} has non-finite value.",
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check offset occurs in 'data'
#'
#' @param nm_offset_data The name of the variable being
#' used as an offset
#' @param nm_offset_mod The name used to refer to the
#' offset in user-visible functions
#' @param data A data frame
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_offset_in_data <- function(nm_offset_data, nm_offset_mod, data) {
  nms_data <- names(data)
  if (!(nm_offset_data %in% nms_data)) {
    abort_msg(c("{.arg {nm_offset_mod}} not found in {.arg data}.",
                i = "{.arg {nm_offset_mod}}: {.val {nm_offset_data}}."),
              call = user_frame())
  }
  invisible(TRUE)
}

## HAS_TESTS
#' Check that Offset Has No Negative Values
#'
#' @param nm_offset_data The name of the variable being
#' used as an offset
#' @param nm_offset_mod The name used to refer to the
#' offset in user-visible functions
#' @param data A data frame
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_offset_nonneg <- function(nm_offset_data, nm_offset_mod, data) {
  offset <- data[[nm_offset_data]]
  n_neg <- sum(offset < 0, na.rm = TRUE)
  if (n_neg > 0L)
    abort_msg(c("{.arg {nm_offset_mod}} has negative {cli::qty(n_neg)} value{?s}.",
                i = "{nm_offset_mod}: {.val {nm_offset_data}}."),
              call = user_frame())
  invisible(TRUE)
}

## HAS_TESTS
#' Raise Error if Model Object Created Using Old Version of 'bage'
#'
#' @param mod Object of class 'bage_mod'
#'
#' @returns TRUE, invisibly
#'
#' @noRd 
check_old_version <- function(x, nm_x) {
  check_bage_mod(x = x, nm_x = nm_x)
  is_norm <- inherits(x, "bage_mod_norm")
  has_covariates <- has_covariates(x)
  nms <- names(x)
  nm_offset_data <- get_nm_offset_data(x)
  is_formula_offset <- !is.null(nm_offset_data) && startsWith(nm_offset_data, "~")
  is_old_version <- (!("draws_hyperrandfree" %in% nms)
    || ("seed_stored_draws" %in% nms)
    || (is_norm && !isTRUE(x[["scale_from_estimation"]]))
    || is_formula_offset)
  if (is_old_version) {
    abort_msg(c("{.arg {nm_x}} appears to have been created with an old version of {.pkg bage}.",
                i = "Please recreate the object using the current version."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check 'original_scale' Argument to 'augment'
#'
#' Includes warning when argument ignored.
#'
#' @param original_scale Logical scalar
#' @param mod Object of class 'bage_mod'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_original_scale <- function(original_scale, mod) {
  check_flag(x = original_scale, nm_x = "original_scale")
  if (isTRUE(original_scale) && !inherits(mod, "bage_mod_norm"))
    warn_msg(paste("{.fun components} ignores {.arg original_scale} if {.arg object} was",
                   "not created with {.fun mod_norm}."),
             call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Prior has Age Dimension
#'
#' @param prior Object of class 'bage_prior'
#' @param nm Name of term
#' @param vname_age Name of age dimension, or NULL
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_prior_age <- function(prior, nm, var_age) {
  str_nm_prior <- str_nm_prior(prior)
  msg1 <- "Problem with {.var {str_nm_prior}} prior for term {.var {nm}}."
  if (is.null(var_age))
    abort_msg(c(msg1,
                i = paste("Can't use {.var {str_nm_prior}} prior when",
                          "age variable not yet identified."),
                i = "Use function {.fun set_var_age} to identify age variable?"),
              call = user_frame())
  nm_split <- strsplit(nm, split = ":")[[1L]]
  if (!(var_age %in% nm_split))
    abort_msg(c(msg1,
                i = "{.var {str_nm_prior}} prior only used with terms involving age."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Prior has Time Dimension
#'
#' @param prior Object of class 'bage_prior'
#' @param nm Name of term
#' @param vname_time Name of time dimension, or NULL
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_prior_time <- function(prior, nm, var_time) {
  str_nm_prior <- str_nm_prior(prior)
  msg1 <- "Problem with {.var {str_nm_prior}} prior for term {.var {nm}}."
  if (is.null(var_time))
    abort_msg(c(msg1,
                i = paste("Can't use {.var {str_nm_prior}} prior when",
                          "time variable not yet identified."),
                i = "Use function {.fun set_var_time} to identify time variable?"),
              call = user_frame())
  nm_split <- strsplit(nm, split = ":")[[1L]]
  if (!(var_time %in% nm_split))
    abort_msg(c(msg1,
                i = "{.var {str_nm_prior}} prior only used with terms involving time."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check Offset not Used in 'formula' Agument
#'
#' @param nm_offset_data The name of the variable being
#' used as an offset
#' @param nm_offset_mod The name used to refer to the
#' offset in user-visible functions
#' @param formula Formula specifying model
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_offset_not_in_formula <- function(nm_offset_data, nm_offset_mod, formula) {
  nms_formula <- all.vars(formula)
  if (nm_offset_data %in% nms_formula) {
    abort_msg(c("{.arg {nm_offset_mod}} included in {.arg formula}.",
                i = "{.arg {nm_offset_mod}}: {.val {nm_offset_data}}.",
                i = "{.arg formula}: {.val {deparse1(formula)}}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check All Elements of Numeric Vector are Positive
#'
#' @param x A numeric vector
#' @param nm_x Name of 'x' to be used in error messages
#' @param nm_df Name of data frame containing 'x',
#' to be used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_positive <- function(x, nm_x, nm_df) {
  n_nonpos <- sum(!is.na(x) & (x <= 0))
  if (n_nonpos > 0L)
    abort_msg(paste("Variable {.var {nm_x}} in {.arg {nm_df}}",
                    "has {cli::qty(n_nonpos)} value{?s}",
                    "less than or equal to 0."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that response variable less than
#' or equal to offset variable
#'
#' @param formula A formula
#' @param nm_offset_data The name of the variable being
#' used as an offset
#' @param nm_offset_mod The name used to refer to the
#' offset in user-visible functions
#' @param data A data frame
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_resp_le_offset <- function(formula,
                                 nm_offset_data,
                                 nm_offset_mod,
                                 data) {
  nm_response <- deparse1(formula[[2L]])
  response <- data[[nm_response]]
  offset <- data[[nm_offset_data]]
  is_gt_offset <- !is.na(response) & !is.na(offset) & (response > offset)
  i_gt_offset <- match(TRUE, is_gt_offset, nomatch = 0L)
  if (i_gt_offset > 0L) {
    abort_msg(c("Response greater than {.var {nm_offset_mod}}.",
                i = "Response: {.var {nm_response}}.",
                i = "{.var {nm_offset_mod}}: {.val {nm_offset_data}}.",
                i = "Value for response: {.val {response[[i_gt_offset]]}}.",
                i = "Value for {.var {nm_offset_mod}}: {.val {offset[[i_gt_offset]]}}."),
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that response variable always zero when
#' offset variable is zero
#'
#' @param formula A formula
#' @param nm_offset_data The name of the variable being
#' used as an offset
#' @param nm_offset_mod The name used to refer to the
#' offset in user-visible functions
#' @param data A data frame
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_resp_zero_if_offset_zero <- function(formula,
                                           nm_offset_data,
                                           nm_offset_mod,
                                           data) {
  nm_response <- deparse1(formula[[2L]])
  response <- data[[nm_response]]
  offset <- data[[nm_offset_data]]
  response_pos <- response > 0
  offset_pos <- offset > 0
  is_pos_nonpos <- !is.na(response) & !is.na(offset) & response_pos & !offset_pos
  i_pos_nonpos <- match(TRUE, is_pos_nonpos, nomatch = 0L)
  if (i_pos_nonpos > 0L)
    abort_msg(c("Response is non-zero but {.var {nm_offset_mod}} is zero.",
                i = "Response: {.var {nm_response}}.",
                i = "{.var {nm_offset_mod}}: {.var {nm_offset_data}}.",
                i = "Value for {.var {nm_response}}: {.val {response[[i_pos_nonpos]]}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that response variable has no
#' negative values
#'
#' @param formula A formula
#' @param data A data frame
#' @param nm_distn Name of the distribution (eg "pois")
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_response_nonneg <- function(formula, data, nm_distn) {
  nm_response <- deparse1(formula[[2L]])
  response <- data[[nm_response]]
  n_neg <- sum(response < 0L, na.rm = TRUE)
  if (n_neg > 0L) 
    abort_msg(c(paste("Model uses {nm_distn} distribution but response variable",
                      "has negative {cli::qty(n_neg)}  value{?s}."),
                i = "Response variable: {.var {nm_response}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Response Variable in Formula is
#' Does Not Involve a Function Call
#'
#' @param formula A formula
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_response_not_call <- function(formula) {
  response <- formula[[2L]]
  if (is.call(response)) {
    str_resp <- deparse1(response)
    nm_fun <- deparse1(response[[1L]])
    abort_msg(c("Response includes function call.",
                i = "Response: {.var {str_resp}}.",
                i = paste("Use function {.fun {nm_fun}} to create a",
                          "new variable in {.arg data} and use",
                          "that as the response?")),
              call = user_frame())
  }
  invisible(TRUE)
}

## HAS_TESTS
#' Check That 'rows' Argument to 'forecast' Consistent
#' With Other Arguments
#'
#' @param rows Rows argument, as quosure
#' @param output "augment" or "components"
#' @param include_estimates Logical flag
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_rows_forecast <- function(rows,
                                output,
                                include_estimates) {
  is_rows_null <- rlang::quo_is_null(rows)
  if (!is_rows_null) {
    if (!identical(output, "augment"))
      abort_msg(c(paste("{.arg output} is {.val {output}} but value",
                        "supplied for {.arg rows}."),
                  i = paste("Value can only be supplied for {.arg rows}",
                            "if {.arg output} is {.val augment}.")),
                call = user_frame())
    if (!identical(include_estimates, FALSE))
      abort_msg(c(paste("{.arg include_estimates} is",
                        "{.val {include_estimates}}, but value",
                        "supplied for {.arg rows}."),
                  i = paste("Value can only be supplied for {.arg rows}",
                            "if {.arg include_estimates} is",
                            "{.val {FALSE}}.")),
                call = user_frame())
  }
  invisible(TRUE)
}
    
## HAS_TESTS
#' Check a scale term
#'
#' Check that `x` is a positive or non-negative
#' finite scalar.
#'
#' @param x A positive or non-negative number.
#' @param nm_x Name for `x` to be
#' used in error messages.
#' @param zero_ok Whether 'x' can be zero.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_scale <- function(x, nm_x, zero_ok) {
    if (!is.numeric(x))
        abort_msg(c("{.arg {nm_x}} is non-numeric.",
                    i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
                  call = user_frame())
    if (length(x) != 1L)
        abort_msg(c("{.arg {nm_x}} does not have length {.val {1}}.",
                    i = "{.arg {nm_x}} has length {.val {length(x)}}."),
                  call = user_frame())
    if (is.na(x))
        abort_msg("{.arg {nm_x}} is {.val {NA}}.",
                  call = user_frame())
    if (is.infinite(x))
        abort_msg("{.arg {nm_x}} is infinite.",
                  call = user_frame())
    if (zero_ok) {
        if (x < 0)
            abort_msg(c("{.arg {nm_x}} is negative.",
                        i = "{.arg {nm_x}} equals {.val {x}}."),
                      call = user_frame())
    }
    else {
        if (x <= 0)
            abort_msg(c("{.arg {nm_x}} is non-positive.",
                        i = "{.arg {nm_x}} equals {.val {x}}."),
                      call = user_frame())
    }
    invisible(TRUE)
}


## HAS_TESTS
#' Check Degrees of Freedom for Innovations
#'
#' Check that `x` is `NULL` or a single
#' positive number. `Inf` is allowed.
#'
#' @param x `NULL` or a positive number.
#' @param nm_x Name for `x` to be
#' used in error messages.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_df <- function(x, nm_x) {
  if (is.null(x))
    return(invisible(TRUE))
  if (!is.numeric(x))
    abort_msg(c("{.arg {nm_x}} has class {.cls {class(x)}}.",
                "*" = "{.arg {nm_x}} must be {.code NULL} or a number."),
              call = user_frame())
  if (length(x) != 1L)
    abort_msg(c("{.arg {nm_x}} has length {.val {length(x)}}.",
                "*" = "{.arg {nm_x}} must be {.code NULL} or a single number."),
              call = user_frame())
  if (is.na(x))
    abort_msg("{.arg {nm_x}} is {.val {NA}}.",
              call = user_frame())
  if (x <= 0)
    abort_msg(c("{.arg {nm_x}} is {.val {x}}.",
                "*" = "{.arg {nm_x}} must be greater than {.val {0}}."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check a String
#'
#' Check that `x` is a character vector
#' of length 1, not blank and not NA.
#'
#' @param x A string
#' @param nm_x Name for `x` to be
#' used in error messages.
#'
#' @return TRUE, invisibly
#'
#' @noRd
check_string <- function(x, nm_x) {
    if (!is.character(x))
        abort_msg(c("{.arg {nm_x}} is non-character.",
                    i = "{.arg {nm_x}} has class {.cls {class(x)}}."),
                  call = user_frame())
    if (length(x) != 1L)
        abort_msg(c("{.arg {nm_x}} does not have length 1.",
                    i = "{.arg {nm_x}} has length {.val {length(x)}}."),
                  call = user_frame())
    if (is.na(x))
        abort_msg("{.arg {nm_x}} is {.val {NA}}.",
                  call = user_frame())
    if (!nzchar(x))
        abort_msg("{.arg {nm_x}} is blank.",
                  call = user_frame())
    invisible(TRUE)
}


## HAS_TESTS
#' Check bage_ssvd Object has Sex/Gender Dimension
#'
#' @param x Object of class 'bage_ssvd'
#' @param nm_x Name used in error messages
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_ssvd_has_sexgender <- function(x, nm_x) {
  if (!has_sexgender(x)) {
    abort_msg("{.arg {nm_x}} does not have a sex/gender dimension.",
              call = user_frame())
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Age-Sex Details of SVD Prior Align with Term
#'
#' @param prior Object of class 'bage_prior' that involves SVD
#' @param nm Name of term
#' @param var_age Name of age variable, or NULL
#' @param var_sexgender Name of sex/gender variable or NULL
#' @param agesex Type of term. Return value from function
#' 'make_agesex'
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_svd_agesex <- function(prior,
                             nm,
                             var_age,
                             agesex) {
  str_nm_prior <- str_nm_prior(prior)
  has_age <- !is.null(var_age)
  msg1 <- "Problem with {.var {str_nm_prior}} prior for term {.var {nm}}."
  ## check that 'var_age' has been identified
  if (!has_age)
    abort_msg(c(msg1,
                i = "Can't use {.var {str_nm_prior}} prior when age variable not yet identified.",
                i = "Use function {.fun set_var_age} to identify age variable?"),
              call = user_frame())
  ## check that 'agesex' is not "other"
  if (agesex == "other")
    abort_msg(c(msg1,
                i = "{.var {str_nm_prior}} prior should be used with terms involving age."),
              call = user_frame())
  invisible(TRUE)
}


## HAS_TESTS
#' Check that Variance or Precision Returned by TMB has No NAs
#'
#' @param x Variance or precision matrix
#' @param est object returned by TMB (a named list)
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_var_prec <- function(x, est) {
  has_na <- is.na(Matrix::diag(x))
  if (any(has_na)) {
    index_term <- which(has_na)
    nm_term <- get_term_from_est(est = est, index_term = index_term)
    abort_posterior_na(what = "variance", nm_term = nm_term, call = NULL)
  }
  invisible(TRUE)
}


## HAS_TESTS
#' Check 'vars_inner' Argument
#'
#' @param vars_inner A character vector.
#'
#' @returns TRUE, invisibly
#'
#' @noRd
check_vars_inner <- function(vars_inner) {
  ## is character
  if (!is.character(vars_inner))
    abort_msg(c("{.arg vars_inner} is not a character vector.",
                i = "{.arg vars_inner} has class {.cls {class(vars_inner)}}."),
              call = user_frame())
  ## not length 0
  if (identical(length(vars_inner), 0L))
    abort_msg("{.arg vars_inner} has length {.val {0}}.",
              call = user_frame())
  ## no NAs
  n_na <- sum(is.na(vars_inner))
  if (n_na > 0L)
    abort_msg("{.arg vars_inner} has {cli::qty(n_na)} NA{?s}.",
              call = user_frame())
  ## blanks
  n_blank <- sum(!nzchar(vars_inner))
  if (n_blank > 0L)
    abort_msg("{.arg vars_inner} has {cli::qty(n_blank)} blank{?s}.",
              call = user_frame())
  ## duplicated
  n_dup <- sum(duplicated(vars_inner))
  if (n_dup > 0L)
    abort_msg("{.arg vars_inner} has {cli::qty(n_dup)} duplicate{?s}.",
              call = user_frame())
  ## return
  invisible(TRUE)
}



## HAS_TESTS
#' Check that 'widths' consists of numbers between 0 and 1
#'
#' @param width s
#'
#' @returns TRUE, invisibly.
#'
#' @noRd
check_widths <- function(widths) {
    if (!is.numeric(widths))
        abort_msg(c("{.arg widths} is non-numeric.",
                    i = "{.arg widths} has class {.cls {class(widths)}}."),
                  call = user_frame())
    if (length(widths) == 0L)
        abort_msg("{.arg widths} has length {.val {0}}.",
                  call = user_frame())
    n_na <- sum(is.na(widths))
    if (n_na > 0L)
        abort_msg("{.arg widths} has {cli::qty(n_na)} NA{?s}.",
                  call = user_frame())
    n_out <- sum((widths <= 0) | (widths > 1))
    if (n_out > 0L)
        abort_msg(c("{.arg widths} has {cli::qty(n_out)} value{?s} not in interval (0, 1].",
                    i = "{.arg widths}: {.val {widths}}."),
                  call = user_frame())
    invisible(TRUE)
}


#' Check 'v' Argument for Scaled SVDs
#'
#' @param v Version. A string.
#' @param ssvd Object of class 'bage_ssvd'
#' @param nm_ssvd Name of 'bage_ssvd' object
#'
#' @returns TRUE invisibly
#'
#' @noRd
check_v_ssvd <- function(v, ssvd, nm_ssvd) {
  if (!is.null(v)) {
    data <- ssvd[["data"]]
    version <- unique(data[["version"]])
    if (!(v %in% version)) {
      n_version <- length(version)
      if (n_version > 1L)
        msg_valid <- "Valid values for {.var v} with {.arg {nm_ssvd}} are: {.val {version}}."
      else
        msg_valid <- "Only valid value for {.var v} with {.arg {nm_ssvd}} is {.val {version}}."
      abort_msg(c("Invalid value for version parameter {.var v}.",
                  i = msg_valid),
                call = user_frame())
    }
  }
  invisible(TRUE)
}
