
## Functions used only with 'bage_ssvd' objects
## that aren't strictly methods

## HAS_TESTS
#' Extract a matrix or offset from a 'bage_ssvd' object
#'
#' @param ssvd Object of class 'bage_ssvd'
#' @param v Version of data
#' @param nm_ssvd Name of 'bage_ssvd' object
#' @param joint Whether SVDs for sexes/genders were
#' carried out jointly or separately
#' @param agesex String describing age main effect
#' or age-sex/gender interaction. One of
#' "age", "age:sex", "sex:ag", "age:other",
#' "age:sex:other", "sex:age:other", "other".
#' @param get_matrix Whether to return matrix
#' or offset
#' @param n_comp Number of components. The matrix uses
#' the first `n_comp` columns in each block, and the
#' offset is element `n_comp`.
#'
#' @returns A matrix or vector.
#'
#' @noRd
get_matrix_or_offset_svd <- function(ssvd,
                                     v,
                                     nm_ssvd,
                                     levels_age,
                                     levels_sexgender,
                                     joint,
                                     agesex,
                                     get_matrix,
                                     n_comp) {
  data <- ssvd[["data"]]
  version <- data[["version"]]
  versions <- unique(version)
  ## subset to data for version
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
  is_version <- data[["version"]] == v
  data_version <- data[is_version, , drop = FALSE]
  ## extract values for subset
  type <- data_version[["type"]]
  labels_age <- data_version[["labels_age"]]
  labels_sexgender <- data_version[["labels_sexgender"]]
  n_comp_max <- get_n_comp(ssvd)
  ## check for duplicates
  for (nm in c("levels_age", "levels_sexgender")) {
    val <- get(nm)
    is_dup <- duplicated(val)
    if (any(is_dup))
      abort_msg("{.arg {nm}} has duplicates.", .internal = TRUE)
  }
  ## determine type of SVD required
  if (agesex %in% c("age", "age:other"))
    type_req <- "total"
  else if (agesex %in% c("age:sex", "sex:age",
                         "age:sex:other", "sex:age:other")) {
    type_req <- if (joint) "joint" else "indep"
  }
  else
    abort_msg("unexpected value for {.var agesex}.", .internal = TRUE) ## nocov
  ## find matched age labels
  is_type_req <- type == type_req
  labels_age_type <- labels_age[is_type_req]
  labels_age_clean <- tryCatch(poputils::reformat_age(levels_age, factor = FALSE),
                               error = function(e) e)
  if (inherits(labels_age_clean, "error"))
    abort_msg(c("Unable to parse age labels when processing SVD prior.",
                i = labels_age_clean[["message"]]),
              call = user_frame())
  is_matched <- vapply(labels_age_type,
                       setequal,
                       TRUE,
                       y = labels_age_clean)
  if (!any(is_matched))
    abort_msg(c(paste("Unable to align age labels from {.arg data} with",
                      "age labels from {.arg ssvd}."),
                i = "Age labels from {.arg data} before re-formatting: {levels_age}.",
                i = "Age labels from {.arg data} after re-formatting: {labels_age_clean}."),
              call = user_frame())
  i_matched <- which(is_matched)
  ## if sex/gender present, make sure that sex/gender labels match
  if (type_req %in% c("joint", "indep")) {
    labels_sexgender_clean <- tryCatch(poputils::reformat_sex(levels_sexgender, factor = FALSE),
                                       error = function(e) e)
    if (inherits(labels_sexgender_clean, "error"))
      abort_msg(c("Unable to parse sex/gender labels when processing SVD prior.",
                  i = labels_sexgender_clean[["message"]]),
                call = user_frame())
    labels_sexgender_type <- labels_sexgender[is_type_req][[i_matched]]
    if (!setequal(labels_sexgender_type, labels_sexgender_clean))
      abort_msg(c(paste("Unable to align sex/gender labels from {.arg data} with",
                        "sex/gender labels from {.arg ssvd}."),
                  i = paste("Sex/gender labels from {.arg data} before re-formatting:",
                            "{levels_sexgender}."),
                  i = paste("Sex/gender labels from {.arg data} after re-formatting:",
                            "{labels_sexgender_clean}."),
                  i = paste("Sex/gender labels from {.arg ssvd}:",
                            "{unique(labels_sexgender_type)}.")),
                call = user_frame())
  }
  ## extract matrix or offset
  if (get_matrix) {
    ans <- data_version[["matrix"]][is_type_req][[i_matched]]
    ans <- Matrix::as.matrix(ans)
    cols <- seq_len(n_comp)
    if (type_req == "indep") {
      cols_extra <- seq.int(from = 0,
                            by = n_comp_max,
                            length.out = ncol(ans) %/% n_comp_max)
      cols_extra <- rep(cols_extra, each = n_comp)
      cols <- cols + cols_extra
    }
    ans <- ans[, cols, drop = FALSE]
    nms_ans <- rownames(ans)
  }
  else {
    ## Element n_comp is the offset for the first n_comp components.
    offset <- data_version[["offset"]][is_type_req][[i_matched]]
    ans <- offset[[n_comp]]
    nms_ans <- names(ans)
  }
  ## align matrix/offset to term
  if (type_req == "total")
    i <- match(labels_age_clean, nms_ans)
  else {
    age_varies_fastest <- startsWith(agesex, "age")
    n_age <- length(labels_age_clean)
    n_sexgender <- length(labels_sexgender_clean)
    if (age_varies_fastest)
      labels_clean <- paste(rep(labels_sexgender_clean, each = n_age),
                            labels_age_clean,
                            sep = ".")
    else
      labels_clean <- paste(labels_sexgender_clean,
                            rep(labels_age_clean, each = n_sexgender),
                            sep = ".")
    i <- match(labels_clean, nms_ans)
  }
  ## return result
  if (get_matrix) {
    ans <- ans[i, , drop = FALSE]
    ans <- Matrix::Matrix(ans)
  }
  else
    ans[i]
}  


## HAS_TESTS
#' Extract Number of Components
#'
#' @param ssvd Object of class bage_ssvd
#'
#' @returns An integer.
#'
#' @noRd
get_n_comp <- function(ssvd) {
  data <- ssvd[["data"]]
  type <- data[["type"]]
  matrix <- data[["matrix"]]
  i <- match("total", type, nomatch = 0L)
  if (i == 0L)
    i <- match("joint", type, nomatch = 0L)
  if (i == 0L)
    abort_msg("Object does not have 'total' or 'joint'.", .internal = TRUE)
  matrix_total <- matrix[[i]]
  n_col(matrix_total)
}


## HAS_TESTS
#' See if 'ssvd' Object has Sex/Gender Dimension
#'
#' @param ssvd Object of class bage_ssvd
#'
#' @returns TRUE or FALSE
#'
#' @noRd
has_sexgender <- function(ssvd) {
  data <- ssvd[["data"]]
  labels_sexgender <- data[["labels_sexgender"]]
  is_null <- vapply(labels_sexgender, is.null, TRUE)
  !all(is_null)
}
