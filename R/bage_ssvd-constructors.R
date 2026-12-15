
## HAS_TESTS
#' Create Object to Hold Data from a Scaled SVD
#'
#' Create an object of class `"bage_ssvd"` to
#' hold results from a scaled [Singular Value Decomposition][base::svd()]
#' (SVD) with `n_comp` components.
#'
#' `data` has the following columns:
#'
#' - `version` Vintage of data
#' - `type` Type of decomposition. Choices are "total",
#'   "joint", and "indep".
#' - `labels_age` Age labels for individual rows of
#'    matrices within `matrix` and individual elements
#'    of vectors within `offset`.
#' - `labels_sexgender` Sex/gender labels for individual rows of
#'    matrices within `matrix` and individual elements
#'    of vectors within `offset`, or `NULL`.
#'    `NULL` when `sexgender` is `"total"`, since in
#'    this case results average across sexes/genders.
#' - `matrix` List column of sparse matrices.
#'   Must have rownames.
#'   Must not have NAs. When `type` is `"total"` or `"joint"`,
#'   each matrix has `n_comp` columns. When `"type"` is `"indep"`,
#'   each matrix has `2 * n_comp` columns.
#' - `offset` List column of lists of vectors.
#'   Element `r` is the offset for the first `r` components.
#'   Each list has length `n_comp`, including when `type`
#'   is `"indep"`.
#'   Each vector must have names, which are identical to the
#'   rownames of the corresponding element of `matrix`.
#'   Must not have NAs.
#'
#' `data` would normally be constructed using functions
#' in package [bssvd](https://bayesiandemography.github.io/bssvd/).
#'   
#' @param data A data frame. See Details for description.
#' 
#' @returns An object of class `"bage_ssvd"`.
#'
#' @seealso
#' - [Scaled SVDs][svds] Overview of scaled SVDs
#'   implemented in \pkg{bage}
#' - [SVD()] Prior based on scaled SVD
#'
#' @examples
#' ssvd(data_wmd)
#' @export
ssvd <- function(data) {
  nms_valid <- c("version",
                 "type",
                 "labels_age",
                 "labels_sexgender",
                 "matrix",
                 "offset")
  type_valid <- c("total", "joint", "indep")
  ## 'data' is a data frame
  check_is_dataframe(x = data, nm_x = "data")
  ## names in 'data' unique
  nms_data <- names(data)
  i_dup <- match(TRUE, duplicated(nms_data), nomatch = 0L)
  if (i_dup > 0L)
    abort_msg("{.arg data} has duplicated name: {.val {nms_data[[i_dup]]}}.",
              call = user_frame())
  ## names in 'data' valid
  if (!setequal(nms_data, nms_valid))
    abort_msg(c("{.arg data} does not have expected variables.",
                i = "{.arg data} has variables {.val {nms_data}}."),
              call = user_frame())
  ## 'version'
  check_na(x = data[["version"]], nm_x = "version")
  ## 'type'
  check_na(x = data[["type"]], nm_x = "type")
  is_valid_type <- data[["type"]] %in% type_valid
  i_invalid_type <- match(FALSE, is_valid_type, nomatch = 0L)
  if (i_invalid_type > 0L) 
    abort_msg(c("{.var type} has invalid category.",
                i = "Actual categories: {.val {unique(data$type)}}.",
                i = "Valid categories: {.val {type_valid}}."),
              call = user_frame())
  ## 'labels_age', 'labels_sexgender', 'matrix', and 'offset'
  ## are all list columns. NAs in 'offset' are checked below.
  for (nm in c("labels_age", "labels_sexgender", "matrix", "offset")) {
    value <- data[[nm]]
    if (!is.list(value))
      abort_msg(c("{.var {nm}} is not a list column.",
                  i = "{.var {nm}} has class {.cls {class(value)}}."),
                call = user_frame())
    ## 'offset' holds a list of vectors, so NAs are checked below
    if (nm == "offset")
      next
    has_na_val <- vapply(value, anyNA, TRUE)
    i_na_val <- match(TRUE, has_na_val, nomatch = 0L)
    if (i_na_val > 0L)
      abort_msg("Element {i_na_val} of {.var {nm}} has NA.",
                call = user_frame())
  }
  ## 'labels_sexgender' is NULL iff 'type' is "total"
  is_lsg_null <- vapply(data[["labels_sexgender"]], is.null, TRUE)
  is_total <- data[["type"]] == "total"
  i_neq_lsg_total <- match(FALSE, is_lsg_null == is_total, nomatch = 0L)
  if (i_neq_lsg_total > 0L) {
    val_type <- data[["type"]][[i_neq_lsg_total]]
    val_lsg <- if (is_lsg_null[[i_neq_lsg_total]]) "NULL" else "non-NULL"
    abort_msg(c("{.var type} and {.var labels_sexgender} are inconsistent.",
                i = "Element {i_neq_lsg_total} of {.var type} is {.val {val_type}}.",
                i = "Element {i_neq_lsg_total} of {.var labels_sexgender} is {.val {val_lsg}}."),
              call = user_frame())
  }
  ## if 'labels_sexgender' non-NULL, then length of element
  ## equals length of element of 'labels_age'
  len_age <- lengths(data[["labels_age"]])
  len_sg <- lengths(data[["labels_sexgender"]])
  is_neq_age_sg <- (len_age != len_sg) & !is_lsg_null
  i_neq_age_sg <- match(TRUE, is_neq_age_sg, nomatch = 0L)
  if (i_neq_age_sg > 0L) {
    val_age <- len_age[[i_neq_age_sg]]
    val_sg <- len_sg[[i_neq_age_sg]]
    abort_msg(c("{.var labels_age} and {.var labels_sexgender} are inconsistent.",
                i = "Element {i_neq_age_sg} of {.var labels_age} has length {val_age}.",
                i = "Element {i_neq_age_sg} of {.var labels_sexgender} has length {val_sg}."),
              call = user_frame())
  }
  ## elements of 'offset' are lists of vectors, or a single NA
  is_na_offset <- vapply(data[["offset"]],
                         function(x) is.atomic(x) && length(x) == 1L && anyNA(x),
                         TRUE)
  i_na_offset <- match(TRUE, is_na_offset, nomatch = 0L)
  if (i_na_offset > 0L)
    abort_msg("Element {i_na_offset} of {.var offset} has NA.",
              call = user_frame())
  is_list_offset <- vapply(data[["offset"]], is.list, TRUE)
  i_nonlist_offset <- match(FALSE, is_list_offset, nomatch = 0L)
  if (i_nonlist_offset > 0L) {
    cls_offset <- class(data[["offset"]][[i_nonlist_offset]])
    abort_msg(c("Element {i_nonlist_offset} of {.var offset} is not a list.",
                i = "Element {i_nonlist_offset} has class {.cls {cls_offset}}."),
              call = user_frame())
  }
  ## 'matrix' consists of sparse matrices
  is_mat <- vapply(data[["matrix"]], methods::is, TRUE, "sparseMatrix")
  i_nonmat <- match(FALSE, is_mat, nomatch = 0L)
  if (i_nonmat > 0L)
    abort_msg(c("Element {i_nonmat} of {.var matrix} is not a sparse matrix.",
                i = "Element {i_nonmat} has class {.cls {class(data$matrix[[i_nonmat]])}}."),
              call = user_frame())
  ## elements of 'matrix' have 'n_comp' columns if type is "total" or "joint"
  ## and 2 * 'n_comp' columns if type is "indep"
  ncol_matrix <- vapply(data[["matrix"]], ncol, 1L)
  is_joint <- data[["type"]] == "joint"
  is_indep <- data[["type"]] == "indep"
  is_total_joint <- is_total | is_joint
  ncol_total_joint_1 <- ncol_matrix[is_total_joint][[1L]]
  ncol_expected <- ifelse(is_indep, 2L * ncol_total_joint_1, ncol_total_joint_1)
  is_ncol_expect <- ncol_matrix == ncol_expected
  i_ncol_unex <- match(FALSE, is_ncol_expect, nomatch = 0L)
  if (i_ncol_unex > 0L)
    abort_msg(c("Elements of {.var matrix} have incompatible numbers of columns.",
                i = paste("Columns for first matrix of type {.val total}",
                          "or {.val joint}: {.val {ncol_total_joint_1}}."),
                i = paste("Columns for element {.val {i_ncol_unex}} of {.var matrix}:",
                          "{.val {ncol_matrix[[i_ncol_unex]]}}."),
                i = paste("Element {.val {i_ncol_unex}} of {.var matrix} has type",
                          "{.val {data$type[[i_ncol_unex]]}}.")),
              call = user_frame())
  ## each element of 'offset' has one vector per component.
  ## Element r is the offset for the first r components.
  ## When type is "indep", the list still has length n_comp.
  n_comp <- ncol_total_joint_1
  n_offset <- lengths(data[["offset"]])
  is_n_offset <- n_offset == n_comp
  i_n_offset <- match(FALSE, is_n_offset, nomatch = 0L)
  if (i_n_offset > 0L) {
    val_n_offset <- n_offset[[i_n_offset]]
    val_type <- data[["type"]][[i_n_offset]]
    abort_msg(c("Element {i_n_offset} of {.var offset} does not have one vector per component.",
                i = "Element {i_n_offset} has length {val_n_offset}.",
                i = "Element {i_n_offset} has type {.val {val_type}}.",
                i = "Number of components: {n_comp}."),
              call = user_frame())
  }
  ## components of 'offset' have no NA
  has_na_comp <- lapply(data[["offset"]], function(offset) vapply(offset, anyNA, TRUE))
  i_na_comp <- match(TRUE, vapply(has_na_comp, any, TRUE), nomatch = 0L)
  if (i_na_comp > 0L) {
    r_na_comp <- match(TRUE, has_na_comp[[i_na_comp]], nomatch = 0L)
    abort_msg("Component {r_na_comp} of element {i_na_comp} of {.var offset} has NA.",
              call = user_frame())
  }
  ## components of 'offset' are numeric vectors
  is_num_vec <- lapply(data[["offset"]],
                       function(offset) vapply(offset,
                                               function(x) is.numeric(x) && is.null(dim(x)),
                                               TRUE))
  i_nonnum <- match(FALSE, vapply(is_num_vec, all, TRUE), nomatch = 0L)
  if (i_nonnum > 0L) {
    r_nonnum <- match(FALSE, is_num_vec[[i_nonnum]], nomatch = 0L)
    cls_comp <- class(data[["offset"]][[i_nonnum]][[r_nonnum]])
    abort_msg(c("Component {r_nonnum} of element {i_nonnum} of {.var offset} is not a numeric vector.",
                i = "Component {r_nonnum} has class {.cls {cls_comp}}."),
              call = user_frame())
  }
  ## each component has the same length as 'labels_age'
  len_comp <- lapply(data[["offset"]], lengths)
  is_len_age <- mapply(function(len, n_age) all(len == n_age),
                       len_comp,
                       len_age)
  i_neq_age_off <- match(FALSE, is_len_age, nomatch = 0L)
  if (i_neq_age_off > 0L) {
    r_neq_age_off <- match(TRUE, len_comp[[i_neq_age_off]] != len_age[[i_neq_age_off]], nomatch = 0L)
    val_age <- len_age[[i_neq_age_off]]
    val_off <- len_comp[[i_neq_age_off]][[r_neq_age_off]]
    abort_msg(c("{.var labels_age} and {.var offset} are inconsistent.",
                i = "Element {i_neq_age_off} of {.var labels_age} has length {val_age}.",
                i = paste("Component {r_neq_age_off} of element {i_neq_age_off}",
                          "of {.var offset} has length {val_off}.")),
              call = user_frame())
  }
  ## each component has length nrow(matrix)
  nrow_matrix <- vapply(data[["matrix"]], nrow, 1L)
  is_len_nrow <- mapply(function(len, n_row) all(len == n_row),
                        len_comp,
                        nrow_matrix)
  i_neq_nrow <- match(FALSE, is_len_nrow, nomatch = 0L)
  if (i_neq_nrow > 0L) {
    r_neq_nrow <- match(TRUE, len_comp[[i_neq_nrow]] != nrow_matrix[[i_neq_nrow]], nomatch = 0L)
    val_nrow <- nrow_matrix[[i_neq_nrow]]
    val_off <- len_comp[[i_neq_nrow]][[r_neq_nrow]]
    abort_msg(c("{.var matrix} and {.var offset} not consistent.",
                i = "Element {i_neq_nrow} of {.var matrix} has {val_nrow} rows.",
                i = paste("Component {r_neq_nrow} of element {i_neq_nrow}",
                          "of {.var offset} has length {val_off}.")),
              call = user_frame())
  }
  ## elements of 'matrix' have rownames
  rn_matrix <- lapply(data[["matrix"]], rownames)
  is_rn_null <- vapply(rn_matrix, is.null, TRUE)
  i_rn_null <- match(TRUE, is_rn_null, nomatch = 0L)
  if (i_rn_null > 0L)
    abort_msg("Element {i_rn_null} of {.var matrix} does not have rownames.",
              call = user_frame())
  ## components of 'offset' have names
  nm_comp <- lapply(data[["offset"]], function(offset) lapply(offset, names))
  is_nm_null <- vapply(nm_comp,
                       function(nms) any(vapply(nms, is.null, TRUE)),
                       TRUE)
  i_nm_null <- match(TRUE, is_nm_null, nomatch = 0L)
  if (i_nm_null > 0L) {
    r_nm_null <- match(TRUE, vapply(nm_comp[[i_nm_null]], is.null, TRUE), nomatch = 0L)
    abort_msg(paste("Component {r_nm_null} of element {i_nm_null}",
                    "of {.var offset} does not have names."),
              call = user_frame())
  }
  ## names of each component match rownames of 'matrix'
  is_same_nm <- mapply(function(nms, rn) all(vapply(nms, identical, TRUE, y = rn)),
                       nm_comp,
                       rn_matrix)
  i_diff_nm <- match(FALSE, is_same_nm, nomatch = 0L)
  if (i_diff_nm > 0L) {
    r_diff_nm <- match(FALSE,
                       vapply(nm_comp[[i_diff_nm]], identical, TRUE, y = rn_matrix[[i_diff_nm]]),
                       nomatch = 0L)
    val_rn <- rn_matrix[[i_diff_nm]]
    val_nm <- nm_comp[[i_diff_nm]][[r_diff_nm]]
    abort_msg(c("{.var matrix} and {.var offset} not consistent.",
                i = "Element {i_diff_nm} of {.var matrix} has rownames {.val {val_rn}}.",
                i = paste("Component {r_diff_nm} of element {i_diff_nm}",
                          "of {.var offset} has names {.val {val_nm}}.")),
              call = user_frame())
  }
  ## no duplicates
  is_dup <- duplicated(data[c("version", "type", "labels_age", "labels_sexgender")])
  i_dup <- match(TRUE, is_dup, nomatch = 0L)
  if (i_dup > 0L)
    abort_msg(paste("Row {.val {i_dup}} of {.arg data} duplicates values for {.arg version},",
                    "{.arg type}, {.arg labels_age}, and {.arg labels_sexgender}",
                    "from earlier row."),
              call = user_frame())
  ## create object
  data <- tibble::as_tibble(data)
  data <- data[c("version", "type", "labels_age", "labels_sexgender", "matrix", "offset")]
  ans <- list(data = data)
  class(ans) <- "bage_ssvd"
  ans
}
