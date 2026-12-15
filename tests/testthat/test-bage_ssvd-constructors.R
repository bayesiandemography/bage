
test_that("'ssvd' creates object of class 'bage_ssvd' with valid inputs", {
    s <- sim_ssvd()
    expect_s3_class(s, "bage_ssvd")
    n_comp <- length(s[["data"]][["offset"]][[1L]])
    expect_identical(lengths(s[["data"]][["offset"]]), rep(n_comp, 3L))
    expect_false(identical(s[["data"]][["offset"]][[1L]][[1L]],
                           s[["data"]][["offset"]][[1L]][[n_comp]]))
    expect_identical(s[["data"]][["offset"]][[1L]][[n_comp]],
                     c("0-4" = 1, "5-9" = 2))
    expect_identical(s[["data"]][["offset"]][[3L]][[n_comp]],
                     c("Female.0-4" = 11,
                       "Female.5-9" = 12,
                       "Male.0-4" = 13,
                       "Male.5-9" = 14))
})

test_that("'ssvd' throws correct error when 'data' is not data frame", {
    expect_error(ssvd(NULL),
                 "`data` is not a data frame.")
})

test_that("'ssvd' throws correct error when names duplicated", {
    data <- sim_ssvd()[["data"]]
    data[["type2"]] <- data[["type"]]
    names(data)[length(names(data))] <- "type"
    expect_error(ssvd(data),
                 "`data` has duplicated name: \"type\".")
})

test_that("'ssvd' throws correct error when name invalid", {
    data <- sim_ssvd()[["data"]]
    names(data)[[1L]] <- "wrong"
    expect_error(ssvd(data),
                 "`data` does not have expected variables.")
})

test_that("'ssvd' throws correct error when version has NA", {
    data <- sim_ssvd()[["data"]]
    data[["version"]][3] <- NA
    expect_error(ssvd(data),
                 "`version` has NA.")
})

test_that("'ssvd' throws correct error when type has NA", {
    data <- sim_ssvd()[["data"]]
    data[["type"]][3] <- NA
    expect_error(ssvd(data),
                 "`type` has NA.")
})

test_that("'ssvd' throws correct error when type has invalid category", {
    data <- sim_ssvd()[["data"]]
    data[["type"]][3] <- "wrong"
    expect_error(ssvd(data),
                 "`type` has invalid category.")
})

test_that("'ssvd' throws correct error when matrix is not list column", {
    data <- sim_ssvd()[["data"]]
    data[["matrix"]] <- 1:3
    expect_error(ssvd(data),
                 "`matrix` is not a list column.")
})

test_that("'ssvd' throws correct error when offset element is NA", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][3] <- list(NA)
    expect_error(ssvd(data),
                 "Element 3 of `offset` has NA.")
})

test_that("'ssvd' throws correct error when offset element is not a list", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][[3]] <- data[["offset"]][[3]][[1]]
    expect_error(ssvd(data),
                 "Element 3 of `offset` is not a list.")
})

test_that("'ssvd' throws correct error when offset has wrong number of components", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][[3]] <- data[["offset"]][[3]][1:2]
    expect_error(ssvd(data),
                 "Element 3 of `offset` does not have one vector per component.")
})

test_that("'ssvd' throws correct error when offset has NA", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][[3]][[1]][1] <- NA
    expect_error(ssvd(data),
                 "Component 1 of element 3 of `offset` has NA.")
})

test_that("'ssvd' throws correct error when 'labels_sexgender' NULL in the wrong place", {
    data <- sim_ssvd()[["data"]]
    data[["labels_sexgender"]][2] <- list(NULL)
    expect_error(ssvd(data),
                 "`type` and `labels_sexgender` are inconsistent.")
})

test_that("'ssvd' throws correct error when 'labels_sexgender' and 'labels_age' inconsistent", {
    data <- sim_ssvd()[["data"]]
    data[["labels_sexgender"]][[2]] <- data[["labels_sexgender"]][[2]][1:2]
    expect_error(ssvd(data),
                 "`labels_age` and `labels_sexgender` are inconsistent.")
})

test_that("'ssvd' throws correct error when 'labels_age' and 'offset' inconsistent", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][[2]][[1]] <- data[["offset"]][[2]][[1]][1:2]
    expect_error(ssvd(data),
                 "`labels_age` and `offset` are inconsistent.")
})

test_that("'ssvd' throws correct error when 'matrix' has non-sparse-matrices", {
    data <- sim_ssvd()[["data"]]
    data[["matrix"]][[2]] <- as.matrix(data[["matrix"]][[2]])
    expect_error(ssvd(data),
                 "Element 2 of `matrix` is not a sparse matrix.")
})

test_that("'ssvd' throws correct error when offset has non-numeric", {
    data <- sim_ssvd()[["data"]]
    data[["offset"]][[3]][[1]] <- "a"
    expect_error(ssvd(data),
                 "Component 1 of element 3 of `offset` is not a numeric vector.")
})

test_that("'ssvd' throws correct error when 'matrix', 'offset' inconsistent", {
    data <- sim_ssvd()[["data"]]
    data[["matrix"]][[3]] <- data[["matrix"]][[3]][-1,]
    expect_error(ssvd(data),
                 "`matrix` and `offset` not consistent")
})

test_that("'ssvd' throws correct error when matrices has unexpected number of columns", {
    data <- sim_ssvd()[["data"]]
    data[["matrix"]][[3]] <- data[["matrix"]][[2]]
    expect_error(ssvd(data),
                 "Elements of `matrix` have incompatible numbers of columns.")
})

test_that("'ssvd' throws correct error when matrix does not have rownames", {
    data <- sim_ssvd()[["data"]]
    rownames(data[["matrix"]][[1]]) <- NULL
    expect_error(ssvd(data),
                 "Element 1 of `matrix` does not have rownames.")
})

test_that("'ssvd' throws correct error when offset does not have names", {
    data <- sim_ssvd()[["data"]]
    names(data[["offset"]][[3]][[1]]) <- NULL
    expect_error(ssvd(data),
                 "Component 1 of element 3 of `offset` does not have names.")
})

test_that("'ssvd' throws correct error when rownames, names different", {
    data <- sim_ssvd()[["data"]]
    names(data[["offset"]][[3]][[1]]) <- c("a", "b", "a", "b")
    expect_error(ssvd(data),
                 "`matrix` and `offset` not consistent.")
})

test_that("'ssvd' throws correct error when duplicates", {
  data <- sim_ssvd()[["data"]]
  data <- rbind(data[1,], data)
  expect_error(ssvd(data),
               paste("Row 2 of `data` duplicates values for `version`,",
                     "`type`, `labels_age`, and `labels_sexgender`",
                     "from earlier row."))
})



















    
