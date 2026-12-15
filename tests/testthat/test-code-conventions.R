
## '$' in package code ---------------------------------------------------------

test_that("no '$' is used in R/ or tests/", {
  skip_on_cran()
  dir_pkg <- testthat::test_path("..", "..")
  dir_r <- file.path(dir_pkg, "R")
  skip_if_not(dir.exists(dir_r), "package source not available")
  files <- c(list.files(dir_r, pattern = "\\.[Rr]$", full.names = TRUE),
             list.files(file.path(dir_pkg, "tests"), pattern = "\\.[Rr]$",
                        recursive = TRUE, full.names = TRUE))
  ## standalone files are copied verbatim from bdtools, so are exempt
  files <- files[!grepl("_problems|import-standalone-", files)]
  uses_dollar <- vapply(files,
                        function(file) {
                          exprs <- parse(file, keep.source = TRUE, encoding = "UTF-8")
                          pd <- utils::getParseData(exprs)
                          any(pd[["token"]] == "'$'")
                        },
                        TRUE)
  expect_identical(basename(files[uses_dollar]), character())
})
