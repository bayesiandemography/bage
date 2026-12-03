# Extracted from test-sim.R:950

# test -------------------------------------------------------------------------
sd <- c(0.3, 2)
matrix_along_by <- matrix(0:9, nc = 2)
set.seed(0)
ans_obtained <- draw_vals_rw(sd = sd,
                               sd_init = 0.5,
                               matrix_along_by = matrix_along_by,
                               levels_effect = letters[1:10],
                               df = Inf)
set.seed(0)
ans_expected <- matrix(NA_real_, nrow = 5, ncol = 4)
ans_expected[1, ] <- stats::rnorm(n = 4, sd = 0.5)
for (i in 2:5)
    ans_expected[i, ] <- stats::rnorm(n = 4, mean = ans_expected[i - 1, ],
                                      sd = rep(sd, each = 2))
ans_expected <- matrix(ans_expected, nrow = 10,
                         dimnames = list(letters[1:10], NULL))
expect_identical(ans_obtained, ans_expected)
