# Extracted from test-sim.R:1673

# test -------------------------------------------------------------------------
set.seed(0)
testthat::skip_on_cran()
data <- expand.grid(age = 0:4, sex = c("F", "M"))
data$popn <- rpois(n = nrow(data), lambda = 100)
data$deaths <- rpois(n = nrow(data), lambda = 10)
formula <- deaths ~ age + sex
mod <- mod_pois(formula = formula,
                  data = data,
                  exposure = popn)
ans_obtained <- report_sim(mod,
                             n_sim = 2,
                             n_core = 2)
