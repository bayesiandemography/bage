## A simulated data set on which fit() fails with the default optimizer
## (spec/optimizer-fallback.md). Run from the package root.
##
## The model is the X1b scenario: Poisson, deaths ~ age * sex + time,
## five-year ages 0-60, 24 periods, with
##   (Intercept) ~ NFix(sd = 0.01), age ~ RW(s = 0.1, sd = 0.2, df = 4),
##   age:sex ~ RW(s = 0.05, sd = 0.1, con = "by"), sex ~ NFix(sd = 0.1),
##   time ~ RW(s = 0.05, sd = 0.1, df = 3), set_disp(mean = 0.02).
## The outcome is the data simulated in simulation 92 of
## report_sim(n_sim = 100, n_core = 2) on 2026-12-14.

devtools::load_all(quiet = TRUE)
mod <- readRDS("dev/optimizer-fallback/fail-x1b-92.rds")

for (optimizer in c("multi", "nlminb", "BFGS", "CG")) {
  res <- tryCatch({
    fitted <- fit(mod, optimizer = optimizer, quiet = TRUE)
    comp <- computations(fitted)
    paste("ok, iterations:", comp$iter)
  }, error = function(e) paste("error:", conditionMessage(e)))
  cat(optimizer, "->", res, "\n")
}
