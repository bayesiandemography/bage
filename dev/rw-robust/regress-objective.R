## Regression check for spec/rw-robust.md: TMB objective at random
## parameter values, for priors whose C++ shares random-walk code.
## Usage (from package root): run on the committed code and on the
## working tree, saving to different files, then compare, e.g.
##   git stash; Rscript dev/rw-robust/regress-objective.R old.rds
##   git stash pop; Rscript dev/rw-robust/regress-objective.R new.rds
## Values with df = NULL should be identical before and after.

args <- commandArgs(trailingOnly = TRUE)
devtools::load_all(quiet = TRUE)
make_obj_no_data <- function(mod) {
  TMB::MakeADFun(data = make_fit_data(mod, aggregate = FALSE),
                 parameters = make_fit_parameters(mod),
                 map = make_fit_map(mod), DLL = "bage",
                 random = NULL, silent = TRUE)
}
data <- expand.grid(age = 0:4, time = 1:12)
data$popn <- 100; data$deaths <- NA_real_
priors <- list(
  RW_Seas(n_seas = 3, s_seas = 0), RW_Seas(n_seas = 3, s_seas = 0.5),
  RW_Seas(n_seas = 3, s_seas = 0, sd = 0), RW_Seas(n_seas = 3, s_seas = 0.5, sd = 0),
  RW2_Seas(n_seas = 3, s_seas = 0), RW2_Seas(n_seas = 3, s_seas = 0.5),
  RW2_Seas(n_seas = 3, s_seas = 0, sd = 0), RW2_Seas(n_seas = 3, s_seas = 0.5, sd = 0),
  RW2_AR(), RW2_AR(sd = 0), RW2_AR1(), RW2_AR1(sd = 0),
  Sp(n_comp = 6), RW(), RW(sd = 0), RW2(), RW2(sd = 0), RW2_Infant(),
  DRW(), DRW2())
vals <- sapply(priors, function(pr) {
  term <- if (inherits(pr, c("bage_prior_spline", "bage_prior_rw2infant"))) "age" else "time"
  mod <- mod_pois(deaths ~ age + time, data = data, exposure = popn)
  mod <- if (term == "age") set_prior(mod, age ~ pr) else set_prior(mod, time ~ pr)
  f <- make_obj_no_data(mod)
  set.seed(1)
  out <- replicate(3, { p <- f$par; p[] <- rnorm(length(p), sd = 0.5); f$fn(p) })
  sum(out)
})
names(vals) <- sapply(priors, str_call_prior)
saveRDS(vals, args[[1]])
