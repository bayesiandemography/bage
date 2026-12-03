## Step 1 of spec/coverage-diagnosis.md: does report_sim() give the
## same coverage in one call (n_sim = 100) as in 100 calls with
## n_sim = 1 (as in the first version of dev/rw-robust/validate.R,
## part 2)? It does not: the 100 calls all simulate the same dataset,
## because report_sim() uses seeds stored in the model object, and
## set.seed() does not change them. Kept as a demonstration.
## Run from package root: Rscript dev/coverage/check-nsim1.R

devtools::load_all(quiet = TRUE)
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1))
n_sim <- 100L
set.seed(0)
one_call <- suppressMessages(report_sim(mod, n_sim = n_sim))[["components"]]
cat("One call, n_sim = 100:\n")
print(one_call)
loop <- lapply(seq_len(n_sim), function(seed) {
  set.seed(seed)
  suppressMessages(report_sim(mod, n_sim = 1))[["components"]]
})
loop <- do.call(rbind, loop)
cat("\n100 calls, n_sim = 1 (means):\n")
print(stats::aggregate(loop[c(".cover_50", ".cover_95")],
                       loop[c("term", "component")], mean))
