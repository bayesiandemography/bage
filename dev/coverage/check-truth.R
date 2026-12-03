## Step 1a of spec/coverage-diagnosis.md: do components() and augment()
## on an unfitted model use the same draws? With the intercept known
## to be 0, log(.expected) should equal the time effect, draw by draw.
## Run from package root: Rscript dev/coverage/check-truth.R

devtools::load_all(quiet = TRUE)
set.seed(0)
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1))
mod[["n_draw"]] <- 10L                      ## as report_sim() does
comp <- components(mod, quiet = TRUE)
aug <- augment(mod, quiet = TRUE)
effect <- as.matrix(comp[comp[["term"]] == "time" & comp[["component"]] == "effect", ][[".fitted"]])
log_expected <- log(as.matrix(aug[[".expected"]]))
cat("max abs difference, log(.expected) - time effect:",
    max(abs(log_expected - effect)), "\n")
cat("correlation, first draw:", cor(log_expected[, 1], effect[, 1]), "\n")
## same draw in other columns?
cat("best-matching column of time effect for each column of log(.expected):\n")
print(apply(log_expected, 2, function(x) which.min(colSums(abs(effect - x)))))
