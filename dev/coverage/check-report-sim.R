## Step 1 of spec/coverage-diagnosis.md: does report_sim() attach
## results to the right rows? Compare the row order of the merge
## inside perform_comp() (fitted components) with the labels built by
## make_report_comp() (unfitted components).
## Run from package root: Rscript dev/coverage/check-report-sim.R

devtools::load_all(quiet = TRUE)
set.seed(0)
data <- data.frame(time = 1:30, popn = 20, deaths = NA)
mod <- mod_pois(deaths ~ time, data = data, exposure = popn) |>
  set_prior(`(Intercept)` ~ Known(0)) |>
  set_prior(time ~ RW(s = 0.1))
mod_sim <- mod
mod_sim[["n_draw"]] <- 5L
comp_sim <- components(mod_sim, quiet = TRUE)
aug_sim <- augment(mod_sim, quiet = TRUE)
mod_est <- mod
mod_est[["outcome"]] <- as.matrix(aug_sim[["deaths"]])[, 1]
mod_est <- suppressMessages(fit(set_seeds(mod_est)))
comp_fitted <- components(mod_est, quiet = TRUE)
comp_unfitted <- components(mod, quiet = TRUE)
key <- function(d) paste(d[["term"]], d[["component"]], d[["level"]], sep = "|")
cat("rows: fitted", nrow(comp_fitted), " unfitted", nrow(comp_unfitted),
    " sim", nrow(comp_sim), "\n")
cat("fitted and unfitted components have identical row order:",
    identical(key(comp_fitted), key(comp_unfitted)), "\n")
## the two merges, as in perform_comp() and make_report_comp()
m_perform <- merge(comp_fitted, comp_sim, by = c("term", "component", "level"), sort = FALSE)
m_report <- merge(comp_unfitted[c("term", "component", "level")],
                  comp_sim[c("term", "component", "level")], sort = FALSE)
cat("merge orders identical:", identical(key(m_perform), key(m_report)), "\n")
cat("\nfirst rows, fitted components:\n"); print(head(key(comp_fitted), 4))
cat("first rows, unfitted components:\n"); print(head(key(comp_unfitted), 4))
cat("\nrows labelled differently (perform_comp order vs labels):\n")
d <- which(key(m_perform) != key(m_report))
print(data.frame(row = d, results_for = key(m_perform)[d], labelled_as = key(m_report)[d])[seq_len(min(10, length(d))), ])
cat("number of rows labelled wrongly:", length(d), "of", nrow(m_report), "\n")
