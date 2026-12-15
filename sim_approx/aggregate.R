# ==============================================================================
# Three-Point Uniqueness Simulation: Aggregate Replications
#
# Usage:  Rscript --vanilla sim_approx/aggregate.R
# Input:  results/sim_approx/temp/*/replications.csv
# Output: results/sim_approx/summary.csv
# ==============================================================================

library(dplyr)

results_dir <- "results/sim_approx"
files <- sort(list.files(file.path(results_dir, "temp"),
                         pattern = "^replications\\.csv$",
                         recursive = TRUE, full.names = TRUE))
if (length(files) == 0) stop("No replication files found in results/sim_approx/temp")

# Pool =========================================================================

draws <- bind_rows(lapply(files, read.csv))
cells <- c("design_idx", "hetero", "nobs")
counts <- count(draws, across(all_of(cells)), estimator)
stopifnot(!anyDuplicated(draws[c(cells, "rep", "estimator")]),
          length(unique(counts$n)) == 1)
cat(sprintf("%d cells, %d draws each\n", nrow(distinct(draws[cells])), counts$n[1]))

# Summarize and save ===========================================================

summary <- draws %>%
  mutate(error = coef - (sample_tau - tau_pop), t = abs(error) / se) %>%
  group_by(design_idx, delta2, hetero, nobs, estimator) %>%
  summarize(n_draws = n(),
            reject95 = 1 - mean(t <= qnorm(.975), na.rm = TRUE),
            .groups = "drop")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(summary, file.path(results_dir, "summary.csv"), row.names = FALSE)
cat("wrote", file.path(results_dir, "summary.csv"), "\n")
