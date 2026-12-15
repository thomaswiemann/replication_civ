# ==============================================================================
# MK Simulation: Aggregate Replications
#
# Usage:  Rscript --vanilla sim_MK/aggregate.R
# Input:  results/sim_MK/temp/*/replications.csv
# Output: results/sim_MK/summary.csv
# ==============================================================================

library(dplyr)

results_dir <- "results/sim_MK"
files <- sort(list.files(file.path(results_dir, "temp"),
                         pattern = "^replications\\.csv$",
                         recursive = TRUE, full.names = TRUE))
if (length(files) == 0) stop("No replication files found in results/sim_MK/temp")

# Pool =========================================================================

draws <- bind_rows(lapply(files, read.csv))
cells <- c("hetero", "nobs", "tau_pop", "K0")
counts <- count(draws, across(all_of(cells)), estimator)
stopifnot(!anyDuplicated(draws[c(cells, "rep", "estimator")]),
          length(unique(counts$n)) == 1)
cat(sprintf("%d cells, %d draws each\n", nrow(distinct(draws[cells])), counts$n[1]))

# Summarize and save ===========================================================

summary <- draws %>%
  mutate(error = coef - (sample_tau - tau_pop), t = abs(error) / se) %>%
  group_by(hetero, nobs, tau_pop, K0, estimator) %>%
  summarize(n_draws = n(),
            is_na = mean(is.na(coef)),
            coef = mean(coef, na.rm = TRUE),
            sd = sd(error, na.rm = TRUE),
            bias = mean(error, na.rm = TRUE),
            mae = median(abs(error), na.rm = TRUE),
            se = mean(se, na.rm = TRUE),
            q10 = unname(quantile(error, .10, na.rm = TRUE)),
            q90 = unname(quantile(error, .90, na.rm = TRUE)),
            q90_10 = q90 - q10,
            cov95 = mean(t <= qnorm(.975), na.rm = TRUE),
            reject95 = 1 - cov95,
            sample_tau = mean(sample_tau, na.rm = TRUE),
            .groups = "drop")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(summary, file.path(results_dir, "summary.csv"), row.names = FALSE)
cat("wrote", file.path(results_dir, "summary.csv"), "\n")
