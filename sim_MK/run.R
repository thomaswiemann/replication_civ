# ==============================================================================
# MK Simulation: Run One Batch
#
# Usage:  Rscript --vanilla sim_MK/run.R <hetero> <nsim> <nobs> <tau_pop> <K0> <seed> <batch_dir>
# Output: <batch_dir>/replications.csv
# ==============================================================================

# Command-line arguments =======================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 7) stop("expected: hetero nsim nobs tau_pop K0 seed batch_dir")
cell <- list(hetero = as.integer(args[1]), nobs = as.integer(args[3]),
             tau_pop = as.numeric(args[4]), K0 = as.integer(args[5]))
nsim <- as.integer(args[2])
seed <- as.integer(args[6])
batch_dir <- args[7]

# Dependencies =================================================================

library(Matrix)

source("sim_MK/dgp.R")
source("_functions/estimators.R")

# Replications =================================================================

rows <- vector("list", nsim)
for (s in seq_len(nsim)) {
  set.seed(seed + s - 1L)
  d <- draw_mk(cell)
  out <- estimate_all(d$y, d$D, d$Z, d$X, civ_K = c(2, 4),
                      oracle = d$oracle, ml_iv = TRUE)
  out$sample_tau <- d$sample_tau
  out$tau_pop <- d$tau_pop
  rows[[s]] <- data.frame(cell, rep = seed + s - 1L, out)
  if (s %% 25 == 0 || s == nsim) cat(sprintf("%s: %d/%d\n", batch_dir, s, nsim))
}#FOR

replications <- dplyr::bind_rows(rows)
if (!any(is.finite(replications$coef[replications$estimator %in% c("civ2", "civ4")]))) {
  stop("all fixed-K CIV fits failed")
}#IF

# Save =========================================================================

dir.create(batch_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(replications, file.path(batch_dir, "replications.csv"), row.names = FALSE)
cat("wrote", file.path(batch_dir, "replications.csv"), "\n")
