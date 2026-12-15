# ==============================================================================
# Three-Point Uniqueness Simulation: Run One Batch
#
# Usage:  Rscript --vanilla sim_approx/run.R <design_idx> <hetero> <nsim> <nobs> <seed> <batch_dir>
# Output: <batch_dir>/replications.csv
# ==============================================================================

# Command-line arguments =======================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 6) stop("expected: design_idx hetero nsim nobs seed batch_dir")
design_idx <- as.integer(args[1])
hetero <- as.integer(args[2])
nsim <- as.integer(args[3])
nobs <- as.integer(args[4])
seed <- as.integer(args[5])
batch_dir <- args[6]

# Dependencies =================================================================

library(Matrix)

source("sim_approx/dgp.R")
source("_functions/estimators.R")

# Design =======================================================================

design <- approx_design(design_idx)
cell <- list(design = design, hetero = hetero, nobs = nobs)
keys <- list(design_idx = design_idx, delta2 = design$delta2,
             hetero = hetero, nobs = nobs)

# Replications =================================================================

rows <- vector("list", nsim)
for (s in seq_len(nsim)) {
  set.seed(seed + s - 1L)
  d <- draw_approx(cell)
  out <- estimate_all(d$y, d$D, d$Z, d$X, civ_K = 2:4,
                      oracle = d$oracle, ml_iv = FALSE)
  out$sample_tau <- d$sample_tau
  out$tau_pop <- d$tau_pop
  rows[[s]] <- data.frame(keys, rep = seed + s - 1L, out)
  if (s %% 25 == 0 || s == nsim) cat(sprintf("%s: %d/%d\n", batch_dir, s, nsim))
}#FOR

replications <- dplyr::bind_rows(rows)
if (!any(is.finite(replications$coef[replications$estimator %in% paste0("civ", 2:4)]))) {
  stop("all fixed-K CIV fits failed")
}#IF

# Save =========================================================================

dir.create(batch_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(replications, file.path(batch_dir, "replications.csv"), row.names = FALSE)
cat("wrote", file.path(batch_dir, "replications.csv"), "\n")
