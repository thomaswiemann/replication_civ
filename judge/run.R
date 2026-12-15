# ==============================================================================
# Miami-Dade Judges Application: Estimation Across Case-Count Bands
#
# Usage:  Rscript --vanilla judge/run.R <data_dir> <results_dir>
# Input:  <data_dir>/clean_Miami_data.dta
# Output: <results_dir>/summary.csv
#         <results_dir>/leniency.csv
#         <results_dir>/ncases.csv
#         <results_dir>/ncases_FE.csv
# ==============================================================================

# Command-line arguments =======================================================

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2) stop("expected: data_dir results_dir")
data_dir <- args[1]
results_dir <- args[2]

# Dependencies =================================================================

library(readstata13)
library(kcmeans)
library(Matrix)
library(dplyr)

source("_functions/estimators.R")

BANDS <- list(c(30, 400), c(30, 500), c(30, 600),
              c(30, 700), c(30, 10000), c(200, 10000))

# Data =========================================================================

miami_path <- file.path(data_dir, "clean_Miami_data.dta")
if (!file.exists(miami_path)) stop("Missing ", miami_path)

dat_all <- read.dta13(miami_path)
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

# Case counts per judge and per court-month (Fig 2, Fig H.1) ===================

write.csv(unique(dat_all[c("judgeid", "n_cases")]),
          file.path(results_dir, "ncases.csv"), row.names = FALSE)
month_x_year <- interaction(dat_all$bailmonth, dat_all$bailyear, drop = TRUE)
write.csv(data.frame(n_obs = as.integer(table(month_x_year))),
          file.path(results_dir, "ncases_FE.csv"), row.names = FALSE)
cat("wrote", file.path(results_dir, "ncases.csv"), "\n")
cat("wrote", file.path(results_dir, "ncases_FE.csv"), "\n")

# Estimation across (lb, ub) bands =============================================

rows <- vector("list", length(BANDS))
for (i in seq_along(BANDS)) {
  lb <- BANDS[[i]][1]
  ub <- BANDS[[i]][2]

  dat <- dat_all[dat_all$n_cases >= lb & dat_all$n_cases <= ub, ]
  nobs <- nrow(dat)
  cat(sprintf("lb=%d ub=%d  n=%d\n", lb, ub, nobs))

  y <- dat$any_guilty
  D <- dat$bail_met
  is_jfe <- grepl("jfe_", colnames(dat))
  is_fe <- grepl("fe_", colnames(dat)) & !is_jfe
  jfe_mat <- Matrix(as.matrix(dat[, is_jfe]), sparse = TRUE)
  jfe_factor <- dat$judgeid
  fe_mat <- cbind(1, Matrix(as.matrix(dat[, is_fe]), sparse = TRUE))

  estimates <- estimate_all(y, D, jfe_factor, fe_mat, civ_K = c(2, 5, 20))
  rows[[i]] <- cbind(lb = lb, ub = ub, nobs = nobs, estimates)

  # Judge leniency and K = 2 types (Fig 3: lb = 30, ub = 500)
  if (lb == 30 && ub == 500) {
    km_K2 <- kcmeans(D, as.matrix(cbind(jfe_factor, fe_mat)), K = 2)
    ols_D_fe <- ols(D, fe_mat)
    D_r_hat <- as.numeric(predict(ols(D - predict(ols_D_fe), jfe_mat)))
    cluster_centers <- unique(km_K2$cluster_map[, 5]) - km_K2$mean_y
    cutoff <- (
      min(km_K2$cluster_map[km_K2$cluster_map[, 4] == 2, 2] - km_K2$mean_y) +
      max(km_K2$cluster_map[km_K2$cluster_map[, 4] == 1, 2] - km_K2$mean_y)
    ) / 2
    leniency <- data.frame(leniency = D_r_hat,
                           cluster_center1 = cluster_centers[1],
                           cluster_center2 = cluster_centers[2],
                           cutoff = cutoff)
    write.csv(leniency, file.path(results_dir, "leniency.csv"), row.names = FALSE)
    cat("wrote", file.path(results_dir, "leniency.csv"), "\n")
  }#IF
}#FOR

summary <- bind_rows(rows)
stopifnot(!anyDuplicated(summary[c("lb", "ub", "estimator")]))
write.csv(summary, file.path(results_dir, "summary.csv"), row.names = FALSE)
cat("wrote", file.path(results_dir, "summary.csv"), "\n")
