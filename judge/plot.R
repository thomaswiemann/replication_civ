# ==============================================================================
# Miami-Dade Judges Application: Generate Histograms
#
# Usage:  Rscript --vanilla judge/plot.R
# Input:  results/judge/{ncases,ncases_FE,leniency}.csv
# Output: output/_images/judge/hist_ncases.pdf
#         output/_images/judge/hist_lb30_ub500.pdf
#         output/_images/judge/hist_ncases_FE.pdf
# ==============================================================================

source("_functions/plots.R")

results_dir <- "results/judge"
out_dir <- "output/_images/judge"

histogram <- function(df, x, xlab, ylab = "") {
  ggplot(df, aes(x = .data[[x]])) +
    geom_histogram(color = "black", fill = "white") +
    xlab(xlab) + ylab(ylab) +
    theme_paper()
}#HISTOGRAM

# Cases per judge and per court-month (Fig 2, Fig H.1) =========================

ncases <- read.csv(file.path(results_dir, "ncases.csv"))
ncases_fe <- read.csv(file.path(results_dir, "ncases_FE.csv"))
save_pdf(histogram(ncases, "n_cases", "Cases per Judge"),
         file.path(out_dir, "hist_ncases.pdf"))
save_pdf(histogram(ncases_fe, "n_obs", "Cases per Court x Month"),
         file.path(out_dir, "hist_ncases_FE.pdf"))

# Judge leniency and K = 2 types (Fig 3) =======================================

leniency <- read.csv(file.path(results_dir, "leniency.csv"))
plt <- histogram(leniency, "leniency", "Estimated Type", "Observation Count") +
  geom_vline(xintercept = leniency$cluster_center1[1], linetype = "dotted", linewidth = 0.75) +
  geom_vline(xintercept = leniency$cluster_center2[1], linetype = "dotted", linewidth = 0.75) +
  geom_vline(xintercept = leniency$cutoff[1], linetype = "dashed", linewidth = 1)
save_pdf(plt, file.path(out_dir, "hist_lb30_ub500.pdf"))
