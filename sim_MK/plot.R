# ==============================================================================
# MK Simulation: Generate Power-Curve Figures
#
# Usage:  Rscript --vanilla sim_MK/plot.R <K0>
# Input:  results/sim_MK/summary.csv
# Output: output/_images/simMK_wjive/simMK_hetero{0,1}_nobs{800,1000}_K2{,app}.pdf
#         output/_images/simMK_wjive/new_simMK_wjive{,_app}-cropped.pdf
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)
K0 <- as.integer(args[1])

source("_functions/plots.R")

summary <- read.csv("results/sim_MK/summary.csv", stringsAsFactors = FALSE)
summary <- summary[summary$K0 == K0, ]
out_dir <- "output/_images/simMK_wjive"

# Series specifications ========================================================

# Main figure (Fig 1)
MAIN_MAP <- c(
  civ2 = "CIV",
  oracle = "Oracle",
  tsls = "TSLS",
  jive = "JIVE",
  liml_cse = "LIML",
  cvlasso = "Lasso-IV (cv)"
)
MAIN_LINETYPES <- c(2, 1, 3, 2, 2, 3)

# Appendix figure (Fig F.1)
APP_MAP <- c(
  civ2 = "CIV (K=2)",
  civ4 = "CIV (K=4)",
  ijive = "IJIVE",
  ujive = "UJIVE",
  rlasso = "Lasso-IV (plug-in)",
  cvridge = "Ridge-IV (cv)",
  xgboost = "xgboost-IV",
  ranger = "ranger-IV"
)
APP_LINETYPES <- c(2, 2, 3, 4, 5, 6, 7, 8)

plot_power <- function(df, label_map, linetypes, point_size) {
  plot_lines(df, "tau_pop", "reject95", label_map, expression(tau[0]),
             "Rejection Rate", linetypes = linetypes,
             shapes = seq_along(label_map),
             colors = PAPER_COLORS[seq_along(label_map)],
             point_size = point_size) +
    geom_hline(yintercept = 0.05, linetype = "dashed")
}#PLOT_POWER
plot_main <- function(df) plot_power(df, MAIN_MAP, MAIN_LINETYPES, point_size = 4)
plot_app <- function(df) plot_power(df, APP_MAP, APP_LINETYPES, point_size = 3)

# Panels and legends ===========================================================

for (hetero in c(0, 1)) {
  for (nobs in c(800, 1000)) {
    df <- summary[summary$hetero == hetero & summary$nobs == nobs, ]
    if (nrow(df) == 0) next
    stem <- sprintf("simMK_hetero%d_nobs%d_K%d", hetero, nobs, K0)
    save_pdf(plot_main(df), file.path(out_dir, paste0(stem, ".pdf")))
    save_pdf(plot_app(df), file.path(out_dir, paste0(stem, "app.pdf")))
  }#FOR
}#FOR

df <- summary[summary$hetero == 1 & summary$nobs == 800, ]
save_legend(plot_legend(plot_main(df), ncol = 1, size = 20, title = "Estimator"),
            file.path(out_dir, "new_simMK_wjive-cropped.pdf"))
save_legend(plot_legend(plot_app(df), ncol = 1, size = 20, title = "Estimator"),
            file.path(out_dir, "new_simMK_wjive_app-cropped.pdf"))
