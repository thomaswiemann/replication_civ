# ==============================================================================
# Three-Point Uniqueness Simulation: Generate Figure G.1
#
# Usage:  Rscript --vanilla sim_approx/plot.R
# Input:  results/sim_approx/summary.csv
# Output: output/_images/simApprox/simApprox_hetero{0,1}_nobs{1200,7200}.pdf
#         output/_images/simApprox/simApprox-legend.pdf
# ==============================================================================

source("_functions/plots.R")

summary <- read.csv("results/sim_approx/summary.csv", stringsAsFactors = FALSE)
out_dir <- "output/_images/simApprox"
HETERO <- sort(unique(summary$hetero))
NOBS <- sort(unique(summary$nobs))

# Series specification =========================================================

MAIN_MAP <- c(
  civ2 = "CIV (K=2)",
  civ3 = "CIV (K=3)",
  civ4 = "CIV (K=4)",
  oracle = "Oracle",
  tsls = "TSLS",
  jive = "JIVE"
)
MAIN_LINETYPES <- c(2, 2, 2, 1, 3, 2)
RP_LIMITS <- list(`25` = c(0, 0.25), `150` = c(0, 0.13))

plot_main <- function(df) {
  ylim <- RP_LIMITS[[as.character(df$nobs[1] / 48)]]
  plt <- plot_lines(df, "delta2", "reject95", MAIN_MAP, expression(delta[2]),
                    "Rejection Rate", linetypes = MAIN_LINETYPES,
                    shapes = seq_along(MAIN_MAP),
                    colors = PAPER_COLORS[seq_along(MAIN_MAP)], point_size = 4) +
    geom_vline(xintercept = 0, linetype = "dotted") +
    geom_hline(yintercept = 0.05, linetype = "dashed") +
    scale_x_continuous(expand = expansion(mult = c(0.04, 0.04)))
  if (!is.null(ylim)) plt <- plt + coord_cartesian(ylim = ylim)
  plt
}#PLOT_MAIN

# Panels and legend ============================================================

for (hetero in HETERO) {
  for (nobs in NOBS) {
    df <- summary[summary$hetero == hetero & summary$nobs == nobs, ]
    stem <- sprintf("simApprox_hetero%d_nobs%d.pdf", hetero, nobs)
    save_pdf(plot_main(df), file.path(out_dir, stem))
  }#FOR
}#FOR

df <- summary[summary$hetero == HETERO[1] & summary$nobs == NOBS[1], ]
save_legend(plot_legend(plot_main(df), ncol = 1, size = 20, title = "Estimator"),
            file.path(out_dir, "simApprox-legend.pdf"))
