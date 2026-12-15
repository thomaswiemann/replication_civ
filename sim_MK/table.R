# ==============================================================================
# MK Simulation: Generate LaTeX Tables
#
# Usage:  Rscript --vanilla sim_MK/table.R
# Input:  results/sim_MK/summary.csv
# Output: output/_tables/simulations/sim_resK{2,4,20}{,_constant}.tex
# ==============================================================================

source("sim_MK/dgp.R")
source("_functions/latex.R")

summary <- read.csv("results/sim_MK/summary.csv", stringsAsFactors = FALSE)
summary <- summary[summary$tau_pop == 0, ]
K_IV <- MK_K * MK_L

# Table specification ==========================================================

EST_MAP <- c(
  oracle = "Oracle",
  civ2 = "CIV (K=2)",
  civ4 = "CIV (K=4)",
  cvlasso = "Lasso-IV (cv)",
  rlasso = "Lasso-IV (plug-in)",
  cvridge = "Ridge-IV (cv)",
  xgboost = "xgboost-IV",
  ranger = "ranger-IV",
  tsls = "TSLS",
  jive = "JIVE",
  ijive = "IJIVE",
  ujive = "UJIVE",
  liml = "LIML"
)

STATS <- c("bias", "mae", "reject95", "q90_10")
NOBS_PAIRS <- list(c(800, 1000), c(4000, 6000))

STAT_HEADER <- paste0(
  cmidrule(2, 5), cmidrule(7, 10),
  "      & Bias & MAE & rp(0.05) & iqr(10,90)",
  " &       & Bias & MAE & rp(0.05) & iqr(10,90) \\\\ \\midrule"
)

panel <- function(hetero, nobs, K0) {
  df <- summary[summary$hetero == hetero & summary$nobs == nobs & summary$K0 == K0, ]
  if (nrow(df) == 0) stop(sprintf("missing cell: hetero=%d nobs=%d K0=%d", hetero, nobs, K0))
  rownames(df) <- df$estimator
  df
}#PANEL

make_table <- function(K0, hetero) {
  lines <- c(
    "\\begin{tabular}{lccccccccc}",
    "\\toprule",
    "\\midrule"
  )

  for (i in seq_along(NOBS_PAIRS)) {
    pair <- NOBS_PAIRS[[i]]
    epnz1 <- pair[1] / K_IV
    epnz2 <- pair[2] / K_IV
    dl <- panel(hetero, pair[1], K0)
    dr <- panel(hetero, pair[2], K0)

    lines <- c(lines,
      tex_row(
        sprintf("$K_0=%d$", K0),
        mc(sprintf("$\\Ep N_z=%d$", epnz1), 4), "",
        mc(sprintf("$\\Ep N_z=%d$", epnz2), 4),
        indent = ""
      ),
      STAT_HEADER
    )

    for (key in names(EST_MAP)) {
      if (!(key %in% rownames(dl))) next
      lines <- c(lines,
        tex_row(
          EST_MAP[key],
          fmt_fixed(dl[key, STATS]),
          "",
          fmt_fixed(dr[key, STATS]),
          indent = ""
        )
      )
    }#FOR

    if (i < length(NOBS_PAIRS)) {
      lines <- c(lines, tex_row(rep("", 10)))
    }#IF
  }#FOR

  c(lines, "\\midrule \\bottomrule", "\\end{tabular}")
}#MAKE_TABLE

# Write tables =================================================================

out_dir <- "output/_tables/simulations"
for (K0 in c(2, 4, 20)) {
  for (hetero in c(1, 0)) {
    stem <- sprintf("sim_resK%d%s", K0, if (hetero == 0) "_constant" else "")
    write_tex(make_table(K0, hetero), file.path(out_dir, paste0(stem, ".tex")))
  }#FOR
}#FOR
