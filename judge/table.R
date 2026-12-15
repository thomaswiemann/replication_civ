# ==============================================================================
# Miami-Dade Judges Application: Generate Table 2
#
# Usage:  Rscript --vanilla judge/table.R
# Input:  results/judge/summary.csv
# Output: output/_tables/empirical/judge_res.tex
# ==============================================================================

source("_functions/latex.R")

summary <- read.csv("results/judge/summary.csv", stringsAsFactors = FALSE)

# Table specification ==========================================================

BANDS <- list(c(30, 400), c(30, 500), c(30, 600),
              c(30, 700), c(30, 10000), c(200, 10000))
MIN_CASES <- c("30", "30", "30", "30", "30", "200")
MAX_CASES <- c("400", "500", "600", "700", mc("$\\infty$"), mc("$\\infty$"))

EST_MAP <- c(
  ols = "OLS",
  tsls = "TSLS",
  civ2 = "CIV (K=2)",
  civ5 = "CIV (K=5)",
  civ20 = "CIV (K=20)",
  jive = "JIVE",
  ijive = "IJIVE",
  ujive = "UJIVE",
  rlasso = "post-Lasso IV"
)

panel <- function(band) {
  df <- summary[summary$lb == band[1] & summary$ub == band[2], ]
  if (nrow(df) == 0) stop(sprintf("missing band: lb=%d ub=%d", band[1], band[2]))
  rownames(df) <- df$estimator
  df
}#PANEL
panels <- lapply(BANDS, panel)
ncols <- length(panels)

# Build table ==================================================================

lines <- c(
  "\\begin{tabular}{lcccccc}",
  "\\toprule",
  "\\midrule",
  tex_row("", vapply(seq_len(ncols), function(i) mc(sprintf("(%d)", i)), character(1))),
  "\\midrule"
)

for (key in names(EST_MAP)) {
  coef_cells <- vapply(panels, function(p) {
    if (key %in% rownames(p)) mc(fmt_trim(p[key, "coef"])) else ""
  }, character(1))#VAPPLY
  se_cells <- vapply(panels, function(p) {
    if (key %in% rownames(p)) mc(sprintf("(%s)", fmt_trim(p[key, "se"]))) else ""
  }, character(1))#VAPPLY
  lines <- c(lines,
    tex_row(mc(EST_MAP[key], align = "l"), coef_cells),
    tex_row("", se_cells)
  )
}#FOR

nobs_cells <- vapply(panels, function(p) fmt_int(p$nobs[1]), character(1))
lines <- c(lines,
  tex_row(rep("", ncols + 1)),
  tex_row(c("min \\# cases", MIN_CASES), indent = ""),
  tex_row(c("max \\# cases", MAX_CASES), indent = ""),
  tex_row(c("Observations", nobs_cells), indent = ""),
  "\\midrule",
  "\\bottomrule",
  "\\end{tabular}"
)

write_tex(lines, "output/_tables/empirical/judge_res.tex")
