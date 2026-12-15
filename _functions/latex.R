# Helpers for building LaTeX tabular fragments.

# Number formatting ============================================================

# Fixed-decimal string (retains trailing zeros).
fmt_fixed <- function(x, digits = 3) {
  formatC(round(as.numeric(x), digits), format = "f", digits = digits)
}#FMT_FIXED

# Trimmed-decimal string (drops trailing zeros).
fmt_trim <- function(x, digits = 3) {
  as.character(round(as.numeric(x), digits))
}#FMT_TRIM

# Comma-formatted integer.
fmt_int <- function(x) formatC(as.integer(x), format = "d", big.mark = ",")

# LaTeX primitives =============================================================

mc <- function(text, n = 1, align = "c") {
  sprintf("\\multicolumn{%d}{%s}{%s}", n, align, text)
}#MC

tex_row <- function(..., indent = "      ") {
  cells <- unlist(list(...))
  paste0(indent, paste(cells, collapse = " & "), " \\\\")
}#TEX_ROW

cmidrule <- function(from, to) sprintf("\\cmidrule{%d-%d}", from, to)

# File output ==================================================================

write_tex <- function(lines, path) {
  if (!dir.exists(dirname(path))) dir.create(dirname(path), recursive = TRUE)
  writeLines(c(lines, "", ""), path)
  cat("wrote", path, "\n")
}#WRITE_TEX
