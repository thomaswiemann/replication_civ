# Shared ggplot2 theme and figure helpers.

library(ggplot2)

# Paper ggplot theme.
theme_paper <- function() {
  theme_classic(base_size = 20) + theme(text = element_text(size = 20, family = "Times"))
}#THEME_PAPER

# Save a ggplot or grob as PDF.
save_pdf <- function(plt, path, w = 8, h = 7) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  pdf(path, w, h)
  if (inherits(plt, "ggplot")) print(plt) else grid::grid.draw(plt)
  dev.off()
  cat("wrote", path, "\n")
}#SAVE_PDF

# Base R ("R4") palette.
PAPER_COLORS <- c(
  "#000000", "#DF536B", "#61D04F", "#2297E6",
  "#28E2E5", "#CD0BBC", "#F5C710", "#9E9E9E"
)

# Line-and-point plot by estimator (legend suppressed).
plot_lines <- function(df, x, y, label_map, xlab, ylab,
                       linetypes = rep(1:6, length.out = length(label_map)),
                       shapes = seq_along(label_map), colors = NULL, point_size = 3) {
  df <- df[df$estimator %in% names(label_map) & is.finite(df[[y]]), ]
  df$estimator <- factor(df$estimator, levels = names(label_map), labels = unname(label_map))
  plt <- ggplot(df, aes(x = .data[[x]], y = .data[[y]]))
  if (is.null(colors)) {
    plt <- plt + geom_line(aes(linetype = estimator), linewidth = 1)
  } else {
    plt <- plt + geom_line(aes(linetype = estimator, color = estimator), linewidth = 1) +
      scale_color_manual(values = colors, drop = FALSE)
  }#IFELSE
  plt +
    geom_point(aes(shape = estimator), size = point_size) +
    scale_linetype_manual(values = linetypes, drop = FALSE) +
    scale_shape_manual(values = shapes, drop = FALSE) +
    xlab(xlab) + ylab(ylab) +
    theme_paper() + theme(legend.position = "none")
}#PLOT_LINES

# Extract legend grob from a ggplot.
plot_legend <- function(plt, ncol = 3, size = 14, title = NULL) {
  plt <- plt +
    labs(linetype = title, shape = title, color = title) +
    theme(legend.position = if (ncol == 1) "right" else "bottom",
          legend.title = if (is.null(title)) element_blank() else element_text(size = size),
          legend.text = element_text(size = size), legend.key.width = unit(1, "cm")) +
    guides(linetype = guide_legend(ncol = ncol), shape = guide_legend(ncol = ncol),
           color = guide_legend(ncol = ncol))
  grobs <- ggplotGrob(plt)
  index <- which(grepl("^guide-box", grobs$layout$name) &
                 !vapply(grobs$grobs, inherits, logical(1), "zeroGrob"))
  if (!length(index)) stop("legend missing")
  grobs$grobs[[index[1]]]
}#PLOT_LEGEND

# Save legend grob cropped to its dimensions.
save_legend <- function(grob, path, margin = 0.1) {
  w <- grid::convertWidth(sum(grob$widths), "in", valueOnly = TRUE) + 2 * margin
  h <- grid::convertHeight(sum(grob$heights), "in", valueOnly = TRUE) + 2 * margin
  save_pdf(grob, path, w, h)
}#SAVE_LEGEND
