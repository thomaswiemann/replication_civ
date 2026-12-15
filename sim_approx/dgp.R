# Three-point uniqueness simulation DGP (48 instrument cells, K0 = 3).

THREE_POINT_J <- 24L
V_STAR <- 8 / 3 * 5 * 1.153^2 / 36
SIGMA_V2 <- 0.9
ERROR_CHOL <- chol(matrix(c(1, 0.6, 0.6, SIGMA_V2), 2, 2))

# Six designs holding min(c_12, c_23) ~ 0.107 fixed while sweeping delta_2 -> 0
APPROX_DESIGNS <- data.frame(
  n1 = c(5L, 7L, 5L, 7L, 6L, 4L),
  n2 = c(6L, 7L, 7L, 9L, 11L, 16L),
  n3 = c(13L, 10L, 12L, 8L, 7L, 4L),
  r = c(0.81506788940304, 0.868958209406149, 0.726583351506627,
        0.78966628080017, 0.669619426004899, 0.604428788263978)
)

# Normalize three support points to mean 0 and variance V_STAR at category counts.
normalize_support <- function(x, counts) {
  p <- counts / sum(counts)
  x <- sort(x)
  x <- x - sum(p * x)
  x * sqrt(V_STAR / sum(p * x^2))
}#NORMALIZE_SUPPORT

# Construct support alpha, counts, and uniqueness gap delta_2 for design idx (1..6).
approx_design <- function(idx, tolerance = 1e-10) {
  row <- APPROX_DESIGNS[idx, ]
  counts <- c(row$n1, row$n2, row$n3)
  alpha <- normalize_support(c(0, 1, 1 + row$r), counts)
  p <- counts / THREE_POINT_J
  c12 <- p[1] * p[2] / (p[1] + p[2]) * (alpha[2] - alpha[1])^2
  c23 <- p[2] * p[3] / (p[2] + p[3]) * (alpha[3] - alpha[2])^2
  gap <- abs(c12 - c23)
  list(alpha = alpha,
       counts = counts,
       delta2 = if (gap <= tolerance * V_STAR) 0 else gap)
}#APPROX_DESIGN

# Draw one sample for cell = list(design, hetero, nobs, ...).
draw_approx <- function(cell) {
  design <- cell$design
  nobs <- cell$nobs
  Q <- sample.int(THREE_POINT_J, nobs, replace = TRUE)
  W <- sample.int(2, nobs, replace = TRUE) - 1L
  type <- rep(1:3, design$counts)[Q]
  UV <- matrix(rnorm(2 * nobs), nobs, 2) %*% ERROR_CHOL
  D <- design$alpha[type] + UV[, 2]
  tau <- if (cell$hetero) W - 0.5 else rep(0, nobs)
  y <- D * tau + UV[, 1]

  list(y = y,
       D = D,
       Z = Q + THREE_POINT_J * W,
       X = cbind(1, W),
       oracle = list(oracle = model.matrix(~ factor(type))[, -1]),
       sample_tau = mean(tau),
       tau_pop = 0)
}#DRAW_APPROX
