# MK simulation DGP (40 instrument cells, K0 in {2, 4, 20}).

MK_K <- 20L # observed categories
MK_L <- 2L  # control levels

# First-stage spread (Var(m_0(Z)) = 0.185 across K0)
MK_C <- c("2" = 0.858, "4" = 1.153, "20" = 1.416)
MK_ERROR_CHOL <- chol(matrix(c(1, 0.6, 0.6, 0.9), 2, 2))

# Draw one MK sample for cell = list(hetero, nobs, tau_pop, K0).
draw_mk <- function(cell) {
  nobs <- cell$nobs
  K0 <- cell$K0
  tau <- if (cell$hetero) {
    c(rep(-0.5, MK_L / 2), rep(0.5, MK_L / 2)) + cell$tau_pop
  } else {
    rep(cell$tau_pop, MK_L)
  }#IFELSE

  Q <- sample.int(MK_K, nobs, replace = TRUE)
  W <- sample.int(MK_L, nobs, replace = TRUE) - 1L
  type <- (Q - 1L) %% K0
  UV <- matrix(rnorm(2 * nobs), nobs, 2) %*% MK_ERROR_CHOL
  D <- type / (K0 - 1) * MK_C[[as.character(K0)]] + UV[, 2]
  y <- D * tau[W + 1] + UV[, 1]

  list(y = y, D = D, Z = Q + MK_K * W, X = model.matrix(~ factor(W)),
       oracle = list(oracle = model.matrix(~ factor(type))[, -1]),
       sample_tau = mean(tau[W + 1]), tau_pop = cell$tau_pop)
}#DRAW_MK
