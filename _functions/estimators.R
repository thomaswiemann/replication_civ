# OLS, TSLS, LIML, ML-IV, and jackknife IV estimators.

# Solve linear system or compute generalized inverse.
csolve <- function(X) {
  X_inv <- tryCatch(solve(X), error = function(e) NA)
  if (any(is.na(X_inv))) {
    X_inv <- MASS::ginv(X)
  }#IF
  X_inv
}#CSOLVE

# OLS ==========================================================================

ols <- function(y, X, const = FALSE, w = NULL) {
  if (const) X <- cbind(1, X)
  if (is.null(w)) {
    XX_inv <- csolve(as.matrix(Matrix::crossprod(X)))
    coef <- XX_inv %*% Matrix::crossprod(X, y)
  } else {
    Xw <- X * w
    XX_inv <- csolve(as.matrix(Matrix::crossprod(Xw, X)))
    coef <- XX_inv %*% Matrix::crossprod(Xw, y)
  }#IFELSE
  coef <- as.matrix(coef)
  if (!is.null(colnames(X))) rownames(coef) <- colnames(X)
  output <- list(coef = coef, y = y, X = X, const = const, w = w)
  class(output) <- "ols"
  output
}#OLS

predict.ols <- function(obj, newdata = NULL) {
  if (is.null(newdata)) {
    newdata <- obj$X
  } else if (obj$const) {
    newdata <- cbind(1, newdata)
  }#IFELSE
  newdata %*% obj$coef
}#PREDICT.OLS

summary.ols <- function(obj, type = "const") {
  nobs <- length(obj$y)
  ncol_X <- ncol(obj$X)
  resid <- as.numeric(obj$y - predict(obj))
  XX_inv <- csolve(as.matrix(Matrix::crossprod(obj$X)))
  if (type == "const") {
    se <- sqrt(diag(sum(resid^2) * XX_inv) / (nobs - ncol_X))
  } else if (type == "HC1") {
    XuuX <- Matrix::crossprod(obj$X * (resid^2), obj$X)
    S1 <- XX_inv %*% XuuX * (nobs / (nobs - ncol_X))
    se <- sqrt(Matrix::diag(S1 %*% XX_inv))
  }#IFELSE
  t_stat <- obj$coef / se
  p_val <- 2 * pnorm(-abs(t_stat))
  res <- cbind(obj$coef, se, t_stat, p_val)
  rownames(res) <- rownames(obj$coef)
  colnames(res) <- c("Coef.", "S.E.", "t Stat.", "p-val.")
  list(res = res, nobs = nobs, R2 = 1 - var(resid) / var(obj$y))
}#SUMMARY.OLS

# TSLS =========================================================================

tsls <- function(y, D, Z, X = matrix(1, length(y))) {
  Z_ <- cbind(Z, X)
  X_ <- cbind(D, X)
  ZZ <- as.matrix(Matrix::crossprod(Z_))
  XZ <- Matrix::crossprod(X_, Z_)
  ZY <- Matrix::crossprod(Z_, y)
  FS <- Matrix::tcrossprod(csolve(ZZ), XZ)
  coef <- as.matrix(Matrix::crossprod(csolve(as.matrix(XZ %*% FS)),
                                      Matrix::crossprod(FS, ZY)))
  output <- list(coef = coef, y = y, X_ = X_, Z_ = Z_, FS = FS)
  class(output) <- "tsls"
  output
}#TSLS

predict.tsls <- function(obj, newdata = NULL) {
  if (is.null(newdata)) newdata <- obj$X_
  newdata %*% obj$coef
}#PREDICT.TSLS

summary.tsls <- function(obj, type = "const") {
  nobs <- length(obj$y)
  ncol_X <- ncol(obj$X_)
  resid <- (obj$y - predict(obj))[, 1]
  PZ <- obj$Z_ %*% obj$FS
  PZZP_inv <- csolve(as.matrix(Matrix::crossprod(obj$X_, obj$Z_) %*% obj$FS))
  if (type == "const") {
    se <- sqrt(diag(sum(resid^2) * PZZP_inv) / (nobs - ncol_X))
  } else if (type == "HC1") {
    XuuX <- Matrix::crossprod(PZ * resid^2, PZ) * (nobs / (nobs - ncol_X))
    se <- sqrt(Matrix::diag(PZZP_inv %*% XuuX %*% PZZP_inv))
  }#IFELSE
  t_stat <- obj$coef / se
  p_val <- 2 * pnorm(-abs(t_stat))
  res <- cbind(obj$coef, se, t_stat, p_val)
  colnames(res) <- c("Coef.", "S.E.", "t Stat.", "p-val.")
  list(res = res, nobs = nobs, R2 = NA)
}#SUMMARY.TSLS

# HC1 coefficient and SE on D for an ivreg fit.
hc1_ivreg <- function(fit) {
  coefs <- coef(fit)
  keep <- !is.na(coefs)
  xhat <- model.matrix(fit, component = "projected")[, keep, drop = FALSE]
  e <- as.numeric(residuals(fit))
  bread <- solve(crossprod(xhat))
  meat <- crossprod(xhat * e)
  vc <- bread %*% meat %*% bread * (nrow(xhat) / (nrow(xhat) - ncol(xhat)))
  se <- setNames(sqrt(diag(vc)), names(coefs)[keep])
  c(coefs["D"], se["D"])
}#HC1_IVREG

# Projections ==================================================================

# Column indices of a full-rank subset of A.
independent_columns <- function(A) {
  q <- qr(as.matrix(Matrix::crossprod(A)))
  sort(q$pivot[seq_len(q$rank)])
}#INDEPENDENT_COLUMNS

# Orthogonal projection onto A and leverage vector h = diag(P_A).
projector <- function(A, AA_inv = csolve(as.matrix(Matrix::crossprod(A))),
                      block = 20000L) {
  h <- numeric(nrow(A))
  for (i in seq(1L, nrow(A), by = block)) {
    idx <- i:min(i + block - 1L, nrow(A))
    Ai <- as.matrix(A[idx, , drop = FALSE])
    h[idx] <- rowSums((Ai %*% AA_inv) * Ai)
  }#FOR
  list(P = function(v) as.numeric(A %*% (AA_inv %*% Matrix::crossprod(A, v))),
       h = h)
}#PROJECTOR

# Jackknife IV =================================================================

# JIVE, IJIVE, and UJIVE with HC1 and Evdokimov-Kolesar (2018) SEs.
jackknife_iv <- function(y, D, Z, X) {
  X <- as.matrix(X)
  X <- X[, apply(X, 2, function(v) any(v != v[1])), drop = FALSE]
  # Iteratively drop leverage-one observations
  keep <- rep(TRUE, length(y))
  repeat {
    A <- cbind(1, X[keep, , drop = FALSE],
               Matrix::sparse.model.matrix(~ 0 + factor(Z[keep])))
    bad <- projector(A)$h > 1 - 1e-6
    if (!any(bad)) break
    keep[which(keep)[bad]] <- FALSE
  }#REPEAT
  dat <- data.frame(y = y, D = D, Z = factor(Z), X = I(X))
  fmla <- if (ncol(X)) y ~ D + X | Z else y ~ D | Z
  fit <- suppressMessages(ManyIV::ujive(fmla, data = dat, subset = keep,
                                        dropleverage = FALSE))
  rows <- c(jive = "jive1", ijive = "ijive1", ujive = "ujive")
  est <- as.matrix(fit$estimate[rows, ])
  n <- fit$IVData$n
  p <- fit$IVData$l + 1L
  out <- cbind(estimate = est[, "estimate"],
               se_hc1 = est[, "se_text"] * sqrt(n / (n - p)),
               se_hte = est[, "se_hte"])
  rownames(out) <- names(rows)
  out
}#JACKKNIFE_IV

# LIML =========================================================================

liml <- function(y, D, Z, X, zero.threshold = 1e-10) {
  Z_ <- cbind(X, Z)
  X_ <- cbind(D, X)
  W <- cbind(y, X_)
  ZZ <- as.matrix(Matrix::crossprod(Z_))
  WW <- as.matrix(Matrix::crossprod(W))
  ZZ_inv <- csolve(ZZ)
  WW_inv <- csolve(WW)
  WZ <- Matrix::crossprod(W, Z_)
  M <- WW_inv %*% WZ %*% Matrix::tcrossprod(ZZ_inv, WZ)
  eigen_res <- eigen(M)
  index <- max(which(Re(eigen_res$values) > zero.threshold))
  coef <- as.numeric(eigen_res$vectors[, index])
  coef <- as.matrix((coef / coef[1] * (-1))[-1])
  output <- list(coef = coef, y = y, X_ = X_, Z_ = Z_, ZZ_inv = ZZ_inv)
  class(output) <- "liml"
  output
}#LIML

predict.liml <- function(obj, data = NULL) {
  if (is.null(data)) data <- obj$X_
  data %*% obj$coef
}#PREDICT.LIML

summary.liml <- function(obj, type = "const") {
  nobs <- length(obj$y)
  nX <- ncol(obj$X_)
  nZ <- ncol(obj$Z_)
  u <- (obj$y - predict(obj))[, 1]
  uu <- sum(u^2)
  XX <- Matrix::crossprod(obj$X_)
  XZ <- Matrix::crossprod(obj$X_, obj$Z_)
  uZ <- Matrix::crossprod(u, obj$Z_)
  uPu <- (Matrix::tcrossprod(uZ %*% obj$ZZ_inv, uZ) / uu)[1]
  XPX <- Matrix::tcrossprod(XZ %*% obj$ZZ_inv, XZ)
  H <- as.matrix(XPX - uPu * XX)
  H_inv <- csolve(H)
  sgm2 <- uu / (nobs - nX)
  if (type == "const") {
    se <- sqrt(sgm2 * Matrix::diag(H_inv))
  } else if (type == "CSE") {
    uX <- Matrix::crossprod(u, obj$X_)
    XuuX <- Matrix::crossprod(uX)
    uPX <- Matrix::tcrossprod(uZ %*% obj$ZZ_inv, XZ)
    XuuPX <- Matrix::crossprod(uX, uPX)
    tau_val <- nZ / nobs
    XX_tld <- XX - XuuX / uu
    XPX_tld <- XPX + uPu * XuuX / uu - (XuuPX + Matrix::t(XuuPX)) / uu
    SgmB <- sgm2 * ((1 - uPu)^2 * XPX_tld + uPu * (XX_tld - XPX_tld))
    # V = (I - P)(X_ - u gamma'), gamma = X_'u / u'u
    PX <- as.matrix(obj$Z_ %*% (obj$ZZ_inv %*% Matrix::t(XZ)))
    Pu <- as.numeric(obj$Z_ %*% (obj$ZZ_inv %*% Matrix::t(uZ)))
    p_ii <- projector(obj$Z_, obj$ZZ_inv)$h
    gam <- as.numeric(uX) / uu
    V <- as.matrix(obj$X_) - outer(u - Pu, gam) - PX
    A <- tcrossprod(colSums((p_ii - tau_val) * PX), colSums(u^2 * V)) / nobs
    kappa <- sum(p_ii^2) / nobs
    B <- crossprod(V, V * (u^2 - sgm2)) * nZ * (kappa - tau_val) /
         (nobs * (1 - 2 * tau_val + kappa * tau_val))
    Sgm <- SgmB + A + Matrix::t(A) + B
    Var <- H_inv %*% Sgm %*% H_inv
    se <- sqrt(Matrix::diag(Var))
  }#IFELSE
  t_stat <- obj$coef / se
  p_val <- 2 * pnorm(-abs(t_stat))
  res <- cbind(obj$coef, se, t_stat, p_val)
  colnames(res) <- c("Coef.", "S.E.", "t Stat.", "p-val.")
  list(res = res, nobs = nobs, R2 = 1 - var(u) / var(obj$y))
}#SUMMARY.LIML

# Estimator set ================================================================

estimator_names <- function(civ_K, oracle = NULL, ml_iv = FALSE) {
  c("ols", "tsls", "liml", "liml_cse", oracle,
    paste0("civ", civ_K), "rlasso",
    if (ml_iv) c("cvlasso", "cvridge", "xgboost", "ranger"),
    "jive", "ijive", "ujive", "ujive_hte")
}#ESTIMATOR_NAMES

# Plug-in post-lasso IV (NA if no instrument selected).
rlasso_iv <- function(y, D, Z, X) {
  pl <- try(hdm::rlassoIV(y = y, d = D, x = as.matrix(X), z = as.matrix(Z),
                          select.X = FALSE), silent = TRUE)
  if (inherits(pl, "try-error") || !isTRUE(any(pl$selected[seq_len(ncol(Z))]))) {
    return(c(NA_real_, NA_real_))
  }#IF
  c(pl$coefficients, pl$se)
}#RLASSO_IV

# Return finite (coef, se) pair with se > 0, else NA.
fit <- function(expr) {
  value <- tryCatch(as.numeric(expr), error = function(e) {
    message("fit failed: ", conditionMessage(e))
    NA_real_
  })#TRYCATCH
  if (length(value) == 2 && all(is.finite(value)) && value[2] > 0) {
    value
  } else {
    c(NA_real_, NA_real_)
  }#IFELSE
}#FIT

# Fit all estimators on one sample; returns data.frame(estimator, coef, se).
estimate_all <- function(y, D, Z, X, civ_K, oracle = NULL, ml_iv = FALSE) {
  if (is.factor(Z)) Z <- as.integer(Z)
  Zd <- Matrix::sparse.model.matrix(~ 0 + factor(Z))

  # Keep all dummies in Zm for ML/lasso; reduce (X, Zd) to full rank for TSLS/LIML
  Zm <- as.matrix(Zd)
  n_X <- ncol(X)
  keep <- independent_columns(cbind(X, Zd))
  X <- X[, keep[keep <= n_X], drop = FALSE]
  Zd <- Zd[, keep[keep > n_X] - n_X, drop = FALSE]
  Xd <- as.matrix(X)

  est_names <- estimator_names(civ_K, names(oracle), ml_iv)
  res <- matrix(NA_real_, length(est_names), 2,
                dimnames = list(est_names, c("coef", "se")))

  # OLS and TSLS
  res["ols", ] <- fit(summary(ols(y, cbind(D, X)), type = "HC1")$res[1, 1:2])
  res["tsls", ] <- fit(summary(tsls(y, D, Zd, X), type = "HC1")$res[1, 1:2])

  # LIML
  liml_fit <- try(liml(y, D, Zd, X, zero.threshold = 1e-16), silent = TRUE)
  res["liml", ] <- fit(summary(liml_fit, type = "const")$res[1, 1:2])
  res["liml_cse", ] <- fit(summary(liml_fit, type = "CSE")$res[1, 1:2])

  # Oracle TSLS
  for (name in names(oracle)) {
    res[name, ] <- fit(summary(tsls(y, D, oracle[[name]], X), type = "HC1")$res[1, 1:2])
  }#FOR

  # CIV
  for (K in civ_K) {
    name <- paste0("civ", K)
    civ_fit <- try(civ::civ(y, D, Z, Xd, K = K), silent = TRUE)
    res[name, ] <- fit(hc1_ivreg(civ_fit$iv_fit))
  }#FOR

  # Post-lasso IV
  res["rlasso", ] <- fit(rlasso_iv(y, D, Zm, Xd))

  # ML first-stage IVs
  if (ml_iv) {
    first_stage_iv <- function(m) {
      if (inherits(m, "try-error") || !is.finite(sd(m)) || sd(m) < 1e-10) {
        return(c(NA_real_, NA_real_))
      }#IF
      fit(summary(tsls(y, D, m, X), type = "HC1")$res[1, 1:2])
    }#FIRST_STAGE_IV
    m_lasso <- try(as.numeric(predict(glmnet::cv.glmnet(Zm, D, alpha = 1), Zm)),
                   silent = TRUE)
    m_ridge <- try(as.numeric(predict(glmnet::cv.glmnet(Zm, D, alpha = 0), Zm)),
                   silent = TRUE)
    m_xgb <- try(as.numeric(predict(xgboost::xgboost(
      x = Zm, y = D, nrounds = 100, verbosity = 0, nthreads = 1
    ), Zm)), silent = TRUE)
    m_rf <- try(as.numeric(predict(ranger::ranger(
      x = Zm, y = D, num.threads = 1
    ), Zm)$predictions), silent = TRUE)
    res["cvlasso", ] <- first_stage_iv(m_lasso)
    res["cvridge", ] <- first_stage_iv(m_ridge)
    res["xgboost", ] <- first_stage_iv(m_xgb)
    res["ranger", ] <- first_stage_iv(m_rf)
  }#IF

  # Jackknife IV
  jackknife <- try(jackknife_iv(y, D, Z, Xd), silent = TRUE)
  for (name in c("jive", "ijive", "ujive")) {
    res[name, ] <- fit(jackknife[name, c("estimate", "se_hc1")])
  }#FOR
  res["ujive_hte", ] <- fit(jackknife["ujive", c("estimate", "se_hte")])

  data.frame(estimator = est_names, coef = res[, "coef"], se = res[, "se"],
             row.names = NULL)
}#ESTIMATE_ALL
