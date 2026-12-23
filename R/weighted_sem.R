# Gaussian spatial-error ML with county/year fixed effects and independent
# innovations of variance sigma^2 / weights_it. Supply weights in pdat row
# order and a time-invariant row-standardized listw in sorted GEOID order.
fit_weighted_sem <- function(fm, pdat, listw, weights) {
  id <- as.character(pdat$GEOID)
  year <- pdat$year
  ids <- sort(unique(id))
  N <- length(ids)
  TT <- length(unique(year))
  n <- nrow(pdat)
  if (N < 2L || TT < 2L || anyNA(id) || anyNA(year) ||
      n != N * TT || anyDuplicated(data.frame(id, year)))
    stop("Expected a balanced panel with one row per GEOID and year.")
  if (!is.numeric(weights) || length(weights) != n ||
      any(!is.finite(weights)) || any(weights <= 0))
    stop("Provide a positive, finite population weight for each observation.")
  ord <- order(year, id)
  w <- as.numeric(weights[ord]) / mean(weights)

  nb <- listw$neighbours
  labels <- attr(nb, "region.id")
  if (length(nb) != N || !identical(lengths(nb), lengths(listw$weights)) ||
      (!is.null(labels) && !identical(as.character(labels), as.character(seq_len(N))) &&
       !identical(as.character(labels), ids)))
    stop("Neighbour list must match the counties in sorted GEOID order.")
  W <- Matrix::sparseMatrix(i = rep(seq_len(N), lengths(nb)), j = unlist(nb),
                            x = unlist(listw$weights), dims = c(N, N))
  if (any(W < 0) || any(abs(Matrix::rowSums(W) - 1) > 1e-10))
    stop("Spatial weights must be nonnegative and row-standardized.")
  I <- Matrix::Diagonal(N)
  mf <- stats::model.frame(fm, as.data.frame(pdat), na.action = stats::na.fail)
  X <- stats::model.matrix(fm, mf)
  X <- X[, attr(X, "assign") != 0L, drop = FALSE]
  Z <- cbind(y = stats::model.response(mf), X)[ord, , drop = FALSE]
  if (!ncol(X) || any(!is.finite(Z)) || n <= N + TT - 1L + ncol(X))
    stop("Expected finite data, regressors and positive residual degrees of freedom.")

  # W acts within each year before weighting. For |rho| < 1, I - rho W
  # preserves the county and year indicator span (W 1 = 1). Thus both
  # Z and WZ can be projected off the same weighted fixed effects once.
  WZ <- matrix(as.matrix(W %*% matrix(Z, nrow = N)), nrow = n)
  time <- diag(TT)[rep(seq_len(TT), each = N), -1L, drop = FALSE]
  A <- cbind(Z, WZ, time)
  group <- rep(seq_len(N), TT)
  means <- rowsum(w * A, group) / as.numeric(rowsum(w, group))
  A <- sqrt(w) * (A - means[group, , drop = FALSE])
  cols <- seq_len(2L * ncol(Z))
  R <- qr.resid(qr(A[, -cols, drop = FALSE]), A[, cols, drop = FALSE])
  if (any(colSums(R[, seq_len(ncol(Z)), drop = FALSE]^2) <=
          .Machine$double.eps * colSums(w * Z^2)))
    stop("A response or regressor is absorbed by the fixed effects.")
  # Compress to a small matrix preserving all cross-products and RSS.
  q <- qr(R, LAPACK = TRUE)
  R <- qr.R(q)[, order(q$pivot), drop = FALSE]
  j <- seq_len(ncol(Z))
  fit_at <- function(rho) {
    B <- R[, j] - rho * R[, j + ncol(Z)]
    fit <- stats::lm.fit(B[, -1L, drop = FALSE], B[, 1L])
    if (fit$rank != ncol(X)) stop("Rank-deficient spatial model after fixed effects.")
    fit
  }
  # Negative profile log likelihood up to constants. ML uses n, including
  # observations used to estimate fixed effects, and one Jacobian per year.
  objective <- function(rho) {
    rss <- sum(fit_at(rho)$residuals^2)
    ld <- Matrix::determinant(I - rho * W, logarithm = TRUE)$modulus
    n / 2 * log(rss / n) - TT * as.numeric(ld)
  }
  opt <- stats::optimize(objective, c(-1, 1), tol = 1e-9)
  rho <- opt$minimum
  if (abs(rho) >= 1 - 1e-5) stop("Spatial ML optimum too close to the boundary.")

  # Block inverse of the observed information. Add the slope uncertainty
  # from estimating rho using profile curvature and d beta_hat(rho) / d rho.
  fit <- fit_at(rho)
  h <- min(1e-4, (1 - abs(rho)) / 4)
  info <- (objective(rho + h) - 2 * opt$objective + objective(rho - h)) / h^2
  if (!is.finite(info) || info <= 0) stop("Nonpositive profile information for rho.")
  db <- (fit_at(rho + h)$coefficients - fit_at(rho - h)$coefficients) / (2 * h)
  sigma2 <- sum(fit$residuals^2) / n
  v <- sigma2 * diag(chol2inv(qr.R(fit$qr)))[order(fit$qr$pivot)]
  estimate <- c(unname(fit$coefficients), rho)
  se <- sqrt(c(unname(v + db^2 / info), 1 / info))
  data.frame(term = c(colnames(X), "rho"), estimate, se,
             p = 2 * stats::pnorm(-abs(estimate / se)))
}
