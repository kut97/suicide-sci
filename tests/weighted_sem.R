source("R/weighted_sem.R")
local({
  set.seed(682)
  N <- 15L
  TT <- 7L
  n <- N * TT
  ids <- sprintf("%05d", seq_len(N) + 1000L)
  d <- expand.grid(GEOID = ids, year = 2010 + seq_len(TT), stringsAsFactors = FALSE)
  d$x1 <- rnorm(n)
  d$x2 <- rnorm(n)
  w <- exp(rnorm(n, sd = 0.85))
  coords <- matrix(runif(2 * N), ncol = 2)
  nb <- spdep::knn2nb(spdep::knearneigh(coords, k = 4), row.names = ids)
  lw <- spdep::nb2listw(nb, style = "W")
  W <- spdep::listw2mat(lw)
  stopifnot(!isSymmetric(W))
  d$y <- 1.2 * d$x1 - 0.4 * d$x2 + rep(rnorm(N), TT) + rep(rnorm(TT), each = N) +
    as.vector(solve(diag(N) - 0.35 * W, matrix(rnorm(n) / sqrt(w), nrow = N)))
  fm <- y ~ x1 + x2
  fit <- fit_weighted_sem(fm, d, lw, w)

  # Independent dense ML: optimize all slopes, county/year indicators,
  # rho and log variance jointly, then invert the full numerical Hessian.
  D <- model.matrix(~ x1 + x2 + factor(GEOID) + factor(year), d)
  b <- seq_len(ncol(D))
  irho <- ncol(D) + 1L
  nll <- function(theta) {
    rho <- theta[irho]
    if (abs(rho) >= 1) return(1e10)
    logvar <- theta[irho + 1L]
    B <- diag(N) - rho * W
    u <- matrix(d$y - D %*% theta[b], nrow = N)
    n / 2 * logvar - TT * log(det(B)) +
      sum(w * as.vector(B %*% u)^2) / (2 * exp(logvar))
  }
  start <- c(lm.fit(D, d$y)$coefficients, 0, 0)
  ref <- optim(start, nll, method = "BFGS", control = list(maxit = 1000L,
               reltol = 1e-13, ndeps = rep(1e-5, length(start))))
  H <- optimHess(ref$par, nll, control = list(ndeps = rep(1e-4, length(start))))
  keep <- c(match(c("x1", "x2"), colnames(D)), irho)
  stopifnot(ref$convergence == 0, identical(fit$term, c("x1", "x2", "rho")),
            max(abs(fit$estimate - ref$par[keep])) < 1e-5,
            max(abs(fit$se - sqrt(diag(solve(H)))[keep])) < 1e-5,
            all.equal(fit$p, 2 * pnorm(-abs(fit$estimate / fit$se))))

  perm <- sample.int(n)
  reordered <- fit_weighted_sem(fm, d[perm, ], lw, w[perm])
  rescaled <- fit_weighted_sem(fm, d, lw, 1e5 * w)
  stopifnot(isTRUE(all.equal(fit, reordered, tolerance = 1e-5)),
            isTRUE(all.equal(fit, rescaled, tolerance = 1e-5)))
  fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
  stopifnot(fails(fit_weighted_sem(fm, d[-1, ], lw, w[-1])),
            fails(fit_weighted_sem(fm, d, lw, replace(w, 1L, 0))),
            fails(fit_weighted_sem(y ~ x1 + I(2 * x1), d, lw, w)))
  message("Weighted spatial-error estimates and SEs agree with dense Gaussian ML.")
})
