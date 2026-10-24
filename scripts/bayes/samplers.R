# Gibbs samplers used across the Bayesian models (STA 602 / modern-bayes methods)
#   gibbs_lm:      semi-conjugate normal linear regression (labs/10-linear-regression; Hoff ch. 9)
#   gibbs_hier:    regression with group random intercepts, multi-stage Gibbs (lecture-7)
#   gibbs_oprobit: ordered probit via latent-variable data augmentation (lecture-9 probit; Hoff ch. 12)

suppressMessages(library(coda))

# Draw from N(m, V) without mvtnorm
rmvn <- function(m, V) drop(m + t(chol(V)) %*% rnorm(length(m)))

# Draw from N(m, 1) truncated to (a, b) by inverse CDF
rtnorm <- function(m, a, b) {
  lo <- pnorm(a - m); hi <- pnorm(b - m)
  u <- runif(length(m), lo, hi)
  m + qnorm(pmin(pmax(u, 1e-12), 1 - 1e-12))
}

# y | beta, tau ~ N(X beta, tau^-1 I);  beta ~ N(b0, S0);  tau ~ Gamma(a, b)
gibbs_lm <- function(y, X, b0, S0, a, b, n_iter = 6000, burn = 1000) {
  n <- length(y); p <- ncol(X)
  S0_inv <- solve(S0); XtX <- crossprod(X); Xty <- crossprod(X, y)
  beta <- drop(solve(XtX, Xty)); tau <- 1 / var(y)
  out <- matrix(NA, n_iter, p + 1, dimnames = list(NULL, c(colnames(X), "sigma")))
  for (s in 1:n_iter) {
    V <- solve(S0_inv + tau * XtX)
    beta <- rmvn(V %*% (S0_inv %*% b0 + tau * Xty), V)
    resid <- y - X %*% beta
    tau <- rgamma(1, a + n / 2, b + sum(resid^2) / 2)
    out[s, ] <- c(beta, 1 / sqrt(tau))
  }
  mcmc(out[-(1:burn), ])
}

# y_i = alpha_g(i) + x_i' beta + e_i,  e_i ~ N(0, tau^-1)
# alpha_j ~ N(mu, kappa^-1);  mu ~ N(0, 100^2);  beta ~ N(0, s2_beta I)
# tau ~ Gamma(a, b);  kappa ~ Gamma(a_k, b_k)
gibbs_hier <- function(y, X, g, s2_beta = 20^2, a = 0.1, b = 0.1, a_k = 1, b_k = 25,
                       n_iter = 6000, burn = 1000) {
  X <- as.matrix(X); p <- ncol(X)
  g <- as.integer(factor(g)); J <- max(g); n_j <- tabulate(g, J); n <- length(y)
  alpha <- as.numeric(tapply(y, g, mean)); mu <- mean(alpha); tau <- 1 / var(y); kappa <- 1 / var(alpha)
  XtX <- crossprod(X)
  out <- matrix(NA, n_iter, p + 4, dimnames = list(NULL, c(colnames(X), "mu", "sigma", "sigma_conf", "icc")))
  for (s in 1:n_iter) {
    V <- solve(diag(1 / s2_beta, p) + tau * XtX)
    beta <- rmvn(V %*% (tau * crossprod(X, y - alpha[g])), V)
    r <- y - drop(X %*% beta)
    prec_a <- kappa + tau * n_j
    alpha <- rnorm(J, (kappa * mu + tau * as.numeric(tapply(r, g, sum))) / prec_a, 1 / sqrt(prec_a))
    prec_mu <- 1 / 100^2 + kappa * J
    mu <- rnorm(1, kappa * sum(alpha) / prec_mu, 1 / sqrt(prec_mu))
    kappa <- rgamma(1, a_k + J / 2, b_k + sum((alpha - mu)^2) / 2)
    tau <- rgamma(1, a + n / 2, b + sum((r - alpha[g])^2) / 2)
    out[s, ] <- c(beta, mu, 1 / sqrt(tau), 1 / sqrt(kappa), (1 / kappa) / (1 / kappa + 1 / tau))
  }
  mcmc(out[-(1:burn), ])
}

# Ordered probit: y_i in 1..K,  z_i ~ N(x_i' beta, 1),  y_i = k  iff  g_{k-1} < z_i <= g_k
# beta ~ N(0, s2_beta I);  cutpoints g_k ~ N(0, s2_g) restricted to be ordered.
# X has no intercept (the cutpoints absorb it).
gibbs_oprobit <- function(y, X, s2_beta = 4, s2_g = 100, n_iter = 20000, burn = 5000, thin = 5) {
  X <- as.matrix(X); n <- length(y); p <- ncol(X); K <- max(y)
  V <- solve(diag(1 / s2_beta, p) + crossprod(X))
  beta <- rep(0, p)
  g <- qnorm(cumsum(tabulate(y, K))[-K] / n)          # start cutpoints at empirical quantiles
  z <- rtnorm(rep(0, n), c(-Inf, g)[y], c(g, Inf)[y])
  keep <- seq(burn + 1, n_iter, by = thin)
  out <- matrix(NA, length(keep), p + K - 1, dimnames = list(NULL, c(colnames(X), paste0("cut", 1:(K - 1)))))
  j <- 0
  for (s in 1:n_iter) {
    beta <- rmvn(V %*% crossprod(X, z), V)
    eta <- drop(X %*% beta)
    for (k in 1:(K - 1)) {                             # cutpoint between categories k and k+1
      a <- max(z[y == k], if (k > 1) g[k - 1] else -Inf)
      b <- min(z[y == k + 1], if (k < K - 1) g[k + 1] else Inf)
      g[k] <- sqrt(s2_g) * rtnorm(0, a / sqrt(s2_g), b / sqrt(s2_g))
    }
    z <- rtnorm(eta, c(-Inf, g)[y], c(g, Inf)[y])
    if (s %in% keep) { j <- j + 1; out[j, ] <- c(beta, g) }
  }
  mcmc(out)
}

run_chains <- function(f, n_chains = 4) do.call(mcmc.list, lapply(1:n_chains, function(i) f()))

summarise_chains <- function(ch, model, season) {
  m <- as.matrix(ch)
  data.frame(model = model, season = season, param = colnames(m),
             mean = colMeans(m), sd = apply(m, 2, sd),
             q025 = apply(m, 2, quantile, .025), q975 = apply(m, 2, quantile, .975),
             p_gt0 = colMeans(m > 0), ess = round(effectiveSize(ch)),
             rhat = round(gelman.diag(ch, multivariate = FALSE)$psrf[, 1], 3), row.names = NULL)
}
