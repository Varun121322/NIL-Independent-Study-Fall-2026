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
  keep <- seq(burn + 1, n_iter, by = thin); keep_flag <- seq_len(n_iter) %in% keep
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
    if (keep_flag[s]) { j <- j + 1; out[j, ] <- c(beta, g) }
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

# ---------------------------------------------------------------------------------------------
# Extensions (Nov 2026): Student-t link and measurement error in one covariate
# ---------------------------------------------------------------------------------------------
# Measurement-error (errors-in-variables) step shared by both samplers.
# Observed x_obs = x* + u,  u ~ N(0, sd_u^2)   (sd_u = 0 means "measured exactly")
# Exposure model x* ~ N(W gamma, s2_x),  gamma ~ N(0, 10^2 I),  s2_x ~ InvGamma(1, 1)
# Outcome side: the latent linear response w_i = rest_i + b * x*_i + e_i,  e_i ~ N(0, 1 / prec_i)
# so x* | . is normal: it pools the noisy measurement, the exposure model and the outcome.
me_init <- function(me, x_obs) {
  me$x <- x_obs; me$gamma <- rep(0, ncol(me$W)); me$s2_x <- var(x_obs)
  me$free <- me$sd_u > 0; me$WtW <- crossprod(me$W); me
}
me_step <- function(me, x_obs, b, resid_wo_x, prec) {
  f <- me$free
  if (any(f)) {
    m_x <- drop(me$W %*% me$gamma)
    P <- 1 / me$sd_u[f]^2 + 1 / me$s2_x + b^2 * prec[f]
    M <- (x_obs[f] / me$sd_u[f]^2 + m_x[f] / me$s2_x + b * prec[f] * resid_wo_x[f]) / P
    me$x[f] <- rnorm(sum(f), M, 1 / sqrt(P))
  }
  Vg <- solve(diag(1 / 100, ncol(me$W)) + me$WtW / me$s2_x)
  me$gamma <- rmvn(Vg %*% crossprod(me$W, me$x) / me$s2_x, Vg)
  r <- me$x - drop(me$W %*% me$gamma)
  me$s2_x <- 1 / rgamma(1, 1 + length(r) / 2, 1 + sum(r^2) / 2)
  me
}

# Ordered probit / ordered robit (Student-t link) with optional measurement error.
#   z_i = x_i' beta + e_i,  e_i | lambda_i ~ N(0, 1 / lambda_i),  lambda_i ~ Gamma(nu/2, nu/2)
#   => e_i ~ t_nu (Albert & Chib 1993 scale-mixture representation; nu = Inf gives the probit).
#   nu: Inf (probit), a number (fixed), or "learn" (uniform prior on nu_grid, sampled given lambda).
#   me: NULL, or list(col = <column of X measured with error>, sd_u = <per-obs sd>, W = <exposure design>).
# Returns mcmc draws of beta, cutpoints, nu, plus attributes:
#   "lambda_mean" (small values flag outcomes the model finds surprising) and "x_mean" (latent x*).
gibbs_oprobit_ext <- function(y, X, nu = Inf, nu_grid = c(1, 2, 3, 4, 5, 6, 8, 10, 15, 20, 30, 50, 100),
                              me = NULL, s2_beta = 4, s2_g = 100,
                              n_iter = 30000, burn = 6000, thin = 6) {
  X <- as.matrix(X); n <- length(y); p <- ncol(X); K <- max(y)
  learn_nu <- identical(nu, "learn"); nu_cur <- if (learn_nu) 8 else nu
  if (!is.null(me)) { j_x <- match(me$col, colnames(X)); x_obs <- X[, j_x]; me <- me_init(me, x_obs) }
  beta <- rep(0, p); lambda <- rep(1, n)
  g <- qnorm(cumsum(tabulate(y, K))[-K] / n)
  z <- rtnorm(rep(0, n), c(-Inf, g)[y], c(g, Inf)[y])
  keep <- seq(burn + 1, n_iter, by = thin); keep_flag <- seq_len(n_iter) %in% keep
  out <- matrix(NA, length(keep), p + K, dimnames = list(NULL, c(colnames(X), paste0("cut", 1:(K - 1)), "nu")))
  lam_sum <- rep(0, n); x_sum <- rep(0, n); j <- 0
  for (s in 1:n_iter) {
    if (!is.null(me)) {
      rest <- z - drop(X[, -j_x, drop = FALSE] %*% beta[-j_x])
      me <- me_step(me, x_obs, beta[j_x], rest, lambda)
      X[, j_x] <- me$x
    }
    V <- solve(diag(1 / s2_beta, p) + crossprod(X, lambda * X))
    beta <- rmvn(V %*% crossprod(X, lambda * z), V)
    eta <- drop(X %*% beta)
    for (k in 1:(K - 1)) {
      a <- max(z[y == k], if (k > 1) g[k - 1] else -Inf)
      b <- min(z[y == k + 1], if (k < K - 1) g[k + 1] else Inf)
      g[k] <- sqrt(s2_g) * rtnorm(0, a / sqrt(s2_g), b / sqrt(s2_g))
    }
    sd_e <- 1 / sqrt(lambda)
    z <- eta + sd_e * rtnorm(rep(0, n), (c(-Inf, g)[y] - eta) / sd_e, (c(g, Inf)[y] - eta) / sd_e)
    if (is.finite(nu_cur)) {
      lambda <- rgamma(n, (nu_cur + 1) / 2, (nu_cur + (z - eta)^2) / 2)
      if (learn_nu) {
        lp <- sapply(nu_grid, function(v) sum(dgamma(lambda, v / 2, v / 2, log = TRUE)))
        nu_cur <- sample(nu_grid, 1, prob = exp(lp - max(lp)))
      }
    }
    if (keep_flag[s]) {
      j <- j + 1; out[j, ] <- c(beta, g, nu_cur)
      lam_sum <- lam_sum + lambda; if (!is.null(me)) x_sum <- x_sum + X[, j_x]
    }
  }
  res <- mcmc(out)
  attr(res, "lambda_mean") <- lam_sum / j
  attr(res, "x_mean") <- if (!is.null(me)) x_sum / j else NULL
  res
}

# Hierarchical regression (as gibbs_hier) with optional measurement error in one covariate.
gibbs_hier_me <- function(y, X, g, me = NULL, s2_beta = 20^2, a = 0.1, b = 0.1, a_k = 1, b_k = 25,
                          n_iter = 6000, burn = 1000) {
  X <- as.matrix(X); p <- ncol(X)
  g <- as.integer(factor(g)); J <- max(g); n_j <- tabulate(g, J); n <- length(y)
  if (!is.null(me)) { j_x <- match(me$col, colnames(X)); x_obs <- X[, j_x]; me <- me_init(me, x_obs) }
  alpha <- as.numeric(tapply(y, g, mean)); mu <- mean(alpha); tau <- 1 / var(y); kappa <- 1 / var(alpha)
  beta <- rep(0, p)
  out <- matrix(NA, n_iter, p + 4, dimnames = list(NULL, c(colnames(X), "mu", "sigma", "sigma_conf", "icc")))
  for (s in 1:n_iter) {
    if (!is.null(me)) {
      rest <- y - alpha[g] - drop(X[, -j_x, drop = FALSE] %*% beta[-j_x])
      me <- me_step(me, x_obs, beta[j_x], rest, rep(tau, n))
      X[, j_x] <- me$x
    }
    V <- solve(diag(1 / s2_beta, p) + tau * crossprod(X))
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
