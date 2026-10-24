# Initial Bayesian models: team NIL spending vs. team strength and tournament results
# Follows STA 602 (modern-bayes/) methods:
#   - Semi-conjugate normal linear regression via Gibbs (labs/10-linear-regression; Hoff ch. 9)
#   - Hierarchical normal model with multi-stage Gibbs (lecturesModernBayes20/lecture-7)
# Input:  data/clean/team_spend_2025_2026.csv (built by scripts/eda/eda_team_spend.R)
# Output: output/bayes/*.png, output/bayes/posterior_summary.csv, printed summaries

suppressMessages({ library(dplyr); library(ggplot2) })
set.seed(602)
dir.create("output/bayes", recursive = TRUE, showWarnings = FALSE)

team <- read.csv("data/clean/team_spend_2025_2026.csv")

source("scripts/bayes/samplers.R")

# Weakly informative priors on centered predictors (lab 10 form): b0 = 0, wide S0, Gamma(0.1, 0.1) on tau
results <- list(); draws_spend <- list()

for (yr in c(2025, 2026)) {
  d <- team |> filter(season == yr) |>
    mutate(x_spend = log_spend - mean(log_spend), x_power = as.numeric(power) - mean(power))

  # Model A: adj. efficiency margin ~ log10 spend + power conference (all D1)
  XA <- cbind(intercept = 1, log10_spend = d$x_spend, power = d$x_power)
  chA <- run_chains(function() gibbs_lm(d$adj_em, XA, b0 = c(0, 0, 0), S0 = diag(c(50, 20, 20)^2), a = .1, b = .1))
  results[[paste("A", yr)]] <- summarise_chains(chA, "A: adjEM ~ spend + power", yr)

  # Model B: adj. efficiency margin ~ log10 spend + conference random intercepts
  chB <- run_chains(function() gibbs_hier(d$adj_em, cbind(log10_spend = d$x_spend), d$conference))
  results[[paste("B", yr)]] <- summarise_chains(chB, "B: adjEM ~ spend + (1|conf)", yr)

  # Model C: tournament wins ~ log10 spend + seed (tournament teams only)
  dt <- d |> filter(in_tourney) |>
    mutate(x_spend = log_spend - mean(log_spend), x_seed = seed - mean(seed))
  XC <- cbind(intercept = 1, log10_spend = dt$x_spend, seed = dt$x_seed)
  chC <- run_chains(function() gibbs_lm(dt$wins_t, XC, b0 = c(0, 0, 0), S0 = diag(c(5, 2, 1)^2), a = .1, b = .1))
  results[[paste("C", yr)]] <- summarise_chains(chC, "C: wins ~ spend + seed", yr)

  draws_spend[[as.character(yr)]] <- rbind(
    data.frame(season = yr, model = "A: adjEM ~ spend + power", beta = as.matrix(chA)[, "log10_spend"]),
    data.frame(season = yr, model = "B: adjEM ~ spend + (1|conf)", beta = as.matrix(chB)[, "log10_spend"]),
    data.frame(season = yr, model = "C: wins ~ spend + seed", beta = as.matrix(chC)[, "log10_spend"]))

  # Posterior predictive check for Model A: SD and max of replicated adjEM vs. observed
  mA <- as.matrix(chA); idx <- sample(nrow(mA), 1000)
  rep_stats <- t(sapply(idx, function(s) {
    yrep <- XA %*% mA[s, 1:3] + rnorm(nrow(d), 0, mA[s, "sigma"])
    c(sd = sd(yrep), max = max(yrep), min = min(yrep))
  }))
  cat(sprintf("PPC Model A %d: P(sd_rep > sd_obs) = %.2f, P(max_rep > max_obs) = %.2f, P(min_rep < min_obs) = %.2f\n",
              yr, mean(rep_stats[, "sd"] > sd(d$adj_em)), mean(rep_stats[, "max"] > max(d$adj_em)),
              mean(rep_stats[, "min"] < min(d$adj_em))))
  if (yr == 2025) png("output/bayes/trace_modelA_2025.png", 900, 600); if (yr == 2025) { plot(chA[, "log10_spend"]); dev.off() }
}

post <- bind_rows(results)
write.csv(post, "output/bayes/posterior_summary.csv", row.names = FALSE)
cat("\n== Posterior summaries (slopes per 10x spend; 4 chains x 5000 draws) ==\n")
print(post |> mutate(across(c(mean, sd, q025, q975), ~ round(.x, 2))), row.names = FALSE)

cat("\n== Spend effect per doubling of spend (beta * log10(2)) ==\n")
print(bind_rows(draws_spend) |> group_by(model, season) |>
  summarise(mean = round(mean(beta * log10(2)), 2),
            lo95 = round(quantile(beta * log10(2), .025), 2), hi95 = round(quantile(beta * log10(2), .975), 2),
            p_gt0 = round(mean(beta > 0), 3), .groups = "drop"), row.names = FALSE)

ggsave("output/bayes/posterior_spend_slope.png", width = 9, height = 4,
  ggplot(bind_rows(draws_spend), aes(beta, fill = factor(season))) +
    geom_density(alpha = .5) + geom_vline(xintercept = 0, linetype = 2) +
    facet_wrap(~model, scales = "free") +
    labs(x = "Posterior slope on log10(NIL spend)", y = "Density", fill = "Season") +
    theme_minimal(base_size = 11))
cat("\nFigures written to output/bayes/\n")
