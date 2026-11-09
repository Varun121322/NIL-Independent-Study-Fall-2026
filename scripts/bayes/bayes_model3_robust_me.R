# 2025-26 robustness upgrades to the M1/M2 models (bayes_model2_2025_26.R)
#   A. Robust link: ordered robit (Student-t errors) for the tournament model, nu learned from the data.
#      Which tournament results does the model find most surprising? (small latent precision lambda_i)
#   B. Measurement error in the budget: errors-in-variables Bayesian models over a grid of assumed error
#      sizes sd_u (log2 units; 0.5 = a typical estimate is off by a factor of ~1.4). Imputed budgets get extra
#      error equal to the imputation model's residual sd, which turns the deterministic imputation into a
#      proper Bayesian one (the deterministic version is circular for M1, whose outcome built the imputation).
#   C. Sample checks: drop imputed budgets; drop teams whose Sideline note cites 2025/2026 tournament results
#      (possible look-ahead leakage in a snapshot taken after the tournament).
# Inputs:  data/clean/model_data_2025_26.csv, data/clean/team_spend_2025_2026.csv
# Outputs: results/m3_*.csv (tracked), output/bayes/m3_draws.rds

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
set.seed(2026)
dir.create("output/bayes", recursive = TRUE, showWarnings = FALSE)

d <- read.csv("data/clean/model_data_2025_26.csv")
notes <- read.csv("data/clean/team_spend_2025_2026.csv") |> filter(season == 2025) |> select(team, note)
leak_teams <- notes$team[grepl("2025|2026|Elite Eight", notes$note) & !grepl("^20(1|21|22|23)", notes$note)]
d <- d |> mutate(imputed = team_budget_source == "imputed_from_team_strength", leak_flag = team %in% leak_teams)
cat("Leakage-flagged teams:", paste(intersect(leak_teams, d$team), collapse = ", "), "\n")

# residual sd of the original imputation model, in log2 units
imp_fit <- lm(log2(team_budget) ~ adj_em + power, data = filter(d, !imputed))
sd_imp <- sigma(imp_fit)
cat("Imputation residual sd (log2):", round(sd_imp, 2), "\n")

ctr <- function(x) x - mean(x)
design_m1 <- function(dd) cbind(log2_budget = ctr(dd$log2_budget), conc_10pts = ctr(dd$top1_share) * 10)
design_m2 <- function(dd) cbind(log2_budget = ctr(dd$log2_budget), conc_10pts = ctr(dd$top1_share) * 10,
                                seed = ctr(dd$seed))
tourney <- filter(d, in_tourney)

summ <- function(ch, model, extra = list()) {
  s <- summarise_chains(ch, model, "2025-26")
  for (nm in names(extra)) s[[nm]] <- extra[[nm]]
  s
}
draws <- list(); res <- list()

# ================= A. Ordered robit =================
cat("\n--- A. ordered probit vs robit (tournament teams, n =", nrow(tourney), ") ---\n")
X2 <- design_m2(tourney)
fits_A <- list(
  probit       = function() gibbs_oprobit_ext(tourney$round_k, X2, nu = Inf),
  robit_nu4    = function() gibbs_oprobit_ext(tourney$round_k, X2, nu = 4),
  robit_learn  = function() gibbs_oprobit_ext(tourney$round_k, X2, nu = "learn", n_iter = 90000, burn = 15000, thin = 15))
for (nm in names(fits_A)) {
  ch <- run_chains(fits_A[[nm]])
  draws$A[[nm]] <- ch
  res[[paste0("A_", nm)]] <- summ(ch[, colnames(ch[[1]]) != "nu" | nm == "robit_learn"], paste0("M2 ", nm))
}
# posterior of nu
nu_post <- table(as.matrix(draws$A$robit_learn)[, "nu"]) / niter(draws$A$robit_learn) / nchain(draws$A$robit_learn)
cat("Posterior of nu:\n"); print(round(nu_post, 3))
write.csv(data.frame(nu = as.numeric(names(nu_post)), prob = as.numeric(nu_post)), "results/m3_nu_posterior.csv", row.names = FALSE)

# surprising tournament runs: average lambda across chains (robit, nu learned)
lam <- rowMeans(sapply(draws$A$robit_learn, attr, "lambda_mean"))
surprise <- tourney |> mutate(lambda_mean = lam) |>
  select(team, seed, round_reached, team_budget, top1_share, lambda_mean) |> arrange(lambda_mean)
write.csv(surprise, "results/m3_surprising_runs.csv", row.names = FALSE)
cat("\nMost surprising results (lowest lambda):\n"); print(head(surprise, 8), row.names = FALSE)

# Comparable effects on the probability scale: P(Sweet 16+) for seed s, budget x2 vs x1 (link-specific CDF)
p_s16_diff <- function(ch, seed, nu_fixed = NULL) {
  m <- as.matrix(ch); F <- function(q) if (all(is.infinite(m[, "nu"]))) pnorm(q) else pt(q, df = m[, "nu"])
  eta0 <- m[, "seed"] * (seed - mean(tourney$seed))
  p0 <- 1 - F(m[, "cut2"] - eta0); p1 <- 1 - F(m[, "cut2"] - eta0 - m[, "log2_budget"])
  c(seed = seed, p_base = mean(p0), diff_mean = mean(p1 - p0), lo = unname(quantile(p1 - p0, .05)),
    hi = unname(quantile(p1 - p0, .95)), p_gt0 = mean(p1 > p0))
}
eff_A <- bind_rows(lapply(names(draws$A), function(nm)
  bind_rows(lapply(c(1, 4, 8), function(s) as.data.frame(t(p_s16_diff(draws$A[[nm]], s))))) |> mutate(model = nm)))
write.csv(eff_A, "results/m3_budget_doubling_s16.csv", row.names = FALSE)
cat("\nEffect of doubling budget on P(Sweet 16+), 90% interval:\n"); print(eff_A |> mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)

# ================= B. Measurement error grid =================
cat("\n--- B. measurement error in the budget ---\n")
sd_grid <- c(0, 0.25, 0.5, 0.75, 1.0)
me_rows <- list()
for (su in sd_grid) {
  # M1: all D1, conference random intercepts
  X1 <- design_m1(d)
  sd_u1 <- ifelse(d$imputed, sqrt(su^2 + sd_imp^2), su)
  W1 <- cbind(1, power = d$power, conc = X1[, "conc_10pts"])
  ch1 <- run_chains(function() gibbs_hier_me(d$adj_em, X1, d$conference,
                                             me = list(col = "log2_budget", sd_u = sd_u1, W = W1)))
  s1 <- summ(ch1, "M1 adjEM", list(sd_u = su))
  # M2: tournament teams, probit
  sd_u2 <- ifelse(tourney$imputed, sqrt(su^2 + sd_imp^2), su)
  W2 <- cbind(1, power = tourney$power, conc = X2[, "conc_10pts"], seed = X2[, "seed"])
  ch2 <- run_chains(function() gibbs_oprobit_ext(tourney$round_k, X2,
                                                 me = list(col = "log2_budget", sd_u = sd_u2, W = W2),
                                                 n_iter = 90000, burn = 15000, thin = 15))
  s2 <- summ(ch2[, colnames(ch2[[1]]) != "nu"], "M2 round (probit)", list(sd_u = su))
  me_rows[[as.character(su)]] <- bind_rows(s1, s2)
  draws$B[[as.character(su)]] <- list(m1 = ch1, m2 = ch2)
  cat(sprintf("sd_u = %.2f | M1 budget %.2f [%.2f, %.2f] | M2 budget %.3f [%.3f, %.3f], P>0 = %.2f\n", su,
              s1$mean[1], s1$q025[1], s1$q975[1], s2$mean[1], s2$q025[1], s2$q975[1], s2$p_gt0[1]))
}
me_tab <- bind_rows(me_rows)
write.csv(me_tab, "results/m3_measurement_error_grid.csv", row.names = FALSE)

# ================= C. Sample checks =================
cat("\n--- C. sample checks ---\n")
samples <- list(full = d, drop_imputed = filter(d, !imputed), drop_leak = filter(d, !leak_flag),
                drop_both = filter(d, !imputed, !leak_flag))
c_rows <- list()
for (nm in names(samples)) {
  dd <- samples[[nm]]; tt <- filter(dd, in_tourney)
  ch1 <- run_chains(function() gibbs_hier(dd$adj_em, design_m1(dd), dd$conference))
  ch2 <- run_chains(function() gibbs_oprobit_ext(tt$round_k, design_m2(tt)))
  c_rows[[nm]] <- bind_rows(summ(ch1, "M1 adjEM", list(sample = nm, n = nrow(dd))),
                            summ(ch2[, colnames(ch2[[1]]) != "nu"], "M2 round (probit)", list(sample = nm, n = nrow(tt))))
}
c_tab <- bind_rows(c_rows)
write.csv(c_tab, "results/m3_sample_checks.csv", row.names = FALSE)
print(c_tab |> filter(param %in% c("log2_budget", "conc_10pts")) |>
        select(model, sample, n, param, mean, q025, q975, p_gt0) |> mutate(across(c(mean, q025, q975, p_gt0), ~ round(.x, 3))),
      row.names = FALSE)

res_tab <- bind_rows(res)
write.csv(res_tab, "results/m3_link_comparison.csv", row.names = FALSE)
all_tab <- bind_rows(res_tab, me_tab, c_tab)
cat("\nConvergence: max Rhat =", max(all_tab$rhat, na.rm = TRUE),
    "| min ESS (non-cutpoint) =", min(all_tab$ess[!grepl("^cut", all_tab$param)], na.rm = TRUE), "\n")
saveRDS(draws, "output/bayes/m3_draws.rds")
