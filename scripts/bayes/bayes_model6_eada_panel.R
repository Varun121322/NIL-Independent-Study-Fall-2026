# The real-data pillar: federally reported men's basketball spending (EADA), 2016-17 to 2024-25.
# Every number here is a filing a school made to the U.S. Department of Education. Nothing is estimated or imputed.
# EADA covers institutional spending (coaches, staff, scholarships, travel, recruiting, operations). It does NOT
# include collective / third-party NIL, so it measures the part of the arms race schools pay for themselves.
#   K. Validation: how well does The Sideline's 2025-26 NIL estimate track each school's real 2024-25 EADA spending?
#   L. Within-program panel: when a program raises its own basketball spending, does it get better? Team random
#      intercepts + season effects, 2017-2025 (n ~ 3,150 program-seasons). Also the same slope before vs after NIL (July 2021).
#   M. March on real money: ordered robit on round reached ~ seed + log2 spending, 2017-2025 tournaments (8 brackets).
#   N. The arms race in real dollars: spending inequality and the power vs non-power ratio, by season.
# Inputs:  data/raw/eada/eada_mbb_d1_2017_2025.csv, data/raw/eada/eada_sr_crosswalk.csv, data/raw/sr_ratings_2017_2026.csv,
#          data/raw/tourney_results_2017_2021.csv, data/raw/tourney_results_2022_2026.csv, data/clean/model_data_2025_26.csv
# Outputs: data/clean/eada_panel_2017_2025.csv, results/m6_*.csv, output/bayes/m6_draws.rds

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
source("scripts/approx/name_utils.R")
set.seed(2027)

power_confs <- c("ACC", "Big Ten", "Big 12", "SEC", "Pac-12", "Big East")
e  <- read.csv("data/raw/eada/eada_mbb_d1_2017_2025.csv")
cw <- read.csv("data/raw/eada/eada_sr_crosswalk.csv")
sr <- read.csv("data/raw/sr_ratings_2017_2026.csv")
pan <- e |> inner_join(cw, by = "unitid") |>
  group_by(season, sr_slug) |> summarise(mbb_expense = sum(mbb_expense), mbb_revenue = sum(mbb_revenue),
                                          institution = first(institution), unitid = first(unitid), .groups = "drop") |>
  inner_join(sr |> select(season, sr_slug, school, conf, srs, wins, losses), by = c("season", "sr_slug")) |>
  filter(mbb_expense > 0, !is.na(srs)) |>
  mutate(power = conf %in% power_confs, post_nil = season >= 2022, log2_exp = log2(mbb_expense))
cat("Panel:", nrow(pan), "program-seasons,", n_distinct(pan$sr_slug), "programs\n"); print(table(pan$season))
write.csv(pan, "data/clean/eada_panel_2017_2025.csv", row.names = FALSE)

# ---------------- K. validate The Sideline against EADA ----------------
m25 <- read.csv("data/clean/model_data_2025_26.csv")
v <- pan |> filter(season == 2025) |> mutate(team = to_bart(school)) |>
  inner_join(m25 |> select(team, team_budget, team_budget_source, adj_em), by = "team")
vo <- filter(v, team_budget_source == "sideline_2025_snapshot")
fitK <- lm(log2(team_budget) ~ log2_exp, data = vo)
K_tab <- data.frame(
  n_matched = nrow(v), n_sideline_observed = nrow(vo),
  cor_log_all = cor(log(v$team_budget), log(v$mbb_expense)),
  cor_log_observed = cor(log(vo$team_budget), log(vo$mbb_expense)),
  elasticity = unname(coef(fitK)[2]), r2 = summary(fitK)$r.squared,
  median_ratio_sideline_to_eada = median(vo$team_budget / vo$mbb_expense),
  cor_eada_adjem = cor(v$log2_exp, v$adj_em), cor_sideline_adjem = cor(log2(v$team_budget), v$adj_em))
cat("\nK. Sideline 2025-26 estimate vs EADA 2024-25 reported spending:\n"); print(signif(K_tab, 3))
write.csv(K_tab, "results/m6_sideline_vs_eada.csv", row.names = FALSE)

# ---------------- L. within-program panel ----------------
yrs <- sort(unique(pan$season))
Yd <- sapply(yrs[-1], function(y) as.numeric(pan$season == y)); colnames(Yd) <- paste0("y", yrs[-1])
xc <- pan$log2_exp - mean(pan$log2_exp)
# Mundlak device: adding each program's mean spending (and mean of the interaction) makes the random-intercept
# slope a pure within-program slope, i.e. the Bayesian analogue of a two-way fixed-effects estimate.
xbar <- ave(xc, pan$sr_slug); xpost <- xc * pan$post_nil; xpbar <- ave(xpost, pan$sr_slug)
L_specs <- list(
  pooled_all   = list(X = cbind(log2_exp = xc, power = as.numeric(pan$power), Yd), g = rep(1, nrow(pan))),
  within_all   = list(X = cbind(log2_exp = xc, prog_mean_log2_exp = xbar, Yd), g = pan$sr_slug),
  within_prepost = list(X = cbind(log2_exp = xc, log2_exp_x_post = xpost, prog_mean_log2_exp = xbar, prog_mean_x_post = xpbar, Yd),
                        g = pan$sr_slug))
L_draws <- list(); L_rows <- list()
for (nm in names(L_specs)) {
  sp <- L_specs[[nm]]
  if (nm == "pooled_all") {
    X <- cbind(int = 1, sp$X)
    ch <- run_chains(function() gibbs_lm(pan$srs, X, b0 = rep(0, ncol(X)), S0 = diag(20^2, ncol(X)), a = 1, b = 1))
  } else {
    ch <- run_chains(function() gibbs_hier(pan$srs, sp$X, sp$g, a_k = 1, b_k = 25, n_iter = 6000, burn = 1000))
  }
  L_draws[[nm]] <- ch
  L_rows[[nm]] <- summarise_chains(ch, paste("L", nm), "2017-2025")
}
L_tab <- bind_rows(L_rows)
# slope after NIL = pre slope + interaction
mp <- as.matrix(L_draws$within_prepost); post_slope <- mp[, "log2_exp"] + mp[, "log2_exp_x_post"]
L_tab <- bind_rows(L_tab, data.frame(model = "L within_prepost", season = "2022-2025", param = "log2_exp_post_slope",
  mean = mean(post_slope), sd = sd(post_slope), q025 = quantile(post_slope, .025), q975 = quantile(post_slope, .975),
  p_gt0 = mean(post_slope > 0), ess = NA, rhat = NA, row.names = NULL))
# frequentist two-way fixed-effects cross-check
fe <- lm(srs ~ log2_exp + factor(sr_slug) + factor(season), data = pan)
fe_pp <- lm(srs ~ log2_exp + log2_exp:post_nil + factor(sr_slug) + factor(season), data = pan)
L_tab <- bind_rows(L_tab,
  data.frame(model = "L two-way FE (OLS)", season = "2017-2025", param = c("log2_exp", "log2_exp_pre", "log2_exp_x_post"),
             mean = c(coef(fe)["log2_exp"], coef(fe_pp)["log2_exp"], coef(fe_pp)["log2_exp:post_nilTRUE"]),
             sd = c(summary(fe)$coef["log2_exp", 2], summary(fe_pp)$coef["log2_exp", 2], summary(fe_pp)$coef["log2_exp:post_nilTRUE", 2])) |>
    mutate(q025 = mean - 1.96 * sd, q975 = mean + 1.96 * sd))
cat("\nL. SRS per doubling of reported MBB spending:\n")
print(L_tab |> filter(grepl("log2_exp", param)) |> select(model, param, mean, q025, q975, p_gt0, rhat) |>
        mutate(across(c(mean, q025, q975, p_gt0), ~ round(.x, 3))), row.names = FALSE)
write.csv(L_tab, "results/m6_within_program.csv", row.names = FALSE)

# ---------------- M. March on real money ----------------
tr <- bind_rows(read.csv("data/raw/tourney_results_2017_2021.csv"), read.csv("data/raw/tourney_results_2022_2026.csv")) |>
  filter(season <= 2025) |>
  mutate(round_k = case_when(round_reached %in% c("First Four", "R64") ~ 1L, round_reached == "R32" ~ 2L,
                             round_reached == "S16" ~ 3L, TRUE ~ 4L))
tm <- tr |> inner_join(pan |> select(season, sr_slug, log2_exp, mbb_expense, srs, power), by = c("season", "sr_slug"))
cat("\nM. Tournament team-seasons with EADA spending:", nrow(tm), "of", nrow(tr), "\n")
ctr <- function(x) x - mean(x)
M_specs <- list(
  seed_spend = cbind(seed = ctr(tm$seed), log2_exp = ctr(tm$log2_exp)),
  seed_spend_srs = cbind(seed = ctr(tm$seed), log2_exp = ctr(tm$log2_exp), srs = ctr(tm$srs)),
  seed_spend_prepost = cbind(seed = ctr(tm$seed), log2_exp = ctr(tm$log2_exp),
                             log2_exp_x_post = ctr(tm$log2_exp) * (tm$season >= 2022), post = ctr(tm$season >= 2022)))
M_draws <- list(); M_rows <- list()
old <- if (file.exists("output/bayes/m6_draws.rds") && Sys.getenv("RERUN_M") != "1") readRDS("output/bayes/m6_draws.rds")$M else NULL
for (nm in names(M_specs)) {
  if (!is.null(old[[nm]])) { M_draws[[nm]] <- old[[nm]]; M_rows[[nm]] <- summarise_chains(old[[nm]], paste("M robit", nm), "2017-2025"); next }
  ch <- run_chains(function() gibbs_oprobit_ext(tm$round_k, M_specs[[nm]], nu = "learn", n_iter = 60000, burn = 10000, thin = 10))
  M_draws[[nm]] <- ch; M_rows[[nm]] <- summarise_chains(ch, paste("M robit", nm), "2017-2025")
}
M_tab <- bind_rows(M_rows)
cat("Ordered robit on round reached:\n")
print(M_tab |> filter(!grepl("^cut", param)) |> select(model, param, mean, q025, q975, p_gt0, ess, rhat) |>
        mutate(across(c(mean, q025, q975, p_gt0), ~ round(.x, 3))), row.names = FALSE)
write.csv(M_tab, "results/m6_tourney_eada.csv", row.names = FALSE)

# ---------------- N. the arms race in reported dollars ----------------
gini <- function(x) { x <- sort(as.numeric(x)); n <- length(x); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
N_tab <- pan |> group_by(season) |>
  summarise(programs = n(), total_spend = sum(mbb_expense), median_spend = median(mbb_expense),
            power_median = median(mbb_expense[power]), nonpower_median = median(mbb_expense[!power]),
            power_to_nonpower = power_median / nonpower_median, power_share = sum(mbb_expense[power]) / sum(mbb_expense),
            top25_share = sum(sort(mbb_expense, decreasing = TRUE)[1:25]) / sum(mbb_expense),
            gini = gini(mbb_expense), .groups = "drop")
cat("\nN. Reported MBB spending by season:\n")
print(N_tab |> mutate(across(c(total_spend, median_spend, power_median, nonpower_median), ~ signif(.x / 1e6, 3)),
                      across(c(power_to_nonpower, power_share, top25_share, gini), ~ round(.x, 3))))
# growth: pre-NIL (2017->2021) vs NIL era (2021->2025), median program, power vs not
g <- pan |> filter(season %in% c(2017, 2021, 2025)) |> group_by(sr_slug) |> filter(n() == 3) |> ungroup() |>
  group_by(power = power, season) |> summarise(med = median(mbb_expense), .groups = "drop") |>
  tidyr::pivot_wider(names_from = season, values_from = med, names_prefix = "s") |>
  mutate(growth_2017_2021 = s2021 / s2017 - 1, growth_2021_2025 = s2025 / s2021 - 1)
print(g)
write.csv(N_tab, "results/m6_arms_race.csv", row.names = FALSE)
write.csv(g, "results/m6_growth.csv", row.names = FALSE)
saveRDS(list(L = L_draws, M = M_draws), "output/bayes/m6_draws.rds")

# P(Sweet 16) at seeds 2/4/8 for a program at the field's median spending vs one spending twice as much (real-data model M)
mm <- as.matrix(M_draws$seed_spend)
s16 <- bind_rows(lapply(c(2, 4, 8), function(s) {
  e0 <- mm[, "seed"] * (s - mean(tm$seed)) + mm[, "log2_exp"] * (median(tm$log2_exp) - mean(tm$log2_exp))
  e1 <- e0 + mm[, "log2_exp"]
  p0 <- 1 - pt(mm[, "cut2"] - e0, mm[, "nu"]); p1 <- 1 - pt(mm[, "cut2"] - e1, mm[, "nu"])
  data.frame(seed = s, p_s16_median_spend = mean(p0), p_s16_double = mean(p1), diff = mean(p1 - p0),
             lo90 = quantile(p1 - p0, .05), hi90 = quantile(p1 - p0, .95), row.names = NULL)
}))
cat("\nP(Sweet 16): median-spending program vs. one spending twice as much, same seed (EADA, 2017-2025):\n"); print(s16, digits = 3)
write.csv(s16, "results/m6_tourney_s16_by_spend.csv", row.names = FALSE)
