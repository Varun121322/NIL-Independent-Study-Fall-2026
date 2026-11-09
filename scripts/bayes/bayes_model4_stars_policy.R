# Stars across five tournaments, what a budget dollar buys, and a revenue-sharing-cap counterfactual
#   D. Q2 on real data, 2022-2026: does having an On3 top-100 NIL player (pre-Selection Sunday snapshot) predict
#      a deeper run than the seed implies? Independent of the approximated 2025-26 player split.
#   E. What a dollar buys: chain budget -> adj. efficiency margin (M1, measurement-error version, sd_u = 0.5)
#      -> seed (2022-26 seed vs adjEM model) -> P(Sweet 16) (model D), carrying full posterior uncertainty.
#   F. Policy: if MBB budgets were capped (e.g. at a revenue-sharing-sized slice), how much would the strength gap
#      between power and non-power programs narrow? Uses the M1 slope; assumes it is causal (strong assumption).
# Inputs:  data/raw/on3_top100_preselection_2022_2026.csv, data/raw/tourney_results_2022_2026.csv,
#          data/raw/barttorvik_pretourney_2022_2026.csv, data/clean/model_data_2025_26.csv, output/bayes/m3_draws.rds
# Outputs: results/m4_*.csv, data/clean/tourney_stars_2022_2026.csv

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
source("scripts/approx/name_utils.R")
set.seed(2027)

# ---------------- D. stars, 2022-2026 ----------------
tr <- read.csv("data/raw/tourney_results_2022_2026.csv")
bt <- read.csv("data/raw/barttorvik_pretourney_2022_2026.csv") |>
  transmute(season, team, adj_em = adj_oe - adj_de, experience, talent)
on3 <- read.csv("data/raw/on3_top100_preselection_2022_2026.csv") |> filter(is_enrolled %in% c("True", "TRUE"))

slugify <- function(x) gsub("-+", "-", gsub("[^a-z0-9]+", "-", tolower(sub(" St\\.$", " State", x))))
cands <- unique(c(tr$sr_slug, slugify(unique(bt$team))))
manual <- c("ole-miss-rebels" = "mississippi", "nc-state-wolfpack" = "north-carolina-state",
            "saint-marys-gaels" = "saint-marys-ca", "miami-hurricanes" = "miami-fl",
            "st-johns-red-storm" = "st-johns-ny", "florida-am-rattlers" = "florida-am")
on3$team_slug <- ifelse(on3$college_slug %in% names(manual), manual[on3$college_slug],
  sapply(on3$college_slug, function(s) { h <- cands[startsWith(s, paste0(cands, "-"))]; if (length(h)) h[which.max(nchar(h))] else NA }))
on3$on3_college_rank <- ave(on3$on3_rank, on3$season, FUN = rank)

star_team <- on3 |> group_by(season, team_slug) |>
  summarise(n_top100 = n(), best_college_rank = min(on3_college_rank),
            top_valuation = suppressWarnings(max(valuation, na.rm = TRUE)), .groups = "drop") |>
  mutate(top_valuation = ifelse(is.finite(top_valuation), top_valuation, NA))

dd <- tr |> mutate(team = to_bart(school)) |>
  left_join(bt, by = c("season", "team")) |>
  left_join(star_team, by = c("season", "sr_slug" = "team_slug")) |>
  mutate(n_top100 = coalesce(n_top100, 0L), has_star = n_top100 > 0,
         top25_star = coalesce(best_college_rank <= 25, FALSE),
         round_k = case_when(round_reached %in% c("First Four", "R64") ~ 1L, round_reached == "R32" ~ 2L,
                             round_reached == "S16" ~ 3L, TRUE ~ 4L))
cat("Team-seasons:", nrow(dd), "| missing Barttorvik join:", sum(is.na(dd$adj_em)), "\n")
print(table(season = dd$season, has_star = dd$has_star))
write.csv(dd, "data/clean/tourney_stars_2022_2026.csv", row.names = FALSE)

seed_mean <- dd |> group_by(seed) |> summarise(seed_wins = mean(wins))
desc <- dd |> left_join(seed_mean, by = "seed") |> mutate(excess = wins - seed_wins) |>
  group_by(has_star) |> summarise(n = n(), mean_seed = mean(seed), mean_wins = mean(wins),
                                  mean_excess_wins = mean(excess), .groups = "drop")
cat("\nRaw comparison (excess wins = wins minus the 2022-26 average for that seed):\n"); print(desc)
write.csv(desc, "results/m4_star_descriptive.csv", row.names = FALSE)

dm <- filter(dd, !is.na(experience))
ctr <- function(x) x - mean(x)
specs <- list(
  star_any   = cbind(seed = ctr(dm$seed), has_star = ctr(dm$has_star), experience = ctr(dm$experience)),
  star_top25 = cbind(seed = ctr(dm$seed), top25_star = ctr(dm$top25_star), experience = ctr(dm$experience)),
  n_stars    = cbind(seed = ctr(dm$seed), n_top100 = ctr(dm$n_top100), experience = ctr(dm$experience)),
  # is the star just a marker of a better team than its seed? control for pre-tournament adjEM too
  star_adjem = cbind(seed = ctr(dm$seed), has_star = ctr(dm$has_star), experience = ctr(dm$experience),
                     adj_em = ctr(dm$adj_em)))
d_rows <- list(); d_draws <- list()
for (nm in names(specs)) {
  ch <- run_chains(function() gibbs_oprobit_ext(dm$round_k, specs[[nm]], nu = "learn",
                                                    n_iter = 90000, burn = 15000, thin = 15))
  d_draws[[nm]] <- ch
  d_rows[[nm]] <- summarise_chains(ch, paste("D robit", nm), "2022-2026")
}
d_tab <- bind_rows(d_rows)
write.csv(d_tab, "results/m4_stars_2022_2026.csv", row.names = FALSE)
cat("\nStars model (ordered robit, n =", nrow(dm), "):\n")
print(d_tab |> filter(!grepl("^cut", param)) |> select(model, param, mean, q025, q975, p_gt0, ess, rhat) |>
        mutate(across(c(mean, q025, q975, p_gt0), ~ round(.x, 3))), row.names = FALSE)

# P(Sweet 16) with vs without a star at seeds 1/4/8 (spec star_any)
m <- as.matrix(d_draws$star_any)
star_eff <- bind_rows(lapply(c(1, 4, 8), function(s) {
  e0 <- m[, "seed"] * (s - mean(dm$seed)) - m[, "has_star"] * mean(dm$has_star)
  e1 <- e0 + m[, "has_star"]
  p0 <- 1 - pt(m[, "cut2"] - e0, m[, "nu"]); p1 <- 1 - pt(m[, "cut2"] - e1, m[, "nu"])
  data.frame(seed = s, p_s16_no_star = mean(p0), p_s16_star = mean(p1), diff = mean(p1 - p0),
             lo90 = quantile(p1 - p0, .05), hi90 = quantile(p1 - p0, .95), row.names = NULL)
}))
cat("\nP(Sweet 16+) with vs without an On3 top-100 player:\n"); print(star_eff |> mutate(across(-seed, ~ round(.x, 3))))
write.csv(star_eff, "results/m4_star_s16_effect.csv", row.names = FALSE)

# ---------------- E. what a dollar buys ----------------
m3 <- readRDS("output/bayes/m3_draws.rds")
b_budget <- as.matrix(m3$B[["0.5"]]$m1)[, "log2_budget"]           # adjEM per doubling, ME-corrected
# seed ~ adjEM among tournament teams, 2022-26 (Bayesian linear regression)
sd_ <- filter(dd, !is.na(adj_em))
Xs <- cbind(int = 1, adj_em = sd_$adj_em)
ch_seed <- gibbs_lm(sd_$seed, Xs, b0 = c(0, 0), S0 = diag(c(100, 10)^2), a = 1, b = 1)
b_seed <- as.matrix(ch_seed)[, "adj_em"]
# P(S16 | seed) from model D (no star, mean experience)
nd <- min(length(b_budget), length(b_seed), nrow(m))
idx <- function(k) sample(k, nd, replace = k < nd)
bb <- b_budget[idx(length(b_budget))]; bs <- b_seed[idx(length(b_seed))]; mm <- m[idx(nrow(m)), ]
team25 <- read.csv("data/clean/model_data_2025_26.csv") |> filter(in_tourney)
dollar <- bind_rows(lapply(c(2, 4, 6, 8, 10), function(s) {
  base_budget <- median(team25$team_budget[abs(team25$seed - s) <= 1])
  dseed <- bs * bb                                                    # seed lines per doubling (negative = better)
  e0 <- mm[, "seed"] * (s - mean(dm$seed)) - mm[, "has_star"] * mean(dm$has_star)
  e1 <- mm[, "seed"] * (s + dseed - mean(dm$seed)) - mm[, "has_star"] * mean(dm$has_star)
  p0 <- 1 - pt(mm[, "cut2"] - e0, mm[, "nu"]); p1 <- 1 - pt(mm[, "cut2"] - e1, mm[, "nu"])
  data.frame(seed = s, median_budget = base_budget, extra_cost = base_budget,
             seed_lines_gained = -mean(dseed), p_s16_base = mean(p0), p_s16_gain = mean(p1 - p0),
             gain_lo90 = quantile(p1 - p0, .05), gain_hi90 = quantile(p1 - p0, .95),
             cost_per_seed_line = base_budget / -mean(dseed),
             cost_per_pp_s16 = base_budget / (100 * mean(p1 - p0)), row.names = NULL)
}))
cat("\nWhat doubling the budget buys (via team strength -> seed), by current seed:\n")
print(dollar |> mutate(across(-seed, ~ signif(.x, 3))), row.names = FALSE)
cat("Seed lines per +1 adjEM:", round(mean(b_seed), 3), "| adjEM per doubling:", round(mean(b_budget), 2), "\n")
write.csv(dollar, "results/m4_what_a_dollar_buys.csv", row.names = FALSE)

# ---------------- F. policy: budget concentration and a cap counterfactual ----------------
all25 <- read.csv("data/clean/model_data_2025_26.csv")
gini <- function(x) { x <- sort(x); n <- length(x); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
conc <- data.frame(
  total_spend = sum(all25$team_budget), gini_across_teams = gini(all25$team_budget),
  power_share = sum(all25$team_budget[all25$power]) / sum(all25$team_budget),
  power_team_share = mean(all25$power),
  top25_share = sum(sort(all25$team_budget, decreasing = TRUE)[1:25]) / sum(all25$team_budget),
  tourney_teams_share = sum(all25$team_budget[all25$in_tourney]) / sum(all25$team_budget))
cat("\nSpending concentration, 2025-26:\n"); print(signif(conc, 3))
write.csv(conc, "results/m4_spend_concentration.csv", row.names = FALSE)

caps <- c(3e6, 5e6, 8e6, 12e6)
cap_rows <- lapply(caps, function(C) {
  shrink <- log2(all25$team_budget) - log2(pmin(all25$team_budget, C))
  gap_draws <- sapply(sample(b_budget, 2000), function(b) {
    em <- all25$adj_em - b * shrink
    c(gap = mean(em[all25$power]) - mean(em[!all25$power]), sd = sd(em),
      top_gap = mean(em[all25$in_tourney & all25$power]) - mean(em[all25$in_tourney & !all25$power]))
  })
  data.frame(cap = C, teams_capped = sum(all25$team_budget > C), power_teams_capped = sum(all25$team_budget > C & all25$power),
             gap_now = mean(all25$adj_em[all25$power]) - mean(all25$adj_em[!all25$power]),
             gap_capped = mean(gap_draws["gap", ]), gap_lo90 = quantile(gap_draws["gap", ], .05),
             gap_hi90 = quantile(gap_draws["gap", ], .95), sd_now = sd(all25$adj_em), sd_capped = mean(gap_draws["sd", ]),
             row.names = NULL)
})
cap_tab <- bind_rows(cap_rows)
cat("\nCap counterfactual: power vs non-power adjEM gap (assumes the M1 slope is causal):\n")
print(cap_tab |> mutate(across(-cap, ~ round(.x, 2))), row.names = FALSE)
write.csv(cap_tab, "results/m4_cap_counterfactual.csv", row.names = FALSE)
saveRDS(list(D = d_draws, seed = ch_seed), "output/bayes/m4_draws.rds")
