# 2025-26 Bayesian models: team NIL budget and how it is split across the roster
#   Q1 (spending):     does a bigger NIL budget go with a stronger team / deeper tournament run?
#   Q2 (distribution): do star-heavy rosters (high top-player share) do better or worse than balanced ones?
# Models
#   M1: adj. efficiency margin ~ log2(budget) + top-player share + conference random intercepts (all D1)
#   M2: ordered probit on round reached ~ log2(budget) + top-player share + seed (tournament teams)
#   Sensitivity: both models with the roster Gini coefficient in place of top-player share
# Inputs:  data/clean/team_data_2025_26.csv, data/raw/barttorvik_pretourney_2022_2026.csv,
#          data/raw/tourney_results_2022_2026.csv
# Outputs: data/clean/model_data_2025_26.csv, output/bayes/m2_*.csv (summaries + posterior draws)

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
source("scripts/approx/name_utils.R")
set.seed(2026)

team <- read.csv("data/clean/team_data_2025_26.csv")
bart <- read.csv("data/raw/barttorvik_pretourney_2022_2026.csv") |>
  filter(season == 2026) |> transmute(team, adj_em = adj_oe - adj_de, barthag)
tourney <- read.csv("data/raw/tourney_results_2022_2026.csv") |>
  filter(season == 2026) |> transmute(team = to_bart(school), seed, round_reached, wins)

round_levels <- c("First Four/R64", "R32", "Sweet 16", "Elite 8+")
d <- team |>
  inner_join(bart, by = "team") |>
  left_join(tourney, by = "team") |>
  mutate(power = conference %in% c("SEC", "B10", "B12", "ACC", "BE"),
         log2_budget = log2(pmax(team_budget, 1e5)),          # $0 academies floored at $100k
         in_tourney = !is.na(seed),
         round_k = case_when(round_reached %in% c("First Four", "R64") ~ 1L, round_reached == "R32" ~ 2L,
                             round_reached == "S16" ~ 3L, !is.na(round_reached) ~ 4L),
         round_label = factor(round_levels[round_k], levels = round_levels)) |>
  filter(team_budget > 0)                                    # drop $0-budget academies (no roster split to measure)
write.csv(d, "data/clean/model_data_2025_26.csv", row.names = FALSE)
cat("D1 teams:", nrow(d), "| tournament teams:", sum(d$in_tourney), "\n")
print(table(d$round_label))

std <- function(x) (x - mean(x)) / sd(x)
results <- list(); draws <- list()

for (conc in c("top1_share", "gini")) {
  # ---- M1: all D1, conference random intercepts ----
  X1 <- cbind(log2_budget = d$log2_budget - mean(d$log2_budget),
              conc_10pts  = (d[[conc]] - mean(d[[conc]])) * 10)   # per +10 percentage points of concentration
  ch1 <- run_chains(function() gibbs_hier(d$adj_em, X1, d$conference))
  results[[paste("M1", conc)]] <- summarise_chains(ch1, paste0("M1 adjEM (", conc, ")"), "2025-26")

  # ---- M2: tournament teams, ordered probit ----
  dt <- filter(d, in_tourney)
  X2 <- cbind(log2_budget = dt$log2_budget - mean(dt$log2_budget),
              conc_10pts  = (dt[[conc]] - mean(dt[[conc]])) * 10,
              seed        = dt$seed - mean(dt$seed))
  ch2 <- run_chains(function() gibbs_oprobit(dt$round_k, X2))
  results[[paste("M2", conc)]] <- summarise_chains(ch2, paste0("M2 round (", conc, ")"), "2025-26")

  draws[[conc]] <- list(m1 = as.matrix(ch1), m2 = as.matrix(ch2),
                        centers = c(budget = mean(dt$log2_budget), conc = mean(dt[[conc]]), seed = mean(dt$seed)))
}

post <- bind_rows(results)
write.csv(post, "output/bayes/m2_posterior_summary_2025_26.csv", row.names = FALSE)
cat("\n== Posterior summaries ==\n")
print(post |> filter(!grepl("^cut|^mu$", param)) |> mutate(across(c(mean, sd, q025, q975), ~ round(.x, 3))), row.names = FALSE)

# ---- What it means: P(reach Sweet 16+) for hypothetical tournament teams (main spec: top1_share) ----
m2 <- draws$top1_share$m2; ctr <- draws$top1_share$centers
p_s16 <- function(budget, top1, seed) {
  eta <- m2[, "log2_budget"] * (log2(budget) - ctr["budget"]) + m2[, "conc_10pts"] * (top1 - ctr["conc"]) * 10 +
         m2[, "seed"] * (seed - ctr["seed"])
  1 - pnorm(m2[, "cut2"] - eta)                     # P(round >= Sweet 16)
}
scen <- expand.grid(seed = c(1, 4, 8), budget = c(3e6, 6e6, 12e6), top1 = c(0.15, 0.30))
scen <- cbind(scen, t(mapply(function(s, b, t1) { p <- p_s16(b, t1, s); c(p_mean = mean(p), lo = quantile(p, .1), hi = quantile(p, .9)) },
                             scen$seed, scen$budget, scen$top1)))
names(scen)[4:6] <- c("p_s16", "p10", "p90")
write.csv(scen, "output/bayes/m2_scenarios_s16_2025_26.csv", row.names = FALSE)
cat("\n== P(reach Sweet 16) by seed, budget, top-player share (posterior mean [80% interval]) ==\n")
print(scen |> mutate(across(c(p_s16, p10, p90), ~ round(.x, 2))), row.names = FALSE)

saveRDS(draws, "output/bayes/m2_draws_2025_26.rds")
