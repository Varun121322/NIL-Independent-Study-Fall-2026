# Approximate 2025-26 player NIL values by allocating each team's NIL budget across its roster.
#
# Team budget: The Sideline's school-level MBB estimate, treated as the 2025-26 budget.
#   Teams with no Sideline estimate get a budget imputed from team strength + power conference.
# Player values:
#   1. Players with a publicly reported On3 2025-26 valuation are fixed at that value.
#   2. The rest of the budget is split across the remaining players in proportion to a weight:
#        weight = playing time x production x recruiting pedigree x On3 star rank
#      so stars and starters get more than bench players.
#   3. Every row carries a nil_source flag. These are approximations, not observed earnings.
#
# Inputs:  The Sideline xlsx, data/raw/barttorvik_players_2025_26.csv,
#          data/raw/barttorvik_pretourney_2022_2026.csv, data/raw/on3_anchors_2025_26.csv,
#          data/raw/on3_top100_preselection_2022_2026.csv
# Outputs: data/clean/player_data.csv, data/clean/team_data_2025_26.csv

suppressMessages({ library(readxl); library(dplyr) })
source("scripts/approx/name_utils.R")

FLOOR <- 5000          # minimum value for any rostered player on a team with a budget
ROUND_TO <- 1000

# ---- Team budgets ----
sideline <- read_excel("The_Sideline_Varun_Mittal_Academic_MBB_Data_2026-10-21.xlsx", "2025 School Estimates") |>
  transmute(team = to_bart(School), sideline_budget = `Men’s basketball estimate`)
bart_team <- read.csv("data/raw/barttorvik_pretourney_2022_2026.csv") |>
  filter(season == 2026) |>
  transmute(team, conference, adj_em = adj_oe - adj_de, power = conference %in% c("SEC", "B10", "B12", "ACC", "BE"))

players <- read.csv("data/raw/barttorvik_players_2025_26.csv")
teams <- players |> distinct(team, conf) |>
  left_join(bart_team, by = "team") |> left_join(sideline, by = "team") |>
  mutate(conference = coalesce(conference, conf), power = coalesce(power, conf %in% c("SEC", "B10", "B12", "ACC", "BE")))

# Impute missing budgets: log budget ~ adj. efficiency margin + power, fit on Sideline teams (excluding $0 academies)
fit <- lm(log(sideline_budget) ~ adj_em + power, data = filter(teams, sideline_budget > 0))
teams <- teams |>
  mutate(imputed = round(exp(predict(fit, newdata = teams)) / 25000) * 25000,
         team_budget = coalesce(sideline_budget, imputed),
         team_budget_source = ifelse(is.na(sideline_budget), "imputed_from_team_strength", "sideline_2025_snapshot")) |>
  select(team, conference, power, adj_em, team_budget, team_budget_source)

# ---- On3 signals ----
anchors <- read.csv("data/raw/on3_anchors_2025_26.csv") |> mutate(key = name_key(player))
on3_2026 <- read.csv("data/raw/on3_top100_preselection_2022_2026.csv") |>
  filter(season == 2026, is_enrolled %in% c("True", "TRUE", TRUE)) |>
  arrange(on3_rank) |> mutate(on3_college_rank = row_number(), key = name_key(name)) |>
  select(key, college_slug, on3_college_rank)

players <- players |>
  mutate(key = name_key(player)) |>
  left_join(anchors |> select(key, team, on3_value = on3_value), by = c("key", "team")) |>
  left_join(on3_2026 |> select(key, on3_college_rank) |> distinct(key, .keep_all = TRUE), by = "key") |>
  left_join(teams, by = "team")

# ---- Allocation weights ----
# On3 valuations run far below Sideline payroll budgets, so the 10 reported On3 values are not
# pinned in dollars (that would push their teammates above them). Instead they mark those players
# as top-of-market: max star multiplier, playing time judged preseason (injuries ignored), and a
# higher share cap. Everyone else is capped so no one outranks the reported national top earners.
MAX_SHARE <- 0.30      # max share of a team budget for most players
TOP10_SHARE <- 0.40    # max share for On3 national top-10 earners
MAX_OTHER <- 3.5e6     # absolute cap for players outside the On3 top 10
clamp <- function(x, lo, hi) pmin(pmax(x, lo), hi)

# Normalize weights to shares, enforcing a per-player cap and redistributing any excess
cap_shares <- function(w, cap) {
  s <- w / sum(w)
  for (i in 1:50) {
    over <- s > cap + 1e-12
    if (!any(over) || all(over | s >= cap)) break
    excess <- sum(s[over] - cap[over]); s[over] <- cap[over]
    free <- s < cap
    s[free] <- s[free] + excess * s[free] / sum(s[free])
  }
  s
}

players <- players |>
  mutate(
    w_time    = ifelse(!is.na(on3_value), pmax(min_pct / 100 + 0.10, 0.85),  # top-10: paid on preseason expectations
                       min_pct / 100 + 0.10),                                 # playing time (+ base: deals are set preseason)
    w_prod    = exp(0.05 * clamp(coalesce(bpm, -10), -10, 12)),               # +1 BPM ~ +5%
    w_recruit = 1 + 0.8 * pmax(0, (coalesce(recruit_pctile, 0) - 80) / 20)^2, # top recruits up to 1.8x
    w_star    = case_when(!is.na(on3_value) ~ 3,                              # On3 national top-10 earners
                          !is.na(on3_college_rank) ~ 1 + 1.5 * ((101 - on3_college_rank) / 100)^2,  # On3 top-100: up to 2.5x
                          TRUE ~ 1),
    weight    = w_time * w_prod * w_recruit * w_star
  ) |>
  group_by(team) |>
  mutate(
    pool      = pmax(team_budget - FLOOR * n() * (team_budget > 0), 0),
    cap       = ifelse(!is.na(on3_value), TOP10_SHARE, pmin(MAX_SHARE, (MAX_OTHER - FLOOR) / pmax(pool, 1))),
    nil_value = ifelse(team_budget == 0, 0, round((FLOOR + pool * cap_shares(weight, cap)) / ROUND_TO) * ROUND_TO),
    nil_source = case_when(
      team_budget == 0  ~ "zero_team_budget",
      !is.na(on3_value) ~ "approx_allocation_on3_top10_informed",
      team_budget_source == "imputed_from_team_strength" ~ "approx_allocation_imputed_budget",
      TRUE ~ "approx_allocation_sideline_budget"),
    share_of_team = nil_value / sum(nil_value)
  ) |>
  ungroup()

player_data <- players |>
  transmute(season = "2025-26", player, team, conference, class, role, height, gp, min_pct, mpg, pts, bpm,
            recruit_pctile, on3_college_rank, on3_reported_value = on3_value, nil_value, nil_source, share_of_team = round(share_of_team, 4),
            team_budget, team_budget_source, barttorvik_pid = pid) |>
  arrange(desc(nil_value))
write.csv(player_data, "data/clean/player_data.csv", row.names = FALSE)

gini <- function(x) { x <- sort(x); n <- length(x); if (sum(x) == 0) return(NA); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
team_data <- player_data |>
  arrange(team, desc(nil_value)) |>
  group_by(team, conference, team_budget, team_budget_source) |>
  summarise(n_players = n(), roster_total = sum(nil_value),
            top_player = first(player), top_value = first(nil_value),
            top1_share = first(nil_value) / sum(nil_value), top3_share = sum(head(nil_value, 3)) / sum(nil_value),
            gini = gini(nil_value), n_on3_top10 = sum(nil_source == "approx_allocation_on3_top10_informed"), .groups = "drop") |>
  mutate(season = "2025-26", .before = 1) |>
  arrange(desc(team_budget))
write.csv(team_data, "data/clean/team_data_2025_26.csv", row.names = FALSE)

cat("players:", nrow(player_data), "| teams:", nrow(team_data), "\n")
print(table(player_data$nil_source))
cat("On3 top-10 players placed:", sum(!is.na(player_data$on3_reported_value)), "/", nrow(anchors), "\n")
cat("teams by budget source:\n"); print(table(team_data$team_budget_source))
