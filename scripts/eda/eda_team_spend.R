# EDA: team-level NIL spending (The Sideline) vs. team strength and NCAA tournament results
# Inputs: Sideline xlsx (project root), data/raw/tourney_results_2022_2026.csv,
#         data/raw/barttorvik_pretourney_2022_2026.csv
# Outputs: data/clean/team_spend_2025_2026.csv, output/eda/*.png, printed summaries

suppressMessages({
  library(readxl); library(dplyr); library(tidyr); library(ggplot2)
})

sideline_file <- "The_Sideline_Varun_Mittal_Academic_MBB_Data_2026-10-21.xlsx"
dir.create("data/clean", showWarnings = FALSE)
dir.create("output/eda", recursive = TRUE, showWarnings = FALSE)

# ---- Name crosswalk: map every source to Barttorvik team names ----
to_bart <- function(x) {
  manual <- c(
    "UConn" = "Connecticut", "UNC" = "North Carolina", "Miami (FL)" = "Miami FL",
    "Miami (OH)" = "Miami OH", "St. John's (NY)" = "St. John's", "Ole Miss" = "Mississippi",
    "NC State" = "N.C. State", "Pitt" = "Pittsburgh", "Loyola (IL)" = "Loyola Chicago",
    "McNeese" = "McNeese St.", "Grambling" = "Grambling St.", "Omaha" = "Nebraska Omaha",
    "Saint Francis (PA)" = "Saint Francis", "California Baptist" = "Cal Baptist",
    "Queens (NC)" = "Queens", "Queens University" = "Queens",
    "Texas A&M–Corpus Christi" = "Texas A&M Corpus Chris", "Corpus Christi" = "Texas A&M Corpus Chris",
    "FDU" = "Fairleigh Dickinson", "College of Charleston" = "Charleston",
    "USF" = "South Florida", "Louisiana (Lafayette)" = "Louisiana",
    "Saint Bonaventure" = "St. Bonaventure", "Sam Houston" = "Sam Houston St.",
    "NC Central" = "North Carolina Central", "NC A&T" = "North Carolina A&T",
    "Bethune-Cookman" = "Bethune Cookman", "Gardner-Webb" = "Gardner Webb",
    "SE Missouri State" = "Southeast Missouri St.", "SE Louisiana" = "Southeastern Louisiana",
    "American University" = "American", "UIC" = "Illinois Chicago",
    "UTRGV" = "UT Rio Grande Valley", "Seattle University" = "Seattle",
    "IUPUI" = "IU Indy", "Bryant University" = "Bryant"
  )
  ifelse(x %in% names(manual), manual[x], sub("^Cal State ", "Cal St. ", sub(" State$", " St.", x)))
}

# ---- Load ----
s25 <- read_excel(sideline_file, "2025 School Estimates") |>
  rename(espn_id = `ESPN school ID`, school_sideline = School, conf_sideline = Conference,
         mbb_est = `Men’s basketball estimate`, note = `Historical note`,
         allsport_est = `All-sport estimate`) |>
  mutate(team = to_bart(school_sideline))
players <- read_excel(sideline_file, "Current Players") |>
  rename(school_sideline = School, value = `Estimated value`, basis = `Value basis`) |>
  mutate(team = to_bart(school_sideline))
bart <- read.csv("data/raw/barttorvik_pretourney_2022_2026.csv")
tourney <- read.csv("data/raw/tourney_results_2022_2026.csv") |> mutate(team = to_bart(school))

cat("Bart names in N.C. State form? ", "N.C. State" %in% bart$team, "\n")
cat("Unmatched Sideline -> Bart:", paste(setdiff(s25$team, bart$team), collapse = ", "), "\n")
cat("Unmatched tourney -> Bart:", paste(setdiff(tourney$team, bart$team), collapse = ", "), "\n\n")

# ---- 1. Timing / leakage audit of the "2025" school file ----
outcome_words <- "champion|Final Four|Elite Eight|Sweet 16|2025|2026|Flagg|Dybantsa"
cat("== Notes that reference results or specific seasons ==\n")
print(as.data.frame(s25 |> filter(grepl(outcome_words, note)) |> select(school_sideline, mbb_est, note)))

# ---- 2. Team-season table (all D1 teams, 2025 & 2026) ----
seed_exp <- tourney |> filter(!first_four | wins > 0) |>   # historical mean wins by seed, 2022-26
  group_by(seed) |> summarise(seed_mean_wins = mean(wins), .groups = "drop")

team <- bart |> filter(season %in% c(2025, 2026)) |>
  mutate(adj_em = adj_oe - adj_de) |>
  inner_join(s25 |> select(team, espn_id, mbb_est, note), by = "team") |>
  left_join(tourney |> select(season, team, seed, wins_t = wins, round_reached, first_four), by = c("season", "team")) |>
  left_join(seed_exp, by = "seed") |>
  mutate(in_tourney = !is.na(seed),
         log_spend = log10(pmax(mbb_est, 1e5)),          # floor service academies ($0) at $100k
         excess_wins = wins_t - seed_mean_wins,
         power = conference %in% c("SEC", "B10", "B12", "ACC", "BE"))
write.csv(team, "data/clean/team_spend_2025_2026.csv", row.names = FALSE)

cat("\n== Coverage ==\n")
print(team |> group_by(season) |> summarise(d1_teams = n(), tourney_teams = sum(in_tourney)))
cat("2025 tourney teams without Sideline estimate:",
    paste(setdiff(tourney$team[tourney$season == 2025], team$team[team$season == 2025]), collapse = ", "), "\n")

cat("\n== Spending distribution (Sideline 2025 MBB estimate, $M) ==\n")
print(summary(s25$mbb_est / 1e6))
print(team |> filter(season == 2025) |> group_by(power) |>
        summarise(n = n(), median_M = median(mbb_est) / 1e6, p90_M = quantile(mbb_est, .9) / 1e6))
cat("Distinct values:", n_distinct(s25$mbb_est), "of", nrow(s25), "| share that are round $50k multiples:",
    mean(s25$mbb_est %% 5e4 == 0), "\n")

# ---- 3. Spend vs. strength and results ----
cor_tab <- team |> group_by(season) |>
  summarise(
    r_adjEM_all   = cor(log_spend, adj_em),
    r_talent_all  = cor(log_spend, talent),
    r_exper_all   = cor(log_spend, experience),
    r_adjEM_P5    = cor(log_spend[power], adj_em[power]),
    r_seed_T      = cor(log_spend[in_tourney], seed[in_tourney]),
    r_wins_T      = cor(log_spend[in_tourney], wins_t[in_tourney]),
    r_excess_T    = cor(log_spend[in_tourney], excess_wins[in_tourney], use = "complete"),
    .groups = "drop")
cat("\n== Correlations with log10(spend) ==\n"); print(as.data.frame(cor_tab), digits = 2)

cat("\n== OLS sketches (frequentist baseline for the Bayesian models) ==\n")
for (yr in c(2025, 2026)) {
  d <- filter(team, season == yr)
  cat("\n-- season", yr, ": adj_em ~ log_spend + power (all D1)\n")
  print(round(coef(summary(lm(adj_em ~ log_spend + power, d))), 3))
  dt <- filter(d, in_tourney)
  cat("-- season", yr, ": tourney wins ~ log_spend + seed (n =", nrow(dt), ")\n")
  print(round(coef(summary(lm(wins_t ~ log_spend + seed, dt))), 3))
  cat("-- season", yr, ": tourney wins ~ log_spend + barthag\n")
  print(round(coef(summary(lm(wins_t ~ log_spend + barthag, dt))), 3))
}

cat("\n== Top-spending tournament teams vs. result ==\n")
print(as.data.frame(team |> filter(in_tourney) |> arrange(season, desc(mbb_est)) |>
  group_by(season) |> slice_head(n = 12) |>
  select(season, team, spend_M = mbb_est, seed, wins_t, round_reached) |>
  mutate(spend_M = spend_M / 1e6)))

# ---- 4. Player snapshot (2026-27 rosters): within-team distribution ----
gini <- function(x) { x <- sort(x); n <- length(x); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
roster <- players |> filter(!is.na(value)) |> group_by(team) |>
  arrange(desc(value), .by_group = TRUE) |>
  summarise(n_players = n(), roster_total = sum(value), top1_share = value[1] / sum(value),
            top3_share = sum(head(value, 3)) / sum(value), gini = gini(value),
            n_distinct_vals = n_distinct(value), any_anchor = any(basis == "Public anchor"), .groups = "drop") |>
  left_join(s25 |> select(team, mbb_est), by = "team") |>
  left_join(bart |> filter(season == 2026) |> transmute(team, adj_em_2026 = adj_oe - adj_de), by = "team")

cat("\n== Player snapshot: roster distribution measures (", nrow(roster), "teams) ==\n")
print(summary(roster |> select(n_players, roster_total, top1_share, top3_share, gini)))
cat("cor(roster_total, Sideline 2025 school est):", round(cor(log(roster$roster_total), log(pmax(roster$mbb_est, 1e5)), use = "complete"), 2), "\n")
cat("cor(roster_total, top1_share):", round(cor(log(roster$roster_total), roster$top1_share), 2), "\n")
cat("cor(roster_total, gini):", round(cor(log(roster$roster_total), roster$gini), 2), "\n")
cat("cor(gini, 2026 adj_em):", round(cor(roster$gini, roster$adj_em_2026, use = "complete"), 2), "\n")
cat("Ratio roster_total / school est, quantiles:\n")
print(quantile(roster$roster_total / roster$mbb_est, c(.1, .25, .5, .75, .9), na.rm = TRUE))

# Is the within-team split a fixed template? Compare rank-share curves across teams
rank_share <- players |> filter(!is.na(value)) |> group_by(team) |>
  arrange(desc(value), .by_group = TRUE) |>
  mutate(rank = row_number(), share = value / sum(value), total = sum(value)) |> ungroup() |>
  mutate(tier = cut(total, quantile(total, c(0, .5, .9, 1)), labels = c("bottom 50%", "50-90%", "top 10%"), include.lowest = TRUE))
cat("\nMean share by roster rank (top 5) and team-spend tier:\n")
print(as.data.frame(rank_share |> filter(rank <= 5) |> group_by(tier, rank) |>
  summarise(mean_share = round(mean(share), 3), sd_share = round(sd(share), 3), .groups = "drop") |>
  pivot_wider(names_from = rank, values_from = c(mean_share, sd_share))))
write.csv(roster, "data/clean/roster_distribution_2026_27.csv", row.names = FALSE)

# ---- 5. Figures ----
theme_set(theme_minimal(base_size = 11))
ggsave("output/eda/01_spend_distribution.png", width = 7, height = 4,
  ggplot(team |> filter(season == 2025), aes(mbb_est / 1e6, fill = power)) +
    geom_histogram(bins = 40) + scale_x_log10() +
    labs(x = "Sideline 2025 MBB NIL estimate ($M, log scale)", y = "Teams", fill = "Power conf."))
ggsave("output/eda/02_spend_vs_adjEM.png", width = 9, height = 4,
  ggplot(team, aes(mbb_est / 1e6, adj_em, colour = power)) + geom_point(alpha = .6) +
    geom_smooth(aes(group = 1), method = "lm", colour = "black", se = FALSE) +
    scale_x_log10() + facet_wrap(~season) +
    labs(x = "NIL estimate ($M, log)", y = "Pre-tourney adj. efficiency margin"))
ggsave("output/eda/03_spend_vs_tourney.png", width = 9, height = 4,
  ggplot(filter(team, in_tourney), aes(mbb_est / 1e6, excess_wins)) +
    geom_hline(yintercept = 0, linetype = 2) + geom_jitter(width = 0, height = .1, alpha = .7) +
    geom_smooth(method = "lm", se = TRUE) + scale_x_log10() + facet_wrap(~season) +
    labs(x = "NIL estimate ($M, log)", y = "Tourney wins minus seed expectation"))
ggsave("output/eda/04_roster_rank_shares.png", width = 7, height = 4,
  ggplot(filter(rank_share, rank <= 12), aes(rank, share, group = team)) +
    geom_line(alpha = .08) + facet_wrap(~tier) +
    labs(x = "Player rank within roster", y = "Share of roster NIL", title = "2026-27 player snapshot"))
cat("\nFigures written to output/eda/\n")
