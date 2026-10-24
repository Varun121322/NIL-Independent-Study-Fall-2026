# Story charts for the 2025-26 NIL analysis
# Inputs:  data/clean/model_data_2025_26.csv, data/clean/player_data.csv,
#          output/bayes/m2_posterior_summary_2025_26.csv, output/bayes/m2_draws_2025_26.rds,
#          data/raw/tourney_results_2022_2026.csv
# Outputs: output/story/01-05_*.png

suppressMessages({ library(dplyr); library(tidyr); library(ggplot2) })
dir.create("output/story", recursive = TRUE, showWarnings = FALSE)

# ---- Palette (validated: dataviz reference palette, light mode) ----
col <- list(surface = "#fcfcfb", text = "#0b0b0b", text2 = "#52514e", muted = "#8a8984",
            grid = "#e9e8e4", context = "#c9c7c1",
            blue = "#2a78d6", orange = "#eb6834",
            ramp = c("#0d366b", "#1c5cab", "#3987e5", "#86b6ef"))   # ordinal: dark = top earner
source_note <- "Data: The Sideline team estimates (treated as 2025-26), approximated player values, Barttorvik, Sports-Reference."

theme_story <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = col$surface, colour = NA),
          panel.grid.major = element_line(colour = col$grid, linewidth = 0.3),
          panel.grid.minor = element_blank(),
          text = element_text(colour = col$text),
          axis.text = element_text(colour = col$text2),
          axis.title = element_text(colour = col$text2, size = 11),
          plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(colour = col$text2, size = 11, margin = margin(b = 10)),
          plot.caption = element_text(colour = col$muted, size = 8.5, hjust = 0),
          plot.title.position = "plot", plot.caption.position = "plot",
          legend.position = "top", legend.justification = "left",
          strip.text = element_text(face = "bold", hjust = 0, size = 11),
          plot.margin = margin(16, 20, 12, 16))
}
money <- function(x) paste0("$", ifelse(x >= 1e6, paste0(signif(x / 1e6, 2), "M"), paste0(round(x / 1e3), "K")))
save <- function(p, name, w = 10, h = 6.5) ggsave(file.path("output/story", name), p, width = w, height = h, dpi = 200, bg = col$surface)

d <- read.csv("data/clean/model_data_2025_26.csv")
players <- read.csv("data/clean/player_data.csv")
post <- read.csv("output/bayes/m2_posterior_summary_2025_26.csv")
draws <- readRDS("output/bayes/m2_draws_2025_26.rds")
seed_avg <- read.csv("data/raw/tourney_results_2022_2026.csv") |> group_by(seed) |> summarise(seed_wins = mean(wins))
d <- d |> left_join(seed_avg, by = "seed") |> mutate(wins_above_seed = wins - seed_wins)
b1 <- post |> filter(model == "M1 adjEM (top1_share)", param == "log2_budget")

# ---- 01: Money buys a stronger team ----
lab1 <- c("Kentucky", "Duke", "Connecticut", "Tennessee", "BYU", "Villanova", "Arizona")
p1 <- ggplot(d, aes(team_budget, adj_em)) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = col$text2, linewidth = 0.6, linetype = "22") +
  geom_point(data = filter(d, !in_tourney), colour = col$context, size = 1.8, alpha = 0.8) +
  geom_point(data = filter(d, in_tourney), colour = col$surface, fill = col$blue, shape = 21, size = 2.6, stroke = 0.6) +
  geom_text(data = filter(d, team %in% lab1), aes(label = team), colour = col$text, size = 3.1, hjust = -0.15, vjust = 0.4) +
  geom_point(data = filter(d, team == "Michigan"), colour = col$orange, size = 4.2, shape = 21, stroke = 1.2) +
  geom_text(data = filter(d, team == "Michigan"), aes(label = "Michigan, 2026 champion"), colour = col$text, fontface = "bold",
            size = 3.2, hjust = 1.08, vjust = -0.6) +
  annotate("text", x = 1.3e5, y = 37, hjust = 0, size = 3.4, colour = col$blue, fontface = "bold", label = "● NCAA tournament team") +
  annotate("text", x = 1.3e5, y = 33.5, hjust = 0, size = 3.4, colour = col$muted, label = "● Other Division I team") +
  scale_x_log10(labels = money, breaks = c(1e5, 3e5, 1e6, 3e6, 1e7, 2e7), expand = expansion(mult = c(0.03, 0.1))) +
  coord_cartesian(clip = "off") +
  labs(title = "Money buys a better team",
       subtitle = sprintf("Each doubling of a program's NIL budget goes with about +%.1f points of efficiency margin (95%% interval %.1f to %.1f),\neven comparing teams within the same conference.", b1$mean, b1$q025, b1$q975),
       x = "Men's basketball NIL budget, 2025-26 (log scale)", y = "Pre-tournament adjusted efficiency margin",
       caption = paste(source_note, "362 teams; service academies ($0) excluded.")) +
  theme_story()
save(p1, "01_money_buys_strength.png")

# ---- 02: Inside the roster: how the 16 biggest budgets are split ----
top16 <- d |> arrange(desc(team_budget)) |> slice_head(n = 16) |> pull(team)
split <- players |> filter(team %in% top16) |> group_by(team) |> arrange(desc(nil_value), .by_group = TRUE) |>
  mutate(slot = case_when(row_number() == 1 ~ "Top player", row_number() == 2 ~ "2nd", row_number() == 3 ~ "3rd", TRUE ~ "Rest of roster")) |>
  group_by(team, slot) |> summarise(share = sum(share_of_team), .groups = "drop") |>
  left_join(d |> select(team, team_budget, top1_share, round_reached), by = "team") |>
  left_join(players |> group_by(team) |> slice_max(nil_value, n = 1, with_ties = FALSE) |> select(team, top_name = player), by = "team") |>
  mutate(slot = factor(slot, levels = rev(c("Top player", "2nd", "3rd", "Rest of roster"))),
         team_lab = paste0(team, "  ", money(team_budget)),
         team_lab = reorder(team_lab, top1_share))
p2 <- ggplot(split, aes(share, team_lab, fill = slot)) +
  geom_col(width = 0.72, colour = col$surface, linewidth = 0.5) +
  geom_text(data = filter(split, slot == "Top player"), aes(x = 1.01, label = paste0(top_name, " (", round(100 * top1_share), "%)")),
            hjust = 0, size = 3, colour = col$text2) +
  scale_fill_manual(values = setNames(rev(col$ramp), levels(split$slot)), breaks = c("Top player", "2nd", "3rd", "Rest of roster"), name = NULL) +
  scale_x_continuous(labels = scales::percent, breaks = seq(0, 1, .25), expand = expansion(mult = c(0, 0.32))) +
  labs(title = "Inside the roster: star-heavy vs. balanced",
       subtitle = "Share of each team's NIL budget going to its top three players, for the 16 biggest budgets.\nSorted by how much the single top player takes.",
       x = "Share of team NIL budget", y = NULL,
       caption = paste(source_note, "Player splits are approximations, not reported contracts.")) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p2, "02_inside_the_roster.png", h = 7)

# ---- 03: In March, the seed does the work ----
lab3 <- c("Kentucky", "Duke", "Gonzaga", "Villanova", "Iowa", "Connecticut", "BYU", "Tennessee")
lab3_left <- c("Michigan")
lab3_above <- c("Texas")
dt <- filter(d, in_tourney)
p3 <- ggplot(dt, aes(team_budget, wins_above_seed)) +
  geom_hline(yintercept = 0, colour = col$text2, linewidth = 0.4) +
  geom_point(colour = col$surface, fill = col$blue, shape = 21, size = 2.8, stroke = 0.6) +
  geom_text(data = filter(dt, team %in% lab3), aes(label = paste0(team, " (", seed, ")")), size = 3.1,
            colour = col$text, hjust = -0.15) +
  geom_text(data = filter(dt, team %in% lab3_left), aes(label = paste0(team, " (", seed, ")")), size = 3.1,
            colour = col$text, hjust = 1.15) +
  geom_text(data = filter(dt, team %in% lab3_above), aes(label = paste0(team, " (", seed, ")")), size = 3.1,
            colour = col$text, vjust = -1) +
  annotate("text", x = 2.2e5, y = 3.3, hjust = 0, size = 3.3, colour = col$text2, label = "Won more than a typical team with that seed") +
  annotate("text", x = 2.2e5, y = -1.9, hjust = 0, size = 3.3, colour = col$text2, label = "Won less than expected for its seed") +
  scale_x_log10(labels = money, breaks = c(3e5, 1e6, 3e6, 1e7, 2e7), expand = expansion(mult = c(0.03, 0.12))) +
  coord_cartesian(clip = "off") +
  labs(title = "In March, the seed does the work",
       subtitle = "2026 tournament: wins above what a team with the same seed typically gets (2022-26 average).\nBig budgets show no clear tendency to beat their seed. Label shows seed.",
       x = "NIL budget, 2025-26 (log scale)", y = "Tournament wins above seed expectation",
       caption = source_note) +
  theme_story()
save(p3, "03_march_seed_does_the_work.png")

# ---- 04: Posterior effects ----
eff <- post |> filter(model %in% c("M1 adjEM (top1_share)", "M2 round (top1_share)"), param %in% c("log2_budget", "conc_10pts", "seed")) |>
  mutate(panel = ifelse(grepl("^M1", model), "Team strength (all D1)\nefficiency-margin points", "Tournament run (68 teams)\nordered probit scale, given seed"),
         term = recode(param, log2_budget = "Budget doubles", conc_10pts = "Top player's share +10 pts", seed = "Seed one line worse"),
         term = factor(term, levels = rev(c("Budget doubles", "Top player's share +10 pts", "Seed one line worse"))),
         p_lab = sprintf("P(> 0) = %.2f", p_gt0))
m_all <- c(draws$top1_share$m1[, c("log2_budget", "conc_10pts")] |> as.data.frame() |> pivot_longer(everything()) |> mutate(panel = unique(eff$panel)[1]) |> list(),
           draws$top1_share$m2[, c("log2_budget", "conc_10pts", "seed")] |> as.data.frame() |> pivot_longer(everything()) |> mutate(panel = unique(eff$panel)[2]) |> list()) |> bind_rows()
q80 <- m_all |> group_by(panel, name) |> summarise(lo80 = quantile(value, .1), hi80 = quantile(value, .9), .groups = "drop") |> rename(param = name)
eff <- left_join(eff, q80, by = c("panel", "param"))
p4 <- ggplot(eff, aes(y = term)) +
  geom_vline(xintercept = 0, colour = col$text2, linewidth = 0.4) +
  geom_linerange(aes(xmin = q025, xmax = q975), colour = col$blue, linewidth = 0.7) +
  geom_linerange(aes(xmin = lo80, xmax = hi80), colour = col$blue, linewidth = 2.2) +
  geom_point(aes(x = mean), shape = 21, fill = col$surface, colour = col$blue, size = 3, stroke = 1.2) +
  geom_text(aes(x = pmax(q975, 0), label = p_lab), hjust = -0.2, size = 3.1, colour = col$text2) +
  facet_wrap(~panel, scales = "free_x") +
  scale_x_continuous(expand = expansion(mult = c(0.08, 0.45))) +
  labs(title = "What the Bayesian models say",
       subtitle = "Posterior means with 80% (thick) and 95% (thin) credible intervals.\nMoney and star concentration clearly go with stronger teams, but once the seed is known, neither reliably predicts a deeper run.",
       x = "Effect size", y = NULL,
       caption = paste(source_note, "Gibbs samplers, 4 chains, all R-hat <= 1.003.\nCaution: the top-player share is partly built from player production, so its link to team strength is partly by construction.")) +
  theme_story() + theme(panel.grid.major.y = element_blank(), panel.spacing = unit(2, "lines"))
save(p4, "04_posterior_effects.png", h = 5.2)

# ---- 05: What it means: Sweet 16 odds ----
m2 <- draws$top1_share$m2; ctr <- draws$top1_share$centers
grid <- expand.grid(budget = exp(seq(log(2e6), log(16e6), length.out = 40)), top1 = c(0.15, 0.30), seed = c(1, 4, 8))
grid <- bind_cols(grid, t(sapply(seq_len(nrow(grid)), function(i) {
  eta <- m2[, "log2_budget"] * (log2(grid$budget[i]) - ctr["budget"]) + m2[, "conc_10pts"] * (grid$top1[i] - ctr["conc"]) * 10 +
         m2[, "seed"] * (grid$seed[i] - ctr["seed"])
  p <- 1 - pnorm(m2[, "cut2"] - eta); c(p = mean(p), lo = unname(quantile(p, .1)), hi = unname(quantile(p, .9)))
}))) |>
  mutate(roster = ifelse(top1 == 0.15, "Balanced (top player 15%)", "Star-heavy (top player 30%)"),
         seed_lab = factor(paste0(seed, "-seed"), levels = c("1-seed", "4-seed", "8-seed")))
ends <- grid |> group_by(seed_lab, roster) |> slice_max(budget, n = 1)
p5 <- ggplot(grid, aes(budget, p, colour = roster, fill = roster)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.9) +
  geom_text(data = filter(ends, seed_lab == "1-seed"), aes(label = ifelse(top1 == .3, "Star-heavy", "Balanced")),
            hjust = 1, vjust = ifelse(filter(ends, seed_lab == "1-seed")$top1 == .3, -1.2, 2.2), size = 3.1, show.legend = FALSE) +
  facet_wrap(~seed_lab) +
  scale_colour_manual(values = c(col$blue, col$orange), name = NULL) +
  scale_fill_manual(values = c(col$blue, col$orange), name = NULL) +
  scale_x_log10(labels = money, breaks = c(2e6, 4e6, 8e6, 16e6)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "What it means: Sweet 16 odds",
       subtitle = "Model-implied chance of reaching the Sweet 16. Moving from a $2M to a $16M budget, or from a balanced\nto a star-heavy roster, shifts the odds modestly and uncertainly; moving from a 1-seed to an 8-seed changes everything.",
       x = "NIL budget (log scale)", y = "P(reach Sweet 16)",
       caption = paste0(source_note, "\nBands show 80% credible intervals. One season (68 teams), so intervals are wide.")) +
  theme_story()
save(p5, "05_sweet16_odds.png", h = 5.6)

cat("Charts written to output/story/\n")
