# Charts for the policy levers and the pre-registered 2027 forecast (model 5). Same visual system as results_robustness.R.
# Inputs:  results/m5_marginal_dollar.csv, results/m5_policy_levers.csv, results/m5_forecast_2027.csv
# Outputs: figures/10_marginal_dollar.png, figures/11_policy_levers.png, figures/12_forecast_2027.png

suppressMessages({ library(dplyr); library(ggplot2) })
source("scripts/viz/theme_paper.R")

# ---- 10: diminishing returns ----
md <- read.csv("results/m5_marginal_dollar.csv") |> tidyr::pivot_wider(names_from = slope, values_from = adjem_per_1m)
p10 <- ggplot(md, aes(budget)) +
  geom_ribbon(aes(ymin = short_run, ymax = long_run), fill = col$blue, alpha = 0.15) +
  geom_line(aes(y = cross_section_me), colour = col$blue, linewidth = 1) +
  geom_point(aes(y = cross_section_me), shape = 21, fill = col$blue, colour = col$surface, size = 3.2, stroke = 1) +
  geom_text(data = filter(md, budget %in% c(5e5, 1e6, 5e6, 2e7)),
            aes(y = cross_section_me, label = sprintf("%.1f", cross_section_me)), vjust = -1.1, size = 3.4, colour = col$text) +
  scale_x_log10(labels = money, breaks = c(2.5e5, 5e5, 1e6, 2e6, 5e6, 1e7, 2e7)) +
  labs(title = "The same $1M buys about 14 times more at a $1M program than at a $20M one",
       subtitle = "Gain in adjusted efficiency margin from one extra $1M, by current MBB NIL budget.\nLine = cross-sectional slope corrected for measurement error; band = one-season (low) to long-run (high) effect from the persistence model.",
       x = "Current Men's Basketball NIL Budget (Log Scale)", y = "Efficiency Gain per Extra $1M", caption = src_25) +
  theme_story()
save(p10, "10_marginal_dollar.png", h = 5.4)

# ---- 11: policy levers ----
pl <- read.csv("results/m5_policy_levers.csv") |> filter(slope == "cross_section_me", policy != "Status quo")
gap0 <- 22.0357
pl <- pl |> mutate(closed = gap0 - gap, closed_lo = gap0 - gap_hi, closed_hi = gap0 - gap_lo,
                   kind = ifelse(grepl("cap", policy), "Removes money (cap)", "Moves money (tax or floor)"),
                   cost = ifelse(grepl("cap", policy), paste0(money(1000.9e6 - total_spend), " removed"), paste0(money(moved), " moved")),
                   policy = factor(policy, levels = policy[order(closed)]))
p11 <- ggplot(pl, aes(closed, policy)) +
  geom_errorbarh(aes(xmin = closed_lo, xmax = closed_hi, colour = kind), height = 0, linewidth = 1.6, alpha = 0.45) +
  geom_point(aes(fill = kind), shape = 21, colour = col$surface, size = 4.2, stroke = 1) +
  geom_text(aes(x = closed_hi, label = paste0("  ", sprintf("%.1f", closed), " pts  ·  ", cost)), hjust = 0, size = 3.3, colour = col$text2) +
  scale_colour_manual(values = c("Removes money (cap)" = col$orange, "Moves money (tax or floor)" = col$blue), name = NULL) +
  scale_fill_manual(values = c("Removes money (cap)" = col$orange, "Moves money (tax or floor)" = col$blue), name = NULL) +
  scale_x_continuous(limits = c(0, 10.5), expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Moving money down the ladder closes the gap almost as well as capping it",
       subtitle = "How much of the 22-point power vs non-power efficiency gap each policy closes (2025-26 field).\nAssumes the budget slope is causal. Lines = 90% interval.",
       x = "Gap Closed (Efficiency Points)", y = NULL, caption = src_25) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p11, "11_policy_levers.png", h = 5)

# ---- 12: 2027 forecast ----
fc <- read.csv("results/m5_forecast_2027.csv") |> slice_head(n = 25) |>
  mutate(lab = paste0(team, ifelse(n_on3_stars > 0, paste0("  (", n_on3_stars, "★)"), "")),
         lab = factor(lab, levels = rev(lab)), star = ifelse(n_on3_stars > 0, "Has an On3 top-100 player", "No On3 top-100 player"))
p12 <- ggplot(fc, aes(proj_adjem, lab)) +
  geom_errorbarh(aes(xmin = proj_lo, xmax = proj_hi, colour = star), height = 0, linewidth = 1.4, alpha = 0.45) +
  geom_point(aes(x = adj_em_2026), shape = 124, size = 3.5, colour = col$muted) +
  geom_point(aes(fill = star), shape = 21, colour = col$surface, size = 3.6, stroke = 1) +
  geom_text(aes(x = proj_hi, label = sprintf("  S16 %d%%", round(100 * p_s16))), hjust = 0, size = 3.1, colour = col$text2) +
  scale_colour_manual(values = c("Has an On3 top-100 player" = col$orange, "No On3 top-100 player" = col$blue), name = NULL) +
  scale_fill_manual(values = c("Has an On3 top-100 player" = col$orange, "No On3 top-100 player" = col$blue), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.12))) +
  labs(title = "Pre-registered: the 2027 top 25 by projected strength",
       subtitle = "Projected 2026-27 adjEM (dot, 80% interval) from last season's rating plus the 2026-27 NIL budget. Tick = 2025-26 rating.\nS16 = pre-season probability of reaching the Sweet 16 via projected seed and the 2022-26 star model. Frozen 2026-11-22.",
       x = "Projected Adjusted Efficiency Margin", y = NULL,
       caption = "Data: Barttorvik T-Rank 2025-26; The Sideline 2026-27 roster snapshot (2026-10-05); On3 NIL top-100 (Internet Archive, 2026-11-16).") +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p12, "12_forecast_2027.png", h = 8)

# ---- 13: the arms race in reported (EADA) dollars ----
pan <- read.csv("data/clean/eada_panel_2017_2025.csv")
ar <- pan |> group_by(season, grp = ifelse(power, "Power-conference programs", "Everyone else")) |>
  summarise(med = median(mbb_expense), .groups = "drop") |> mutate(grp = factor(grp, levels = c("Power-conference programs", "Everyone else")))
p13 <- ggplot(ar, aes(season, med / 1e6, colour = grp)) +
  annotate("rect", xmin = 2021.5, xmax = 2025.4, ymin = -Inf, ymax = Inf, fill = col$grid, alpha = 0.6) +
  annotate("text", x = 2021.6, y = 15.2, label = "NIL era (from July 2021)", hjust = 0, size = 3.4, colour = col$text2) +
  geom_line(linewidth = 1) +
  geom_point(shape = 21, aes(fill = grp), colour = col$surface, size = 3, stroke = 1) +
  geom_text(data = filter(ar, season %in% c(2019, 2025)), aes(label = money(med)), vjust = -1, size = 3.3, colour = col$text, show.legend = FALSE) +
  scale_colour_manual(values = c("Power-conference programs" = col$orange, "Everyone else" = col$blue), name = NULL) +
  scale_fill_manual(values = c("Power-conference programs" = col$orange, "Everyone else" = col$blue), name = NULL) +
  scale_x_continuous(breaks = 2017:2025) + scale_y_continuous(labels = function(x) paste0("$", x, "M"), limits = c(0, 16)) +
  labs(title = "Program spending is growing faster at power schools",
       subtitle = "Median men's basketball spending a school reported to the federal government, by season (tournament year).\nInstitutional money only: coaches, staff, scholarships, travel, recruiting. Collective NIL is not in these filings. The 2021 dip is the COVID season.",
       x = NULL, y = "Median Spending", caption = src_eada) +
  theme_story()
save(p13, "13_arms_race_eada.png", h = 3.9)

# ---- 14: do the estimates track the real filings? ----
m25 <- read.csv("data/clean/model_data_2025_26.csv")
source("scripts/approx/name_utils.R")
v <- pan |> filter(season == 2025) |> mutate(team = to_bart(school)) |>
  inner_join(m25 |> select(team, team_budget, team_budget_source), by = "team") |>
  mutate(src = factor(ifelse(team_budget_source == "sideline_2025_snapshot", "Sideline estimate", "Imputed by our model (from team strength)"), levels = c("Sideline estimate", "Imputed by our model (from team strength)")))
r <- with(filter(v, src == "Sideline estimate"), cor(log(team_budget), log(mbb_expense)))
lab_pts <- v |> filter(team %in% c("Kentucky", "Duke", "Indiana", "Gonzaga"))
p14 <- ggplot(v, aes(mbb_expense, team_budget)) +
  geom_point(aes(fill = src), shape = 21, colour = col$surface, size = 2.6, stroke = 0.5, alpha = 0.9) +
  geom_smooth(data = filter(v, src == "Sideline estimate"), method = "lm", se = FALSE, colour = col$text2, linewidth = 0.6, formula = y ~ x) +
  ggrepel::geom_text_repel(aes(label = ifelse(team %in% lab_pts$team, team, "")), max.overlaps = Inf, size = 3.1, colour = col$text, seed = 3, min.segment.length = 0.2, segment.colour = col$muted, segment.size = 0.3, box.padding = 0.35, point.padding = 0.25) +
  scale_x_log10(labels = money, expand = expansion(mult = c(0.03, 0.06))) + scale_y_log10(labels = money) +
  scale_fill_manual(values = c("Sideline estimate" = col$blue, "Imputed by our model (from team strength)" = col$aqua), name = NULL) +
  labs(title = "NIL estimates line up with real program spending",
       subtitle = "Each dot is a program. x = 2024-25 men's basketball program spending reported to the Dept. of Education (real, but not NIL).\ny = 2025-26 NIL budget used in our models (The Sideline estimate, or our imputation where The Sideline had none).",
       x = "Reported Program Spending, EADA 2024-25 (Log Scale)", y = "NIL Budget Used in Models (Log Scale)",
       caption = "Data: EADA (U.S. Dept. of Education); The Sideline market estimate (2026-10-05); imputation: scripts/approx/build_player_data.R.") +
  theme_story()
save(p14, "14_sideline_vs_eada.png", h = 6.2)

# ---- 15: the portal is where the money goes ----
tt <- read.csv("results/m6_transfer_team.csv") |> mutate(grp = factor(ifelse(power, "Power conference", "Everyone else"), levels = c("Power conference", "Everyone else")))
tm <- read.csv("results/m6_transfer_model.csv") |> filter(param == "log2_budget", grepl("^Transfer", model))
lab15 <- c("Indiana", "Memphis", "UCF", "Kentucky", "Duke", "Michigan", "Harvard", "Houston")
p15 <- ggplot(tt, aes(team_budget, transfer_min_share)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = col$navy, fill = col$navy, alpha = 0.08, linewidth = 0.8) +
  geom_point(aes(fill = grp), shape = 21, colour = col$surface, size = 2.6, stroke = 0.5, alpha = 0.9) +
  ggrepel::geom_text_repel(data = filter(tt, team %in% lab15), aes(label = team), size = 3.1, colour = col$text, seed = 3, min.segment.length = 0.2, segment.colour = col$muted, segment.size = 0.3, box.padding = 0.35, point.padding = 0.25) +
  scale_fill_manual(values = c("Power conference" = col$orange, "Everyone else" = col$blue), name = NULL) +
  guides(fill = guide_legend(override.aes = list(size = 3.6))) +
  scale_x_log10(labels = money, breaks = c(1e5, 3e5, 1e6, 3e6, 1e7, 2e7), expand = expansion(mult = c(0.03, 0.1))) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  coord_cartesian(clip = "off") +
  labs(title = "Bigger NIL budgets are spent in the transfer portal",
       subtitle = sprintf("Share of each team's 2025-26 minutes played by players who transferred in that season. Each doubling of the NIL budget\ngoes with about +%.1f percentage points more minutes from transfers (95%% interval %.1f to %.1f), holding conference tier fixed.",
                          tm$mean, tm$q025, tm$q975),
       x = "Men's Basketball NIL Budget, 2025-26 (Log Scale)", y = "Minutes Played by Incoming Transfers",
       caption = "Data: Barttorvik player stats 2024-25 and 2025-26 (players matched by Barttorvik ID); The Sideline NIL estimates plus our imputations.") +
  theme_paper()
save(p15, "15_transfer_share_budget.png", h = 6.2)

# ---- 16: the pipeline ----
up <- read.csv("results/m6_transfer_upmove.csv") |> mutate(bpm_bin = factor(bpm_bin, levels = bpm_bin))
p16 <- ggplot(up, aes(bpm_bin, share_up)) +
  geom_col(aes(fill = share_up), width = 0.66) +
  geom_text(aes(label = scales::percent(share_up, 1)), vjust = -0.6, size = 3.6, fontface = "bold", colour = col$navy) +
  geom_text(aes(y = 0, label = paste0(n_up, " of ", n)), vjust = 1.6, size = 3.1, colour = col$text2) +
  scale_fill_gradient(low = col$ramp[4], high = col$ramp[1], guide = "none") +
  scale_y_continuous(labels = scales::percent, limits = c(-0.05, 0.78), breaks = seq(0, 0.75, 0.25)) +
  labs(title = "Better mid-major players are more likely to move up",
       subtitle = "Players who left a non-power program after 2024-25 and played Division I in 2025-26: share who moved to a power-conference program,\nby how good they were in their last season (box plus-minus). Counts under each bar.",
       x = "Box Plus-Minus at Previous School, 2024-25", y = "Share Who Moved Up",
       caption = "Data: Barttorvik player stats 2024-25 and 2025-26. Power = ACC, Big Ten, Big 12, SEC, Big East.") +
  theme_paper() + theme(panel.grid.major.x = element_blank())
save(p16, "16_transfer_pipeline.png", h = 4.6)
