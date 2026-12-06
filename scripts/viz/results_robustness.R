# Charts for the robustness / stars / policy results (models 3 and 4). Same visual system as story_2025_26.R.
# Inputs:  results/m3_*.csv, results/m4_*.csv
# Outputs: figures/06-09_*.png (tracked), and copies of output/story/01-05 into figures/

suppressMessages({ library(dplyr); library(ggplot2) })
dir.create("figures", showWarnings = FALSE)
source("scripts/viz/theme_paper.R")

# ---- 06: the tournament budget effect disappears without the four look-ahead teams ----
sc <- read.csv("results/m3_sample_checks.csv") |> filter(param == "log2_budget", grepl("^M2", model)) |>
  mutate(lab = recode(sample, full = "All 68 tournament teams", drop_imputed = "Without 4 imputed budgets",
                      drop_leak = "Without Houston, Florida, Tennessee, Michigan", drop_both = "Without both"),
         lab = factor(lab, levels = rev(lab)), hl = sample %in% c("drop_leak", "drop_both"))
p6 <- ggplot(sc, aes(mean, lab)) +
  geom_vline(xintercept = 0, colour = col$text2, linewidth = 0.4) +
  geom_errorbarh(aes(xmin = q025, xmax = q975, colour = hl), height = 0, linewidth = 1.6) +
  geom_point(aes(fill = hl), shape = 21, colour = col$surface, size = 4, stroke = 1) +
  geom_text(aes(x = q975, label = sprintf("  P(effect > 0) = %.2f", p_gt0)), hjust = 0, size = 3.3, colour = col$text2) +
  scale_colour_manual(values = c(`FALSE` = col$orange, `TRUE` = col$blue), guide = "none") +
  scale_fill_manual(values = c(`FALSE` = col$orange, `TRUE` = col$blue), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.5))) + scale_y_discrete(labels = scales::label_wrap(24)) +
  labs(title = "The small spending edge in March rests on four teams",
       subtitle = "Effect of doubling the NIL budget on how far a team goes, holding seed fixed (ordered probit, 95% interval).\nThe four dropped teams have Sideline notes that cite their 2025/2026 tournament runs, so their budgets may reflect hindsight.",
       x = "Budget Effect on Tournament Progress (Latent Scale, per Doubling)", y = NULL, caption = src_25) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p6, "06_tourney_budget_effect_sample_checks.png", h = 4.2)

# ---- 07: measurement error sensitivity, M1 ----
me <- read.csv("results/m3_measurement_error_grid.csv") |> filter(param == "log2_budget", grepl("^M1", model))
p7 <- ggplot(me, aes(sd_u, mean)) +
  geom_ribbon(aes(ymin = q025, ymax = q975), fill = col$blue, alpha = 0.15) +
  geom_line(colour = col$blue, linewidth = 1) +
  geom_point(colour = col$surface, fill = col$blue, shape = 21, size = 3.5, stroke = 1) +
  geom_text(aes(label = sprintf("%.1f", mean)), vjust = -1.3, size = 3.3, colour = col$text) +
  scale_x_continuous(breaks = me$sd_u, labels = function(x) sprintf("%.2f\n(x%.2f)", x, 2^x)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Noisier budget estimates mean money matters more, not less",
       subtitle = "Adjusted-efficiency gain per doubling of NIL budget, all D1, as the assumed error in the budget estimates grows.\nImputed budgets always carry their imputation error. Shaded band = 95% interval.",
       x = "Assumed Error in Log2 Budget (SD, and Typical Multiplicative Miss)", y = "Gain per Doubling", caption = src_25) +
  theme_story()
save(p7, "07_measurement_error_sensitivity.png", h = 4.4)

# ---- 08: stars, 2022-2026 ----
st <- read.csv("results/m4_star_s16_effect.csv")
stl <- bind_rows(transmute(st, seed, grp = "No On3 top-100 player", p = p_s16_no_star),
                 transmute(st, seed, grp = "Has an On3 top-100 player", p = p_s16_star)) |>
  mutate(seed_lab = factor(paste0(seed, " seed"), levels = paste0(rev(st$seed), " seed")))
p8 <- ggplot(stl, aes(p, seed_lab)) +
  geom_line(aes(group = seed_lab), colour = col$context, linewidth = 2) +
  geom_point(aes(fill = grp), shape = 21, colour = col$surface, size = 5, stroke = 1) +
  geom_text(aes(label = scales::percent(p, 1), hjust = ifelse(grp == "No On3 top-100 player", 1.6, -0.6)), size = 3.4, colour = col$text) +
  scale_fill_manual(values = c("No On3 top-100 player" = col$orange, "Has an On3 top-100 player" = col$blue), name = NULL,
                    breaks = c("Has an On3 top-100 player", "No On3 top-100 player")) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Same seed, deeper run: teams with an NIL star",
       subtitle = "Chance of reaching the Sweet 16, 2022-2026 tournaments (340 team-seasons), from an ordered robit\nwith seed and roster experience held fixed.",
       x = "P(Reach Sweet 16)", y = NULL, caption = src_on3) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p8, "08_star_effect_2022_2026.png", h = 4.8)

# ---- 09: cap counterfactual ----
cap <- read.csv("results/m4_cap_counterfactual.csv")
capl <- bind_rows(data.frame(lab = "No cap (2025-26)", gap = cap$gap_now[1], lo = NA, hi = NA),
                  transmute(cap, lab = paste0("Cap at ", money(cap), " (", teams_capped, " teams over)"), gap = gap_capped, lo = gap_lo90, hi = gap_hi90)) |>
  mutate(lab = factor(lab, levels = rev(lab)))
p9 <- ggplot(capl, aes(gap, lab)) +
  geom_col(fill = col$blue, width = 0.6) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, colour = col$text2, linewidth = 0.6, na.rm = TRUE) +
  geom_text(aes(x = 0, label = sprintf("  %.1f", gap)), hjust = 0, colour = col$surface, size = 3.5, fontface = "bold") +
  labs(title = "A spending cap would narrow, not close, the power-conference gap",
       subtitle = "Average adjusted-efficiency gap, power-conference teams minus everyone else, if MBB NIL budgets were capped.\nAssumes the cross-sectional budget slope (measurement-error model) is causal. Lines = 90% interval.",
       x = "Power vs. Non-Power Efficiency Gap (Points)", y = NULL, caption = src_25) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p9, "09_cap_counterfactual.png", h = 4.8)

cat("figures written:", paste(list.files("figures"), collapse = ", "), "\n")
