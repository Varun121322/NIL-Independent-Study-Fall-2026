# Charts for the robustness / stars / policy results (models 3 and 4). Same visual system as story_2025_26.R.
# Inputs:  results/m3_*.csv, results/m4_*.csv
# Outputs: figures/06-09_*.png (tracked), and copies of output/story/01-05 into figures/

suppressMessages({ library(dplyr); library(ggplot2) })
dir.create("figures", showWarnings = FALSE)
col <- list(surface = "#fcfcfb", text = "#0b0b0b", text2 = "#52514e", muted = "#8a8984",
            grid = "#e9e8e4", context = "#c9c7c1", blue = "#2a78d6", orange = "#eb6834")
src_25 <- "Data: The Sideline team NIL estimates (treated as 2025-26), Barttorvik T-Rank, Sports-Reference CBB."
src_on3 <- "Data: On3 NIL Valuations top-100 (Internet Archive snapshots before Selection Sunday), Barttorvik T-Rank, Sports-Reference CBB."
theme_story <- function() {
  theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = col$surface, colour = NA),
          panel.grid.major = element_line(colour = col$grid, linewidth = 0.3), panel.grid.minor = element_blank(),
          text = element_text(colour = col$text), axis.text = element_text(colour = col$text2),
          axis.title = element_text(colour = col$text2, size = 11),
          plot.title = element_text(face = "bold", size = 15),
          plot.subtitle = element_text(colour = col$text2, size = 11, margin = margin(b = 10)),
          plot.caption = element_text(colour = col$muted, size = 8.5, hjust = 0),
          plot.title.position = "plot", plot.caption.position = "plot",
          legend.position = "top", legend.justification = "left",
          strip.text = element_text(face = "bold", hjust = 0, size = 11), plot.margin = margin(16, 20, 12, 16))
}
save <- function(p, name, w = 10, h = 6) ggsave(file.path("figures", name), p, width = w, height = h, dpi = 200, bg = col$surface)
money <- function(x) paste0("$", ifelse(x >= 1e6, paste0(signif(x / 1e6, 2), "M"), paste0(round(x / 1e3), "K")))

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
  scale_colour_manual(values = c(`FALSE` = col$context, `TRUE` = col$blue), guide = "none") +
  scale_fill_manual(values = c(`FALSE` = col$text2, `TRUE` = col$blue), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.45))) +
  labs(title = "The small spending edge in March rests on four teams",
       subtitle = "Effect of doubling the NIL budget on how far a team goes, holding seed fixed (ordered probit, 95% interval).\nThe four dropped teams have Sideline notes that cite their 2025/2026 tournament runs, so their budgets may reflect hindsight.",
       x = "Budget effect on the latent tournament-progress scale (per doubling)", y = NULL, caption = src_25) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p6, "06_tourney_budget_effect_sample_checks.png", h = 5)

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
       x = "Assumed error sd in log2 budget (and the typical multiplicative miss)", y = "adjEM points per doubling", caption = src_25) +
  theme_story()
save(p7, "07_measurement_error_sensitivity.png", h = 5.5)

# ---- 08: stars, 2022-2026 ----
st <- read.csv("results/m4_star_s16_effect.csv")
stl <- bind_rows(transmute(st, seed, grp = "No On3 top-100 player", p = p_s16_no_star),
                 transmute(st, seed, grp = "Has an On3 top-100 player", p = p_s16_star)) |>
  mutate(seed_lab = factor(paste0(seed, " seed"), levels = paste0(rev(st$seed), " seed")))
p8 <- ggplot(stl, aes(p, seed_lab)) +
  geom_line(aes(group = seed_lab), colour = col$context, linewidth = 2) +
  geom_point(aes(fill = grp), shape = 21, colour = col$surface, size = 5, stroke = 1) +
  geom_text(aes(label = scales::percent(p, 1), hjust = ifelse(grp == "No On3 top-100 player", 1.6, -0.6)), size = 3.4, colour = col$text) +
  scale_fill_manual(values = c("No On3 top-100 player" = col$context, "Has an On3 top-100 player" = col$blue), name = NULL,
                    breaks = c("Has an On3 top-100 player", "No On3 top-100 player")) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Same seed, deeper run: teams with an NIL star",
       subtitle = "Chance of reaching the Sweet 16, 2022-2026 tournaments (340 team-seasons), from an ordered robit\nwith seed and roster experience held fixed.",
       x = "P(reach Sweet 16)", y = NULL, caption = src_on3) +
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
       x = "Power minus non-power adjEM (points)", y = NULL, caption = src_25) +
  theme_story() + theme(panel.grid.major.y = element_blank())
save(p9, "09_cap_counterfactual.png", h = 4.8)

file.copy(list.files("output/story", full.names = TRUE), "figures", overwrite = TRUE)
cat("figures written:", paste(list.files("figures"), collapse = ", "), "\n")
