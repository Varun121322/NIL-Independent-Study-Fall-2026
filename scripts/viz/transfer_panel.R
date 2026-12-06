# Policy figure: players moving up from smaller programs, 2017-18 to 2025-26.
# Input: results/m7_transfer_panel.csv (from scripts/policy_transfer_panel.R). Output: figures/17_moving_up.png
suppressMessages(library(dplyr)); source("scripts/viz/theme_paper.R")
d <- read.csv("results/m7_transfer_panel.csv") |> mutate(lab = paste0(season - 1, "-", substr(season, 3, 4)))
p <- ggplot(d, aes(season, up_share_power_minutes)) +
  annotate("rect", xmin = 2021.5, xmax = 2026.4, ymin = -Inf, ymax = Inf, fill = col$grid, alpha = 0.6) +
  annotate("text", x = 2021.6, y = 0.29, label = "NIL and one-time transfers allowed", hjust = 0, size = 3.4, colour = col$text2) +
  geom_line(colour = col$blue, linewidth = 1) + geom_point(shape = 21, fill = col$blue, colour = col$surface, size = 3.2, stroke = 1) +
  geom_text(aes(label = scales::percent(up_share_power_minutes, 1)), vjust = -1.1, size = 3.5, colour = col$text) +
  scale_x_continuous(breaks = d$season, labels = d$lab) + scale_y_continuous(labels = scales::percent, limits = c(0, 0.3)) +
  labs(title = "Power programs increasingly rely on smaller schools",
       subtitle = "Share of power-conference minutes played by players in their first season after moving up from a non-power program.",
       x = NULL, y = "Share of Power-Conference Minutes",
       caption = "Data: Barttorvik player stats, 2015-16 to 2025-26. Power = ACC, Big Ten, Big 12, SEC, Big East, and the Pac-12 through 2023-24.") +
  theme_paper()
save(p, "17_moving_up.png", h = 5.2)
