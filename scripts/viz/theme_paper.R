# Shared visual system for every figure in the paper. Source this from each viz script.
# Palette: validated dataviz reference palette (light mode). Slots 1-3 (blue, orange, aqua) pass all-pairs CVD checks,
# so any chart may use up to three categorical colours. Titles in deep navy; text in neutral inks.

suppressMessages({ library(ggplot2) })
dir.create("figures", showWarnings = FALSE)

col <- list(surface = "#ffffff", panel = "#ffffff", text = "#0b0b0b", text2 = "#52514e", muted = "#8a8984",
            grid = "#e3e6ea", context = "#c9c7c1", navy = "#0d366b",
            blue = "#2a78d6", orange = "#eb6834", aqua = "#1baf7a",
            ramp = c("#0d366b", "#1c5cab", "#3987e5", "#86b6ef"))   # ordinal blues, dark = most

theme_paper <- function() {
  theme_minimal(base_size = 12, base_family = "Helvetica") +
    theme(plot.background = element_rect(fill = col$surface, colour = NA),
          panel.background = element_rect(fill = col$panel, colour = NA),
          panel.grid.major = element_line(colour = col$grid, linewidth = 0.4),
          panel.grid.minor = element_blank(),
          text = element_text(colour = col$text),
          axis.text = element_text(colour = col$text2, size = 10),
          axis.title = element_text(colour = col$text2, size = 11, face = "bold"),
          axis.title.x = element_text(margin = margin(t = 8)), axis.title.y = element_text(margin = margin(r = 8)),
          plot.title = element_text(face = "bold", size = 14, colour = col$navy, margin = margin(b = 8)),
          plot.subtitle = element_text(colour = col$text2, size = 10.5, lineheight = 1.15, margin = margin(t = 2, b = 12)),
          plot.caption = element_text(colour = col$muted, size = 8, hjust = 0, lineheight = 1.1, margin = margin(t = 10)),
          plot.title.position = "plot", plot.caption.position = "plot",
          legend.position = "top", legend.justification = "left", legend.location = "plot", legend.text = element_text(size = 10, colour = col$text2),
          legend.key = element_rect(fill = NA, colour = NA), legend.margin = margin(0, 0, 4, 0),
          strip.text = element_text(face = "bold", hjust = 0, size = 11, colour = col$navy),
          strip.background = element_rect(fill = NA, colour = NA),
          plot.margin = margin(16, 20, 12, 16))
}
theme_story <- theme_paper   # old name, kept so older scripts still run

# Charts print at about 6 inches wide, so they are drawn at 7.5 to keep text readable. Subtitles and source notes
# are dropped from the image: that detail lives in the figure captions in paper/paper.Rmd.
save <- function(p, name, w = 10, h = 6) {
  p <- p + labs(title = paste(strwrap(p$labels$title, 62), collapse = "\n"), subtitle = NULL, caption = NULL)
  ggsave(file.path("figures", name), p, width = 0.75 * w, height = 0.75 * h, dpi = 300, bg = col$surface)
}
money <- function(x) paste0("$", ifelse(x >= 1e6, paste0(signif(x / 1e6, 2), "M"), paste0(round(x / 1e3), "K")))

src_25 <- "Data: The Sideline team NIL estimates (treated as 2025-26), Barttorvik T-Rank, Sports-Reference CBB."
src_on3 <- "Data: On3 NIL Valuations top-100 (Internet Archive snapshots before Selection Sunday), Barttorvik T-Rank, Sports-Reference CBB."
src_eada <- "Data: U.S. Department of Education EADA filings (men's basketball total expenses), Sports-Reference CBB conference labels."
