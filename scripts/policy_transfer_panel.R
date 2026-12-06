# Policy section: who develops players, and who do they play for next? (2017-18 to 2025-26)
# Real player records only; no NIL estimates are used.
# Needs: data/raw/barttorvik_players/{2016..2024}.csv, from https://barttorvik.com/getadvstats.php?year=YYYY&csv=1
#        (no header row; columns follow barttorvik_players_2025_26.csv), plus the 2024-25 and 2025-26 files in data/raw.
# A player is an incoming transfer in season t if the last team he played for, in t-1 or t-2, is a different team.
# The two-season lookback matters: before 2021 most transfers sat out a year, so matching to t-1 alone would miss them.
# "Power" means ACC, Big Ten, Big 12, SEC, Big East, or (through 2023-24) Pac-12, using the conference in that season.
# Outputs: results/m7_transfer_panel.csv, results/m7_transfer_retention.csv
suppressMessages(library(dplyr))
nm <- names(read.csv("data/raw/barttorvik_players_2025_26.csv", nrows = 1))
rd <- function(y) {
  f <- switch(as.character(y), "2026" = "data/raw/barttorvik_players_2025_26.csv", "2025" = "data/raw/barttorvik_players_2024_25.csv",
              paste0("data/raw/barttorvik_players/", y, ".csv"))
  d <- read.csv(f, header = y == 2026)
  if (y != 2026) names(d)[seq_len(min(ncol(d), length(nm)))] <- nm[seq_len(min(ncol(d), length(nm)))]
  d |> transmute(season = y, pid, team, conf, class, bpm = as.numeric(bpm), min_pct = as.numeric(min_pct),
                 w = as.numeric(min_pct) * as.numeric(gp))
}
a <- bind_rows(lapply(2016:2026, rd)) |> mutate(power = conf %in% c("ACC", "B10", "B12", "SEC", "BE", "P12"))
always <- a |> distinct(team, season, power) |> group_by(team) |> summarise(all_p = all(power), any_p = any(power))

prev <- function(k) a |> transmute(pid, season = season + k, t = team, p = power, b = bpm, m = min_pct)
pl <- a |> filter(season >= 2018) |>
  left_join(prev(1), by = c("pid", "season")) |>
  left_join(prev(2), by = c("pid", "season"), suffix = c("1", "2")) |>
  mutate(from = coalesce(t1, t2), from_power = ifelse(!is.na(t1), p1, p2), from_bpm = ifelse(!is.na(t1), b1, b2),
         transfer = !is.na(from) & from != team) |>
  left_join(always, by = "team") |> left_join(always |> rename(from_all = all_p, from_any = any_p), by = c("from" = "team"))

out <- pl |> group_by(season) |> summarise(
  up_share_power_minutes = sum(w[power & transfer & !from_power], na.rm = TRUE) / sum(w[power], na.rm = TRUE),
  # same thing with realignment removed: programs that were power, or non-power, in every season
  up_share_fixed = sum(w[all_p & transfer & !from_any], na.rm = TRUE) / sum(w[all_p], na.rm = TRUE),
  # what a t-1-only match would have shown
  up_share_lag1 = sum(w[power & !is.na(t1) & t1 != team & !p1], na.rm = TRUE) / sum(w[power], na.rm = TRUE),
  n_up = sum(power & transfer & !from_power, na.rm = TRUE),
  n_sending = n_distinct(from[power & transfer & !from_power]),
  n_down = sum(!power & transfer & from_power, na.rm = TRUE),
  up_bpm = mean(from_bpm[power & transfer & !from_power], na.rm = TRUE),
  down_bpm = mean(from_bpm[!power & transfer & from_power], na.rm = TRUE), .groups = "drop")
print(as.data.frame(out |> mutate(across(where(is.double), ~ round(.x, 3)))))
write.csv(out, "results/m7_transfer_panel.csv", row.names = FALSE)

# where did the best returning non-power players play next? (regulars, BPM 4+, not seniors; next season played within two years)
nxt <- function(k) a |> transmute(pid, season = season - k, t = team, p = power)
ret <- a |> filter(!power, min_pct >= 40, bpm >= 4, !class %in% c("Sr"), season >= 2017, season <= 2025) |>
  left_join(nxt(1), by = c("pid", "season")) |> left_join(nxt(2), by = c("pid", "season"), suffix = c("1", "2")) |>
  mutate(to = coalesce(t1, t2), to_power = ifelse(!is.na(t1), p1, p2)) |> filter(!is.na(to)) |>
  group_by(season) |> summarise(n = n(), moved_up = sum(to != team & to_power), stayed = sum(to == team),
                                share_up = moved_up / n, share_stayed = stayed / n, .groups = "drop")
print(as.data.frame(ret)); write.csv(ret, "results/m7_transfer_retention.csv", row.names = FALSE)
