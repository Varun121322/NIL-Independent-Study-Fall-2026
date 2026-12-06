# Do high-budget programs build through the transfer portal? (policy section)
# Needs: data/raw/barttorvik_players_2024_25.csv  (Barttorvik player stats, 2024-25 season;
#        download by hand from https://barttorvik.com/getadvstats.php?year=2025&csv=1 and save under that name).
#        The download has no header row; columns are assigned from the 2025-26 file, which has the same layout.
# Uses:  data/raw/barttorvik_players_2025_26.csv, data/clean/model_data_2025_26.csv
# Outputs: results/m6_transfer_team.csv, results/m6_transfer_model.csv, results/m6_transfer_flows.csv

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
set.seed(2027)
f24 <- "data/raw/barttorvik_players_2024_25.csv"
if (!file.exists(f24)) stop("Missing ", f24, ". See the header of this script for where to get it.")

p26 <- read.csv("data/raw/barttorvik_players_2025_26.csv")
raw <- read.csv(f24, header = FALSE)
if (identical(as.character(raw[1, 1]), "player")) raw <- read.csv(f24) else names(raw)[seq_len(min(ncol(raw), ncol(p26)))] <- names(p26)[seq_len(min(ncol(raw), ncol(p26)))]
p25 <- raw |> transmute(pid, team_prev = team, conf_prev = conf, bpm_prev = as.numeric(bpm), min_prev = as.numeric(min_pct))

m25 <- read.csv("data/clean/model_data_2025_26.csv")
power_conf <- c("ACC", "B10", "B12", "SEC", "BE")
pl <- p26 |> left_join(p25, by = "pid") |>
  mutate(status = case_when(is.na(team_prev) & class == "Fr" ~ "freshman",
                            is.na(team_prev) ~ "new_other",                    # juco, international, redshirt, not in data
                            team_prev == team ~ "returning",
                            TRUE ~ "transfer_in"),
         w = as.numeric(min_pct) * as.numeric(gp))
team <- pl |> group_by(team) |>
  summarise(transfer_min_share = sum(w[status == "transfer_in"], na.rm = TRUE) / sum(w, na.rm = TRUE),
            returning_min_share = sum(w[status == "returning"], na.rm = TRUE) / sum(w, na.rm = TRUE),
            freshman_min_share = sum(w[status == "freshman"], na.rm = TRUE) / sum(w, na.rm = TRUE),
            n_transfers = sum(status == "transfer_in"), .groups = "drop") |>
  inner_join(m25 |> select(team, team_budget, log2_budget, power, adj_em, team_budget_source), by = "team")
write.csv(team, "results/m6_transfer_team.csv", row.names = FALSE)
cat("Teams:", nrow(team), "\n"); print(summary(team[, c("transfer_min_share", "returning_min_share", "freshman_min_share")]))

ctr <- function(x) x - mean(x)
X1 <- cbind(int = 1, log2_budget = ctr(team$log2_budget), power = as.numeric(team$power))
ch1 <- run_chains(function() gibbs_lm(100 * team$transfer_min_share, X1, b0 = rep(0, 3), S0 = diag(c(100, 20, 20)^2), a = 1, b = 1))
X2 <- cbind(int = 1, log2_budget = ctr(team$log2_budget), transfer_10pts = ctr(10 * team$transfer_min_share), power = as.numeric(team$power))
ch2 <- run_chains(function() gibbs_lm(team$adj_em, X2, b0 = rep(0, 4), S0 = diag(c(100, 10, 10, 20)^2), a = 1, b = 1))
tab <- bind_rows(summarise_chains(ch1, "Transfer minutes share (pp) ~ budget", "2025-26"),
                 summarise_chains(ch2, "adjEM ~ budget + transfer share", "2025-26"))
print(tab |> select(model, param, mean, q025, q975, p_gt0) |> mutate(across(where(is.numeric), ~ round(.x, 3))), row.names = FALSE)
write.csv(tab, "results/m6_transfer_model.csv", row.names = FALSE)

# where transfers come from and go to, and how good they were before moving
fl <- pl |> filter(status == "transfer_in") |>
  left_join(m25 |> select(team, dest_budget = team_budget, dest_power = power), by = "team") |>
  left_join(m25 |> select(team, orig_budget = team_budget, orig_power = power), by = c("team_prev" = "team")) |>
  mutate(move = paste(ifelse(orig_power %in% TRUE, "power", "non-power"), "->", ifelse(dest_power %in% TRUE, "power", "non-power")))
flows <- fl |> group_by(move) |>
  summarise(n = n(), mean_prev_bpm = mean(bpm_prev, na.rm = TRUE), median_budget_ratio = median(dest_budget / orig_budget, na.rm = TRUE),
            share_of_minutes_at_dest = sum(w, na.rm = TRUE), .groups = "drop") |>
  mutate(share_of_minutes_at_dest = share_of_minutes_at_dest / sum(share_of_minutes_at_dest))
print(flows); write.csv(flows, "results/m6_transfer_flows.csv", row.names = FALSE)

# the pipeline: of players who left a non-power program, how often did they move up, by how good they were there?
pl2 <- pl |> left_join(m25 |> select(team, dest_power = power), by = "team") |>
  left_join(m25 |> select(team, orig_power = power), by = c("team_prev" = "team"))
up <- pl2 |> filter(status == "transfer_in", orig_power %in% FALSE, !is.na(bpm_prev)) |>
  mutate(bpm_bin = cut(bpm_prev, c(-Inf, 0, 2, 4, 6, Inf), labels = c("Below 0", "0 to 2", "2 to 4", "4 to 6", "6 and up"), right = FALSE)) |>
  group_by(bpm_bin) |> summarise(n = n(), n_up = sum(dest_power %in% TRUE), share_up = mean(dest_power %in% TRUE), .groups = "drop")
print(up); write.csv(up, "results/m6_transfer_upmove.csv", row.names = FALSE)
pw <- pl2 |> filter(dest_power %in% TRUE)
cat("Share of power-program minutes from players who were at a non-power program last season:",
    round(sum(pw$w[pw$status == "transfer_in" & pw$orig_power %in% FALSE], na.rm = TRUE) / sum(pw$w, na.rm = TRUE), 3), "\n")
