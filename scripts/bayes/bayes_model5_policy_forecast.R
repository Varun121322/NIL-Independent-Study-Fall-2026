# Policy extensions and a pre-registered 2027 forecast
#   G. Persistence check: does budget predict 2025-26 strength *beyond* 2024-25 strength?
#      (adjEM_2026 ~ adjEM_2025 + log2 budget + power). Gives a short-run and a long-run budget effect,
#      a tighter footing for the policy counterfactuals than the pure cross-section.
#   H. Policy levers on the 2025-26 field: what an extra $1M buys at each budget level (diminishing
#      returns), a hard cap, a luxury tax redistributed to non-power programs, and a spending floor.
#      Plus where the money sits relative to a revenue-sharing slice (the part of each budget that
#      must come from third-party NIL, i.e. outside the House cap).
#   I. Stars and the Final Four, 2022-2026 (descriptive).
#   J. PRE-REGISTERED 2027 FORECAST. Fit on 2025-26, frozen before the 2026-27 season's conference play.
#      (1) projected 2026-27 adjEM for every D1 team from 2025-26 adjEM + Sideline 2026-27 roster total;
#      (2) a persistence-only baseline; (3) P(field), P(Sweet 16), P(Elite 8) by Monte Carlo through a
#      projected seed and the 2022-26 star model, with stars from On3's 2026-11-16 list.
#      Scoring rules are written into results/m5_forecast_protocol.txt.
# Inputs:  data/clean/model_data_2025_26.csv, data/raw/barttorvik_pretourney_2022_2026.csv,
#          data/clean/roster_distribution_2026_27.csv, data/raw/on3_top100_2026_27_current.csv,
#          data/clean/tourney_stars_2022_2026.csv, output/bayes/m3_draws.rds, output/bayes/m4_draws.rds
# Outputs: results/m5_*.csv, results/m5_forecast_protocol.txt, output/bayes/m5_draws.rds

suppressMessages(library(dplyr))
source("scripts/bayes/samplers.R")
set.seed(2027)

m25 <- read.csv("data/clean/model_data_2025_26.csv")
bt  <- read.csv("data/raw/barttorvik_pretourney_2022_2026.csv") |> mutate(adj_em = adj_oe - adj_de)
prev <- bt |> filter(season == 2025) |> select(team, adj_em_2025 = adj_em)
m3 <- readRDS("output/bayes/m3_draws.rds"); m4 <- readRDS("output/bayes/m4_draws.rds")
b_me <- as.matrix(m3$B[["0.5"]]$m1)[, "log2_budget"]           # cross-sectional slope, ME-corrected

# ---------------- G. persistence ----------------
g <- m25 |> inner_join(prev, by = "team") |> filter(!is.na(adj_em_2025))
fitG <- function(d, label) {
  X <- cbind(int = 1, adj_em_2025 = d$adj_em_2025, log2_budget = d$log2_budget - mean(d$log2_budget),
             power = as.numeric(d$power))
  ch <- run_chains(function() gibbs_lm(d$adj_em, X, b0 = rep(0, 4), S0 = diag(c(100, 10, 10, 20)^2), a = 1, b = 1))
  list(ch = ch, tab = summarise_chains(ch, label, "2025-26") |> mutate(n = nrow(d)))
}
G_full <- fitG(g, "G persistence, full")
G_obs  <- fitG(filter(g, team_budget_source == "sideline_2025_snapshot"), "G persistence, observed budgets")
G_tab <- bind_rows(G_full$tab, G_obs$tab)
mg <- as.matrix(G_full$ch)
lr <- mg[, "log2_budget"] / (1 - mg[, "adj_em_2025"])           # long-run effect if budgets persist
G_tab <- bind_rows(G_tab, data.frame(model = "G persistence, full", season = "2025-26", param = "long_run_per_doubling",
  mean = mean(lr), sd = sd(lr), q025 = quantile(lr, .025), q975 = quantile(lr, .975), p_gt0 = mean(lr > 0),
  ess = NA, rhat = NA, n = nrow(g), row.names = NULL))
cat("\nG. Budget effect given last season's strength (n =", nrow(g), "):\n")
print(G_tab |> filter(param %in% c("adj_em_2025", "log2_budget", "power", "long_run_per_doubling", "sigma")) |>
        select(model, param, mean, q025, q975, p_gt0, rhat) |> mutate(across(c(mean, q025, q975, p_gt0), ~ round(.x, 3))),
      row.names = FALSE)
write.csv(G_tab, "results/m5_persistence.csv", row.names = FALSE)

# ---------------- H. policy levers ----------------
# Which slope to use: report all three so the reader sees the range.
slopes <- list(cross_section_me = b_me, short_run = mg[, "log2_budget"], long_run = lr)

marg <- expand.grid(budget = c(0.25, 0.5, 1, 2, 3, 5, 10, 20) * 1e6, slope = names(slopes)) |>
  rowwise() |> mutate(adjem_per_1m = mean(slopes[[slope]]) * log2((budget + 1e6) / budget)) |> ungroup()
cat("\nH1. adjEM gained from one extra $1M, by current budget:\n")
print(tidyr::pivot_wider(marg, names_from = slope, values_from = adjem_per_1m) |> mutate(across(-budget, ~ round(.x, 2))))
write.csv(marg, "results/m5_marginal_dollar.csv", row.names = FALSE)

# where the money sits relative to a revenue-sharing slice (power programs, the ones that opted in at full cap)
pw <- filter(m25, power)
slice <- data.frame(mbb_share = c(0.15, 0.203, 0.44), label = c("15% (back-pay formula)", "20.3% (Opendorse P4 avg.)", "44% (Memphis 2026-27, $9M)"))
slice <- slice |> rowwise() |> mutate(
  slice_dollars = 20.5e6 * mbb_share,
  power_spend = sum(pw$team_budget),
  above_slice = sum(pmax(pw$team_budget - slice_dollars, 0)),
  share_above = above_slice / power_spend,
  power_teams_above = sum(pw$team_budget > slice_dollars)) |> ungroup()
cat("\nH2. Power-conference MBB spend that a revenue-sharing slice cannot cover (must be third-party NIL):\n")
print(slice |> mutate(across(c(slice_dollars, power_spend, above_slice), ~ signif(.x, 3)), share_above = round(share_above, 3)))
write.csv(slice, "results/m5_revshare_slice.csv", row.names = FALSE)

# counterfactual budgets -> adjEM, with the gap and the D1 spread
apply_policy <- function(newb, slope_draws, n = 2000) {
  shift <- log2(newb) - log2(m25$team_budget)
  r <- sapply(sample(slope_draws, n, replace = TRUE), function(b) {
    em <- m25$adj_em + b * shift
    c(gap = mean(em[m25$power]) - mean(em[!m25$power]), sd = sd(em),
      top25_gap = mean(sort(em, decreasing = TRUE)[1:25]) - median(em))
  })
  c(gap = mean(r["gap", ]), gap_lo = unname(quantile(r["gap", ], .05)), gap_hi = unname(quantile(r["gap", ], .95)),
    sd = mean(r["sd", ]), top25_gap = mean(r["top25_gap", ]))
}
B <- m25$team_budget; np <- !m25$power
lux <- function(thr, rate) { tax <- pmax(B - thr, 0) * rate; nb <- B - tax; nb[np] <- nb[np] + sum(tax) / sum(np); nb }
# floor funded by a flat-rate levy on the whole budget of every program over $5M
flr <- function(f) { need <- sum(pmax(f - B, 0)); big <- B > 5e6; nb <- pmax(B, f); nb[big] <- B[big] * (1 - need / sum(B[big])); nb }
policies <- list(
  "Status quo" = B,
  "Hard cap $3M (revenue-share slice)" = pmin(B, 3e6),
  "Hard cap $5M" = pmin(B, 5e6),
  "Luxury tax 50% above $8M, to non-power" = lux(8e6, 0.5),
  "Luxury tax 100% above $8M, to non-power" = lux(8e6, 1),
  "Floor $1M, levy on programs over $5M" = flr(1e6),
  "Floor $1.5M, levy on programs over $5M" = flr(1.5e6))
pol_tab <- bind_rows(lapply(names(policies), function(nm) {
  nb <- policies[[nm]]
  bind_rows(lapply(names(slopes), function(s) {
    r <- apply_policy(nb, slopes[[s]])
    data.frame(policy = nm, slope = s, total_spend = sum(nb), moved = sum(abs(nb - B)) / 2,
               power_share_spend = sum(nb[m25$power]) / sum(nb), t(r), row.names = NULL)
  }))
}))
cat("\nH3. Policy counterfactuals (power vs non-power adjEM gap; status quo gap is",
    round(mean(m25$adj_em[m25$power]) - mean(m25$adj_em[np]), 1), "):\n")
print(pol_tab |> filter(slope == "cross_section_me") |>
        mutate(across(c(total_spend, moved), ~ signif(.x / 1e6, 3)), across(c(power_share_spend, gap, gap_lo, gap_hi, sd, top25_gap), ~ round(.x, 2))),
      row.names = FALSE)
write.csv(pol_tab, "results/m5_policy_levers.csv", row.names = FALSE)

# ---------------- I. stars and the Final Four ----------------
ts <- read.csv("data/clean/tourney_stars_2022_2026.csv")
ff <- ts |> mutate(stage = case_when(round_reached == "Champion" ~ "Champion",
                                     round_reached %in% c("Champion", "Runner-up", "F4") ~ "Final Four",
                                     TRUE ~ "Other")) |>
  mutate(ff = round_reached %in% c("Champion", "Runner-up", "F4"))
I_tab <- bind_rows(
  ff |> summarise(group = "All tournament teams", n = n(), share_with_star = mean(has_star), mean_n_top100 = mean(n_top100)),
  ff |> filter(seed <= 4) |> summarise(group = "Seeds 1-4", n = n(), share_with_star = mean(has_star), mean_n_top100 = mean(n_top100)),
  ff |> filter(ff) |> summarise(group = "Final Four teams", n = n(), share_with_star = mean(has_star), mean_n_top100 = mean(n_top100)),
  ff |> filter(round_reached == "Champion") |> summarise(group = "Champions", n = n(), share_with_star = mean(has_star), mean_n_top100 = mean(n_top100)))
cat("\nI. Star presence by tournament stage, 2022-2026:\n"); print(I_tab)
cat("Champions:\n"); print(ff |> filter(round_reached == "Champion") |> select(season, school, seed, n_top100))
write.csv(I_tab, "results/m5_stars_final_four.csv", row.names = FALSE)

# ---------------- J. pre-registered 2027 forecast ----------------
rd <- read.csv("data/clean/roster_distribution_2026_27.csv")
cur <- bt |> filter(season == 2026) |> select(team, conference, adj_em_2026 = adj_em) |>
  left_join(rd |> select(team, roster_total), by = "team") |>
  left_join(m25 |> select(team, team_budget, power), by = "team")
# 2026-27 budget: Sideline 2026-27 roster total; else the 2025-26 budget (flagged)
cur <- cur |> mutate(budget_2027 = ifelse(!is.na(roster_total) & roster_total > 0, roster_total, team_budget),
                     budget_2027_source = ifelse(!is.na(roster_total) & roster_total > 0, "sideline_2026_27_roster", "carried_2025_26"),
                     power = coalesce(power, FALSE)) |> filter(!is.na(budget_2027))

# On3 2026-27 stars (snapshot 2026-11-16) -> Barttorvik team
on3 <- read.csv("data/raw/on3_top100_2026_27_current.csv") |> filter(is_enrolled %in% c("True", "TRUE"))
slug <- function(x) { x <- tolower(gsub("['.]", "", sub(" St\\.$", " State", x))); gsub("-+", "-", gsub("[^a-z0-9]+", "-", x)) }
manual <- c("miami-hurricanes" = "Miami FL", "ole-miss-rebels" = "Mississippi", "nc-state-wolfpack" = "N.C. State",
            "uconn-huskies" = "Connecticut", "byu-cougars" = "BYU", "lsu-tigers" = "LSU", "ucla-bruins" = "UCLA",
            "usc-trojans" = "USC", "smu-mustangs" = "SMU", "tcu-horned-frogs" = "TCU", "vcu-rams" = "VCU")
tslug <- setNames(cur$team, slug(cur$team))
on3$team <- ifelse(on3$college_slug %in% names(manual), manual[on3$college_slug],
  sapply(on3$college_slug, function(s) { h <- names(tslug)[startsWith(s, paste0(names(tslug), "-"))]
    if (length(h)) tslug[[h[which.max(nchar(h))]]] else NA }))
cat("\nOn3 2026-27 enrolled players:", nrow(on3), "| unmatched:", sum(is.na(on3$team)), "\n")
if (any(is.na(on3$team))) print(on3$college_slug[is.na(on3$team)])
stars27 <- on3 |> filter(!is.na(team)) |> group_by(team) |>
  summarise(n_on3_stars = n(), star_names = paste(name, collapse = "; "), top_valuation = max(valuation, na.rm = TRUE), .groups = "drop")
cur <- cur |> left_join(stars27, by = "team") |> mutate(n_on3_stars = coalesce(n_on3_stars, 0L), has_star = n_on3_stars > 0)

# forecast model = model G fit (adjEM_t ~ adjEM_{t-1} + log2 budget + power), applied one season ahead
mu_lb <- mean(g$log2_budget)
Xf <- cbind(1, cur$adj_em_2026, log2(cur$budget_2027) - mu_lb, as.numeric(cur$power))
Xb <- cbind(int = 1, adj_em_2025 = g$adj_em_2025, power = as.numeric(g$power))   # persistence-only baseline
chB <- run_chains(function() gibbs_lm(g$adj_em, Xb, b0 = rep(0, 3), S0 = diag(c(100, 10, 20)^2), a = 1, b = 1))
mb <- as.matrix(chB)
nd <- 4000
iG <- sample(nrow(mg), nd, TRUE); iB <- sample(nrow(mb), nd, TRUE)
predG <- sapply(seq_len(nd), function(k) drop(Xf %*% mg[iG[k], 1:4]) + rnorm(nrow(cur), 0, mg[iG[k], "sigma"]))
predB <- sapply(seq_len(nd), function(k) drop(cbind(1, cur$adj_em_2026, as.numeric(cur$power)) %*% mb[iB[k], 1:3]))
cur$proj_adjem <- rowMeans(predG); cur$proj_lo <- apply(predG, 1, quantile, .1); cur$proj_hi <- apply(predG, 1, quantile, .9)
cur$base_adjem <- rowMeans(predB)

# tournament: seed from projected adjEM rank (S-curve, top 64 at-large proxy), then the 2022-26 star robit
D <- as.matrix(m4$D$star_any)
mseed <- mean(ts$seed); mstar <- mean(ts$has_star)
iD <- sample(nrow(D), nd, TRUE)
rk <- apply(-predG, 2, rank, ties.method = "random")
seed_draw <- ifelse(rk <= 64, ceiling(rk / 4), NA)
p_s16 <- p_e8 <- matrix(0, nrow(cur), nd)
for (k in seq_len(nd)) {
  d <- D[iD[k], ]; s <- seed_draw[, k]; inf <- !is.na(s)
  eta <- d["seed"] * (s[inf] - mseed) + d["has_star"] * (cur$has_star[inf] - mstar)
  p_s16[inf, k] <- 1 - pt(d["cut2"] - eta, d["nu"]); p_e8[inf, k] <- 1 - pt(d["cut3"] - eta, d["nu"])
}
cur$p_top64 <- rowMeans(!is.na(seed_draw)); cur$proj_seed <- apply(seed_draw, 1, function(x) median(x, na.rm = TRUE))
cur$p_s16 <- rowMeans(p_s16); cur$p_e8 <- rowMeans(p_e8)
fc <- cur |> arrange(desc(proj_adjem)) |> mutate(proj_rank = row_number()) |>
  select(proj_rank, team, conference, power, adj_em_2026, budget_2027, budget_2027_source, n_on3_stars, star_names,
         proj_adjem, proj_lo, proj_hi, base_adjem, proj_seed, p_top64, p_s16, p_e8)
cat("\nJ. 2027 forecast, top 30 by projected adjEM:\n")
print(head(fc, 30) |> transmute(proj_rank, team, adj_em_2026 = round(adj_em_2026, 1), budget_m = budget_2027 / 1e6, stars = n_on3_stars,
                                proj = round(proj_adjem, 1), base = round(base_adjem, 1), seed = proj_seed,
                                p_s16 = round(p_s16, 2), p_e8 = round(p_e8, 2)), row.names = FALSE)
write.csv(fc, "results/m5_forecast_2027.csv", row.names = FALSE)

writeLines(c(
  "PRE-REGISTERED FORECAST PROTOCOL: 2027 NCAA men's tournament (Varun Mittal, NIL independent study)",
  paste("Frozen:", format(Sys.Date()), "| model script: scripts/bayes/bayes_model5_policy_forecast.R | forecast: results/m5_forecast_2027.csv"),
  "Inputs frozen at: Barttorvik 2025-26 pre-tournament ratings; Sideline 2026-27 roster snapshot (2026-10-05); On3 NIL top-100 archived 2026-11-16.",
  "",
  "H1 (strength). Projected 2026-27 adjEM (budget model) beats the persistence-only baseline on Barttorvik's",
  "    pre-Selection-Sunday 2027 adjEM: lower RMSE across all D1 teams, and higher Spearman correlation on the top 68.",
  "H2 (March, budget). Refitting model M2 on the 2027 field with seed as a control, P(budget effect > 0) stays below 0.80.",
  "    That is, money still shows no March bonus beyond the seed it buys.",
  "H3 (March, stars). Teams with an On3 top-100 player in the last archived snapshot before Selection Sunday (2027-03-14)",
  "    beat their seed: mean (wins - 2022-26 seed average) is positive for star teams and negative for the rest.",
  "H4 (calibration). After the bracket is set, the star model's P(Sweet 16 | actual seed, star) has a lower Brier score",
  "    on the 64 main-bracket teams than a seed-only model fitted on 2022-26. Pre-season P(S16) in the forecast file is",
  "    reported for transparency; it is scored too, but H4 is the test.",
  "",
  "Nothing in the model, data or code is to be changed after this date for the purpose of scoring. Any later analysis",
  "is labeled exploratory."), "results/m5_forecast_protocol.txt")

saveRDS(list(G = G_full$ch, G_obs = G_obs$ch, base = chB), "output/bayes/m5_draws.rds")
