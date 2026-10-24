library(tidyverse)
library(broom)
library(gt)

setwd("/Users/varunmittal/Desktop/R Projects/NIL")

# ── Data ──────────────────────────────────────────────────────────────────────
top40 <- read_csv("top40.csv", show_col_types = FALSE) %>%
  mutate(
    nil        = parse_number(as.character(`NIL Valuation`)),
    social     = parse_number(as.character(`Total Social Following`)),
    log_nil    = log(nil),
    log_social = if_else(!is.na(social) & social > 0, log(social), NA_real_),
    football   = if_else(Sport == "Football", 1, 0),
    power_conf = if_else(Conference %in% c("SEC","Big Ten","ACC","Big 12"), 1, 0)
  ) %>%
  filter(!is.na(nil), nil > 0)

nba <- read_csv("nil_nba_research_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(avg_bpm_3yr), !is.na(nil_value), nil_value > 0,
         !is.na(draft_pick), !is.na(rating)) %>%
  mutate(log_nil = log(nil_value), class_year = factor(class_year))

nfl <- read_csv("nfl_nil_research_clean.csv", show_col_types = FALSE) %>%
  filter(!is.na(av), !is.na(nil_value), nil_value > 0, !is.na(rating)) %>%
  mutate(log_nil = log(nil_value), year_f = factor(year),
         position_group_f = factor(position_group))

eada <- read_csv("final.csv", show_col_types = FALSE) %>%
  mutate(
    total_athletes = `Grand Total Men's Participation` + `Grand Total Women's Participation`,
    no_income_tax  = if_else(`State CD` %in% c("FL","TX","TN","WA","NV","SD","WY","AK","NH"), 1, 0),
    post_nil       = if_else(`Survey Year` >= 2021, 1, 0)
  ) %>%
  filter(!is.na(total_athletes))

# ── Models ────────────────────────────────────────────────────────────────────
top40_m <- lm(log_nil ~ log_social + Rating + football + power_conf,
              data = top40 %>% filter(!is.na(log_social), !is.na(Rating)))

nba_m_pick   <- lm(avg_bpm_3yr ~ draft_pick,                                data = nba)
nba_m_rating <- lm(avg_bpm_3yr ~ rating,                                    data = nba)
nba_m_nil    <- lm(avg_bpm_3yr ~ log_nil,                                   data = nba)
nba_m_all    <- lm(avg_bpm_3yr ~ log_nil + draft_pick + rating,             data = nba)
nba_m_full   <- lm(avg_bpm_3yr ~ log_nil + draft_pick + rating + class_year, data = nba)

nfl_m1 <- lm(av ~ log_nil,                                             data = nfl)
nfl_m2 <- lm(av ~ log_nil + pick,                                      data = nfl)
nfl_m3 <- lm(av ~ log_nil + pick + rating + year_f,                    data = nfl)
nfl_m4 <- lm(av ~ log_nil + pick + rating + year_f + position_group_f, data = nfl)

did_m <- lm(
  log(total_athletes) ~ no_income_tax:post_nil +
    factor(`Institution Name`) + factor(`Survey Year`),
  data = eada
)

# ── Helper ────────────────────────────────────────────────────────────────────
stars <- function(p) case_when(p < 0.01 ~ "**", p < 0.05 ~ "*", p < 0.10 ~ "†", TRUE ~ "")

fmt_cell <- function(m, trm) {
  td <- tidy(m) %>% filter(term == trm)
  if (nrow(td) == 0) return(c("", ""))
  s <- stars(td$p.value)
  c(paste0(sprintf("%.3f", td$estimate), s),
    paste0("(", sprintf("%.3f", td$std.error), ")"))
}

build_reg_tbl <- function(models, col_names, terms, term_labels) {
  rows <- lapply(terms, function(trm) {
    cells <- lapply(models, fmt_cell, trm = trm)
    coef_row <- c(term_labels[[trm]], sapply(cells, `[[`, 1))
    se_row   <- c("",                  sapply(cells, `[[`, 2))
    list(coef_row, se_row)
  })
  flat <- do.call(rbind, lapply(rows, function(r) rbind(r[[1]], r[[2]])))
  df <- as.data.frame(flat, stringsAsFactors = FALSE)
  colnames(df) <- c("Term", col_names)
  rownames(df) <- NULL
  df
}

save_gt <- function(gt_tbl, filename) {
  gtsave(gt_tbl, filename = filename)
  message("Saved: ", filename)
}

# ── TABLE 1: Horse-race ───────────────────────────────────────────────────────
hr_tbl <- tibble(
  Predictor          = c("log(NIL Valuation)", "Draft Pick", "Recruiting Rating"),
  `R-squared`        = c(
    round(summary(nba_m_nil)$r.squared,   3),
    round(summary(nba_m_pick)$r.squared,  3),
    round(summary(nba_m_rating)$r.squared,3)
  ),
  `Adj. R-squared`   = c(
    round(summary(nba_m_nil)$adj.r.squared,   3),
    round(summary(nba_m_pick)$adj.r.squared,  3),
    round(summary(nba_m_rating)$adj.r.squared,3)
  ),
  N = c(nrow(nba), nrow(nba), nrow(nba))
)

gt_hr <- hr_tbl %>%
  gt() %>%
  tab_header(title = "Table 1. Bivariate R² for NBA BPM (3-year), n = 50") %>%
  cols_align(align = "center", columns = c(`R-squared`, `Adj. R-squared`, N)) %>%
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_column_labels()) %>%
  tab_options(table.font.size = 13, table.width = pct(80))

save_gt(gt_hr, "table1_horserace.png")

# ── TABLE 2: NBA BPM regressions ──────────────────────────────────────────────
terms_nba  <- c("log_nil","draft_pick","rating","class_year2023","(Intercept)")
labels_nba <- c(
  log_nil        = "log(NIL Valuation)",
  draft_pick     = "Draft Pick",
  rating         = "Recruiting Rating",
  class_year2023 = "Class Year 2023",
  `(Intercept)`  = "Intercept"
)
models_nba <- list(nba_m_nil, nba_m_all, nba_m_full)
cols_nba   <- c("M1: NIL only", "M2: NIL + Pick", "M3: Full Model")

nba_df <- build_reg_tbl(models_nba, cols_nba, terms_nba, labels_nba)
nba_df <- bind_rows(
  nba_df,
  setNames(data.frame("N", "50", "50", "50", stringsAsFactors = FALSE), c("Term", cols_nba)),
  setNames(data.frame(
    "R²",
    as.character(round(summary(nba_m_nil)$r.squared,  3)),
    as.character(round(summary(nba_m_all)$r.squared,  3)),
    as.character(round(summary(nba_m_full)$r.squared, 3)),
    stringsAsFactors = FALSE
  ), c("Term", cols_nba))
)

gt_nba <- nba_df %>%
  gt() %>%
  tab_header(
    title    = "Table 2. NBA BPM Regressions",
    subtitle = "Dependent variable: 3-year Box Plus/Minus"
  ) %>%
  tab_footnote("Standard errors in parentheses. † p<0.10, * p<0.05, ** p<0.01.") %>%
  cols_align(align = "center", columns = c(`M1: NIL only`, `M2: NIL + Pick`, `M3: Full Model`)) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) %>%
  tab_style(
    style    = cell_text(color = "#888888", size = "small"),
    locations = cells_body(rows = Term == "")
  ) %>%
  tab_options(table.font.size = 13, table.width = pct(90))

save_gt(gt_nba, "table2_nba.png")

# ── TABLE 3: NFL AV regressions ───────────────────────────────────────────────
terms_nfl  <- c("log_nil","pick","rating","year_f2023","(Intercept)")
labels_nfl <- c(
  log_nil    = "log(NIL Valuation)",
  pick       = "Draft Pick",
  rating     = "Recruiting Rating",
  year_f2023 = "Year 2023",
  `(Intercept)` = "Intercept"
)
models_nfl <- list(nfl_m1, nfl_m2, nfl_m3, nfl_m4)
cols_nfl   <- c("M1: NIL only", "M2: NIL + Pick", "M3: Full Model", "M4: + Position")

nfl_df <- build_reg_tbl(models_nfl, cols_nfl, terms_nfl, labels_nfl)
nfl_df <- bind_rows(
  nfl_df,
  setNames(data.frame("N","80","80","80","80", stringsAsFactors = FALSE), c("Term", cols_nfl)),
  setNames(data.frame(
    "R²",
    as.character(round(summary(nfl_m1)$r.squared, 3)),
    as.character(round(summary(nfl_m2)$r.squared, 3)),
    as.character(round(summary(nfl_m3)$r.squared, 3)),
    as.character(round(summary(nfl_m4)$r.squared, 3)),
    stringsAsFactors = FALSE
  ), c("Term", cols_nfl))
)

gt_nfl <- nfl_df %>%
  gt() %>%
  tab_header(
    title    = "Table 3. NFL AV Regressions",
    subtitle = "Dependent variable: Career Approximate Value"
  ) %>%
  tab_footnote("Standard errors in parentheses. † p<0.10, * p<0.05, ** p<0.01.") %>%
  cols_align(align = "center", columns = all_of(cols_nfl)) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) %>%
  tab_style(
    style    = cell_text(color = "#888888", size = "small"),
    locations = cells_body(rows = Term == "")
  ) %>%
  tab_options(table.font.size = 13, table.width = pct(100))

save_gt(gt_nfl, "table3_nfl.png")

# ── TABLE 4: Correlation matrix ───────────────────────────────────────────────
cor_df <- tibble(
  Variable           = c("log(NIL)", "Avg BPM (3yr)", "Draft Pick", "Recruiting Rating"),
  `log(NIL)`         = c(1.000, round(cor(nba$log_nil, nba$avg_bpm_3yr),3),
                         round(cor(nba$log_nil, nba$draft_pick),3),
                         round(cor(nba$log_nil, nba$rating),3)),
  `Avg BPM (3yr)`    = c(NA, 1.000, round(cor(nba$avg_bpm_3yr, nba$draft_pick),3),
                         round(cor(nba$avg_bpm_3yr, nba$rating),3)),
  `Draft Pick`       = c(NA, NA, 1.000, round(cor(nba$draft_pick, nba$rating),3)),
  `Recruiting Rating`= c(NA, NA, NA, 1.000)
) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.na(.), "—", as.character(.))),
         across(where(is.character) & !c(Variable), ~ ifelse(. == "NA", "—", .)))

gt_cor <- cor_df %>%
  gt() %>%
  tab_header(title = "Table 4. Pairwise Correlations — NBA Sample (n = 50)") %>%
  cols_align(align = "center",
             columns = c(`log(NIL)`, `Avg BPM (3yr)`, `Draft Pick`, `Recruiting Rating`)) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) %>%
  tab_options(table.font.size = 13, table.width = pct(85))

save_gt(gt_cor, "table4_correlation.png")

# ── TABLE 5: Top-40 OLS ───────────────────────────────────────────────────────
top40_tidy <- tidy(top40_m) %>%
  mutate(
    term = recode(term,
      "(Intercept)"  = "Intercept",
      "log_social"   = "log(Social Following)",
      "Rating"       = "Recruiting Rating",
      "football"     = "Football (=1)",
      "power_conf"   = "Power Conference (=1)"
    ),
    coef_str = paste0(sprintf("%.3f", estimate), stars(p.value)),
    se_str   = paste0("(", sprintf("%.3f", std.error), ")")
  )

rows5 <- lapply(seq_len(nrow(top40_tidy)), function(i) {
  rbind(
    c(top40_tidy$term[i],     top40_tidy$coef_str[i]),
    c("",                     top40_tidy$se_str[i])
  )
})
top40_df <- as.data.frame(do.call(rbind, rows5), stringsAsFactors = FALSE)
colnames(top40_df) <- c("Term", "Estimate")
top40_df <- bind_rows(
  top40_df,
  data.frame(Term = "N",   Estimate = as.character(nobs(top40_m)),                stringsAsFactors = FALSE),
  data.frame(Term = "R²",  Estimate = as.character(round(summary(top40_m)$r.squared, 3)), stringsAsFactors = FALSE)
)

gt_top40 <- top40_df %>%
  gt() %>%
  tab_header(
    title    = "Table 5. Top-40 NIL OLS",
    subtitle = "Dependent variable: log(NIL Valuation)"
  ) %>%
  tab_footnote("Standard errors in parentheses. † p<0.10, * p<0.05, ** p<0.01.") %>%
  cols_align(align = "center", columns = Estimate) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) %>%
  tab_style(
    style    = cell_text(color = "#888888", size = "small"),
    locations = cells_body(rows = Term == "")
  ) %>%
  tab_options(table.font.size = 13, table.width = pct(60))

save_gt(gt_top40, "table5_top40.png")

# ── TABLE 6: DiD ──────────────────────────────────────────────────────────────
did_coef <- tidy(did_m) %>%
  filter(term == "no_income_tax:post_nil") %>%
  mutate(
    Term      = "No-tax State x Post-NIL",
    Estimate  = sprintf("%.4f", estimate),
    `Std. Error` = sprintf("%.4f", std.error),
    `p-value`    = sprintf("%.3f", p.value)
  ) %>%
  select(Term, Estimate, `Std. Error`, `p-value`)

gt_did <- did_coef %>%
  gt() %>%
  tab_header(
    title    = "Table 6. Difference-in-Differences: Tax State Migration",
    subtitle = "Dependent variable: log(Total Athletes). Institution and year FE included."
  ) %>%
  tab_footnote("Coefficient on interaction term only; institution and year fixed effects omitted for brevity.") %>%
  cols_align(align = "center", columns = c(Estimate, `Std. Error`, `p-value`)) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) %>%
  tab_options(table.font.size = 13, table.width = pct(75))

save_gt(gt_did, "table6_did.png")

message("All table images saved.")
