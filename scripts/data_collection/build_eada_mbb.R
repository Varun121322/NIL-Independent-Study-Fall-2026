# Federal EADA (Equity in Athletics Disclosure Act) filings -> men's basketball spending panel, NCAA Division I, 2016-17 to 2024-25.
# Source: U.S. Dept. of Education, Office of Postsecondary Education, EADA data files (ope.ed.gov/athletics), downloaded 2026-11-25.
# File EADA_YYYY-(YYYY+1) covers the academic year July YYYY - June YYYY+1, i.e. the season whose tournament is in YYYY+1.
# usage: Rscript scripts/data_collection/build_eada_mbb.R EADA_DIR   (EADA_DIR holds EADA_YYYY-YYYY/[Ss]chools.xlsx)
# Output: data/raw/eada/eada_mbb_d1_2017_2025.csv  (season = tournament year)
suppressMessages({ library(readxl); library(dplyr) })
dir <- commandArgs(TRUE)[1]
out <- bind_rows(lapply(list.dirs(dir, recursive = FALSE), function(d) {
  f <- list.files(d, pattern = "^[Ss]chools\\.xlsx$", full.names = TRUE)
  if (!length(f)) return(NULL)
  y <- as.integer(sub(".*EADA_\\d{4}-(\\d{4})$", "\\1", d))
  x <- read_excel(f); names(x) <- toupper(names(x))
  x |> filter(SPORTS == "Basketball", grepl("^NCAA Division I(-| without| with|$)", CLASSIFICATION_NAME)) |>
    transmute(season = y, unitid = as.integer(UNITID), institution = INSTITUTION_NAME, state = STATE_CD,
              classification = CLASSIFICATION_NAME, mbb_expense = as.numeric(EXP_MEN), mbb_revenue = as.numeric(REV_MEN),
              mbb_participants = as.numeric(PARTIC_MEN))
}))
print(table(out$season)); print(table(out$classification))
write.csv(out, "data/raw/eada/eada_mbb_d1_2017_2025.csv", row.names = FALSE)
