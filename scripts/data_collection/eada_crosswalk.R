# Crosswalk: EADA UNITID -> Sports-Reference school slug, built by name normalization + manual fixes.
# Output: data/raw/eada/eada_sr_crosswalk.csv
suppressMessages(library(dplyr))
e <- read.csv("data/raw/eada/eada_mbb_d1_2017_2025.csv") |> group_by(unitid) |> slice_max(season, n = 1, with_ties = FALSE) |> ungroup()
s <- read.csv("data/raw/sr_ratings_2017_2026.csv") |> distinct(sr_slug, school)
norm <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
  x <- gsub("&", " and ", x); x <- gsub("[.'’,()]", "", x)
  x <- gsub("-main campus|-campus immersion| main campus", "", x)
  x <- gsub("\\bthe\\b|\\buniversity of\\b|\\buniversity\\b|\\bcollege\\b|\\bat\\b", " ", x)
  x <- gsub("\\bst\\b", "saint", x); x <- gsub("-", " ", x)
  trimws(gsub("[^a-z0-9]+", " ", x))
}
# SR slugs are usually the cleanest key: "north-carolina-state" etc.
e$key <- norm(e$institution); s$key <- norm(s$school); s$key2 <- gsub("-", " ", s$sr_slug)
m1 <- e |> left_join(s |> select(sr_slug, key), by = "key", relationship = "many-to-many")
m2 <- e |> left_join(s |> select(sr_slug, key2), by = c("key" = "key2"), relationship = "many-to-many")
cw <- bind_rows(m1, m2) |> filter(!is.na(sr_slug)) |> distinct(unitid, sr_slug, institution)
write.csv(cw, "data/raw/eada/cw_auto.csv", row.names = FALSE)
cat("EADA schools:", nrow(e), "| auto-matched:", n_distinct(cw$unitid), "| dup unitids:", sum(duplicated(cw$unitid)), "\n")
un <- e |> filter(!unitid %in% cw$unitid)
writeLines(paste(un$unitid, un$institution, sep = " | "), "data/raw/eada/unmatched_eada.txt")
sr_un <- s |> filter(!sr_slug %in% cw$sr_slug)
writeLines(paste(sr_un$sr_slug, sr_un$school, sep = " | "), "data/raw/eada/unmatched_sr.txt")
