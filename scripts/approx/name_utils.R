# Shared name helpers: map school names to Barttorvik team names; normalize player names for joins

to_bart <- function(x) {
  manual <- c(
    "UConn" = "Connecticut", "UNC" = "North Carolina", "Miami (FL)" = "Miami FL",
    "Miami (OH)" = "Miami OH", "St. John's (NY)" = "St. John's", "Ole Miss" = "Mississippi",
    "NC State" = "N.C. State", "Pitt" = "Pittsburgh", "Loyola (IL)" = "Loyola Chicago",
    "McNeese" = "McNeese St.", "Grambling" = "Grambling St.", "Omaha" = "Nebraska Omaha",
    "Saint Francis (PA)" = "Saint Francis", "California Baptist" = "Cal Baptist",
    "Queens (NC)" = "Queens", "Queens University" = "Queens",
    "Texas A&M–Corpus Christi" = "Texas A&M Corpus Chris", "Corpus Christi" = "Texas A&M Corpus Chris",
    "FDU" = "Fairleigh Dickinson", "College of Charleston" = "Charleston",
    "USF" = "South Florida", "Louisiana (Lafayette)" = "Louisiana",
    "Saint Bonaventure" = "St. Bonaventure", "Sam Houston" = "Sam Houston St.",
    "NC Central" = "North Carolina Central", "NC A&T" = "North Carolina A&T",
    "Bethune-Cookman" = "Bethune Cookman", "Gardner-Webb" = "Gardner Webb",
    "SE Missouri State" = "Southeast Missouri St.", "SE Louisiana" = "Southeastern Louisiana",
    "American University" = "American", "UIC" = "Illinois Chicago",
    "UTRGV" = "UT Rio Grande Valley", "Seattle University" = "Seattle",
    "IUPUI" = "IU Indy", "Bryant University" = "Bryant"
  )
  ifelse(x %in% names(manual), manual[x], sub("^Cal State ", "Cal St. ", sub(" State$", " St.", x)))
}

# "J.T. Toppin" / "JT Toppin" / "Morez Johnson Jr." -> "jt toppin" / "morez johnson"
name_key <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
  x <- gsub("[.'’`-]", "", x)
  x <- gsub("\\s+(jr|sr|ii|iii|iv)$", "", x)
  trimws(gsub("\\s+", " ", x))
}
