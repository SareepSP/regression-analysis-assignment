# =============================================================================
# 02_read.R  —  Analyse part 1: Read
#
# Imports the raw dataset, standardises names and types, runs data checks,
# and saves an analysis-ready copy. Nothing is removed or altered apart from
# names and types; any problem found stops the script.
#
# Run from the project root:   Rscript R/02_read.R
# Input : data/raw/qol_data.csv
# Output: data/processed/qol_clean.rds
#         output/tables/02_data_checks.csv
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(janitor)
})

if (!file.exists("R/02_read.R")) {
  stop("Run this script from the project root, e.g.  Rscript R/02_read.R")
}
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------
# 1. Import
# -----------------------------------------------------------------------------
# Column types are declared explicitly, so a malformed value shows up as a
# parsing problem instead of being guessed silently.
raw <- read_csv(
  "data/raw/qol_data.csv",
  col_types = cols(
    id = col_integer(),
    years_working = col_double(),
    phys_activity = col_double(),
    obesity = col_character(),
    qol = col_double()
  )
)
parse_issues <- problems(raw)

# -----------------------------------------------------------------------------
# 2. Clean names and set types
# -----------------------------------------------------------------------------
# clean_names() gives snake_case names. They are already snake_case here, so
# this is a safeguard against future edits to the raw file.
qol_clean <- raw %>%
  clean_names() %>%
  mutate(
    obesity_raw = obesity,
    # "not obese" is listed first, so it is the reference level in lm().
    obesity = factor(obesity, levels = c("not obese", "obese"))
  )

# -----------------------------------------------------------------------------
# 3. Checks
# -----------------------------------------------------------------------------
expected_names <- c("id", "years_working", "phys_activity", "obesity", "qol")

checks <- tibble::tribble(
  ~check, ~result, ~pass,
  "parsing problems on import", as.character(nrow(parse_issues)), nrow(parse_issues) == 0,
  "rows", as.character(nrow(qol_clean)), nrow(qol_clean) == 400,
  "column names as expected",
  paste(setdiff(names(qol_clean), "obesity_raw"), collapse = ", "),
  identical(setdiff(names(qol_clean), "obesity_raw"), expected_names),
  "types: id integer; years, activity, qol double; obesity factor",
  paste(vapply(select(qol_clean, all_of(expected_names)), function(x) class(x)[1], ""),
        collapse = ", "),
  is.integer(qol_clean$id) && is.double(qol_clean$years_working) &&
    is.double(qol_clean$phys_activity) && is.double(qol_clean$qol) &&
    is.factor(qol_clean$obesity),
  "obesity levels (reference first)", paste(levels(qol_clean$obesity), collapse = " < "),
  identical(levels(qol_clean$obesity), c("not obese", "obese")),
  "obesity: unrecognised labels became NA",
  as.character(sum(is.na(qol_clean$obesity) & !is.na(qol_clean$obesity_raw))),
  sum(is.na(qol_clean$obesity) & !is.na(qol_clean$obesity_raw)) == 0,
  "missing values (all columns)",
  paste(names(qol_clean), colSums(is.na(qol_clean)), sep = "=", collapse = "; "),
  !anyNA(qol_clean),
  "duplicate ids", as.character(sum(duplicated(qol_clean$id))), !any(duplicated(qol_clean$id)),
  "fully duplicated rows (excluding id)",
  as.character(sum(duplicated(select(qol_clean, -id, -obesity_raw)))),
  !any(duplicated(select(qol_clean, -id, -obesity_raw))),
  "years_working within 0-40",
  paste(range(qol_clean$years_working), collapse = " to "),
  all(between(qol_clean$years_working, 0, 40)),
  "phys_activity within 0-10",
  paste(range(qol_clean$phys_activity), collapse = " to "),
  all(between(qol_clean$phys_activity, 0, 10)),
  "qol within 0-100",
  paste(range(qol_clean$qol), collapse = " to "),
  all(between(qol_clean$qol, 0, 100))
)

qol_clean <- select(qol_clean, all_of(expected_names))

write_csv(checks, "output/tables/02_data_checks.csv")
cat("\n==== Data checks ====\n")
print(as.data.frame(checks), right = FALSE)

if (!all(checks$pass)) {
  stop("One or more data checks failed; see output/tables/02_data_checks.csv")
}

# -----------------------------------------------------------------------------
# 4. Save
# -----------------------------------------------------------------------------
# RDS keeps the factor and its level order, which a CSV would lose.
saveRDS(qol_clean, "data/processed/qol_clean.rds")
cat("\nAll checks passed. Saved data/processed/qol_clean.rds\n")
str(qol_clean)
