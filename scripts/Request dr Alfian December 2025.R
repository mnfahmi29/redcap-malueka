library(readxl)
library(dplyr)
library(openxlsx)

# =============================================================================
# SETTINGS
# =============================================================================

cutoff   <- as.Date("2025-12-31")
in_file  <- "output/crf_merged_coded.xlsx"
out_file <- "output/crf_merged_coded_until_2025-12.xlsx"

# =============================================================================
# 1. LOAD
# =============================================================================

df <- read_excel(in_file, sheet = 1, guess_max = 5000)

# trial 3 uses Episode_Date; script 3 uses Episode_Admission_Date
date_col <- intersect(c("Episode_Date", "Episode_Admission_Date"), names(df))[1]
stopifnot(!is.na(date_col))
cat("Cut-off applied on:", date_col, "\n")

df <- df %>% mutate(.ep_date = as.Date(.data[[date_col]]))

# =============================================================================
# 2. SPLIT
# =============================================================================

until_cutoff <- df %>%
  filter(!is.na(.ep_date), .ep_date <= cutoff)

after_cutoff <- df %>%
  filter(!is.na(.ep_date), .ep_date > cutoff)

no_date <- df %>%
  filter(is.na(.ep_date))

# dates before the oldest CRF (2018) are probably typos (e.g. a birth date)
check_before_2018 <- until_cutoff %>%
  filter(.ep_date < as.Date("2018-01-01"))

stopifnot(nrow(until_cutoff) + nrow(after_cutoff) + nrow(no_date) == nrow(df))

# =============================================================================
# 3. SUMMARY
# =============================================================================

summary_tbl <- until_cutoff %>%
  group_by(Source_DB) %>%
  summarise(
    admissions = n(),
    patients   = n_distinct(`Medical Record Number`, na.rm = TRUE),
    first_date = min(.ep_date),
    last_date  = max(.ep_date),
    .groups = "drop"
  )

print(summary_tbl)
cat("Kept:", nrow(until_cutoff),
    "| after cut-off:", nrow(after_cutoff),
    "| no date (excluded):", nrow(no_date),
    "| check, before 2018:", nrow(check_before_2018), "\n")

# =============================================================================
# 4. EXPORT
# =============================================================================

write.xlsx(
  list(
    Data              = until_cutoff      %>% select(-.ep_date),
    summary           = summary_tbl,
    excluded_no_date  = no_date           %>% select(-.ep_date),
    check_before_2018 = check_before_2018 %>% select(-.ep_date)
  ),
  out_file,
  overwrite = TRUE,
  keepNA = TRUE
)

cat("Saved:", out_file, "\n")
