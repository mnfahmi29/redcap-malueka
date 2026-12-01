library(dplyr)
library(readxl)
library(tidyr)
library(writexl)
library(rlang)
library(stringr)

# 1. LOAD
data <- read_excel("input/Book280926.xlsx")

# 2. COLLAPSE DUPLICATES
merged_instance <- data %>%
  group_by(`Record ID`, `Repeat Instance`) %>%
  summarise(across(everything(), 
                   ~ {
                     non_na_vals <- na.omit(.)
                     if(length(non_na_vals) == 0) NA else non_na_vals[1]
                   }),
            .groups = "drop")

# 3. GET STATIC DATA
static_vars <- c("Record ID", "Patient initial", "Patient name", 
                 "Medical record number", "Sex", "Place of Birth", "Birth date")

static_data <- data %>%
  select(all_of(static_vars)) %>%
  distinct(`Record ID`, .keep_all = TRUE)

# 4. JOIN (remove static vars from merged_instance first)
ids_with_instance <- unique(data$`Record ID`[!is.na(data$`Repeat Instance`)])
ids_no_instance   <- setdiff(unique(data$`Record ID`), ids_with_instance)

cat("Records with demographics but no instance (dropped):",
    length(ids_no_instance), "\n")
print(ids_no_instance)

final_long <- merged_instance %>%
  select(-all_of(static_vars[-1])) %>%  # Keep Record ID, remove others
  left_join(static_data, by = "Record ID") %>%
  filter(!is.na(`Repeat Instance`)) %>%
  rename(Instance = `Repeat Instance`)

# 5. EXPORT
write_xlsx(final_long, "output/01_redcap_cleaned.xlsx")
