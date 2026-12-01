library(readxl)
library(dplyr)
library(stringr)
library(openxlsx)

# =============================================================================
# SETTINGS
# =============================================================================

in_file  <- "output/crf_merged_coded.xlsx"
out_file <- "output/MESCC_pneumonia.xlsx"

# =============================================================================
# 1. LOAD
# =============================================================================

df <- read_excel(in_file, sheet = "Data", guess_max = 10000)

# trial 3 uses Episode_Date; script 3 uses Episode_Admission_Date
date_col <- intersect(c("Episode_Date", "Episode_Admission_Date",
                        "Date of Admission", "Date of Initial Admission"), names(df))[1]
stopifnot(!is.na(date_col))
cat("Admission date taken from:", date_col, "\n")

df <- df %>% mutate(Admission_Date = as.Date(.data[[date_col]]))

# column if it exists, otherwise NA (some columns only exist in CRF 2025+)
col <- function(name) if (name %in% names(df)) df[[name]] else NA

is_yes <- function(x) str_to_lower(str_trim(as.character(x))) %in% c("yes", "checked", "1")

# worst MRC grade in one cell: "4", "3/5", "5555" -> 4, 3, 5
mrc <- function(x) {
  sapply(as.character(x), function(s) {
    v <- suppressWarnings(as.numeric(s))
    if (!is.na(v) && v <= 5) return(v)                 # "4", "4.0"
    d <- str_extract_all(s, "[0-5]")[[1]]              # "3/5", "5555"
    if (is.na(s) || length(d) == 0) NA_real_ else min(as.numeric(d))
  }, USE.NAMES = FALSE)
}

# whole CRF section = every column between two anchor columns
# (column order follows the REDCap / CRF 2025+ form; "Complete?" flags dropped)
block <- function(from, to) {
  i <- match(from, names(df))
  j <- match(to, names(df))
  if (is.na(i) || is.na(j) || j < i) {
    warning("Block not found: ", from, " -> ", to, call. = FALSE)
    return(character(0))
  }
  cols <- names(df)[i:j]
  cols[!str_detect(cols, "^Complete\\?")]
}

history_cols <- block("Diabetes mellitus", "Specify history of hospitalization")
lab_cols     <- block("Haemoglobin (g/dL)", "Measurement_34")
tx_cols      <- c(block("Surgery", "Other treatments (physiotherapy, etc)"),
                  intersect(c("Treatment Plan", "Other_Meds_Summary"), names(df)))

cat("Past history columns:", length(history_cols),
    "| lab columns:", length(lab_cols),
    "| treatment columns:", length(tx_cols), "\n")

# =============================================================================
# 2. SELECT MESCC + RECODE
# =============================================================================

mescc <- df %>%
  mutate(
    is_mescc = dx_mescc %in% 1 |
      (dx_secondary_cns %in% 1 &
         (is_yes(col("Spinal Compression")) | is_yes(col("Location (choice=Extradural)")))),
    
    # exposure: worst limb strength
    MRC_worst = pmin(mrc(col("Tubuh Kanan Bawah")), mrc(col("Tubuh Kiri Bawah")),
                     mrc(col("Tubuh Kanan Atas")),  mrc(col("Tubuh Kiri Atas")),
                     na.rm = TRUE),
    Motoric_Grade_Group = case_when(
      MRC_worst <= 2 ~ "0-2",
      MRC_worst <= 4 ~ "3-4",
      MRC_worst == 5 ~ "5"
    ),
    
    # outcome: pneumonia in complication fields
    complication_text = str_to_lower(paste(
      col("Treatment Complication"), col("Specify Treatment Complication"),
      col("Other diagnosis (list)"), sep = " | ")),
    complication_text = str_remove_all(complication_text, "biopsi aspirasi|aspirasi jarum|fnab"),
    pneu_complication = str_detect(
      complication_text,
      "pneumoni|\\bhap\\b|\\bvap\\b|aspirasi|infiltrat paru|infeksi paru"),
    
    # pneumonia / sepsis already coded by Script 4 from all diagnosis fields
    pneu_diagnosis = dx_pneumonia %in% 1,
    Pneumonia_Event = as.integer(pneu_complication | pneu_diagnosis),
    Pneumonia_Source = case_when(
      pneu_complication & pneu_diagnosis ~ "complication + diagnosis",
      pneu_complication                  ~ "complication",
      pneu_diagnosis                     ~ "diagnosis",
      TRUE                               ~ NA_character_
    ),
    Sepsis_Event = as.integer(dx_sepsis %in% 1 | is_yes(col("Sepsis")))
  ) %>%
  filter(is_mescc)

# =============================================================================
# 3. ONE ROW PER PATIENT (first admission)
# =============================================================================

mescc_pt <- mescc %>%
  group_by(`Medical Record Number`) %>%
  mutate(n_MESCC_episodes = n_distinct(Harmonized_Instance, na.rm = TRUE)) %>%
  ungroup() %>%
  arrange(`Medical Record Number`, Admission_Date, Harmonized_Instance) %>%
  distinct(`Medical Record Number`, .keep_all = TRUE) %>%
  select(any_of(c(
    "Source_DB", "Medical Record Number", "Patient Name", "Age Year", "Sex",
    "Episode_ID", "Harmonized_Instance", "Source_Instance", "n_MESCC_episodes",
    "Admission_Date", "dx_text_all", "dx_all",
    "Tubuh Kanan Atas", "Tubuh Kiri Atas", "Tubuh Kanan Bawah", "Tubuh Kiri Bawah",
    "Paresis/Paralysis (summary)", "MRC_worst", "Motoric_Grade_Group",
    "Treatment Complication", "Specify Treatment Complication",
    "Pneumonia_Event", "Pneumonia_Source", "Sepsis_Event",
    "Respiratory Rate", "Oxygen Saturation", "Body Temperature",
    "Karnofsky Performance Scale (KPS) (0-100)",
    paste0("C", 3:8), paste0("T", 1:12), paste0("L", 1:5), "S1",
    "Smoking currently", "Number of years smoking", "Body Mass Index (BMI)",
    history_cols,   # all past medical history
    lab_cols,       # all laboratory results
    tx_cols         # all treatments (surgery, RT, chemo, medicines, physio)
  )))

# =============================================================================
# 4. QUICK CHECK + EXPORT
# =============================================================================

cat("MESCC rows:", nrow(mescc), "| patients:", nrow(mescc_pt), "\n")
print(table(mescc_pt$Motoric_Grade_Group, mescc_pt$Pneumonia_Event, useNA = "ifany"))
print(table(mescc_pt$Pneumonia_Source, useNA = "ifany"))
print(table(Sepsis = mescc_pt$Sepsis_Event, Pneumonia = mescc_pt$Pneumonia_Event))

write.xlsx(mescc_pt, out_file, overwrite = TRUE, keepNA = TRUE)
cat("Saved:", out_file, "\n")
