# =============================================================================
# NEURO-ONCOLOGY CRF HARMONISATION
#
# DB A = master / reference CRF
# DB B = 2024-2025
# DB C = 2018-2024
#
# Unit of analysis: main clinical / hospitalization record
# Follow-up is excluded.
# =============================================================================


# =============================================================================
# 0. PACKAGES
# =============================================================================

library(readxl)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(openxlsx)


# =============================================================================
# 1. LOAD RAW DATA
# =============================================================================

dba_raw <- read_excel("output/02_redcap_cleaned_calibrated.xlsx")
dbb_raw <- read_excel("input/g24_long.xlsx")
dbc_raw <- read_excel("input/g18_long.xlsx")

cat(
  "DB A:", nrow(dba_raw), "rows x", ncol(dba_raw), "cols\n",
  "DB B:", nrow(dbb_raw), "rows x", ncol(dbb_raw), "cols\n",
  "DB C:", nrow(dbc_raw), "rows x", ncol(dbc_raw), "cols\n"
)


# =============================================================================
# 2. CLEAN EXCEL HEADER ARTIFACTS
# =============================================================================

clean_excel_names <- function(x) {
  x %>%
    str_replace_all("_x000D_\\\\n", " ") %>%
    str_replace_all("<br>", " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_trim()
}

# Important:
# clean B/C because their old CRFs contain Excel/HTML artifacts.
# Leave DB A names unchanged because DB A defines our canonical schema.

names(dbb_raw) <- clean_excel_names(names(dbb_raw))
names(dbc_raw) <- clean_excel_names(names(dbc_raw))


# =============================================================================
# 3. HELPER FUNCTIONS
# =============================================================================

parse_date_flex <- function(x) {
  
  # Already a Date
  if (inherits(x, "Date")) {
    return(x)
  }
  
  # Excel datetime
  if (inherits(x, "POSIXt")) {
    return(as.Date(x))
  }
  
  x <- as.character(x)
  x[x %in% c("", "NA", "N/A", "-", "NULL")] <- NA_character_
  
  suppressWarnings(
    coalesce(
      dmy(x),
      ymd(x),
      mdy(x)
    )
  )
}


clean_mrn <- function(x) {
  
  x <- as.character(x)
  
  # Remove Excel-style decimal if present
  x <- str_remove(x, "\\.0$")
  
  # Remove separators such as 02.22.15.11
  x <- str_remove_all(x, "[^0-9]")
  
  # Blank values -> NA
  x[x == ""] <- NA_character_
  
  # Pad shorter MR numbers
  ifelse(
    is.na(x),
    NA_character_,
    str_pad(x, width = 8, side = "left", pad = "0")
  )
}


safe_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}


onset_to_days <- function(x) {
  
  x <- tolower(trimws(as.character(x)))
  
  x[x %in% c("", "na", "n/a", "-", "unknown")] <- NA_character_
  
  days_m   <- str_match(x, "(\\d+\\.?\\d*)\\s*day")
  hours_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*hour")
  weeks_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*week")
  months_m <- str_match(x, "(\\d+\\.?\\d*)\\s*month")
  years_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*year")
  
  case_when(
    !is.na(days_m[, 2])   ~ as.numeric(days_m[, 2]),
    !is.na(hours_m[, 2])  ~ as.numeric(hours_m[, 2]) / 24,
    !is.na(weeks_m[, 2])  ~ as.numeric(weeks_m[, 2]) * 7,
    !is.na(months_m[, 2]) ~ as.numeric(months_m[, 2]) * 30,
    !is.na(years_m[, 2])  ~ as.numeric(years_m[, 2]) * 365,
    TRUE                   ~ suppressWarnings(as.numeric(x))
  )
}

# =============================================================================
# 4. DB A DERIVED VARIABLE FUNCTIONS
# =============================================================================

build_paresis_summary <- function(df) {
  
  paresis_map <- list(
    "no paresis" =
      "Paresis / paralysis (choice=no paresis)",
    
    "paraparesis superior" =
      "Paresis / paralysis (choice=paraparesis superior)",
    
    "paraparesis inferior" =
      "Paresis / paralysis (choice=paraparesis inferior)",
    
    "tetraparesis" =
      "Paresis / paralysis (choice=tetraparesis)",
    
    "monoparesis" =
      "Paresis / paralysis (choice=monoparesis)",
    
    "hemiparesis dextra" =
      "Paresis / paralysis (choice=hemiparesis dextra)",
    
    "hemiparesis sinistra" =
      "Paresis / paralysis (choice=hemiparesis sinistra)",
    
    "paraplegia superior" =
      "Paresis / paralysis (choice=paraplegia superior)",
    
    "paraplegia inferior" =
      "Paresis / paralysis (choice=paraplegia inferior)",
    
    "tetraplegia" =
      "Paresis / paralysis (choice=tetraplegia)",
    
    "monoplegia" =
      "Paresis / paralysis (choice=monoplegia)",
    
    "hemiplegia dextra" =
      "Paresis / paralysis (choice=hemiplegia dextra)",
    
    "hemiplegia sinistra" =
      "Paresis / paralysis (choice=hemiplegia sinistra)"
  )
  
  apply(df, 1, function(row) {
    
    checked <- character(0)
    
    for (label in names(paresis_map)) {
      
      col <- paresis_map[[label]]
      
      if (
        col %in% names(row) &&
        !is.na(row[[col]]) &&
        tolower(as.character(row[[col]])) == "checked"
      ) {
        checked <- c(checked, label)
      }
    }
    
    if (length(checked) == 0) {
      return(NA_character_)
    }
    
    paste(checked, collapse = "; ")
  })
}


build_seizure_summary <- function(df) {
  
  seizure_map <- list(
    "Focal to Bilateral Tonic-Clonic" =
      "Focal to Bilateral Tonic-Clonic Seizure",
    
    "General Tonic-Clonic" =
      "General Tonic-Clonic Seizure",
    
    "Motoric Seizure" =
      "Motoric Seizure",
    
    "Focal Seizure" =
      "Focal Seizure",
    
    "General Seizure" =
      "General Seizure"
  )
  
  no_col <- "Seizure (choice=No seizure)"
  
  apply(df, 1, function(row) {
    
    checked <- character(0)
    
    for (label in names(seizure_map)) {
      
      col <- seizure_map[[label]]
      
      if (
        col %in% names(row) &&
        !is.na(row[[col]]) &&
        tolower(as.character(row[[col]])) == "yes"
      ) {
        checked <- c(checked, label)
      }
    }
    
    if (
      no_col %in% names(row) &&
      !is.na(row[[no_col]]) &&
      tolower(as.character(row[[no_col]])) == "checked" &&
      length(checked) == 0
    ) {
      return("No seizure")
    }
    
    if (length(checked) == 0) {
      return(NA_character_)
    }
    
    paste(checked, collapse = "; ")
  })
}

# =============================================================================
# 5. PROCESS DB A — MASTER SCHEMA
# =============================================================================

# Follow-up-only fields in DB A.
#
# Do NOT include:
# - inpatient KPS
# - inpatient Barthel
# - discharge KPS
# - discharge Barthel
#
# Date Deceased is retained as an outcome.

followup_only_patterns <- c(
  "^Date of follow-up$",
  "^Follow-up method$",
  "^Condition at follow-up$",
  "^Karnofsky Performance Status Scale \\(KPS\\)(_[0-9]+)?$",
  "^Barthel Index \\(BI\\)( ?_[0-9]+)?$",
  "^RANO criteria(_[0-9]+)?$",
  "^Examiner name$"
)

is_followup_col <- Reduce(
  `|`,
  lapply(
    followup_only_patterns,
    function(p) str_detect(names(dba_raw), regex(p, ignore_case = TRUE))
  )
)

dba_proc <- dba_raw[, !is_followup_col]

dba_proc <- dba_proc %>%
  mutate(
    
    Source_DB = "CRF 2025+",
    
    # -------------------------------------------------------------------------
    # IDENTIFIERS
    # -------------------------------------------------------------------------
    
    `Patient Name` =
      as.character(`Patient name`),
    
    `Patient Initial` =
      as.character(`Patient initial`),
    
    `Medical Record Number` =
      clean_mrn(`Medical record number`),
    
    # -------------------------------------------------------------------------
    # CORE DATES
    # -------------------------------------------------------------------------
    
    `Birth Date` =
      parse_date_flex(`Birth date`),
    
    `Date of Admission` =
      parse_date_flex(`Date of Admission`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of hospital discharge`),
    
    # -------------------------------------------------------------------------
    # DERIVED CLINICAL VARIABLES
    # -------------------------------------------------------------------------
    
    Alertness =
      if_else(
        is.na(`Glasgow Coma Scale: Eye`) &
          is.na(`Glasgow Coma Scale: Verbal`) &
          is.na(`Glasgow Coma Scale: Motoric`),
        
        NA_character_,
        
        paste0(
          "E", coalesce(as.character(`Glasgow Coma Scale: Eye`), "X"),
          "V", coalesce(as.character(`Glasgow Coma Scale: Verbal`), "X"),
          "M", coalesce(as.character(`Glasgow Coma Scale: Motoric`), "X")
        )
      ),
    
    `Paresis/Paralysis (summary)` =
      build_paresis_summary(dba_raw),
    
    `Seizure (summary)` =
      build_seizure_summary(dba_raw)
  )

dba_proc <- dba_proc %>%
  mutate(
    
    Source_DB = "CRF 2025+",
    
    # -------------------------------------------------------------------------
    # IDENTIFIERS
    # -------------------------------------------------------------------------
    
    `Patient Name` =
      as.character(`Patient name`),
    
    `Patient Initial` =
      as.character(`Patient initial`),
    
    `Medical Record Number` =
      clean_mrn(`Medical record number`),
    
    # -------------------------------------------------------------------------
    # CORE DATES
    # -------------------------------------------------------------------------
    
    `Birth Date` =
      parse_date_flex(`Birth date`),
    
    `Date of Admission` =
      parse_date_flex(`Date of Admission`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of hospital discharge`),
    
    # -------------------------------------------------------------------------
    # DERIVED CLINICAL VARIABLES
    # -------------------------------------------------------------------------
    
    Alertness =
      if_else(
        is.na(`Glasgow Coma Scale: Eye`) &
          is.na(`Glasgow Coma Scale: Verbal`) &
          is.na(`Glasgow Coma Scale: Motoric`),
        
        NA_character_,
        
        paste0(
          "E", coalesce(as.character(`Glasgow Coma Scale: Eye`), "X"),
          "V", coalesce(as.character(`Glasgow Coma Scale: Verbal`), "X"),
          "M", coalesce(as.character(`Glasgow Coma Scale: Motoric`), "X")
        )
      ),
    
    `Paresis/Paralysis (summary)` =
      build_paresis_summary(dba_raw),
    
    `Seizure (summary)` =
      build_seizure_summary(dba_raw)
  )

dba_proc <- dba_proc %>%
  mutate(
    
    Source_DB = "CRF 2025+",
    
    # -------------------------------------------------------------------------
    # IDENTIFIERS
    # -------------------------------------------------------------------------
    
    `Patient Name` =
      as.character(`Patient name`),
    
    `Patient Initial` =
      as.character(`Patient initial`),
    
    `Medical Record Number` =
      clean_mrn(`Medical record number`),
    
    # -------------------------------------------------------------------------
    # CORE DATES
    # -------------------------------------------------------------------------
    
    `Birth Date` =
      parse_date_flex(`Birth date`),
    
    `Date of Admission` =
      parse_date_flex(`Date of Admission`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of hospital discharge`),
    
    # -------------------------------------------------------------------------
    # DERIVED CLINICAL VARIABLES
    # -------------------------------------------------------------------------
    
    Alertness =
      if_else(
        is.na(`Glasgow Coma Scale: Eye`) &
          is.na(`Glasgow Coma Scale: Verbal`) &
          is.na(`Glasgow Coma Scale: Motoric`),
        
        NA_character_,
        
        paste0(
          "E", coalesce(as.character(`Glasgow Coma Scale: Eye`), "X"),
          "V", coalesce(as.character(`Glasgow Coma Scale: Verbal`), "X"),
          "M", coalesce(as.character(`Glasgow Coma Scale: Motoric`), "X")
        )
      ),
    
    `Paresis/Paralysis (summary)` =
      build_paresis_summary(dba_raw),
    
    `Seizure (summary)` =
      build_seizure_summary(dba_raw)
  )

# =============================================================================
# 6. NORMALIZE DB A DATE STORAGE
# =============================================================================

# Convert existing POSIXct/POSIXt datetime variables to Date.
# This preserves all meaningful DB-A dates while removing meaningless 00:00:00.

dba_proc <- dba_proc %>%
  mutate(
    across(
      where(~ inherits(.x, "POSIXct") || inherits(.x, "POSIXt")),
      as.Date
    )
  )

# =============================================================================
# 7. DB A DATE AUDIT
# =============================================================================

dba_date_audit <- tibble(
  variable = names(dba_proc),
  class = sapply(dba_proc, function(x) class(x)[1])
) %>%
  filter(
    str_detect(variable, regex("date", ignore_case = TRUE)) |
      class %in% c("Date", "POSIXct", "POSIXt")
  )

print(dba_date_audit, n = Inf)

# =============================================================================
# 8. DB A FOLLOW-UP EXCLUSION AUDIT
# =============================================================================

removed_from_dba <- setdiff(
  names(dba_raw),
  names(dba_proc)
)

cat("\nRemoved from DB A:\n")
print(removed_from_dba)

cat(
  "\nDB A:",
  nrow(dba_proc), "rows x",
  ncol(dba_proc), "columns\n"
)

must_keep <- c(
  "Patient Name",
  "Patient Initial",
  "Medical Record Number",
  "Birth Date",
  "Date of Admission",
  "Date of hospital discharge",
  "Karnofsky Performance Scale (KPS) (0-100)",
  "Barthel Index (BI) (0-100)",
  "Karnofsky Performance Status Scale (KPS) at discharge",
  "Barthel Index at discharge",
  "Date Deceased",
  "Paresis/Paralysis (summary)",
  "Seizure (summary)"
)

tibble(
  variable = must_keep,
  present = must_keep %in% names(dba_proc)
)

print(removed_from_dba)

tibble(
  variable = must_keep,
  present = must_keep %in% names(dba_proc)
)

# =============================================================================
# 9. PROCESS DB B
# =============================================================================

# -----------------------------------------------------------------------------
# 9.1 Identify long / variable column names
# -----------------------------------------------------------------------------

onset_col_b <- grep(
  "^Onset",
  names(dbb_raw),
  value = TRUE
)[1]

cancer_hist_b <- grep(
  "history of cancer.*specify",
  names(dbb_raw),
  value = TRUE,
  ignore.case = TRUE
)[1]

hospital_hist_b <- grep(
  "if there was history of hospitalization",
  names(dbb_raw),
  value = TRUE,
  ignore.case = TRUE
)[1]

surgery_col_b <- grep(
  "^1\\. Surgery",
  names(dbb_raw),
  value = TRUE
)[1]

radiation_col_b <- grep(
  "^2\\. Radiation",
  names(dbb_raw),
  value = TRUE
)[1]

chemo_col_b <- grep(
  "^3\\. Chemotherapy",
  names(dbb_raw),
  value = TRUE
)[1]


# Check that these were found correctly
cat("\nDB B detected columns:\n")

print(c(
  onset = onset_col_b,
  cancer_history = cancer_hist_b,
  hospitalization_history = hospital_hist_b,
  surgery = surgery_col_b,
  radiation = radiation_col_b,
  chemotherapy = chemo_col_b
))

# -----------------------------------------------------------------------------
# 9.2 Create convenient internal names
# -----------------------------------------------------------------------------

dbb2 <- dbb_raw %>%
  rename(
    Onset_raw = all_of(onset_col_b),
    cancer_history_raw = all_of(cancer_hist_b),
    hospitalization_history_raw = all_of(hospital_hist_b),
    surgery_raw = all_of(surgery_col_b),
    radiation_raw = all_of(radiation_col_b),
    chemotherapy_raw = all_of(chemo_col_b)
  )

# =============================================================================
# 10. DB B — IDENTIFIERS / DEMOGRAPHICS
# =============================================================================

dbb_ids <- dbb2 %>%
  transmute(
    
    Source_DB = "CRF 2024-2025",
    
    `Patient Name` =
      as.character(Name),
    
    `Patient Initial` =
      as.character(Initial),
    
    `Medical Record Number` =
      clean_mrn(`MR Number`),
    
    `Birth Date` =
      parse_date_flex(`Date of Birth`),
    
    `Age Year` =
      safe_numeric(Age),
    
    Sex =
      as.character(Sex),
    
    `Referral status` =
      as.character(`Referral Status`),
    
    `Referred from` =
      as.character(`(If referral) referred from`),
    
    `Highest education` =
      as.character(`Highest education`),
    
    `Marital status` =
      as.character(`Marital status`),
    
    Religion =
      as.character(Religion),
    
    Address =
      as.character(Address)
  )

# =============================================================================
# 11. DB B — DATES
# =============================================================================

dbb_dates <- dbb2 %>%
  transmute(
    
    `Date of Initial Admission` =
      parse_date_flex(`Date of initial admission`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of Discharge`)
  )

# =============================================================================
# 12. DB B — PRESENTING SYMPTOMS
# =============================================================================

dbb_symptoms <- dbb2 %>%
  transmute(
    
    `Main symptom at admission` =
      as.character(`Main symptom`),
    
    # Preserve original text
    Onset_raw =
      as.character(Onset_raw),
    
    # Derived harmonised variable
    Onset_days =
      onset_to_days(Onset_raw),
    
    `Onset type` =
      as.character(`Onset type`),
    
    `Loss of consciousness` =
      as.character(`Loss of consciousness`),
    
    Anosmia =
      as.character(Anosmia),
    
    `Loss of vision` =
      as.character(`Loss of vision`),
    
    Diplopia =
      as.character(Diplopia),
    
    `Facial paralysis` =
      as.character(`Facial paralysis`),
    
    `Balance disorder` =
      as.character(`Balance disorder`),
    
    Dysarthria =
      as.character(Dysarthria),
    
    Dysphagia =
      as.character(Dysphagia),
    
    Headache =
      as.character(Headache),
    
    `Dizziness / vertigo` =
      as.character(`Dizziness/vertigo`),
    
    `Nausea / vomiting` =
      as.character(`Nausea/vomiting`),
    
    `Speech changes` =
      as.character(
        `Speech changes (e.g. aphasia, slow communication, etc)`
      ),
    
    `Personality / behavioral changes` =
      as.character(`Personality/behavioral changes`),
    
    `Gait abnormality` =
      as.character(`Gait abnormality`),
    
    `Sensory disorder` =
      as.character(`Sensory disorder`),
    
    `Paresis/Paralysis (summary)` =
      as.character(`Paresis/paralysis`),
    
    `Seizure (summary)` =
      as.character(Seizure),
    
    `Other symptoms (if any)` =
      as.character(`Other symptoms (if any)`)
  )

# =============================================================================
# 13. DB B — COMORBIDITIES / HISTORY
# =============================================================================

dbb_history <- dbb2 %>%
  transmute(
    
    `Diabetes mellitus` =
      as.character(`Diabetes mellitus`),
    
    `Renal insufficiency` =
      as.character(`Renal insufficiency`),
    
    `Hepatic insufficiency` =
      as.character(`Hepatic insufficiency`),
    
    `Cardiovascular disease` =
      as.character(`Cardiovascular disease`),
    
    Sepsis =
      as.character(Sepsis),
    
    Trauma =
      as.character(Trauma),
    
    Stroke =
      as.character(Stroke),
    
    `HIV / AIDS` =
      as.character(`HIV/AIDS`),
    
    Others =
      as.character(Others),
    
    `History of cancer` =
      as.character(`History of cancer`),
    
    # DB B stores location/histology/TNM/date together.
    # DO NOT pretend this is only "Type (histology)".
    `History of cancer details` =
      as.character(cancer_history_raw),
    
    `History of hospitalization` =
      as.character(`History of Hospitalization`),
    
    `Specify history of hospitalization` =
      as.character(hospitalization_history_raw)
  )

# =============================================================================
# 14. DB B — LIFESTYLE / EXPOSURE
# =============================================================================

dbb_lifestyle <- dbb2 %>%
  transmute(
    
    `Smoking currently` =
      as.character(`Smoking currently`),
    
    `Number of years smoking` =
      safe_numeric(
        `If smoking currently, number of years smoking`
      ),
    
    `Smoking previously (filled if a patient who previously smoked has now stopped smoking)` =
      as.character(
        `Smoking previously (fill if the patient currently does not smoke)`
      ),
    
    `Number of years smoking previously` =
      safe_numeric(
        `If smoking previously, number of years smoking`
      ),
    
    `Second hand smoke (SHS)` =
      as.character(`Second Hand Smoking`),
    
    # B has one summary variable while A is more granular
    `Occupational Exposure Summary` =
      as.character(
        `Occupational Exposure (If others, please specify)`
      ),
    
    `Indoor air pollutant` =
      as.character(`Indoor air pollutant`),
    
    `Type of indoor air pollutant` =
      as.character(`Type of indoor air pollutant`),
    
    `Outdoor air pollutant` =
      as.character(`Outdoor air pollutant`),
    
    `Type of outdoor air pollutant` =
      as.character(`Type of outdoor air pollutant`),
    
    `Alcohol consumption` =
      as.character(`Alcohol consumption`),
    
    `Number of years drinking alcohol` =
      safe_numeric(
        `If there was alcohol consumption, number of years drinking alcohol`
      ),
    
    `Chemical exposure` =
      as.character(`Chemical Exposure`),
    
    `Chemical exposure details` =
      as.character(
        `Type of chemical exposure and Length of exposure`
      ),
    
    `Height (cm)` =
      safe_numeric(`Body height (cm)`),
    
    `Weight (kg)` =
      safe_numeric(`Body weight (kg)`),
    
    `Contraceptive use` =
      as.character(Contraceptive),
    
    `Contraceptive details` =
      as.character(
        `Type(s) of contraceptive(s) and Duration`
      ),
    
    `Herbal/traditional medication use` =
      as.character(
        `Herbal/traditional medication use, specify the type(s) of medication(s) and duration (fill 'none' if no use)`
      ),
    
    `Duration mobile phone usage (hours/day)` =
      safe_numeric(`Mobile phone usage (hours/day)`),
    
    `Family history of cancer (specify) (fill 'none' if no family history)` =
      as.character(
        `Family history of cancer (specify) (fill 'none' if no family history)`
      )
  )

# =============================================================================
# 15. DB B — CLINICAL / NEUROLOGICAL EXAMINATION
# =============================================================================

dbb_clinical <- dbb2 %>%
  transmute(
    
    `Glasgow Coma Scale: Eye` =
      safe_numeric(`Glasgow Coma Scale: Eye`),
    
    `Glasgow Coma Scale: Verbal` =
      as.character(`Glasgow Coma Scale: Verbal`),
    
    `Glasgow Coma Scale: Motoric` =
      as.character(`Glasgow Coma Scale: Motor`),
    
    Alertness =
      if_else(
        is.na(`Glasgow Coma Scale: Eye`) &
          is.na(`Glasgow Coma Scale: Verbal`) &
          is.na(`Glasgow Coma Scale: Motor`),
        
        NA_character_,
        
        paste0(
          "E", coalesce(as.character(`Glasgow Coma Scale: Eye`), "X"),
          "V", coalesce(as.character(`Glasgow Coma Scale: Verbal`), "X"),
          "M", coalesce(as.character(`Glasgow Coma Scale: Motor`), "X")
        )
      ),
    
    `NPS (0-10)` =
      safe_numeric(`NPS (0-10)`),
    
    `Karnofsky Performance Scale (KPS) (0-100)` =
      safe_numeric(
        `Karnofsky Performance Scale (KPS) (0-100)`
      ),
    
    `Barthel Index (BI) (0-100)` =
      safe_numeric(`Barthel Index (BI) (0-100)`),
    
    `Cranial nerves deficits` =
      as.character(`Cranial nerves deficits`),
    
    `Meningeal signs` =
      as.character(`Meningeal signs`),
    
    `Motoric deficits` =
      as.character(`Motoric deficits`),
    
    `Sensory deficits` =
      as.character(`Sensory deficits`),
    
    `Other deficits (if any)` =
      as.character(`Other deficits (if any)`),
    
    `Mini Mental State Examination (MMSE)` =
      as.character(MMSE),
    
    `Montreal Cognitive Assessment (MoCA-Ina)` =
      as.character(`MoCA INA`),
    
    ADL =
      safe_numeric(ADL),
    
    IADL =
      safe_numeric(IADL)
  )

# =============================================================================
# 16. DB B — LABORATORY
# =============================================================================

dbb_labs <- dbb2 %>%
  transmute(
    
    `Haemoglobin (g/dL)` =
      safe_numeric(`Haemoglobin (g/dL)`),
    
    `Haematocrit (%)` =
      safe_numeric(`Haematocrit (%)`),
    
    `Platelets (10^3/mcL)` =
      safe_numeric(`Platelets (10^3/uL)`),
    
    `Red blood cell (RBC) count (10^6/mcL)` =
      safe_numeric(`RBC Count (10^6/uL)`),
    
    `White blood cell (WBC) count (10^3/mcL)` =
      safe_numeric(`WBC Count (10^3/uL)`),
    
    `Neutrophils (%Neu)` =
      safe_numeric(`%Neu`),
    
    `Lymphoblasts (%Lim)` =
      safe_numeric(`%Lim`),
    
    `Monocytes (%Mono)` =
      safe_numeric(`%Mono`),
    
    `Eosinophils (%Eos)` =
      safe_numeric(`%Eos`),
    
    `Basophils (%Bas)` =
      safe_numeric(`%Bas`),
    
    `SGOT (AST) (U/L)` =
      safe_numeric(`SGOT (U/L)`),
    
    `SGPT (ALT) (U/L)` =
      safe_numeric(`SGPT (U/L)`),
    
    `Total protein (g/dL)` =
      safe_numeric(`Total Protein (g/dL)`),
    
    `Serum globulin (g/dL)` =
      safe_numeric(`Serum globulin (g/dL)`),
    
    `Serum albumin (g/dL)` =
      safe_numeric(`Serum Albumin (g/dL)`),
    
    `BUN (mg/dL)` =
      safe_numeric(`BUN (mg/dL)`),
    
    `Creatinine (mg/dL)` =
      safe_numeric(`Creatinine (mg/dL)`),
    
    `Random blood glucose (mg/dL)` =
      safe_numeric(`Random Blood Glucose (mg/dL)`),
    
    `Fasting blood glucose (mg/dL)` =
      safe_numeric(`Fasting Blood Glucose (mg/dL)`),
    
    `2hPP blood glucose (mg/dL)` =
      safe_numeric(`2hPP Blood Glucose (mg/dL)`),
    
    `HbA1c (%)` =
      safe_numeric(`Hba1C (%)`),
    
    `Triglyceride (mg/dL)` =
      safe_numeric(`Triglyceride (mg/dL)`),
    
    `Total cholesterol (mg/dL)` =
      safe_numeric(`Total Cholesterol (mg/dL)`),
    
    `LDL (mg/dL)` =
      safe_numeric(`LDL (mg/dL)`),
    
    `HDL (mg/dL)` =
      safe_numeric(`HDL (mg/dL)`),
    
    `Uric acid (mg/dL)` =
      safe_numeric(`Uric Acid (mg/dL)`),
    
    `D-Dimer (mcg/L)` =
      safe_numeric(`D dimer`),
    
    `Fibrinogen (mg/dL)` =
      safe_numeric(Fibrinogen),
    
    `APTT (seconds)` =
      safe_numeric(APTT),
    
    `APTT control (seconds)` =
      safe_numeric(`APTT kontrol`),
    
    `PT (seconds)` =
      safe_numeric(PT),
    
    `PT control (seconds)` =
      safe_numeric(`PT kontrol`),
    
    `INR (seconds)` =
      safe_numeric(INR),
    
    `Sodium (Na) (mmol/L)` =
      safe_numeric(`Natrium (mmol/L)`),
    
    `Potassium (K) (mmol/L)` =
      safe_numeric(`Kalium (mmol/L)`),
    
    `Chloride (Cl) (mmol/L)` =
      safe_numeric(`Chloride (mmol/L)`),
    
    `Magnesium (Mg) (mEq/L)` =
      safe_numeric(`Magnesium (mEq/L)`),
    
    `Calcium (Ca) (mmol/L)` =
      safe_numeric(`Calcium (mmol/L)`),
    
    `Alpha fetoprotein (ng/mL)` =
      safe_numeric(`Alpha Fetoprotein (ng/mL)`),
    
    `Beta human chorionic gonadotropin (HCG) (IU/L)` =
      safe_numeric(`Beta-HCG (IU/L)`),
    
    `CA19-9 (U/mL)` =
      safe_numeric(`CA19-9 (U/mL)`),
    
    `Carcinoembryonic antigen (CEA) (mcg/L)` =
      safe_numeric(`CEA (ug/L)`),
    
    `Prostatic acid phosphatase (PAP) (U/dL)` =
      safe_numeric(`PAP (U/dL)`),
    
    `Prostate specific antigen (PSA) (mcg/L)` =
      safe_numeric(`PSA (mcg/L)`),
    
    `C-reactive protein (mg/L)` =
      safe_numeric(`CRP (mg/L)`),
    
    `LDH (U/L)` =
      safe_numeric(`LDH (U/L)`),
    
    `Other Lab Data` =
      as.character(`Other Lab Data`)
  )

# =============================================================================
# 17. DB B — IMAGING
# =============================================================================

dbb_imaging <- dbb2 %>%
  transmute(
    
    `Is the CT scan done on/during hospitalization ?` =
      as.character(
        `Is the CT scan done on/during hospitalization?`
      ),
    
    `CT Contrast` =
      as.character(Contrast),
    
    # DB A canonical CT examination date
    `Date of Examination` =
      parse_date_flex(Date_dup1),
    
    `Interpretation    (kesimpulan ekspertise)` =
      as.character(`CT Scan Interpretation`),
    
    
    `Is the MRI done on/during hospitalization ?` =
      as.character(
        `Is the MRI done on/during hospitalization?`
      ),
    
    `MRI Contrast` =
      as.character(Contrast_dup1),
    
    # DB A canonical head MRI date
    `Date of Examination_37` =
      parse_date_flex(Date_dup2),
    
    `Other Interpretation` =
      as.character(`MRI Interpretation`),
    
    
    # Other examination
    `Other Examination Name` =
      as.character(`Examination name`),
    
    `Other Examination Date` =
      parse_date_flex(`Date of examination`),
    
    `Other Examination Interpretation` =
      as.character(Interpretation)
  )

# =============================================================================
# 18. DB B — DIAGNOSIS / PATHOLOGY
# =============================================================================

dbb_dx <- dbb2 %>%
  transmute(
    
    `Histologic Type (WHO Classification of tumours of the CNS)` =
      as.character(`Histologic Type`),
    
    `Histologic Grade (WHO Histologic Grade)` =
      as.character(`WHO Grade`),
    
    `Clinical Diagnosis` =
      as.character(`Clinical Diagnosis`),
    
    `Topical Diagnosis` =
      as.character(`Topical Diagnosis`),
    
    `Diagnosis of Aetiology` =
      as.character(`Diagnosis of Aetiology`),
    
    `Other diagnosis (list)` =
      as.character(`Other diagnosis (list)`),
    
    `Tumor Coding` =
      as.character(
        `Coding (Glioma=1/Meningioma=2/Other PBT=3/Spinal Tumor=4/Brain Metas=5/Spinal Metas=6)`
      ),
    
    # Convenient combined variable, but originals remain available
    Diagnosis =
      paste(
        ifelse(
          !is.na(`Clinical Diagnosis`),
          paste0("Clinical: ", `Clinical Diagnosis`),
          ""
        ),
        
        ifelse(
          !is.na(`Topical Diagnosis`),
          paste0("Topical: ", `Topical Diagnosis`),
          ""
        ),
        
        ifelse(
          !is.na(`Diagnosis of Aetiology`),
          paste0("Aetiology: ", `Diagnosis of Aetiology`),
          ""
        ),
        
        sep = " | "
      ) %>%
      str_replace_all(
        "(\\s*\\|\\s*){2,}",
        " | "
      ) %>%
      str_remove("^\\s*\\|\\s*") %>%
      str_remove("\\s*\\|\\s*$") %>%
      str_trim() %>%
      na_if("")
  )

# =============================================================================
# 19. DB B — TREATMENT
# =============================================================================

dbb_treatment <- dbb2 %>%
  transmute(
    
    `Surgery Summary` =
      as.character(surgery_raw),
    
    `Radiation Therapy Summary` =
      as.character(radiation_raw),
    
    `Chemotherapy Summary` =
      as.character(chemotherapy_raw),
    
    `Other medications (list)` =
      as.character(`Other medications (list)`),
    
    `Other treatments (physiotherapy, etc)` =
      as.character(
        `Other treatments (physiotherapy, etc)`
      ),
    
    `Treatment Plan` =
      paste(
        ifelse(
          !is.na(surgery_raw),
          paste0("Surgery: ", surgery_raw),
          ""
        ),
        
        ifelse(
          !is.na(radiation_raw),
          paste0("Radiation: ", radiation_raw),
          ""
        ),
        
        ifelse(
          !is.na(chemotherapy_raw),
          paste0("Chemotherapy: ", chemotherapy_raw),
          ""
        ),
        
        sep = " | "
      ) %>%
      str_replace_all(
        "(\\s*\\|\\s*){2,}",
        " | "
      ) %>%
      str_remove("^\\s*\\|\\s*") %>%
      str_remove("\\s*\\|\\s*$") %>%
      str_trim() %>%
      na_if("")
  )

# =============================================================================
# 20. DB B — DISCHARGE
# =============================================================================

dbb_discharge <- dbb2 %>%
  transmute(
    
    `Condition at discharge` =
      as.character(`Condition at Discharge`),
    
    `Karnofsky Performance Status Scale (KPS) at discharge` =
      safe_numeric(`KPS at Discharge`)
  )

# =============================================================================
# 21. ASSEMBLE DB B
# =============================================================================

dbb_proc <- bind_cols(
  dbb_ids,
  dbb_dates,
  dbb_symptoms,
  dbb_history,
  dbb_lifestyle,
  dbb_clinical,
  dbb_labs,
  dbb_imaging,
  dbb_dx,
  dbb_treatment,
  dbb_discharge
)

cat(
  "\nDB B processed:",
  nrow(dbb_proc), "rows x",
  ncol(dbb_proc), "columns\n"
)

# =============================================================================
# 22. DB B QC
# =============================================================================

duplicated_b <- names(dbb_proc)[duplicated(names(dbb_proc))]

if (length(duplicated_b) == 0) {
  
  cat("DB B: no duplicated column names.\n")
  
} else {
  
  cat("WARNING: duplicated DB B columns:\n")
  print(duplicated_b)
}

glimpse(dbb_proc)

# =============================================================================
# 23. PROCESS DB C
# =============================================================================
#
# DB C is the oldest / least granular CRF.
# Map genuine equivalents to DB A canonical names.
# Preserve coarse DB C variables as summary fields where necessary.
# =============================================================================


# =============================================================================
# 24. DB C — IDENTIFIERS / DEMOGRAPHICS
# =============================================================================

dbc_ids <- dbc_raw %>%
  transmute(
    
    Source_DB = "CRF pre-2024",
    
    `Patient Name` =
      as.character(Name),
    
    `Patient Initial` =
      as.character(Initial),
    
    `Medical Record Number` =
      clean_mrn(`MR Number`),
    
    `Birth Date` =
      parse_date_flex(`Date of Birth`),
    
    `Age Year` =
      safe_numeric(Age),
    
    Sex =
      as.character(Sex),
    
    `Referral status` =
      as.character(`Referral Status`)
  )

# =============================================================================
# 25. DB C — DATES
# =============================================================================

dbc_dates <- dbc_raw %>%
  transmute(
    
    `Date of Initial Admission` =
      parse_date_flex(`Date of initial admission`),
    
    `Date of Form Filling` =
      parse_date_flex(`Date of Form Filling`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of Discharge`)
  )

# =============================================================================
# 26. DB C — PRESENTING SYMPTOMS
# =============================================================================

dbc_symptoms <- dbc_raw %>%
  transmute(
    
    `Main symptom at admission` =
      as.character(`Main symptom`),
    
    # Preserve exactly what C recorded
    Onset_raw =
      as.character(Onset),
    
    # Additional harmonized variable
    Onset_days =
      onset_to_days(Onset_raw),
    
    # C does not separate individual symptoms
    `Other symptoms (if any)` =
      as.character(`Other Symptoms & Signs`)
  )

# =============================================================================
# 27. DB C — MEDICAL HISTORY
# =============================================================================

dbc_history <- dbc_raw %>%
  transmute(
    
    `Past History Summary` =
      as.character(`Past History`),
    
    `History of hospitalization` =
      as.character(`History of Hospitalization`)
  )

# =============================================================================
# 28. DB C — LIFESTYLE / EXPOSURES
# =============================================================================

dbc_lifestyle <- dbc_raw %>%
  transmute(
    
    `Smoking currently` =
      as.character(Smoking),
    
    `Smoking previously (filled if a patient who previously smoked has now stopped smoking)` =
      as.character(`Smoking previously`),
    
    `Second hand smoke (SHS)` =
      as.character(`Second Hand Smoking`),
    
    # C contains one broad occupational exposure variable
    `Occupational Exposure Summary` =
      as.character(`Occupational Exposure`),
    
    # C combines indoor/outdoor exposure
    `Indoor/Outdoor Air Pollutant Summary` =
      as.character(`Indoor/Outdoor air pollutant`),
    
    `Alcohol consumption` =
      as.character(`Alcohol consumption`),
    
    `Chemical exposure` =
      as.character(`Chemical Exposure`),
    
    `Contraceptive use` =
      as.character(Contraceptive),
    
    `Herbal/traditional medication use` =
      as.character(
        `Herbal/traditional medication use`
      ),
    
    `Mobile Phone Usage Summary` =
      as.character(`Mobile Phone`),
    
    `Family history of cancer (specify) (fill 'none' if no family history)` =
      as.character(`Family history of cancer`)
  )

# =============================================================================
# 29. DB C — CLINICAL / NEUROLOGICAL
# =============================================================================

dbc_clinical <- dbc_raw %>%
  transmute(
    
    Alertness =
      as.character(Alertness),
    
    `NPS (0-10)` =
      safe_numeric(`NPS /VAS`),
    
    `Karnofsky Performance Scale (KPS) (0-100)` =
      safe_numeric(KPS),
    
    `Barthel Index (BI) (0-100)` =
      safe_numeric(`Barthel Index`),
    
    # C combines neurological deficits
    `Neurological Deficit Summary` =
      as.character(`Neurological deficit`),
    
    `Mini Mental State Examination (MMSE)` =
      as.character(MMSE),
    
    `Montreal Cognitive Assessment (MoCA-Ina)` =
      as.character(`MoCA INA`),
    
    ADL =
      safe_numeric(ADL),
    
    IADL =
      safe_numeric(IADL)
  )

# =============================================================================
# 29. DB C — CLINICAL / NEUROLOGICAL
# =============================================================================

dbc_clinical <- dbc_raw %>%
  transmute(
    
    # Preserve original compact GCS
    Alertness =
      str_to_upper(
        str_remove_all(
          as.character(Alertness),
          "\\s+"
        )
      ),
    
    # Extract GCS components
    `Glasgow Coma Scale: Eye` =
      str_extract(
        str_to_upper(as.character(Alertness)),
        "(?<=E)[0-9X]+"
      ),
    
    `Glasgow Coma Scale: Verbal` =
      str_extract(
        str_to_upper(as.character(Alertness)),
        "(?<=V)[0-9X]+"
      ),
    
    `Glasgow Coma Scale: Motoric` =
      str_extract(
        str_to_upper(as.character(Alertness)),
        "(?<=M)[0-9X]+"
      ),
    
    `NPS (0-10)` =
      safe_numeric(`NPS /VAS`),
    
    `Karnofsky Performance Scale (KPS) (0-100)` =
      safe_numeric(KPS),
    
    `Barthel Index (BI) (0-100)` =
      safe_numeric(`Barthel Index`),
    
    `Neurological Deficit Summary` =
      as.character(`Neurological deficit`),
    
    `Mini Mental State Examination (MMSE)` =
      as.character(MMSE),
    
    `Montreal Cognitive Assessment (MoCA-Ina)` =
      as.character(`MoCA INA`),
    
    ADL =
      safe_numeric(ADL),
    
    IADL =
      safe_numeric(IADL)
  )

# =============================================================================
# 30. DB C — LABORATORY
# =============================================================================

dbc_labs <- dbc_raw %>%
  transmute(
    
    # -------------------------------------------------------------------------
    # ROUTINE BLOOD
    # -------------------------------------------------------------------------
    
    `Haemoglobin (g/dL)` =
      safe_numeric(`Haemoglobin (g/dL)`),
    
    `Haematocrit (%)` =
      safe_numeric(`Haematocrit (%)`),
    
    `Platelets (10^3/mcL)` =
      safe_numeric(`Platelets (10^3/uL)`),
    
    `Red blood cell (RBC) count (10^6/mcL)` =
      safe_numeric(`RBC Count (10^6/uL)`),
    
    `White blood cell (WBC) count (10^3/mcL)` =
      safe_numeric(`WBC Count (10^3/uL)`),
    
    `Neutrophils (%Neu)` =
      safe_numeric(`%Neu`),
    
    `Lymphoblasts (%Lim)` =
      safe_numeric(`%Lim`),
    
    `Monocytes (%Mono)` =
      safe_numeric(`%Mono`),
    
    `Eosinophils (%Eos)` =
      safe_numeric(`%Eos`),
    
    `Basophils (%Bas)` =
      safe_numeric(`%Bas`),
    
    
    # -------------------------------------------------------------------------
    # BIOCHEMISTRY
    # -------------------------------------------------------------------------
    
    `SGOT (AST) (U/L)` =
      safe_numeric(`SGOT (U/L)`),
    
    `SGPT (ALT) (U/L)` =
      safe_numeric(`SGPT (U/L)`),
    
    `Total protein (g/dL)` =
      safe_numeric(`Total Protein (g/dL)`),
    
    `Serum globulin (g/dL)` =
      safe_numeric(`Serum globulin (g/dL)`),
    
    `Serum albumin (g/dL)` =
      safe_numeric(`Serum Albumin (g/dL)`),
    
    `BUN (mg/dL)` =
      safe_numeric(`BUN (mg/dL)`),
    
    `Creatinine (mg/dL)` =
      safe_numeric(`Creatinine (mg/dL)`),
    
    `Random blood glucose (mg/dL)` =
      safe_numeric(`Random Blood Glucose (mg/dL)`),
    
    `Fasting blood glucose (mg/dL)` =
      safe_numeric(`Fasting Blood Glucose (mg/dL)`),
    
    `2hPP blood glucose (mg/dL)` =
      safe_numeric(`2hPP Blood Glucose (mg/dL)`),
    
    `HbA1c (%)` =
      safe_numeric(`Hba1C (%)`),
    
    `Triglyceride (mg/dL)` =
      safe_numeric(`Triglyceride (mg/dL)`),
    
    `Total cholesterol (mg/dL)` =
      safe_numeric(`Total Cholesterol (mg/dL)`),
    
    `LDL (mg/dL)` =
      safe_numeric(`LDL (mg/dL)`),
    
    `HDL (mg/dL)` =
      safe_numeric(`HDL (mg/dL)`),
    
    `Uric acid (mg/dL)` =
      safe_numeric(`Uric Acid (mg/dL)`),
    
    
    # -------------------------------------------------------------------------
    # COAGULATION
    # -------------------------------------------------------------------------
    
    `D-Dimer (mcg/L)` =
      safe_numeric(`D dimer`),
    
    `Fibrinogen (mg/dL)` =
      safe_numeric(Fibrinogen),
    
    `APTT (seconds)` =
      safe_numeric(APTT),
    
    `APTT control (seconds)` =
      safe_numeric(`APTT kontrol`),
    
    `PT (seconds)` =
      safe_numeric(PT),
    
    `PT control (seconds)` =
      safe_numeric(`PT kontrol`),
    
    `INR (seconds)` =
      safe_numeric(INR),
    
    
    # -------------------------------------------------------------------------
    # ELECTROLYTES
    # -------------------------------------------------------------------------
    
    `Sodium (Na) (mmol/L)` =
      safe_numeric(`Natrium (mmol/L)`),
    
    `Potassium (K) (mmol/L)` =
      safe_numeric(`Kalium (mmol/L)`),
    
    `Chloride (Cl) (mmol/L)` =
      safe_numeric(`Chloride (mmol/L)`),
    
    `Magnesium (Mg) (mEq/L)` =
      safe_numeric(`Magnesium (mEq/L)`),
    
    `Calcium (Ca) (mmol/L)` =
      safe_numeric(`Calcium (mmol/L)`),
    
    
    # -------------------------------------------------------------------------
    # TUMOUR MARKERS / OTHER LAB
    # -------------------------------------------------------------------------
    
    `Alpha fetoprotein (ng/mL)` =
      safe_numeric(`Alpha Fetoprotein (ng/mL)`),
    
    `Beta human chorionic gonadotropin (HCG) (IU/L)` =
      safe_numeric(`Beta-HCG (IU/L)`),
    
    `CA19-9 (U/mL)` =
      safe_numeric(`CA19-9 (U/mL)`),
    
    `Carcinoembryonic antigen (CEA) (mcg/L)` =
      safe_numeric(`CEA (ug/L)`),
    
    `Prostatic acid phosphatase (PAP) (U/dL)` =
      safe_numeric(`PAP (U/dL)`),
    
    `Prostate specific antigen (PSA) (mcg/L)` =
      safe_numeric(`PSA (mcg/L)`),
    
    `C-reactive protein (mg/L)` =
      safe_numeric(`CRP (mg/L)`),
    
    `LDH (U/L)` =
      safe_numeric(`LDH (U/L)`),
    
    `Other Lab Data` =
      as.character(`Other lab data`)
  )

# =============================================================================
# 31. DB C — IMAGING
# =============================================================================

dbc_imaging <- dbc_raw %>%
  transmute(
    
    `CT Scan Summary` =
      as.character(`CT Scan`),
    
    `MRI Summary` =
      as.character(MRI)
  )

# =============================================================================
# 32. DB C — DIAGNOSIS / HISTOPATHOLOGY
# =============================================================================

dbc_dx <- dbc_raw %>%
  transmute(
    
    `Histologic Type (WHO Classification of tumours of the CNS)` =
      as.character(`Histologic Type`),
    
    `Histologic Grade (WHO Histologic Grade)` =
      as.character(`WHO Grade`),
    
    `Clinical Diagnosis` =
      as.character(`Clinical Diagnosis`),
    
    `Topical Diagnosis` =
      as.character(`Topical Diagnosis`),
    
    `Diagnosis of Aetiology` =
      as.character(`Diagnosis of Aetiology`),
    
    Diagnosis =
      paste(
        ifelse(
          !is.na(`Clinical Diagnosis`),
          paste0("Clinical: ", `Clinical Diagnosis`),
          ""
        ),
        
        ifelse(
          !is.na(`Topical Diagnosis`),
          paste0("Topical: ", `Topical Diagnosis`),
          ""
        ),
        
        ifelse(
          !is.na(`Diagnosis of Aetiology`),
          paste0("Aetiology: ", `Diagnosis of Aetiology`),
          ""
        ),
        
        sep = " | "
      ) %>%
      str_replace_all(
        "(\\s*\\|\\s*){2,}",
        " | "
      ) %>%
      str_remove("^\\s*\\|\\s*") %>%
      str_remove("\\s*\\|\\s*$") %>%
      str_trim() %>%
      na_if("")
  )

# =============================================================================
# 33. DB C — TREATMENT
# =============================================================================

dbc_treatment <- dbc_raw %>%
  transmute(
    
    `Treatment Plan` =
      as.character(`Treatment Plan`)
  )

# =============================================================================
# 34. DB C — DISCHARGE
# =============================================================================

dbc_discharge <- dbc_raw %>%
  transmute(
    
    `Condition at discharge` =
      as.character(`Condition at Discharge`),
    
    `Karnofsky Performance Status Scale (KPS) at discharge` =
      safe_numeric(`KPS at Discharge`)
  )

# =============================================================================
# 35. ASSEMBLE DB C
# =============================================================================

dbc_proc <- bind_cols(
  dbc_ids,
  dbc_dates,
  dbc_symptoms,
  dbc_history,
  dbc_lifestyle,
  dbc_clinical,
  dbc_labs,
  dbc_imaging,
  dbc_dx,
  dbc_treatment,
  dbc_discharge
)

cat(
  "\nDB C processed:",
  nrow(dbc_proc), "rows x",
  ncol(dbc_proc), "columns\n"
)

# =============================================================================
# 36A. CROSS-DATABASE TYPE HARMONISATION
# =============================================================================

# Helper: only convert a variable when that database actually contains it
convert_if_exists <- function(df, cols, fun) {
  
  existing <- intersect(cols, names(df))
  
  df %>%
    mutate(
      across(
        all_of(existing),
        fun
      )
    )
}


# -----------------------------------------------------------------------------
# Duration variables -> numeric
# -----------------------------------------------------------------------------

duration_cols <- c(
  "Number of years smoking",
  "Number of years drinking alcohol"
)

dba_proc <- convert_if_exists(
  dba_proc,
  duration_cols,
  safe_numeric
)

dbb_proc <- convert_if_exists(
  dbb_proc,
  duration_cols,
  safe_numeric
)

dbc_proc <- convert_if_exists(
  dbc_proc,
  duration_cols,
  safe_numeric
)


# -----------------------------------------------------------------------------
# GCS components -> character
#
# Character is intentional because some records use "X",
# e.g. E4VXMX.
# -----------------------------------------------------------------------------

gcs_cols <- c(
  "Glasgow Coma Scale: Eye",
  "Glasgow Coma Scale: Verbal",
  "Glasgow Coma Scale: Motoric"
)

dba_proc <- dba_proc %>%
  mutate(
    across(
      any_of(gcs_cols),
      as.character
    )
  )

dbb_proc <- dbb_proc %>%
  mutate(
    across(
      any_of(gcs_cols),
      as.character
    )
  )

dbc_proc <- dbc_proc %>%
  mutate(
    across(
      any_of(gcs_cols),
      as.character
    )
  )

# =============================================================================
# 36. DB C QC
# =============================================================================

duplicated_c <- names(dbc_proc)[duplicated(names(dbc_proc))]

if (length(duplicated_c) == 0) {
  
  cat("DB C: no duplicated column names.\n")
  
} else {
  
  cat("WARNING: duplicated DB C columns:\n")
  print(duplicated_c)
}

glimpse(dbc_proc)

# =============================================================================
# PRE-MERGE SCHEMA AUDIT COMPARISON
# =============================================================================

cat("\nDataset dimensions:\n")

print(
  tibble(
    database = c("A", "B", "C"),
    rows = c(
      nrow(dba_proc),
      nrow(dbb_proc),
      nrow(dbc_proc)
    ),
    columns = c(
      ncol(dba_proc),
      ncol(dbb_proc),
      ncol(dbc_proc)
    )
  )
)


# Variables shared by all three
shared_abc <- Reduce(
  intersect,
  list(
    names(dba_proc),
    names(dbb_proc),
    names(dbc_proc)
  )
)

cat(
  "\nVariables shared by A/B/C:",
  length(shared_abc),
  "\n"
)


# B variables that do not currently exist in A
b_not_a <- setdiff(
  names(dbb_proc),
  names(dba_proc)
)

# C variables that do not currently exist in A
c_not_a <- setdiff(
  names(dbc_proc),
  names(dba_proc)
)

cat("\nDB B variables not in DB A:\n")
print(b_not_a)

cat("\nDB C variables not in DB A:\n")
print(c_not_a)

# Type comparison ONLY for variables genuinely shared by all 3.
# Unlike the previous script, this cannot fail because of unequal
# numbers of columns.

type_check_abc <- tibble(
  variable = shared_abc,
  
  A = sapply(
    dba_proc[shared_abc],
    function(x) class(x)[1]
  ),
  
  B = sapply(
    dbb_proc[shared_abc],
    function(x) class(x)[1]
  ),
  
  C = sapply(
    dbc_proc[shared_abc],
    function(x) class(x)[1]
  )
) %>%
  filter(
    A != B |
      A != C |
      B != C
  )

print(type_check_abc, n = Inf)

# =============================================================================
# 38. STANDARDISE SHARED LABORATORY TYPES
# =============================================================================

numeric_lab_cols <- c(
  "Serum globulin (g/dL)",
  "2hPP blood glucose (mg/dL)",
  "HbA1c (%)",
  "Triglyceride (mg/dL)",
  "Total cholesterol (mg/dL)",
  "LDL (mg/dL)",
  "HDL (mg/dL)",
  "Uric acid (mg/dL)",
  "Alpha fetoprotein (ng/mL)",
  "Beta human chorionic gonadotropin (HCG) (IU/L)",
  "CA19-9 (U/mL)",
  "Carcinoembryonic antigen (CEA) (mcg/L)",
  "Prostatic acid phosphatase (PAP) (U/dL)",
  "Prostate specific antigen (PSA) (mcg/L)",
  "C-reactive protein (mg/L)",
  "LDH (U/L)"
)

dba_proc <- dba_proc %>%
  mutate(
    across(
      all_of(numeric_lab_cols),
      safe_numeric
    )
  )

dbb_proc <- dbb_proc %>%
  mutate(
    across(
      any_of(numeric_lab_cols),
      safe_numeric
    )
  )

dbc_proc <- dbc_proc %>%
  mutate(
    across(
      any_of(numeric_lab_cols),
      safe_numeric
    )
  )

shared_abc <- Reduce(
  intersect,
  list(
    names(dba_proc),
    names(dbb_proc),
    names(dbc_proc)
  )
)

type_check_abc <- tibble(
  variable = shared_abc,
  A = sapply(dba_proc[shared_abc], \(x) class(x)[1]),
  B = sapply(dbb_proc[shared_abc], \(x) class(x)[1]),
  C = sapply(dbc_proc[shared_abc], \(x) class(x)[1])
) %>%
  filter(
    A != B |
      A != C |
      B != C
  )

print(type_check_abc, n = Inf)

# =============================================================================
# 39. DEFINE FINAL MASTER SCHEMA
# =============================================================================

legacy_cols <- union(
  setdiff(names(dbb_proc), names(dba_proc)),
  setdiff(names(dbc_proc), names(dba_proc))
)

cat(
  "\nAdditional legacy/harmonised variables:",
  length(legacy_cols),
  "\n"
)

print(legacy_cols)

# =============================================================================
# 40. LEGACY VARIABLES WORTH PRESERVING
# =============================================================================

legacy_keep <- c(
  
  # Symptoms
  "Onset_raw",
  "Onset_days",
  "Onset type",
  
  # Medical history
  "History of cancer details",
  "Past History Summary",
  
  # Lifestyle / exposure
  "Number of years smoking previously",
  "Occupational Exposure Summary",
  "Indoor/Outdoor Air Pollutant Summary",
  "Chemical exposure details",
  "Contraceptive details",
  "Herbal/traditional medication use",
  "Mobile Phone Usage Summary",
  
  # Neurological examination
  "Cranial nerves deficits",
  "Meningeal signs",
  "Motoric deficits",
  "Neurological Deficit Summary",
  
  # Imaging information that cannot be cleanly represented
  # by the detailed DB-A structure
  "CT Contrast",
  "MRI Contrast",
  "CT Scan Summary",
  "MRI Summary",
  
  # Other examination
  "Other Examination Name",
  "Other Examination Date",
  "Other Examination Interpretation",
  
  # Diagnosis
  "Clinical Diagnosis",
  "Topical Diagnosis",
  "Diagnosis of Aetiology",
  "Other diagnosis (list)",
  "Tumor Coding",
  
  # Treatment summaries from older CRF
  "Surgery Summary",
  "Radiation Therapy Summary",
  "Chemotherapy Summary",
  "Other medications (list)",
  "Treatment Plan"
)

legacy_keep <- intersect(
  legacy_keep,
  union(names(dbb_proc), names(dbc_proc))
)

print(legacy_keep)

# =============================================================================
# 41. FINAL COLUMN SCHEMA
# =============================================================================

final_cols <- c(
  names(dba_proc),
  setdiff(legacy_keep, names(dba_proc))
)

cat(
  "\nFinal harmonised schema:",
  length(final_cols),
  "variables\n"
)

# =============================================================================
# 42. HELPER — CREATE TYPED NA FROM PROTOTYPE
# =============================================================================

typed_na_like <- function(x, n) {
  
  if (inherits(x, "Date")) {
    return(rep(as.Date(NA), n))
  }
  
  if (inherits(x, "POSIXct")) {
    return(rep(as.POSIXct(NA), n))
  }
  
  if (is.integer(x)) {
    return(rep(NA_integer_, n))
  }
  
  if (is.numeric(x)) {
    return(rep(NA_real_, n))
  }
  
  if (is.character(x)) {
    return(rep(NA_character_, n))
  }
  
  if (is.logical(x)) {
    return(rep(NA, n))
  }
  
  # Conservative fallback
  rep(NA_character_, n)
}

# =============================================================================
# 43. BUILD MASTER PROTOTYPES
# =============================================================================

get_prototype <- function(col) {
  
  if (col %in% names(dba_proc)) {
    return(dba_proc[[col]])
  }
  
  if (col %in% names(dbb_proc)) {
    return(dbb_proc[[col]])
  }
  
  if (col %in% names(dbc_proc)) {
    return(dbc_proc[[col]])
  }
  
  stop(
    paste("No prototype found for:", col)
  )
}

# =============================================================================
# 44. ADD MISSING COLUMNS WITH CORRECT TYPES
# =============================================================================

harmonize_schema <- function(df, final_cols) {
  
  missing_cols <- setdiff(
    final_cols,
    names(df)
  )
  
  for (col in missing_cols) {
    
    prototype <- get_prototype(col)
    
    df[[col]] <- typed_na_like(
      prototype,
      nrow(df)
    )
  }
  
  # Same column order everywhere
  df %>%
    select(all_of(final_cols))
}

dba_final <- harmonize_schema(
  dba_proc,
  final_cols
)

dbb_final <- harmonize_schema(
  dbb_proc,
  final_cols
)

dbc_final <- harmonize_schema(
  dbc_proc,
  final_cols
)

# =============================================================================
# 45. PRE-BIND QC
# =============================================================================

schema_dimensions <- tibble(
  database = c("A", "B", "C"),
  
  rows = c(
    nrow(dba_final),
    nrow(dbb_final),
    nrow(dbc_final)
  ),
  
  columns = c(
    ncol(dba_final),
    ncol(dbb_final),
    ncol(dbc_final)
  )
)

print(schema_dimensions)
stopifnot(
  identical(
    names(dba_final),
    names(dbb_final)
  )
)

stopifnot(
  identical(
    names(dba_final),
    names(dbc_final)
  )
)

cat(
  "✓ Column names and order identical across A/B/C\n"
)

stopifnot(
  identical(
    names(dba_final),
    names(dbb_final)
  )
)

stopifnot(
  identical(
    names(dba_final),
    names(dbc_final)
  )
)

cat(
  "✓ Column names and order identical across A/B/C\n"
)

# =============================================================================
# 47. FINAL TYPE AUDIT
# =============================================================================

final_type_check <- tibble(
  
  variable = final_cols,
  
  A = sapply(
    dba_final,
    function(x) class(x)[1]
  ),
  
  B = sapply(
    dbb_final,
    function(x) class(x)[1]
  ),
  
  C = sapply(
    dbc_final,
    function(x) class(x)[1]
  )
) %>%
  filter(
    A != B |
      A != C |
      B != C
  )

print(
  final_type_check,
  n = Inf
)

nrow(final_type_check) == 0

# =============================================================================
# 47A. RESOLVE REMAINING TYPE CONFLICTS
# =============================================================================

# -----------------------------------------------------------------------------
# Smoking duration
# -----------------------------------------------------------------------------

dba_proc$`Number of years smoking` <-
  safe_numeric(dba_proc$`Number of years smoking`)

dbb_proc$`Number of years smoking` <-
  safe_numeric(dbb_proc$`Number of years smoking`)


# -----------------------------------------------------------------------------
# Alcohol duration
# -----------------------------------------------------------------------------

dba_proc$`Number of years drinking alcohol` <-
  safe_numeric(dba_proc$`Number of years drinking alcohol`)

dbb_proc$`Number of years drinking alcohol` <-
  safe_numeric(dbb_proc$`Number of years drinking alcohol`)


# -----------------------------------------------------------------------------
# GCS components
# -----------------------------------------------------------------------------

dba_proc$`Glasgow Coma Scale: Verbal` <-
  safe_numeric(dba_proc$`Glasgow Coma Scale: Verbal`)

dbb_proc$`Glasgow Coma Scale: Verbal` <-
  safe_numeric(dbb_proc$`Glasgow Coma Scale: Verbal`)

dbc_proc$`Glasgow Coma Scale: Verbal` <-
  safe_numeric(dbc_proc$`Glasgow Coma Scale: Verbal`)


dba_proc$`Glasgow Coma Scale: Motoric` <-
  safe_numeric(dba_proc$`Glasgow Coma Scale: Motoric`)

dbb_proc$`Glasgow Coma Scale: Motoric` <-
  safe_numeric(dbb_proc$`Glasgow Coma Scale: Motoric`)

dbc_proc$`Glasgow Coma Scale: Motoric` <-
  safe_numeric(dbc_proc$`Glasgow Coma Scale: Motoric`)

# =============================================================================
# 47B. CHECK VALUES LOST DURING NUMERIC CONVERSION
# =============================================================================

check_numeric_loss <- function(x) {
  
  original <- as.character(x)
  converted <- safe_numeric(original)
  
  sort(unique(
    original[
      !is.na(original) &
        trimws(original) != "" &
        is.na(converted)
    ]
  ))
}


cat("\nDB A smoking years non-numeric values:\n")
print(
  check_numeric_loss(
    dba_raw$`Number of years smoking`
  )
)


cat("\nDB A alcohol years non-numeric values:\n")
print(
  check_numeric_loss(
    dba_raw$`Number of years drinking alcohol`
  )
)


cat("\nDB B GCS Verbal non-numeric values:\n")
print(
  check_numeric_loss(
    dbb2$`Glasgow Coma Scale: Verbal`
  )
)


cat("\nDB B GCS Motor non-numeric values:\n")
print(
  check_numeric_loss(
    dbb2$`Glasgow Coma Scale: Motor`
  )
)

dba_final <- harmonize_schema(
  dba_proc,
  final_cols
)

dbb_final <- harmonize_schema(
  dbb_proc,
  final_cols
)

dbc_final <- harmonize_schema(
  dbc_proc,
  final_cols
)

# =============================================================================
# 48. MERGE A + B + C
# =============================================================================

if (nrow(final_type_check) > 0) {
  
  stop(
    "Type conflicts remain. Resolve final_type_check before merging."
  )
}


# =============================================================================
# RECONSTRUCT CROSS-DATABASE HOSPITALIZATION INSTANCE
# =============================================================================
#
# Logic:
# - Medical Record Number identifies the patient.
# - Each row represents a hospitalization / admission episode.
# - Episodes are ordered chronologically across ALL databases.
# - Earliest admission = Instance 1.
# - Existing Instance from CRF 2025+ is preserved as Source_Instance.
# - B/C may not have Source_Instance.
#
# IMPORTANT:
# Harmonized_Instance is temporary until duplicate episodes have been checked.
# =============================================================================


# -----------------------------------------------------------------------------
# 1. Preserve original database-specific Instance
# -----------------------------------------------------------------------------

merged_main <- bind_rows(dba_final, dbb_final, dbc_final)

merged_main <- merged_main %>%
  rename(
    Source_Instance = Instance
  )


# -----------------------------------------------------------------------------
# 2. Create common admission date for chronological ordering
# -----------------------------------------------------------------------------
#
# Prefer Date of Admission when available.
# Otherwise use Date of Initial Admission.
#

merged_main <- merged_main %>%
  mutate(
    Episode_Admission_Date = coalesce(
      `Date of Admission`,
      `Date of Initial Admission`
    ),
    
    .original_row = row_number()
  )


# -----------------------------------------------------------------------------
# 3. Assign chronological instance for records with MRN
# -----------------------------------------------------------------------------

with_mrn <- merged_main %>%
  filter(
    !is.na(`Medical Record Number`)
  ) %>%
  
  group_by(
    `Medical Record Number`
  ) %>%
  
  arrange(
    Episode_Admission_Date,
    .original_row,
    .by_group = TRUE
  ) %>%
  
  mutate(
    Harmonized_Instance = row_number()
  ) %>%
  
  ungroup()


# -----------------------------------------------------------------------------
# 4. Records without MRN
# -----------------------------------------------------------------------------
#
# Cannot reliably determine whether separate records belong
# to the same patient.
#

without_mrn <- merged_main %>%
  filter(
    is.na(`Medical Record Number`)
  ) %>%
  
  mutate(
    Harmonized_Instance = NA_integer_
  )


# -----------------------------------------------------------------------------
# 5. Recombine and restore original database row order
# -----------------------------------------------------------------------------

merged_main <- bind_rows(
  with_mrn,
  without_mrn
) %>%
  
  arrange(
    .original_row
  ) %>%
  
  select(
    -.original_row
  )


# =============================================================================
# INSTANCE QC
# =============================================================================

cat(
  "\nINSTANCE RECONSTRUCTION COMPLETE\n",
  "Rows:", nrow(merged_main), "\n",
  "Unique MRNs:",
  n_distinct(
    merged_main$`Medical Record Number`,
    na.rm = TRUE
  ),
  "\n"
)


# -----------------------------------------------------------------------------
# 6. Patients with multiple records
# -----------------------------------------------------------------------------

multiple_episode_qc <- merged_main %>%
  
  filter(
    !is.na(`Medical Record Number`)
  ) %>%
  
  group_by(
    `Medical Record Number`
  ) %>%
  
  summarise(
    n_records = n(),
    
    n_admission_dates = n_distinct(
      Episode_Admission_Date,
      na.rm = TRUE
    ),
    
    missing_admission_date = sum(
      is.na(Episode_Admission_Date)
    ),
    
    .groups = "drop"
  ) %>%
  
  filter(
    n_records > 1
  ) %>%
  
  arrange(
    desc(n_records)
  )

print(
  multiple_episode_qc,
  n = 50
)


# -----------------------------------------------------------------------------
# 7. Detect possible duplicate hospitalization episodes
# -----------------------------------------------------------------------------
#
# Same MRN + same admission date may represent the SAME hospitalization
# captured in more than one CRF generation.
#

same_date_duplicates <- merged_main %>%
  
  filter(
    !is.na(`Medical Record Number`),
    !is.na(Episode_Admission_Date)
  ) %>%
  
  count(
    `Medical Record Number`,
    Episode_Admission_Date,
    name = "n_records"
  ) %>%
  
  filter(
    n_records > 1
  ) %>%
  
  arrange(
    desc(n_records)
  )

print(
  same_date_duplicates,
  n = 50
)

# =============================================================================
# EPISODE / INSTANCE QC
# =============================================================================

episode_qc <- merged_main %>%
  filter(!is.na(`Medical Record Number`)) %>%
  group_by(`Medical Record Number`) %>%
  summarise(
    n_records = n(),
    n_admission_dates = n_distinct(
      Episode_Admission_Date,
      na.rm = TRUE
    ),
    missing_admission_date =
      sum(is.na(Episode_Admission_Date)),
    .groups = "drop"
  ) %>%
  filter(n_records > 1) %>%
  arrange(desc(n_records))

episode_qc

same_date_duplicates <- merged_main %>%
  filter(
    !is.na(`Medical Record Number`),
    !is.na(Episode_Admission_Date)
  ) %>%
  count(
    `Medical Record Number`,
    Episode_Admission_Date,
    name = "n_records"
  ) %>%
  filter(n_records > 1) %>%
  arrange(desc(n_records))

same_date_duplicates

# =============================================================================
# 50. CORE VARIABLE QC
# =============================================================================

core_qc <- merged_main %>%
  group_by(Source_DB) %>%
  summarise(
    
    n = n(),
    
    MRN_present =
      sum(!is.na(`Medical Record Number`)),
    
    admission_date_present =
      sum(!is.na(`Date of Admission`)),
    
    KPS_inpatient_present =
      sum(!is.na(
        `Karnofsky Performance Scale (KPS) (0-100)`
      )),
    
    Barthel_inpatient_present =
      sum(!is.na(
        `Barthel Index (BI) (0-100)`
      )),
    
    KPS_discharge_present =
      sum(!is.na(
        `Karnofsky Performance Status Scale (KPS) at discharge`
      )),
    
    .groups = "drop"
  )

print(core_qc)

# =============================================================================
# 51. EXPORT FINAL DATASET + QC
# =============================================================================

dir.create(
  "output",
  showWarnings = FALSE,
  recursive = TRUE
)

output_file <- "output/neuro_oncology_crf_merged.xlsx"

write.xlsx(
  list(
    "Merged_Data" = merged_main,
    "Core_QC" = core_qc
  ),
  file = output_file,
  overwrite = TRUE,
  keepNA = TRUE
)

cat(
  "\n✓ FINAL DATASET SAVED\n",
  "File:", output_file, "\n",
  "Rows:", nrow(merged_main), "\n",
  "Columns:", ncol(merged_main), "\n"
)

