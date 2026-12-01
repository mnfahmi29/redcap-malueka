library(readxl)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(openxlsx)

# =============================================================================
# 0. LOAD RAW DATA
# =============================================================================

dba <- read_excel("output/02_redcap_cleaned_calibrated.xlsx")
dbb <- read_excel("input/g24_long.xlsx")
dbc <- read_excel("input/g18_long.xlsx")

cat("DB A rows:", nrow(dba), "| DB B rows:", nrow(dbb), "| DB C rows:", nrow(dbc), "\n")

# =============================================================================
# 1. STANDARDISE MR NUMBER FORMAT (remove dots, zero-pad to 8 digits)
# =============================================================================

clean_mrn <- function(x) {
  x <- as.character(x)
  x <- str_remove(x, "\\.0$")
  x <- str_remove_all(x, "[^0-9]")
  x[x == ""] <- NA_character_
  ifelse(is.na(x), NA_character_, str_pad(x, width = 8, side = "left", pad = "0"))
}

dba <- dba %>% mutate(`Medical record number` = clean_mrn(`Medical record number`))
dbb <- dbb %>% mutate(`MR Number`             = clean_mrn(`MR Number`))
dbc <- dbc %>% mutate(`MR Number`             = clean_mrn(`MR Number`))

# Verify: how many MRNs overlap between sources (should be > 0 if linking works)
cat("A∩B:", length(intersect(dba$`Medical record number`, dbb$`MR Number`)),
    "| A∩C:", length(intersect(dba$`Medical record number`, dbc$`MR Number`)),
    "| B∩C:", length(intersect(dbb$`MR Number`, dbc$`MR Number`)), "\n")

# =============================================================================
# 2. CLEAN COLUMN NAMES WITH SPECIAL CHARACTERS IN DB B
# =============================================================================

# DB B has columns with _x000D_\n (carriage return artifacts from Excel)
names(dbb) <- names(dbb) %>%
  str_replace_all("_x000D_\\\\n", " ") %>%
  str_replace_all("\\s+", " ") %>%
  str_trim()

# =============================================================================
# 3. HELPER FUNCTIONS
# =============================================================================

parse_date_flex <- function(x) {
  if (inherits(x, "Date"))   return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  x <- as.character(x)
  x[x %in% c("", "NA", "N/A", "-", "NULL")] <- NA_character_
  suppressWarnings(coalesce(dmy(x), ymd(x), mdy(x)))
}

onset_to_days <- function(x) {
  x <- tolower(trimws(as.character(x)))
  days_m   <- str_match(x, "(\\d+\\.?\\d*)\\s*day")
  hours_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*hour")
  weeks_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*week")
  months_m <- str_match(x, "(\\d+\\.?\\d*)\\s*month")
  years_m  <- str_match(x, "(\\d+\\.?\\d*)\\s*year")
  case_when(
    !is.na(days_m[,2])   ~ as.numeric(days_m[,2]),
    !is.na(hours_m[,2])  ~ as.numeric(hours_m[,2]) / 24,
    !is.na(weeks_m[,2])  ~ as.numeric(weeks_m[,2]) * 7,
    !is.na(months_m[,2]) ~ as.numeric(months_m[,2]) * 30,
    !is.na(years_m[,2])  ~ as.numeric(years_m[,2]) * 365,
    TRUE ~ suppressWarnings(as.numeric(x))
  )
}

build_paresis_summary <- function(df) {
  paresis_map <- list(
    "no paresis"           = "Paresis / paralysis (choice=no paresis)",
    "paraparesis superior" = "Paresis / paralysis (choice=paraparesis superior)",
    "paraparesis inferior" = "Paresis / paralysis (choice=paraparesis inferior)",
    "tetraparesis"         = "Paresis / paralysis (choice=tetraparesis)",
    "monoparesis"          = "Paresis / paralysis (choice=monoparesis)",
    "hemiparesis dextra"   = "Paresis / paralysis (choice=hemiparesis dextra)",
    "hemiparesis sinistra" = "Paresis / paralysis (choice=hemiparesis sinistra)",
    "paraplegia superior"  = "Paresis / paralysis (choice=paraplegia superior)",
    "paraplegia inferior"  = "Paresis / paralysis (choice=paraplegia inferior)",
    "tetraplegia"          = "Paresis / paralysis (choice=tetraplegia)",
    "monoplegia"           = "Paresis / paralysis (choice=monoplegia)",
    "hemiplegia dextra"    = "Paresis / paralysis (choice=hemiplegia dextra)",
    "hemiplegia sinistra"  = "Paresis / paralysis (choice=hemiplegia sinistra)"
  )
  apply(df, 1, function(row) {
    checked <- c()
    for (label in names(paresis_map)) {
      col <- paresis_map[[label]]
      if (col %in% names(row) && !is.na(row[[col]]) && tolower(row[[col]]) == "checked")
        checked <- c(checked, label)
    }
    if (length(checked) == 0) return("-")
    paste(checked, collapse = "; ")
  })
}

build_seizure_summary <- function(df) {
  seizure_map <- list(
    "Focal to Bilateral Tonic-Clonic" = "Focal to Bilateral Tonic-Clonic Seizure",
    "General Tonic-Clonic"            = "General Tonic-Clonic Seizure",
    "Motoric Seizure"                 = "Motoric Seizure",
    "Focal Seizure"                   = "Focal Seizure",
    "General Seizure"                 = "General Seizure"
  )
  no_col <- "Seizure (choice=No seizure)"
  apply(df, 1, function(row) {
    checked <- c()
    for (label in names(seizure_map)) {
      col <- seizure_map[[label]]
      if (col %in% names(row) && !is.na(row[[col]]) && tolower(row[[col]]) == "yes")
        checked <- c(checked, label)
    }
    if (no_col %in% names(row) && !is.na(row[[no_col]]) &&
        tolower(row[[no_col]]) == "checked" && length(checked) == 0) return("-")
    if (length(checked) == 0) return(NA_character_)
    paste(checked, collapse = "; ")
  })
}

insert_after <- function(col_list, anchor_col, new_col) {
  col_list <- col_list[col_list != new_col]
  pos <- which(col_list == anchor_col)
  if (length(pos) == 0) return(c(col_list, new_col))
  append(col_list, new_col, after = pos)
}

# =============================================================================
# 4. PROCESS DB A
# =============================================================================

dba_proc <- dba %>%
  mutate(
    Source_DB               = "A",
    `Patient Name`          = as.character(`Patient name`),  # FIX: was Patient Name
    `Medical Record Number` = as.character(`Medical record number`),
    `Birth Date`            = as.Date(`Birth date`),  # FIX: was Birth Date
    `Patient Initial`       = as.character(`Patient initial`),
    Alertness = if_else(
      is.na(`Glasgow Coma Scale: Eye`) & is.na(`Glasgow Coma Scale: Verbal`) &
        is.na(`Glasgow Coma Scale: Motoric`),
      NA_character_,
      paste0("E", coalesce(as.character(`Glasgow Coma Scale: Eye`), "X"),
             "V", coalesce(as.character(`Glasgow Coma Scale: Verbal`), "X"),
             "M", coalesce(as.character(`Glasgow Coma Scale: Motoric`), "X"))
    ),
    Diagnosis = as.character(Diagnosis),
    `Histologic Type (WHO Classification of tumours of the CNS)` =
      as.character(`Histologic Type (WHO Classification of tumours of the CNS)`),
    `Histologic Grade (WHO Histologic Grade)` =
      as.character(`Histologic Grade (WHO Histologic Grade)`),
    `Type (histology)`  = as.character(`Type (histology)`),
    `TNM staging`       = as.character(`TNM staging`),
    `Date of diagnosis` = as.character(`Date of diagnosis`),
    `Paresis/Paralysis (summary)` = Paresis_paralysis,
    `Seizure (summary)`           = Seizure_Awareness,
    `Treatment Plan` = paste0(
      ifelse(!is.na(Surgery) & Surgery != "No",
             paste0("Surgery: ", `Operation type/name`,
                    " [", format(`Date of surgery`, "%d/%m/%Y"), "]"), ""),
      ifelse(!is.na(`Radiation therapy`) & `Radiation therapy` != "No",
             paste0(" | Radiation: ", `Radiation type`,
                    " [", format(`Date of radiation therapy`, "%d/%m/%Y"), "]"), ""),
      ifelse(!is.na(Chemotherapy) & Chemotherapy != "No",
             paste0(" | Chemo: ", `Chemotherapy agent`,
                    " [", format(`Date of chemotherapy`, "%d/%m/%Y"), "]"), "")
    ) %>% str_trim() %>% na_if("")
  )
cat("DB A processed OK:", nrow(dba_proc), "rows\n")

# =============================================================================
# 5. PROCESS DB B
# =============================================================================

onset_col_b     <- grep("^Onset ", names(dbb), value = TRUE)[1]
cancer_hist_b   <- grep("history of cancer.*specify", names(dbb), value = TRUE, ignore.case = TRUE)[1]
surgery_col_b   <- grep("^1\\. Surgery", names(dbb), value = TRUE)[1]
radiation_col_b <- grep("^2\\. Radiation", names(dbb), value = TRUE)[1]
chemo_col_b     <- grep("^3\\. Chemotherapy", names(dbb), value = TRUE)[1]

dbb2 <- dbb %>%
  rename(
    Onset_raw       = !!onset_col_b,
    cancer_hist_raw = !!cancer_hist_b,
    surgery_raw     = !!surgery_col_b,
    radiation_raw   = !!radiation_col_b,
    chemo_raw       = !!chemo_col_b
  )

dbb_ids <- dbb2 %>% transmute(
  Source_DB               = "B",
  `Patient Name`          = as.character(Name),
  `Patient Initial`       = as.character(Initial),
  `Medical Record Number` = as.character(`MR Number`),
  `Birth Date`            = as.Date(`Date of Birth`),
  `Age Year`              = as.integer(Age),
  Sex                     = as.character(Sex),
  `Highest education`     = as.character(`Highest education`),
  `Marital status`        = as.character(`Marital status`),
  Religion                = as.character(Religion),
  Address                 = as.character(Address),
  `Referral status`       = as.character(`Referral Status`),
  `Referred from`         = as.character(`(If referral) referred from`),
  Instance                = NA_integer_
)

dbb_dates <- dbb2 %>%
  transmute(
    `Date of Initial Admission` =
      parse_date_flex(`Date of initial admission`),
    
    `Date of Form Filling` =
      parse_date_flex(`Date of Form Filling`),
    
    `Date of hospital discharge` =
      parse_date_flex(`Date of Discharge`)
  )

dbb_clinical <- dbb2 %>% transmute(
  `Main symptom at admission`   = as.character(`Main symptom`),
  Onset                         = onset_to_days(Onset_raw),
  Alertness = paste0("E", `Glasgow Coma Scale: Eye`,
                     "V", `Glasgow Coma Scale: Verbal`,
                     "M", `Glasgow Coma Scale: Motor`),
  `Glasgow Coma Scale: Eye`     = as.integer(`Glasgow Coma Scale: Eye`),
  `Glasgow Coma Scale: Verbal`  = as.character(`Glasgow Coma Scale: Verbal`),
  `Glasgow Coma Scale: Motoric` = as.character(`Glasgow Coma Scale: Motor`),
  `NPS (0-10)`                  = as.numeric(`NPS (0-10)`),
  `Karnofsky Performance Scale (KPS) (0-100)` =
    as.numeric(`Karnofsky Performance Scale (KPS) (0-100)`),
  `Barthel Index (BI) (0-100)`  = as.numeric(`Barthel Index (BI) (0-100)`),
  `Karnofsky Performance Status Scale (KPS) at discharge` =
    as.numeric(`KPS at Discharge`),
  `Condition at discharge`      = as.character(`Condition at Discharge`)
)

dbb_symptoms <- dbb2 %>% transmute(
  `Loss of consciousness`            = as.character(`Loss of consciousness`),
  Anosmia                            = as.character(Anosmia),
  `Loss of vision`                   = as.character(`Loss of vision`),
  Diplopia                           = as.character(Diplopia),
  `Facial paralysis`                 = as.character(`Facial paralysis`),
  `Balance disorder`                 = as.character(`Balance disorder`),
  Dysarthria                         = as.character(Dysarthria),
  Dysphagia                          = as.character(Dysphagia),
  Headache                           = as.character(Headache),
  `Dizziness / vertigo`              = as.character(`Dizziness/vertigo`),
  `Nausea / vomiting`                = as.character(`Nausea/vomiting`),
  `Speech changes`                   = as.character(
    `Speech changes (e.g. aphasia, slow communication, etc)`),
  `Personality / behavioral changes` = as.character(`Personality/behavioral changes`),
  `Gait abnormality`                 = as.character(`Gait abnormality`),
  `Sensory disorder`                 = as.character(`Sensory disorder`),
  `Paresis/Paralysis (summary)`      = as.character(`Paresis/paralysis`),
  `Seizure (summary)`                = as.character(Seizure)
)

dbb_comorbid <- dbb2 %>% transmute(
  `Diabetes mellitus`      = as.character(`Diabetes mellitus`),
  `Renal insufficiency`    = as.character(`Renal insufficiency`),
  `Hepatic insufficiency`  = as.character(`Hepatic insufficiency`),
  `Cardiovascular disease` = as.character(`Cardiovascular disease`),
  Sepsis                   = as.character(Sepsis),
  Trauma                   = as.character(Trauma),
  Stroke                   = as.character(Stroke),
  `HIV / AIDS`             = as.character(`HIV/AIDS`),
  `History of cancer`      = as.character(`History of cancer`),
  `Type (histology)`       = as.character(cancer_hist_raw),
  `Histologic Type (WHO Classification of tumours of the CNS)` =
    as.character(`Histologic Type`),
  `Histologic Grade (WHO Histologic Grade)` = as.character(`WHO Grade`)
)

dbb_lifestyle <- dbb2 %>% transmute(
  `Smoking currently`       = as.character(`Smoking currently`),
  `Second hand smoke (SHS)` = as.character(`Second Hand Smoking`),
  `Indoor air pollutant`    = as.character(`Indoor air pollutant`),
  `Outdoor air pollutant`   = as.character(`Outdoor air pollutant`),
  `Alcohol consumption`     = as.character(`Alcohol consumption`),
  `Chemical exposure`       = as.character(`Chemical Exposure`),
  `Contraceptive use`       = as.character(Contraceptive),
  `Mobile phone usage`      = as.character(`Mobile phone usage (hours/day)`),
  `Family history of cancer (specify) (fill 'none' if no family history)` =
    as.character(
      `Family history of cancer (specify) (fill 'none' if no family history)`),
  `Height (cm)` = as.numeric(`Body height (cm)`),
  `Weight (kg)` = as.numeric(`Body weight (kg)`)
)

dbb_neuro <- dbb2 %>% transmute(
  `Sensory deficits`                         = as.character(`Sensory deficits`),
  `Other deficits (if any)`                  = as.character(`Other deficits (if any)`),
  `Mini Mental State Examination (MMSE)`     = as.character(MMSE),
  `Montreal Cognitive Assessment (MoCA-Ina)` = as.character(`MoCA INA`),
  ADL  = as.numeric(ADL),
  IADL = as.numeric(IADL)
)

dbb_labs <- suppressWarnings(dbb2 %>% transmute(
  `Haemoglobin (g/dL)`      = as.numeric(`Haemoglobin (g/dL)`),
  `Haematocrit (%)`         = as.numeric(`Haematocrit (%)`),
  `Platelets (10^3/mcL)`    = as.numeric(`Platelets (10^3/uL)`),
  `Red blood cell (RBC) count (10^6/mcL)`   = as.numeric(`RBC Count (10^6/uL)`),
  `White blood cell (WBC) count (10^3/mcL)` = as.numeric(`WBC Count (10^3/uL)`),
  `Neutrophils (%Neu)`      = as.numeric(`%Neu`),
  `Lymphoblasts (%Lim)`     = as.numeric(`%Lim`),
  `Monocytes (%Mono)`       = as.numeric(`%Mono`),
  `Eosinophils (%Eos)`      = as.numeric(`%Eos`),
  `Basophils (%Bas)`        = as.numeric(`%Bas`),
  `SGOT (AST) (U/L)`        = as.numeric(`SGOT (U/L)`),
  `SGPT (ALT) (U/L)`        = as.numeric(`SGPT (U/L)`),
  `Total protein (g/dL)`    = as.numeric(`Total Protein (g/dL)`),
  `Serum albumin (g/dL)`    = as.numeric(`Serum Albumin (g/dL)`),
  `Serum globulin (g/dL)`   = as.numeric(`Serum globulin (g/dL)`),
  `BUN (mg/dL)`             = as.numeric(`BUN (mg/dL)`),
  `Creatinine (mg/dL)`      = as.numeric(`Creatinine (mg/dL)`),
  `Fasting blood glucose (mg/dL)` = as.numeric(`Fasting Blood Glucose (mg/dL)`),
  `Random blood glucose (mg/dL)`  = as.numeric(`Random Blood Glucose (mg/dL)`),
  `2hPP blood glucose (mg/dL)`    = as.numeric(`2hPP Blood Glucose (mg/dL)`),
  `HbA1c (%)`               = as.numeric(`Hba1C (%)`),
  `Triglyceride (mg/dL)`    = as.numeric(`Triglyceride (mg/dL)`),
  `Total cholesterol (mg/dL)`= as.numeric(`Total Cholesterol (mg/dL)`),
  `LDL (mg/dL)`             = as.numeric(`LDL (mg/dL)`),
  `HDL (mg/dL)`             = as.numeric(`HDL (mg/dL)`),
  `Uric acid (mg/dL)`       = as.numeric(`Uric Acid (mg/dL)`),
  `D-Dimer (mcg/L)`         = as.numeric(`D dimer`),
  `Fibrinogen (mg/dL)`      = as.numeric(Fibrinogen),
  `APTT (seconds)`          = as.numeric(APTT),
  `APTT control (seconds)`  = as.numeric(`APTT kontrol`),
  `PT (seconds)`            = as.numeric(PT),
  `PT control (seconds)`    = as.numeric(`PT kontrol`),
  `INR (seconds)`           = as.numeric(INR),
  `Sodium (Na) (mmol/L)`    = as.numeric(`Natrium (mmol/L)`),
  `Potassium (K) (mmol/L)`  = as.numeric(`Kalium (mmol/L)`),
  `Chloride (Cl) (mmol/L)`  = as.numeric(`Chloride (mmol/L)`),
  `Magnesium (Mg) (mEq/L)`  = as.numeric(`Magnesium (mEq/L)`),
  `Calcium (Ca) (mmol/L)`   = as.numeric(`Calcium (mmol/L)`),
  `Alpha fetoprotein (ng/mL)` = as.numeric(`Alpha Fetoprotein (ng/mL)`),
  `Beta human chorionic gonadotropin (HCG) (IU/L)` = as.numeric(`Beta-HCG (IU/L)`),
  `CA19-9 (U/mL)`           = as.numeric(`CA19-9 (U/mL)`),
  `Carcinoembryonic antigen (CEA) (mcg/L)`  = as.numeric(`CEA (ug/L)`),
  `Prostatic acid phosphatase (PAP) (U/dL)` = as.numeric(`PAP (U/dL)`),
  `Prostate specific antigen (PSA) (mcg/L)` = as.numeric(`PSA (mcg/L)`),
  `C-reactive protein (mg/L)` = as.numeric(`CRP (mg/L)`),
  `LDH (U/L)`               = as.numeric(`LDH (U/L)`)
))

dbb_radiology <- dbb2 %>% transmute(
  `Is the CT scan done on/during hospitalization ?` =
    as.character(`Is the CT scan done on/during hospitalization?`),
  `Interpretation    (Kesimpulan Ekspertise)` = as.character(`CT Scan Interpretation`),
  `Is the MRI done on/during hospitalization ?` =
    as.character(`Is the MRI done on/during hospitalization?`),
  `Other Interpretation` = as.character(`MRI Interpretation`)
)

dbb_dx <- dbb2 %>% transmute(
  Diagnosis = paste(
    ifelse(!is.na(`Clinical Diagnosis`),
           paste0("Clinical: ",  `Clinical Diagnosis`),  ""),
    ifelse(!is.na(`Topical Diagnosis`),
           paste0("Topical: ",   `Topical Diagnosis`),   ""),
    ifelse(!is.na(`Diagnosis of Aetiology`),
           paste0("Aetiology: ", `Diagnosis of Aetiology`), ""),
    sep = " | "
  ) %>%
    str_replace_all("(\\s*\\|\\s*){2,}", " | ") %>%
    str_remove("^\\s*\\|\\s*") %>%
    str_remove("\\s*\\|\\s*$") %>%
    na_if("")
)

dbb_tx <- dbb2 %>% transmute(
  `Treatment Plan` = paste(
    ifelse(!is.na(surgery_raw),   paste0("Surgery: ",   surgery_raw),   ""),
    ifelse(!is.na(radiation_raw), paste0("Radiation: ", radiation_raw), ""),
    ifelse(!is.na(chemo_raw),     paste0("Chemo: ",     chemo_raw),     ""),
    sep = " | "
  ) %>% str_replace_all("(\\| )+\\|", "|") %>% str_trim()
)

dbb_proc <- bind_cols(
  dbb_ids, dbb_dates, dbb_clinical, dbb_symptoms,
  dbb_comorbid, dbb_lifestyle, dbb_neuro, dbb_labs,
  dbb_radiology, dbb_dx, dbb_tx
)

cat("DB B processed OK:", nrow(dbb_proc), "rows\n")

# =============================================================================
# 6. PROCESS DB C
# =============================================================================

dbc_ids <- dbc %>% transmute(
  Source_DB               = "C",
  `Patient Name`          = as.character(Name),
  `Patient Initial`       = as.character(Initial),
  `Medical Record Number` = as.character(`MR Number`),
  `Birth Date`            = parse_date_flex(as.character(`Date of Birth`)),
  `Age Year`              = as.integer(Age),
  Sex                     = as.character(Sex),
  `Referral status`       = as.character(`Referral Status`),
  Instance                = NA_integer_
)

dbc_dates <- dbc %>% transmute(
  `Date of Admission`          = parse_date_flex(as.character(`Date of initial admission`)),
  `Date of Initial Admission`  = parse_date_flex(as.character(`Date of initial admission`)),
  `Date of Form Filling`       = parse_date_flex(as.character(`Date of Form Filling`)),
  `Date of hospital discharge` = parse_date_flex(as.character(`Date of Discharge`))
)

dbc_clinical <- dbc %>% transmute(
  `Main symptom at admission`   = as.character(`Main symptom`),
  Onset                         = onset_to_days(as.character(Onset)),
  Alertness                     = as.character(Alertness),
  `Glasgow Coma Scale: Eye`     = as.integer(
    str_extract(as.character(Alertness), "(?<=E)\\d")),
  `Glasgow Coma Scale: Verbal`  = str_extract(
    as.character(Alertness), "(?<=V)[\\dXx]+"),
  `Glasgow Coma Scale: Motoric` = str_extract(
    as.character(Alertness), "(?<=M)[\\dXx]+"),
  `NPS (0-10)`                  = as.numeric(`NPS /VAS`),
  `Karnofsky Performance Scale (KPS) (0-100)` = as.numeric(KPS),
  `Barthel Index (BI) (0-100)`  = as.numeric(`Barthel Index`),
  `Karnofsky Performance Status Scale (KPS) at discharge` =
    as.numeric(`KPS at Discharge`),
  `Condition at discharge`      = as.character(`Condition at Discharge`)
)

dbc_symptoms <- dbc %>% transmute(
  `Other symptoms (if any)`          = as.character(`Other Symptoms & Signs`),
  `Loss of consciousness`            = NA_character_,
  Anosmia                            = NA_character_,
  `Loss of vision`                   = NA_character_,
  Diplopia                           = NA_character_,
  `Facial paralysis`                 = NA_character_,
  `Balance disorder`                 = NA_character_,
  Dysarthria                         = NA_character_,
  Dysphagia                          = NA_character_,
  Headache                           = NA_character_,
  `Dizziness / vertigo`              = NA_character_,
  `Nausea / vomiting`                = NA_character_,
  `Speech changes`                   = NA_character_,
  `Personality / behavioral changes` = NA_character_,
  `Gait abnormality`                 = NA_character_,
  `Sensory disorder`                 = NA_character_,
  `Paresis/Paralysis (summary)`      = NA_character_,
  `Seizure (summary)`                = NA_character_
)

dbc_comorbid <- dbc %>% transmute(
  `Diabetes mellitus`      = NA_character_,
  `Renal insufficiency`    = NA_character_,
  `Hepatic insufficiency`  = NA_character_,
  `Cardiovascular disease` = NA_character_,
  Sepsis                   = NA_character_,
  Trauma                   = NA_character_,
  Stroke                   = NA_character_,
  `HIV / AIDS`             = NA_character_,
  `History of cancer`      = NA_character_,
  `Type (histology)`       = NA_character_,
  `Histologic Type (WHO Classification of tumours of the CNS)` =
    as.character(`Histologic Type`),
  `Histologic Grade (WHO Histologic Grade)` = as.character(`WHO Grade`)
)

dbc_lifestyle <- dbc %>% transmute(
  `Smoking currently`       = as.character(Smoking),
  `Second hand smoke (SHS)` = as.character(`Second Hand Smoking`),
  `Alcohol consumption`     = as.character(`Alcohol consumption`),
  `Chemical exposure`       = as.character(`Chemical Exposure`),
  `Contraceptive use`       = as.character(Contraceptive),
  `Mobile phone usage`      = as.character(`Mobile Phone`),
  `Family history of cancer (specify) (fill 'none' if no family history)` =
    as.character(`Family history of cancer`)
)

dbc_neuro <- dbc %>% transmute(
  `Sensory deficits`                         = NA_character_,
  `Other deficits (if any)`                  = NA_character_,
  `Mini Mental State Examination (MMSE)`     = as.character(MMSE),
  `Montreal Cognitive Assessment (MoCA-Ina)` = as.character(`MoCA INA`),
  ADL  = as.numeric(ADL),
  IADL = as.numeric(IADL)
)

dbc_labs <- suppressWarnings(dbc %>% transmute(
  `Haemoglobin (g/dL)`      = as.numeric(`Haemoglobin (g/dL)`),
  `Haematocrit (%)`         = as.numeric(`Haematocrit (%)`),
  `Platelets (10^3/mcL)`    = as.numeric(`Platelets (10^3/uL)`),
  `Red blood cell (RBC) count (10^6/mcL)`   = as.numeric(`RBC Count (10^6/uL)`),
  `White blood cell (WBC) count (10^3/mcL)` = as.numeric(`WBC Count (10^3/uL)`),
  `Neutrophils (%Neu)`      = as.numeric(`%Neu`),
  `Lymphoblasts (%Lim)`     = as.numeric(`%Lim`),
  `Monocytes (%Mono)`       = as.numeric(`%Mono`),
  `Eosinophils (%Eos)`      = as.numeric(`%Eos`),
  `Basophils (%Bas)`        = as.numeric(`%Bas`),
  `SGOT (AST) (U/L)`        = as.numeric(`SGOT (U/L)`),
  `SGPT (ALT) (U/L)`        = as.numeric(`SGPT (U/L)`),
  `Total protein (g/dL)`    = as.numeric(`Total Protein (g/dL)`),
  `Serum albumin (g/dL)`    = as.numeric(`Serum Albumin (g/dL)`),
  `Serum globulin (g/dL)`   = as.numeric(`Serum globulin (g/dL)`),
  `BUN (mg/dL)`             = as.numeric(`BUN (mg/dL)`),
  `Creatinine (mg/dL)`      = as.numeric(`Creatinine (mg/dL)`),
  `Fasting blood glucose (mg/dL)` = as.numeric(`Fasting Blood Glucose (mg/dL)`),
  `Random blood glucose (mg/dL)`  = as.numeric(`Random Blood Glucose (mg/dL)`),
  `2hPP blood glucose (mg/dL)`    = as.numeric(`2hPP Blood Glucose (mg/dL)`),
  `HbA1c (%)`               = as.numeric(`Hba1C (%)`),
  `Triglyceride (mg/dL)`    = as.numeric(`Triglyceride (mg/dL)`),
  `Total cholesterol (mg/dL)`= as.numeric(`Total Cholesterol (mg/dL)`),
  `LDL (mg/dL)`             = as.numeric(`LDL (mg/dL)`),
  `HDL (mg/dL)`             = as.numeric(`HDL (mg/dL)`),
  `Uric acid (mg/dL)`       = as.numeric(`Uric Acid (mg/dL)`),
  `D-Dimer (mcg/L)`         = as.numeric(`D dimer`),
  `Fibrinogen (mg/dL)`      = as.numeric(Fibrinogen),
  `APTT (seconds)`          = as.numeric(APTT),
  `APTT control (seconds)`  = as.numeric(`APTT kontrol`),
  `PT (seconds)`            = as.numeric(PT),
  `PT control (seconds)`    = as.numeric(`PT kontrol`),
  `INR (seconds)`           = as.numeric(INR),
  `Sodium (Na) (mmol/L)`    = as.numeric(`Natrium (mmol/L)`),
  `Potassium (K) (mmol/L)`  = as.numeric(`Kalium (mmol/L)`),
  `Chloride (Cl) (mmol/L)`  = as.numeric(`Chloride (mmol/L)`),
  `Magnesium (Mg) (mEq/L)`  = as.numeric(`Magnesium (mEq/L)`),
  `Calcium (Ca) (mmol/L)`   = as.numeric(`Calcium (mmol/L)`),
  `Alpha fetoprotein (ng/mL)` = as.numeric(`Alpha Fetoprotein (ng/mL)`),
  `Beta human chorionic gonadotropin (HCG) (IU/L)` = as.numeric(`Beta-HCG (IU/L)`),
  `CA19-9 (U/mL)`           = as.numeric(`CA19-9 (U/mL)`),
  `Carcinoembryonic antigen (CEA) (mcg/L)`  = as.numeric(`CEA (ug/L)`),
  `Prostatic acid phosphatase (PAP) (U/dL)` = as.numeric(`PAP (U/dL)`),
  `Prostate specific antigen (PSA) (mcg/L)` = as.numeric(`PSA (mcg/L)`),
  `C-reactive protein (mg/L)` = as.numeric(`CRP (mg/L)`),
  `LDH (U/L)`               = as.numeric(`LDH (U/L)`)
))

dbc_radiology <- dbc %>% transmute(
  `Is the CT scan done on/during hospitalization ?` = NA_character_,
  `Interpretation    (Kesimpulan Ekspertise)`        = as.character(`CT Scan`),
  `Is the MRI done on/during hospitalization ?`     = NA_character_,
  `Other Interpretation`                            = as.character(MRI)
)

dbc_dx <- dbc %>% transmute(
  Diagnosis = paste(
    ifelse(!is.na(`Clinical Diagnosis`),
           paste0("Clinical: ",  `Clinical Diagnosis`),     ""),
    ifelse(!is.na(`Topical Diagnosis`),
           paste0("Topical: ",   `Topical Diagnosis`),      ""),
    ifelse(!is.na(`Diagnosis of Aetiology`),
           paste0("Aetiology: ", `Diagnosis of Aetiology`), ""),
    sep = " | "
  ) %>% str_replace_all("(\\| )+\\|", "|") %>% str_trim()
)

dbc_tx <- dbc %>% transmute(
  `Treatment Plan` = as.character(`Treatment Plan`)
)

dbc_proc <- bind_cols(
  dbc_ids, dbc_dates, dbc_clinical, dbc_symptoms,
  dbc_comorbid, dbc_lifestyle, dbc_neuro, dbc_labs,
  dbc_radiology, dbc_dx, dbc_tx
)

cat("DB C processed OK:", nrow(dbc_proc), "rows\n")

# =============================================================================
# 7. FOLLOW-UP SUBFILE (long format)
# =============================================================================
# =============================================================================
# 8. BIND MAIN FILE
# =============================================================================

to_num_lossless <- function(x, col) {
  if (inherits(x, c("Date", "POSIXt"))) return(x)
  chr <- as.character(x)
  v   <- suppressWarnings(as.numeric(chr))
  lost <- !is.na(chr) & trimws(chr) != "" & is.na(v)
  if (any(lost)) {
    message("KEPT AS TEXT: ", col, " (", sum(lost), " non-numeric values)")
    return(chr)
  }
  v
}

ensure_cols <- function(df, cols) {
  missing <- setdiff(cols, names(df))
  df[missing] <- NA
  df <- df[cols]
  
  # ── INTEGER columns ──────────────────────────────────────────────────────────
  int_cols <- c(
    "Instance", "Age Year", "Age Month", "Age Day",
    "Onset", "Body Temperature", "Pulse Rate", "Respiratory Rate",
    "Systol", "Diastol", "Oxygen Saturation", "Weight (kg)", "Height (cm)",
    "Body Mass Index (BMI)", "Body Surface Area (BSA)",
    "Glasgow Coma Scale: Eye",
    "SGOT (AST) (U/L)", "SGPT (ALT) (U/L)", "BUN (mg/dL)",
    "Sodium (Na) (mmol/L)", "Potassium (K) (mmol/L)", "Chloride (Cl) (mmol/L)"
  )
  for (col in intersect(int_cols, names(df)))
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  
  # ── NUMERIC columns (complete list from DB A scan) ───────────────────────────
  num_cols <- c(
    "Sample number (leave empty)", "Complete?_1", "Referred from",
    "Phone number (patient's/family's)", "Other Religion", "Insurance Other",
    "Specify Treatment Complication",
    "Karnofsky Performance Status Scale (KPS) at discharge",
    "Barthel Index at discharge", "Other Main symptom at admission",
    "other paresis", "Other seizure", "Others",
    "Age started smoking (currently)", "Number of years smoking",
    "Age started smoking (previously)", "Age stopped smoking",
    "Number of years smoking_6", "Other occupational Exposure",
    "Type of indoor air pollutant", "Type of outdoor air pollutant",
    "Number of Glass/Medium Bottle Tuak Tapanuli 4%", "Glass/Medium Bottle Tuak Tapanuli 4%",
    "Number of Glass/Medium Bottle Ballo 10%", "Glass/Medium Bottle Ballo 10%",
    "Number of Glass/Medium Bottle Moke 13% [10-15]", "Glass/Medium Bottle Moke 13% [10-15]",
    "Number of Glass/Medium Bottle Baram 15% [10-20]", "Glass/Medium Bottle Baram 15% [10-20]",
    "Number of Glass/Medium Bottle Cap Tikus 25% [20-30]", "Glass/Medium Bottle Cap Tikus 25% [20-30]",
    "Number of Glass/Medium Bottle Swansrai 25% [20-30]", "Glass/Medium Bottle Swansrai 25% [20-30]",
    "Number of Glass/Medium Bottle Sopi 30%", "Glass/Medium Bottle Sopi 30%",
    "Number of Glass/Medium Bottle Arak Bali 40% [30-50]", "Glass/Medium Bottle Arak Bali 40% [30-50]",
    "Number of Glass/Medium Bottle Ciu 48% [25-70]", "Glass/Medium Bottle Ciu 48% [25-70]",
    "Number of Glass/Medium Bottle Tuo 95%", "Glass/Medium Bottle Tuo 95%",
    "Number of Glass/Medium Bottle Bir 5%", "Glass/Medium Bottle Bir 5%",
    "Number of Glass/Medium Bottle Cider 5%", "Glass/Medium Bottle Cider 5%",
    "Number of Glass/Medium Bottle Sake dan Soju 16%", "Glass/Medium Bottle Sake dan Soju 16%",
    "Number of Glass/Medium Bottle Vermouth 17% [16-18]", "Glass/Medium Bottle Vermouth 17% [16-18]",
    "Number of Glass/Medium Bottle Wine 20%", "Glass/Medium Bottle Wine 20%",
    "Number of Glass/Medium Bottle Campari 20.5%", "Glass/Medium Bottle Campari 20.5%",
    "Number of Glass/Medium Bottle Rum 40%", "Glass/Medium Bottle Rum 40%",
    "Number of Glass/Medium Bottle Vodka dan Tequila 40%", "Glass/Medium Bottle Vodka dan Tequila 40%",
    "Number of Glass/Medium Bottle Whiskey 45% [40-50]", "Glass/Medium Bottle Whiskey 45% [40-50]",
    "Number of Glass/Medium Bottle Cognac 48% [35-60]", "Glass/Medium Bottle Cognac 48% [35-60]",
    "Number of Glass/Medium Bottle Brandy dan Gin 48% [35-60]", "Glass/Medium Bottle Brandy dan Gin 48% [35-60]",
    "Number of Glass/Medium Bottle Absinthe 65% [40-90]", "Glass/Medium Bottle Absinthe 65% [40-90]",
    "Number of Glass/Medium Bottle Everclear 78% [60-95]", "Glass/Medium Bottle Everclear 78% [60-95]",
    "Other Alcohol Type", "Percentage Other Alcohol",
    "Number of Glass/Medium Bottle Other Alcohol", "Glass/Medium Bottle Other Alcohol",
    "Total Alcohol Consumption (cc/day)", "Total Alcohol Consumption (gr/day)",
    "Age started drinking alcohol", "Type of chemical exposure", "Length of exposure",
    "Other Contraceptive", "Duration Contraceptive Year", "Duration Contraceptive Month",
    "Duration Contraceptive Day", "Duration mobile phone usage (hours/day)",
    "NPS (0-10)", "Karnofsky Performance Scale (KPS) (0-100)", "Barthel Index (BI) (0-100)",
    "Homonimous D", "Homonimous S", "Bitemporal", "Binasal",
    "Superior D", "Inferior D", "Superior S", "Inferior S",
    "Central", "Paracentral", "Peripheral", "Other partial, specify",
    "Paresis Tubuh Kanan Atas", "Paresis Tubuh Kanan Atas_9", "Paresis Tubuh Kanan Atas_10",
    "Paresis Tubuh Kiri Atas", "Paresis Tubuh Kiri Atas_11", "Paresis Tubuh Kiri Atas_12",
    "Paresis Tubuh Kanan Bawah", "Paresis Tubuh Kanan Bawah_13", "Paresis Tubuh Kanan Bawah_14",
    "Paresis Tubuh Kiri Bawah", "Paresis Tubuh Kiri Bawah_15", "Paresis Tubuh Kiri Bawah_16",
    "Awareness", "Specify Sensory deficits",
    "Result/Interpretation (MMSE)", "Result/Interpretation (Moca-Ina)",
    "ADL", "IADL",
    "Haemoglobin (g/dL)", "Haematocrit (%)", "Platelets (10^3/mcL)",
    "Red blood cell (RBC) count (10^6/mcL)", "White blood cell (WBC) count (10^3/mcL)",
    "Neutrophils (%Neu)", "Lymphoblasts (%Lim)", "Monocytes (%Mono)",
    "Eosinophils (%Eos)", "Basophils (%Bas)",
    "Total protein (g/dL)", "Serum albumin (g/dL)", "Serum globulin (g/dL)",
    "Creatinine (mg/dL)", "Fasting blood glucose (mg/dL)", "Random blood glucose (mg/dL)",
    "2hPP blood glucose (mg/dL)", "HbA1c (%)",
    "Triglyceride (mg/dL)", "Total cholesterol (mg/dL)", "LDL (mg/dL)",
    "HDL (mg/dL)", "Uric acid (mg/dL)",
    "D-Dimer (mcg/L)", "Fibrinogen (mg/dL)",
    "APTT (seconds)", "APTT control (seconds)", "PT (seconds)",
    "PT control (seconds)", "INR (seconds)",
    "Magnesium (Mg) (mEq/L)", "Calcium (Ca) (mmol/L)",
    "Alpha fetoprotein (ng/mL)", "Beta human chorionic gonadotropin (HCG) (IU/L)",
    "CA19-9 (U/mL)", "Carcinoembryonic antigen (CEA) (mcg/L)",
    "Prostatic acid phosphatase (PAP) (U/dL)", "Prostate specific antigen (PSA) (mcg/L)",
    "Miscellaneous, Date of Sampling", "C-reactive protein (mg/L)",
    "Quantitative C-reactive protein (CRP) (mg/dL)", "LDH (U/L)",
    "Name of Examination", "Unit", "Measurement",
    "Other Lab Data_19", "Name of Examination_20", "Unit_21", "Measurement_22",
    "Other Lab Data_23", "Name of Examination_24", "Unit_25", "Measurement_26",
    "Other Lab Data_27", "Name of Examination_28", "Unit_29", "Measurement_30",
    "Other Lab Data_31", "Name of Examination_32", "Unit_33", "Measurement_34",
    "Head CT-Scan", "Date of Examination",
    "Is the CT scan done on/during hospitalization ?",
    "Hospitalization Details Head CT Scan",
    "Tumor Present", "Number of Tumors:", "Specify number of tumors multiple",
    "Crossing Midline", "Tumor Size (mm)", "Ring Enhancement", "Contrast Enhancement",
    "Necrotic Area", "Calcification", "Vasogenic Edema",
    "Intratumoral Bleeding", "Specify Intratumoral Bleeding",
    "Interpretation    (kesimpulan ekspertise)",
    "POD", "Specify Return to Teather", "Tumor diameter", "Orthogonal diameter",
    "Tumor Size (mm)_62", "Calcification_65", "Specify Intratumoral Bleeding_68",
    "Comparison with the Previous MRI:", "Hospitalization Details Head MRI_72",
    "POD_77",
    "C3 Grade","C4 Grade","C5 Grade","C6 Grade","C7 Grade","C8 Grade",
    "T1 Grade","T2 Grade","T3 Grade","T4 Grade","T5 Grade","T6 Grade",
    "T7 Grade","T8 Grade","T9 Grade","T10 Grade","T11 Grade","T12 Grade",
    "L1 Grade","L2 Grade","L3 Grade","L4 Grade","L5 Grade","S1 Grade",
    "Comparison with the Previous MRI:_80",
    "Operator name", "ASA Score", "Operation type/name",
    "Specify Extent of Resection (xx%)", "Date of postoperative MRI (±1 day)",
    "Residual tumor on postoperative MRI", "Specify the extent and the follow up",
    "Specify the cause", "Involvement in Clinical Trial",
    "Dose specification", "Treatment Status", "Enrolment in Clinical Trial",
    "Date of chemotherapy", "Date of 1st Chemotherapy",
    "Location (hospital)_86", "Chemotherapy agent",
    "Dose specification_87", "Route of administration",
    "Duration and schedule", "Treatment Status_88", "Enrolment in Clinical Trial_89",
    "Dose Amitriptyline", "Dose Bromocriptine", "Dose Gabapentin",
    "Dose Hydrocortisone", "Dose Mecobalamin", "Dose Methylprednisolone", "Dose Valproic Acid",
    "Duration Amitriptyline", "Duration Bromocriptine", "Duration Dexamethasone",
    "Duration Donepezil", "Duration Folic Acid", "Duration Gabapentin",
    "Duration Hydrocortisone", "Duration Levetiracetam", "Duration Mecobalamin",
    "Duration Methylprednisolone", "Duration Phenytoin", "Duration Trifamol",
    "Duration Valproic Acid", "List of other treatments (physiotherapy, etc)",
    "Date Deceased", "Karnofsky Performance Status Scale (KPS)_91",
    "Barthel Index (BI) _92", "RANO criteria_93",
    "Specify precise location, if known: (Skull)", "Specify precise location, if known (Dura)",
    "Specify precise location, if known (Leptomeninges)", "Specify Other Tumour Site Brain",
    "Specify I-XII, if known (Cranial Nerve)", "Specify precise location, if known (Ventricle)",
    "Specify precise location, if known (Brain Stem)", "Specify precise location, if known (Spinal cord)",
    "Specify precise location, if known (Spinal nerve root(s))",
    "Specify precise location, if known (Peripheral nerve)",
    "Specify precise location, if known (Ganglion)", "Specify Other Procedure",
    "Specimen Size, Gross Description: Greatest dimension",
    "Specimen Size, Gross Description: Additional dimension:",
    "Specimen Handling: Other",
    "Margins (malignant peripheral nerve sheath tumour only)",
    "Margins not involved by tumour: Distance of tumour from closest margin",
    "Margins not involved by tumour: Specify, if possible",
    "Margins involved by tumour: Specify, if possible",
    "Specify Additional Pathologic Findings: Yes",
    "Specify History of Previous Tumour/Familial Syndrome: Known",
    "Treatment Effect", "Specify percent of tumour that is necrotic: (%)",
    "IDH1/2 Mutation", "Specify IDH1/2 Mutation: Present",
    "Explain IDH1/2 Mutation: Cannot be determined",
    "IDH1 R132H Immunohistochemistry",
    "Explain IDH1 R132H Immunohistochemistry: Cannot be determined",
    "CDKN2A/2B", "Explain CDKN2A/2B",
    "1p/19q Deletion", "Specify 1p/19q Deletion: Polysomy",
    "Specify 1p/19q Deletion: Monosomy", "Explain 1p/19q Deletion: Cannot be determined",
    "TP53 Mutation", "Specify TP53 Mutation: Present",
    "Explain TP53 Mutation: Cannot be determined",
    "ATRX Mutation", "Specify ATRX Mutation: Present",
    "Explain ATRX Mutation: Cannot be determined",
    "ATRX Immunohistochemistry", "Explain ATRX Immunohistochemistry: Cannot be determined",
    "EGFR Amplification", "Explain EGFR Amplification: Cannot be determined",
    "10q23 (PTEN Locus) Deletion",
    "Specify 10q23 (PTEN Locus) Deletion: Polysomy",
    "Specify 10q23 (PTEN Locus) Deletion: Monosomy",
    "Explain 10q23 (PTEN Locus) Deletion: Cannot be determined",
    "PTEN Mutation", "Specify PTEN Mutation: Present",
    "Explain PTEN Mutation: Cannot be determined",
    "MGMT IHC", "Specify MGMT IHC: Present",
    "Explain MGMT IHC: Cannot be determined",
    "MGMT Promoter Methylation", "Explain MGMT Promoter Methylation: Cannot be determined",
    "TERT Promoter Methylation", "Explain TERT Promoter Methylation",
    "BRAF Mutation", "Specify BRAF Mutation: Other BRAF mutation present",
    "Explain BRAF Mutation: Cannot be determined",
    "BRAF V600E Immunohistochemistry", "BRAF Rearrangement",
    "Explain BRAF Rearrangement: Cannot be determined",
    "Ki-67: Percentage of positive nuclei (%)",
    "Specify IDH1/2 Mutation Analysis: Other",
    "Immunohistochemistry for IDH1 R132H: Primary Antibody",
    "Specify Immunohistochemistry for IDH1 R132H : Other",
    "Specify 1p/19q Deletion Analysis: Other",
    "Specify TP53 Mutational Analysis: Other",
    "Specify ATRX Mutational Analysis: Other",
    "Immunohistochemistry for ATRX: Primary Antibody",
    "Specify EGFR Amplification Analysis: Other",
    "Specify Chromosome 10q32 (PTEN Locus) Deletion Analysis: Other",
    "Specify PTEN Mutational Analysis: Other",
    "Specify MGMT Promoter Methylation: Other",
    "Specify BRAF V600E Mutational Analysis Mutations Assessed : Other",
    "Specify BRAF V600E Mutational Analysis Testing Method: Other",
    "Immunohistochemistry for BRAF V600E: Primary Antibody",
    "Specify Immunohistochemistry for BRAF V600E: Other",
    "BRAF Rearrangement Analysis: Testing Method (select all that apply)",
    "Specify BRAF Rearrangement Analysis: Other",
    "Immunohistochemistry for Ki-67: Primary Antibody",
    "Specify Immunohistochemistry for Ki-67: Other"
  )
  for (col in intersect(num_cols, names(df)))
    df[[col]] <- to_num_lossless(df[[col]], col)
  
  # ── CHARACTER columns (complete list from DB A scan) ─────────────────────────
  chr_cols <- c(
    "Record ID", "Patient Initial", "Patient Name", "Sex", "Place of Birth",
    "Resident's initial", "Complete?", "Referral status", "Occupation", "Address",
    "Highest education", "Marital status", "Religion", "Race/Ethnicity",
    "Nationality", "Insurance Coverage", "Treatment Complication",
    "Condition at discharge", "Follow Up", "Complete?_2",
    "Main symptom at admission", "Loss of consciousness", "Anosmia",
    "Loss of vision", "Diplopia", "Facial paralysis", "Balance disorder",
    "Dysarthria", "Dysphagia", "Headache", "Dizziness / vertigo",
    "Nausea / vomiting", "Speech changes", "Personality / behavioral changes",
    "Gait abnormality", "Sensory disorder",
    "Paresis / paralysis (choice=no paresis)",
    "Paresis / paralysis (choice=paraparesis superior)",
    "Paresis / paralysis (choice=paraparesis inferior)",
    "Paresis / paralysis (choice=tetraparesis)",
    "Paresis / paralysis (choice=monoparesis)",
    "Paresis / paralysis (choice=hemiparesis dextra)",
    "Paresis / paralysis (choice=hemiparesis sinistra)",
    "Paresis / paralysis (choice=paraplegia superior)",
    "Paresis / paralysis (choice=paraplegia inferior)",
    "Paresis / paralysis (choice=tetraplegia)",
    "Paresis / paralysis (choice=monoplegia)",
    "Paresis / paralysis (choice=hemiplegia dextra)",
    "Paresis / paralysis (choice=hemiplegia sinistra)",
    "Paresis / paralysis (choice=other paresis {other_paresis})",
    "Paresis / paralysis (choice=Unknown)",
    "Seizure (choice=Focal to bilateral tonic clonic seizure)",
    "Seizure (choice=GTCS)", "Seizure (choice=Motor seizure)",
    "Seizure (choice=Focal seizure {awareness_presenting})",
    "Seizure (choice=General seizure)", "Seizure (choice=No seizure)",
    "Seizure (choice=Other)", "Seizure (choice=Unknown)",
    "Awareness (choice=Aware)", "Awareness (choice=Impaired Awareness)",
    "Awareness (choice=Unknown)",
    "Other symptoms (if any)", "Complete?_3",
    "Diabetes mellitus", "Renal insufficiency", "Hepatic insufficiency",
    "Cardiovascular disease", "Sepsis", "Trauma", "Stroke", "HIV / AIDS",
    "History of cancer", "Location", "Type (histology)", "TNM staging",
    "Date of diagnosis", "History of hospitalization",
    "Specify history of hospitalization", "Complete?_4",
    "Smoking currently",
    "Smoking previously (filled if a patient who previously smoked has now stopped smoking)",
    "Second hand smoke (SHS)", "Number of years smoking", "Number of years smoking_6",
    "Occupational Exposure (choice=No)",
    "Occupational Exposure (choice=Yes (Cement dust))",
    "Occupational Exposure (choice=Yes (Grains))",
    "Occupational Exposure (choice=Yes (Paper mill))",
    "Occupational Exposure (choice=Yes (Cotton))",
    "Occupational Exposure (choice=Yes (Metal))",
    "Occupational Exposure (choice=Yes (Silica))",
    "Occupational Exposure (choice=Other)",
    "Occupational Exposure (choice=Unknown)", "Other occupational Exposure",
    "Indoor air pollutant", "Type of indoor air pollutant",
    "Outdoor air pollutant", "Type of outdoor air pollutant",
    "Alcohol consumption",
    "Alcohol Type (Traditional) (choice=Tuak Tapanuli 4% <div>{number_of_tuak_tapanuli}<br>{glass_or_bottle_tuak}</div>)",
    "Alcohol Type (Traditional) (choice=Ballo 10% <div>{number_of_ballo}<br>{glass_or_bottle_ballo}</div>)",
    "Alcohol Type (Traditional) (choice=Moke 13% [10-15] <div>{number_of_moke}<br>{glass_or_bottle_moke}</div>)",
    "Alcohol Type (Traditional) (choice=Baram 15% [10-20] <div>{number_of_baram}<br>{glass_or_bottle_baram}</div>)",
    "Alcohol Type (Traditional) (choice=Cap Tikus 25% [20-30] <div>{number_of_cap_tikus}<br>{glass_or_bottle_cap_tikus}</div>)",
    "Alcohol Type (Traditional) (choice=Swansrai 25% [20-30] <div>{number_of_swansrai}<br>{glass_or_bottle_swansrai}</div>)",
    "Alcohol Type (Traditional) (choice=Sopi 30% <div>{number_of_sopi}<br>{glass_or_bottle_sopi}</div>)",
    "Alcohol Type (Traditional) (choice=Arak Bali 40% [30-50] <div>{number_of_arak_bali}<br>{glass_or_bottle_arak_bali}</div>)",
    "Alcohol Type (Traditional) (choice=Ciu 48% [25-70] <div>{number_of_ciu}<br>{glass_or_bottle_ciu}</div>)",
    "Alcohol Type (Traditional) (choice=Tuo 95% <div>{number_of_tuo}<br>{glass_or_bottle_tuo}</div>)",
    "Alcohol Type (Traditional) (choice=Unknown)",
    "Alcohol Type (Western) (choice=Bir 5% <div>{number_of_bir}<br>{glass_or_bottle_bir}</div>)",
    "Alcohol Type (Western) (choice=Cider 5% <div>{number_of_cider}<br>{glass_or_bottle_cider}</div>)",
    "Alcohol Type (Western) (choice=Sake dan Soju 16% <div>{number_of_sake_soju}<br>{glass_or_bottle_sake_soju}</div>)",
    "Alcohol Type (Western) (choice=Vermouth 17% [16-18] <div>{number_of_vermouth}<br>{glass_or_bottle_vermouth}</div>)",
    "Alcohol Type (Western) (choice=Wine 20% <div>{number_of_wine}<br>{glass_or_bottle_wine}</div>)",
    "Alcohol Type (Western) (choice=Campari 20.5% <div>{number_of_campari}<br>{glass_or_bottle_campari}</div>)",
    "Alcohol Type (Western) (choice=Rum 40% <div>{number_of_rum}<br>{glass_or_bottle_rum}</div>)",
    "Alcohol Type (Western) (choice=Vodka dan Tequila 40% <div>{number_of_vodka}<br>{glass_or_bottle_vodka}</div>)",
    "Alcohol Type (Western) (choice=Whiskey 45% [40-50] <div>{number_of_whiskey}<br>{glass_or_bottle_whiskey}</div>)",
    "Alcohol Type (Western) (choice=Cognac 48% [35-60] <div>{number_of_cognac}<br>{glass_or_bottle_cognac}</div>)",
    "Alcohol Type (Western) (choice=Brandy dan Gin 48% [35-60] <div>{number_of_brandy}<br>{glass_or_bottle_brandy}</div>)",
    "Alcohol Type (Western) (choice=Absinthe 65% [40-90] <div>{number_of_absinthe}<br>{glass_or_bottle_absinthe}</div>)",
    "Alcohol Type (Western) (choice=Everclear 78% [60-95] <div>{number_of_everclear}<br>{glass_or_bottle_everclear}</div>)",
    "Alcohol Type (Western) (choice=Unknown)",
    "Number of years drinking alcohol", "Chemical exposure", "Contraceptive use",
    "Type(s) of contraceptive(s) (choice=Steril)",
    "Type(s) of contraceptive(s) (choice=Natural Planning)",
    "Type(s) of contraceptive(s) (choice=IUD)",
    "Type(s) of contraceptive(s) (choice=Barrier)",
    "Type(s) of contraceptive(s) (choice=Impant)",
    "Type(s) of contraceptive(s) (choice=Hormonal Injection)",
    "Type(s) of contraceptive(s) (choice=Hormonal Pill)",
    "Type(s) of contraceptive(s) (choice=Other)",
    "Type(s) of contraceptive(s) (choice=Unknown)",
    "Herbal/traditional medication use, specify the type(s) of medication(s) and duration (fill 'none' if no use)",
    "Mobile phone usage",
    "Family history of cancer (specify) (fill 'none' if no family history)",
    "Complete?_7", "Body Temperature Measurement Locations",
    "CN I","CN I Right/Left (choice=Right)","CN I Right/Left (choice=Left)","CN I Right/Left (choice=Unknown)",
    "CN II","CN II Right/Left (choice=Right)","CN II Right/Left (choice=Left)","CN II Right/Left (choice=Unknown)",
    "CN III","CN III Right/Left (choice=Right)","CN III Right/Left (choice=Left)","CN III Right/Left (choice=Unknown)",
    "CN IV","CN IV Right/Left (choice=Right)","CN IV Right/Left (choice=Left)","CN IV Right/Left (choice=Unknown)",
    "CN V","CN V Right/Left (choice=Right)","CN V Right/Left (choice=Left)","CN V Right/Left (choice=Unknown)",
    "CN VI","CN VI Right/Left (choice=Right)","CN VI Right/Left (choice=Left)","CN VI Right/Left (choice=Unknown)",
    "CN VII","CN VII Right/Left (choice=Right)","CN VII Right/Left (choice=Left)","CN VII Right/Left (choice=Unknown)",
    "CN VIII","CN VIII Right/Left (choice=Right)","CN VIII Right/Left (choice=Left)","CN VIII Right/Left (choice=Unknown)",
    "CN IX","CN IX Right/Left (choice=Right)","CN IX Right/Left (choice=Left)","CN IX Right/Left (choice=Unknown)",
    "CN X","CN X Right/Left (choice=Right)","CN X Right/Left (choice=Left)","CN X Right/Left (choice=Unknown)",
    "CN XI","CN XI Right/Left (choice=Right)","CN XI Right/Left (choice=Left)","CN XI Right/Left (choice=Unknown)",
    "CN XII","CN XII Right/Left (choice=Right)","CN XII Right/Left (choice=Left)","CN XII Right/Left (choice=Unknown)",
    "Pupillary Size","Pupillary Reflex","Papilledema",
    "Loss of vision: Partial","Loss of Vision: Complete",
    "Tubuh Kanan Atas","Tubuh Kiri Atas","Tubuh Kanan Bawah","Tubuh Kiri Bawah",
    "Focal to Bilateral Tonic-Clonic Seizure","General Tonic-Clonic Seizure",
    "Motoric Seizure","Focal Seizure","General Seizure",
    "Neck Stiffness","Brudzinski I","Brudzinski II","Brudzinski III","Kernig",
    "Sensory deficits","Other deficits (if any)","Complete?_17",
    "Mini Mental State Examination (MMSE)","Montreal Cognitive Assessment (MoCA-Ina)",
    "Complete?_18","Tumor Markers, Date of Sampling","Other Lab Data","Complete?_35",
    "Head CT Scan",
    "Cerebrum Frontal Lobe (choice=Right)","Cerebrum Frontal Lobe (choice=Left)","Cerebrum Frontal Lobe (choice=Unknown)",
    "Cerebrum Parietal Lobe (choice=Right)","Cerebrum Parietal Lobe (choice=Left)","Cerebrum Parietal Lobe (choice=Unknown)",
    "Cerebrum Temporal Lobe (choice=Right)","Cerebrum Temporal Lobe (choice=Left)","Cerebrum Temporal Lobe (choice=Unknown)",
    "Cerebrum Occipital Lobe (choice=Right)","Cerebrum Occipital Lobe (choice=Left)","Cerebrum Occipital Lobe (choice=Unknown)",
    "Cerebrum Central Lobe / Insula (choice=Right)","Cerebrum Central Lobe / Insula (choice=Left)","Cerebrum Central Lobe / Insula (choice=Unknown)",
    "Brain Stem / Truncus Cerebri (choice=Midbrain / Mesencephalon)",
    "Brain Stem / Truncus Cerebri (choice=Pons)",
    "Brain Stem / Truncus Cerebri (choice=Medulla Oblongata)",
    "Brain Stem / Truncus Cerebri (choice=Unknown)",
    "Cerebellum (choice=Right)","Cerebellum (choice=Left)","Cerebellum (choice=Unknown)",
    "Head Magnetic Resonance Imaging (MRI)","Head Magnetic Resonance Imaging (MRI)_36",
    "Is the MRI done on/during hospitalization ?","Hospitalization Details Head MRI",
    "Tumor Present_38","Number of Tumors","Specify number of tumors multiple_39",
    "Operative Status","Return to Teather","Crossing midline.1",
    "Location (choice=Intraaxial)","Location (choice=Extraaxial)",
    "Location (choice=Supratentorial)","Location (choice=Infratentorial)","Location (choice=Unknown)",
    "Cerebrum Frontal Lobe (choice=Right)_40","Cerebrum Frontal Lobe (choice=Left)_41","Cerebrum Frontal Lobe (choice=Unknown)_42",
    "Cerebrum Parietal Lobe (choice=Right)_43","Cerebrum Parietal Lobe (choice=Left)_44","Cerebrum Parietal Lobe (choice=Unknown)_45",
    "Cerebrum Temporal Lobe (choice=Right)_46","Cerebrum Temporal Lobe (choice=Left)_47","Cerebrum Temporal Lobe (choice=Unknown)_48",
    "Cerebrum Occipital Lobe (choice=Right)_49","Cerebrum Occipital Lobe (choice=Left)_50","Cerebrum Occipital Lobe (choice=Unknown)_51",
    "Cerebrum Central Lobe / Insula (choice=Right)_52","Cerebrum Central Lobe / Insula (choice=Left)_53","Cerebrum Central Lobe / Insula (choice=Unknown)_54",
    "Brain Stem / Truncus Cerebri (choice=Midbrain / Mesencephalon)_55",
    "Brain Stem / Truncus Cerebri (choice=Pons)_56",
    "Brain Stem / Truncus Cerebri (choice=Medulla Oblongata)_57",
    "Brain Stem / Truncus Cerebri (choice=Unknown)_58",
    "Cerebellum (choice=Right)_59","Cerebellum (choice=Left)_60","Cerebellum (choice=Unknown)_61",
    "Ring Enhancement_63","Contrast enhancement.1","Necrotic Area_64",
    "Vasogenic Edema_66","Intratumoral Bleeding_67","Other Interpretation",
    "Spinal Magnetic Resonance Imaging (MRI)","Spinal Magnetic Resonance Imaging (MRI)_69",
    "Is the MRI done on/during hospitalization ?_71",
    "Tumor Present_73","Number of Tumors_74","Specify number of tumors multiple_75",
    "Operative Status_76",
    "Location (choice=Extradural)","Location (choice=Intradural Extramedullary)",
    "Location (choice=Intramedullary)","Location (choice=Unknown)_78",
    "Spinal Compression",
    "C3","C4","C5","C6","C7","C8",
    "T1","T2","T3","T4","T5","T6","T7","T8","T9","T10","T11","T12",
    "L1","L2","L3","L4","L5","S1",
    "Disc Degeneration DIV",
    "Disc Degeneration DIV: Yes (choice=C2-3)","Disc Degeneration DIV: Yes (choice=C3-4)",
    "Disc Degeneration DIV: Yes (choice=C4-5)","Disc Degeneration DIV: Yes (choice=C5-6)",
    "Disc Degeneration DIV: Yes (choice=C6-7)","Disc Degeneration DIV: Yes (choice=C7-8)",
    "Disc Degeneration DIV: Yes (choice=C8-T1)","Disc Degeneration DIV: Yes (choice=T1-2)",
    "Disc Degeneration DIV: Yes (choice=T2-3)","Disc Degeneration DIV: Yes (choice=T3-4)",
    "Disc Degeneration DIV: Yes (choice=T4-5)","Disc Degeneration DIV: Yes (choice=T5-6)",
    "Disc Degeneration DIV: Yes (choice=T6-7)","Disc Degeneration DIV: Yes (choice=T7-8)",
    "Disc Degeneration DIV: Yes (choice=T8-9)","Disc Degeneration DIV: Yes (choice=T9-10)",
    "Disc Degeneration DIV: Yes (choice=T10-11)","Disc Degeneration DIV: Yes (choice=T11-12)",
    "Disc Degeneration DIV: Yes (choice=T12-L1)","Disc Degeneration DIV: Yes (choice=L1-2)",
    "Disc Degeneration DIV: Yes (choice=L2-3)","Disc Degeneration DIV: Yes (choice=L3-4)",
    "Disc Degeneration DIV: Yes (choice=L4-5)","Disc Degeneration DIV: Yes (choice=L5-S1)",
    "Disc Degeneration DIV: Yes (choice=Unknown)",
    "Demyelination","Spinal Canal Stenosis","Spondylosis Cervicothoracolumbal",
    "Skeletal Metastasis","Specify Skeletal Metastasis",
    "Other Interpretation_79","Complete?_81",
    "Examination name","Interpretation","Complete?_82",
    "Diagnosis","Complete?_84",
    "Surgery","Location (hospital)","Extent of Resection",
    "Postoperative MRI performed","Return to Theatre",
    "Radiation therapy","Location (hospital)_85","Radiation type",
    "Chemotherapy",
    "Other Medicines Given During Hopitalization",
    "Other Medicines Given During Hopitalization (choice=Amitriptyline)",
    "Other Medicines Given During Hopitalization (choice=Bromocriptine)",
    "Other Medicines Given During Hopitalization (choice=Dexamethasone)",
    "Other Medicines Given During Hopitalization (choice=Donepezil)",
    "Other Medicines Given During Hopitalization (choice=Folic Acid)",
    "Other Medicines Given During Hopitalization (choice=Gabapentin)",
    "Other Medicines Given During Hopitalization (choice=Hydrocortisone)",
    "Other Medicines Given During Hopitalization (choice=Levetiracetam)",
    "Other Medicines Given During Hopitalization (choice=Mecobalamin)",
    "Other Medicines Given During Hopitalization (choice=Methylprednisolone)",
    "Other Medicines Given During Hopitalization (choice=Phenytoin)",
    "Other Medicines Given During Hopitalization (choice=Trifamol)",
    "Other Medicines Given During Hopitalization (choice=Valproic Acid)",
    "Other Medicines Given During Hopitalization (choice=Other)",
    "Other Medicines Given During Hopitalization (choice=Unknown)",
    "Dose Dexamethasone","Dose Donepezil","Dose Folic Acid",
    "Dose Levetiracetam","Dose Phenytoin","Dose Trifamol",
    "List of other medications","Other treatments (physiotherapy, etc)","Complete?_90",
    "Follow-up method","Condition at follow-up",
    "Karnofsky Performance Status Scale (KPS)","Barthel Index (BI)","RANO criteria",
    "Examiner name","Complete?_94",
    "Tumour Site (please select all that apply) (choice=Skull <div>Specify precise location, if known: {specify_skull} </div>)",
    "Tumour Site (please select all that apply) (choice=Dura <div>Specify precise location, if known: {specify_dura} </div>)",
    "Tumour Site (please select all that apply) (choice=Leptomeninges <div>Specify precise location, if known: {specify_leptomeninges} </div>)",
    "Tumour Site (please select all that apply) (choice=Brain {brain_choose} <div>Specify if known: {specify_brain_others} </div>)",
    "Tumour Site (please select all that apply) (choice=Sellar/suprasellar/pituitary)",
    "Tumour Site (please select all that apply) (choice=Cranial nerve <div>Specify I-XII, if known (Cranial Nerve): {specify_cranial_nerve} </div>)",
    "Tumour Site (please select all that apply) (choice=Ventricle <div>Specify precise location, if known: {specify_ventricle} </div>)",
    "Tumour Site (please select all that apply) (choice=Brain stem <div>Specify precise location, if known: {specify_brain_stem} </div>)",
    "Tumour Site (please select all that apply) (choice=Spine (vertebral column) <div>Specify precise location, if known: {specify_spine} </div>)",
    "Tumour Site (please select all that apply) (choice=Spinal cord <div>Specify precise location, if known: {specify_spinal_cord} </div>)",
    "Tumour Site (please select all that apply) (choice=Spinal nerve root(s) <div>Specify precise location, if known: {specify_spinal_nerve_root} </div>)",
    "Tumour Site (please select all that apply) (choice=Peripheral nerve <div>Specify precise location, if known: {specify_peripheral_nerve} </div>)",
    "Tumour Site (please select all that apply) (choice=Ganglion <div>Specify precise location, if known: {specify_ganglion} </div>)",
    "Tumour Site (please select all that apply) (choice=Other <div>Specify Other Tumour Site: {specify_other} </div>)",
    "Tumour Site (please select all that apply) (choice=Unknown)",
    "Tumour Site Brain: Choose (choice=Cerebral lobes)",
    "Tumour Site Brain: Choose (choice=Basal ganglia)",
    "Tumour Site Brain: Choose (choice=Thalamus)",
    "Tumour Site Brain: Choose (choice=Hypothalamus)",
    "Tumour Site Brain: Choose (choice=Pineal)",
    "Tumour Site Brain: Choose (choice=Cerebellum)",
    "Tumour Site Brain: Choose (choice=Cerebellopontine angle)",
    "Tumour Site Brain: Choose (choice=Others)",
    "Tumour Site Brain: Choose (choice=Unknown)",
    "Specify precise location, if known (Spine (vertebral column))",
    "Specify Other Tumour Site",
    "Laterality (choice=Right)","Laterality (choice=Left)","Laterality (choice=Midline)",
    "Laterality (choice=Bilateral)","Laterality (choice=Not specified)",
    "Laterality (choice=Not applicable)","Laterality (choice=Unknown)",
    "Procedure (choice=Open biopsy)","Procedure (choice=Resection)",
    "Procedure (choice=Stereotactic biopsy)",
    "Procedure (choice=Other, specify: {specify_procedure})",
    "Procedure (choice=Not specified)","Procedure (choice=Unknown)",
    "Histologic Type (WHO Classification of tumours of the CNS)",
    "Histologic Grade (WHO Histologic Grade)",
    "Specimen Size, Gross Description (choice=Greatest dimension)",
    "Specimen Size, Gross Description (choice=Additional dimension)",
    "Specimen Size, Gross Description (choice=Cannot be determined)",
    "Specimen Size, Gross Description (choice=Unknown)",
    "Specimen Handling (please select all that apply) (choice=Squash/smear/touch preparation)",
    "Specimen Handling (please select all that apply) (choice=Frozen section)",
    "Specimen Handling (please select all that apply) (choice=Tissue for electron microscopy)",
    "Specimen Handling (please select all that apply) (choice=Frozen tissue)",
    "Specimen Handling (please select all that apply) (choice=Unfrozen, formalin-fixed for permanent paraffin section)",
    "Specimen Handling (please select all that apply) (choice=Other, specify: {specimen_handling_other})",
    "Specimen Handling (please select all that apply) (choice=Not specified)",
    "Specimen Handling (please select all that apply) (choice=Unknown)",
    "Additional Pathologic Findings","History of Previous Tumour/Familial Syndrome","Focality",
    "Pre-section Treatment (please select all that apply) (choice=No therapy)",
    "Pre-section Treatment (please select all that apply) (choice=Chemotherapy)",
    "Pre-section Treatment (please select all that apply) (choice=Radiotherapy)",
    "Pre-section Treatment (please select all that apply) (choice=Corticosteroids)",
    "Pre-section Treatment (please select all that apply) (choice=Embolization)",
    "Pre-section Treatment (please select all that apply) (choice=Therapy performed, type not specified)",
    "Pre-section Treatment (please select all that apply) (choice=Unknown)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Direct Sanger sequencing)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Pyrosequencing)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Polymerase chain reaction (PCR), allele-specific hybridisation)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Real-time PCR)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=High-throughput next-generation sequencing)",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_idh1_2_mutation})",
    "IDH1/2 Mutation Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "1p/19q Deletion Analysis: Testing Method (select all that apply) (choice=In situ hybridisation)",
    "1p/19q Deletion Analysis: Testing Method (select all that apply) (choice=Cytogenomic microarray (CMA))",
    "1p/19q Deletion Analysis: Testing Method (select all that apply) (choice=Loss of heterozygosity)",
    "1p/19q Deletion Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_1p19q_deletion})",
    "1p/19q Deletion Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Direct Sanger sequencing)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Pyrosequencing)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Polymerase chain reaction (PCR), allele-specific hybridisation)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Real-time PCR)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=High-throughput next-generation sequencing)",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_tp53_other})",
    "TP53 Mutational Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Direct Sanger sequencing)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Pyrosequencing)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Polymerase chain reaction (PCR), allele-specific hybridisation)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Real-time PCR)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=High-throughput next-generation sequencing)",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_atrx_other})",
    "ATRX Mutational Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "EGFR Amplification Analysis: Testing Method (select all that apply) (choice=In situ hybridisation)",
    "EGFR Amplification Analysis: Testing Method (select all that apply) (choice=Cytogenomic microarray (CMA))",
    "EGFR Amplification Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_egfr_other})",
    "EGFR Amplification Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "Chromosome 10q32 (PTEN Locus) Deletion Analysis : Testing Method (select all that apply) (choice=In situ hybridisation)",
    "Chromosome 10q32 (PTEN Locus) Deletion Analysis : Testing Method (select all that apply) (choice=Cytogenomic microarray (CMA))",
    "Chromosome 10q32 (PTEN Locus) Deletion Analysis : Testing Method (select all that apply) (choice=Loss of heterozygosity)",
    "Chromosome 10q32 (PTEN Locus) Deletion Analysis : Testing Method (select all that apply) (choice=Other, specify: {specify_10q32_other})",
    "Chromosome 10q32 (PTEN Locus) Deletion Analysis : Testing Method (select all that apply) (choice=Unknown)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Direct Sanger sequencing)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Pyrosequencing)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Polymerase chain reaction (PCR), allele-specific hybridisation)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Real-time PCR)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=High-throughput next-generation sequencing)",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_pten_other})",
    "PTEN Mutational Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "MGMT Promoter Methylation: Testing Method (select all that apply) (choice=Methylation-specific PCR)",
    "MGMT Promoter Methylation: Testing Method (select all that apply) (choice=Other, specify: {specify_mgmt_methylation})",
    "MGMT Promoter Methylation: Testing Method (select all that apply) (choice=Unknown)",
    "BRAF V600E Mutational Analysis: Mutations Assessed (select all that apply) (choice=V600E)",
    "BRAF V600E Mutational Analysis: Mutations Assessed (select all that apply) (choice=Any mutation in exon 15)",
    "BRAF V600E Mutational Analysis: Mutations Assessed (select all that apply) (choice=Other, specify: {specify_braf_mutation_other})",
    "BRAF V600E Mutational Analysis: Mutations Assessed (select all that apply) (choice=Unknown)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Direct Sanger sequencing)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Pyrosequencing)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Polymerase chain reaction (PCR), allele-specific hybridisation)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Real-time PCR)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=High-throughput next-generation sequencing)",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Other, specify: {specify_braf_v600e_other})",
    "BRAF V600E Mutational Analysis: Testing Method (select all that apply) (choice=Unknown)",
    "Complete?_95",
    # New / cross-db columns
    "Medical Record Number","Glasgow Coma Scale: Verbal","Glasgow Coma Scale: Motoric",
    "Date of Form Filling","Alertness","Treatment Plan","Source_DB",
    "Paresis/Paralysis (summary)","Seizure (summary)",
    "Treatment Complication","Specify Treatment Complication",
    "Is the CT scan done on/during hospitalization ?",
    "Is the MRI done on/during hospitalization ?"
  )
  for (col in intersect(chr_cols, names(df)))
    df[[col]] <- as.character(df[[col]])
  
  # ── DATE columns: normalise everything with "Date/date" in the name ──────────
  date_cols <- grep("Date|date", names(df), value = TRUE)
  for (col in date_cols) {
    if (!inherits(df[[col]], c("Date", "POSIXct", "POSIXlt"))) {
      df[[col]] <- parse_date_flex(as.character(df[[col]]))
    }
  }
  
  # ── SAFETY NET: stray logical columns → character ────────────────────────────
  for (col in names(df)) {
    if (inherits(df[[col]], c("numeric","integer","double","Date","POSIXct","POSIXlt"))) next
    if (inherits(df[[col]], "logical")) df[[col]] <- as.character(df[[col]])
  }
  
  df
}

dba_cols <- names(dba_proc)
new_cols  <- c("Source_DB", "Patient Initial", "Alertness",
               "Paresis/Paralysis (summary)", "Seizure (summary)", "Treatment Plan")
all_cols  <- unique(c(new_cols, dba_cols))

followup_only_cols <- grep(
  paste0(
    "^(Date of follow-up|Follow-up method|Condition at follow-up|",
    "Karnofsky Performance Status Scale \\(KPS\\)(_[0-9]+)?|",
    "Barthel Index \\(BI\\)( ?_[0-9]+)?|",
    "RANO criteria(_[0-9]+)?|Examiner name)$"
  ),
  all_cols, value = TRUE
)
print(followup_only_cols)   # check: KPS/Barthel "at discharge" must NOT appear

all_cols <- setdiff(all_cols, followup_only_cols)

dba_final <- ensure_cols(dba_proc, all_cols)
dbb_final <- ensure_cols(dbb_proc, all_cols)
dbc_final <- ensure_cols(dbc_proc, all_cols)


type_check <- tibble(
  variable = names(dba_final),
  A = sapply(dba_final, function(x) class(x)[1]),
  B = sapply(dbb_final, function(x) class(x)[1]),
  C = sapply(dbc_final, function(x) class(x)[1])
) %>%
  filter(A != B | A != C | B != C)

type_check

date_conflicts <- type_check %>%
  filter(A == "POSIXct", B == "Date", C == "Date") %>%
  pull(variable)

dba_final <- dba_final %>%
  mutate(across(all_of(date_conflicts), as.Date))

dbb_final <- dbb_final %>%
  mutate(across(all_of(date_conflicts), as.Date))

dbc_final <- dbc_final %>%
  mutate(across(all_of(date_conflicts), as.Date))

chr_conflicts <- type_check %>%
  filter(!variable %in% date_conflicts,
         A == "character" | B == "character" | C == "character") %>%
  pull(variable)

dba_final <- dba_final %>% mutate(across(all_of(chr_conflicts), as.character))
dbb_final <- dbb_final %>% mutate(across(all_of(chr_conflicts), as.character))
dbc_final <- dbc_final %>% mutate(across(all_of(chr_conflicts), as.character))

# =============================================================================
# MERGE DATABASES
# =============================================================================

merged_main <- bind_rows(
  dba_final,
  dbb_final,
  dbc_final
)

# =============================================================================
# T6 — CROSS-DATABASE EPISODE LINKING
# =============================================================================

same_episode_tolerance_days <- 2L

# -----------------------------------------------------------------------------
# 1. Preserve original database-specific Instance
# -----------------------------------------------------------------------------

if ("Instance" %in% names(merged_main)) {
  merged_main <- merged_main %>%
    rename(Source_Instance = Instance)
} else {
  merged_main$Source_Instance <- NA_integer_
}

# Ensure expected source and date columns exist
stopifnot("Source_DB" %in% names(merged_main))
stopifnot("Medical Record Number" %in% names(merged_main))

# -----------------------------------------------------------------------------
# 2. Build episode dates and retain date provenance
# -----------------------------------------------------------------------------

has_ff <- "Date of Form Filling" %in% names(merged_main)

merged_main <- merged_main %>%
  mutate(
    .row = row_number(),
    
    .adm = as.Date(`Date of Admission`),
    .initial_adm = if_else(Source_DB != "A",
                           as.Date(`Date of Initial Admission`), as.Date(NA)),
    .dis = as.Date(`Date of hospital discharge`),
    
    .ff = if (has_ff) {
      as.Date(`Date of Form Filling`)
    } else {
      as.Date(NA)
    },
    
    # Prefer actual admission date; use initial admission only as fallback.
    # Then use discharge and form-filling dates as further fallbacks.
    Episode_Date = coalesce(
      .adm,
      .initial_adm,
      .dis,
      .ff
    ),
    
    Episode_Date_Source = case_when(
      !is.na(.adm) ~ "admission",
      !is.na(.initial_adm) ~ "initial admission (fallback)",
      !is.na(.dis) ~ "discharge (fallback)",
      !is.na(.ff) ~ "form filling (fallback)",
      TRUE ~ "none"
    ),
    
    # Approximate end of the hospitalization window.
    Episode_End = coalesce(.dis, Episode_Date)
  )

# -----------------------------------------------------------------------------
# 3. Split records that can and cannot be linked
# -----------------------------------------------------------------------------

linkable <- merged_main %>%
  filter(
    !is.na(`Medical Record Number`),
    !is.na(Episode_Date)
  )

unlinkable <- merged_main %>%
  filter(
    is.na(`Medical Record Number`) |
      is.na(Episode_Date)
  )

# -----------------------------------------------------------------------------
# 4. Identify candidate episodes within each MRN
# -----------------------------------------------------------------------------
#
# New episode when:
# - this is the first row for the MRN;
# - the row comes from the same source CRF as the preceding row; or
# - its date falls beyond the end of the current candidate episode
#   plus the allowed tolerance.
#
# IMPORTANT:
# Episode_End_Cumulative tracks the maximum discharge/end date reached
# within the current candidate episode. This avoids comparing only with
# the immediately preceding row.
# -----------------------------------------------------------------------------

linkable <- linkable %>%
  group_by(`Medical Record Number`) %>%
  arrange(Episode_Date, .row, .by_group = TRUE) %>%
  mutate(
    .prev_src = lag(Source_DB),
    
    .prev_episode_end = lag(
      cummax(as.numeric(Episode_End))
    ),
    
    .new_episode = if_else(
      row_number() == 1L,
      TRUE,
      Source_DB == .prev_src |
        as.numeric(Episode_Date) >
        .prev_episode_end + same_episode_tolerance_days
    ),
    
    Harmonized_Instance = cumsum(.new_episode)
  ) %>%
  ungroup()

# -----------------------------------------------------------------------------
# 5. Add episode-level summaries
# -----------------------------------------------------------------------------

linkable <- linkable %>%
  group_by(`Medical Record Number`, Harmonized_Instance) %>%
  mutate(
    Episode_n_records = n(),
    Episode_sources = paste(
      sort(unique(Source_DB)),
      collapse = " + "
    ),
    Cross_CRF_duplicate = n_distinct(Source_DB) > 1L,
    Link_status = if_else(
      Cross_CRF_duplicate,
      "candidate cross-CRF match",
      "single-source episode"
    )
  ) %>%
  ungroup()

# -----------------------------------------------------------------------------
# 6. Flag records that cannot be linked automatically
# -----------------------------------------------------------------------------

unlinkable <- unlinkable %>%
  mutate(
    Harmonized_Instance = NA_integer_,
    Episode_n_records = NA_integer_,
    Episode_sources = NA_character_,
    Cross_CRF_duplicate = NA,
    Link_status = case_when(
      is.na(`Medical Record Number`) ~ "manual review: no MRN",
      is.na(Episode_Date) ~ "manual review: no usable date",
      TRUE ~ "manual review"
    )
  )

# -----------------------------------------------------------------------------
# 7. Recombine; preserve all rows
# -----------------------------------------------------------------------------

merged_main <- bind_rows(linkable, unlinkable) %>%
  arrange(.row) %>%
  mutate(
    Episode_ID = if_else(
      !is.na(Harmonized_Instance),
      paste0(
        `Medical Record Number`,
        "_E",
        Harmonized_Instance
      ),
      NA_character_
    ),
    
    # Temporary compatibility column for downstream code.
    # Do NOT re-number this later.
    Instance = Harmonized_Instance
  ) %>%
  select(
    -any_of(c(
      ".row",
      ".adm",
      ".initial_adm",
      ".dis",
      ".ff",
      ".prev_src",
      ".prev_episode_end",
      ".new_episode"
    ))
  )

# -----------------------------------------------------------------------------
# 8. QC: review potential cross-CRF matches and date collisions
# -----------------------------------------------------------------------------

cross_crf_dups <- merged_main %>%
  filter(Cross_CRF_duplicate %in% TRUE) %>%
  arrange(`Medical Record Number`, Episode_Date)

same_date_duplicates <- merged_main %>%
  filter(
    !is.na(`Medical Record Number`),
    !is.na(Episode_Date)
  ) %>%
  count(
    `Medical Record Number`,
    Episode_Date,
    name = "n_records"
  ) %>%
  filter(n_records > 1L) %>%
  arrange(desc(n_records))

link_status_qc <- merged_main %>%
  count(Link_status, name = "n_records") %>%
  arrange(desc(n_records))

cat("\nCROSS-DATABASE EPISODE LINKING COMPLETE\n")
cat("Rows retained:", nrow(merged_main), "\n")
cat(
  "Unique MRNs:",
  n_distinct(merged_main$`Medical Record Number`, na.rm = TRUE),
  "\n"
)
cat("Candidate cross-CRF duplicate rows:", nrow(cross_crf_dups), "\n")
cat("Same-MRN/date collision groups:", nrow(same_date_duplicates), "\n\n")

print(link_status_qc)
print(same_date_duplicates, n = 50)

# Inspect candidate matches before treating them as confirmed duplicates.
print(
  cross_crf_dups %>%
    select(
      any_of(c(
        "Source_DB",
        "Source_Instance",
        "Medical Record Number",
        "Patient Name",
        "Birth Date",
        "Date of Admission",
        "Date of Initial Admission",
        "Date of hospital discharge",
        "Episode_Date",
        "Episode_Date_Source",
        "Episode_ID",
        "Instance",
        "Episode_sources",
        "Cross_CRF_duplicate",
        "Link_status"
      ))
    ),
  n = 100
)

# Place episode-linking fields after Source_DB
merged_main <- merged_main %>%
  relocate(
    any_of(c(
      "Episode_ID",
      "Instance",
      "Harmonized_Instance",
      "Source_Instance",
      "Episode_Date",
      "Episode_Date_Source",
      "Episode_End",
      "Link_status",
      "Episode_n_records",
      "Episode_sources",
      "Cross_CRF_duplicate"
    )),
    .after = Source_DB
  )

# =============================================================================
# T6 QC — read these before trusting the instance numbers
# =============================================================================

# (a) how many rows linked, per source
link_summary <- merged_main %>%
  count(Source_DB, Link_status, Episode_Date_Source)
print(link_summary, n = Inf)

# (b) same hospitalization in >1 CRF — inspect side by side
cross_crf_dups <- merged_main %>%
  filter(Cross_CRF_duplicate %in% TRUE) %>%
  select(any_of(c(
    "Episode_ID", "Source_DB", "Source_Instance",
    "Medical Record Number", "Patient Name",
    "Date of Admission", "Date of hospital discharge", "Episode_Date_Source",
    "Histologic Type (WHO Classification of tumours of the CNS)",
    "Diagnosis", "Treatment Plan"
  ))) %>%
  arrange(Episode_ID, Source_DB)
cat("\nCross-CRF duplicate episodes:",
    n_distinct(cross_crf_dups$Episode_ID), "\n")

# (c) same CRF, same MRN, same date -> likely data-entry duplicate
same_source_same_date <- merged_main %>%
  filter(!is.na(Harmonized_Instance)) %>%
  count(`Medical Record Number`, Source_DB, Episode_Date, name = "n") %>%
  filter(n > 1)
print(same_source_same_date, n = 50)

# (d) REDCap's own instance order disagrees with date order
instance_order_conflict <- merged_main %>%
  filter(!is.na(Source_Instance), !is.na(Harmonized_Instance)) %>%
  group_by(`Medical Record Number`, Source_DB) %>%
  filter(n_distinct(Source_Instance) > 1) %>%
  mutate(
    conflict =
      rank(Source_Instance, ties.method = "first") !=
      rank(Harmonized_Instance, ties.method = "first")
  ) %>%
  filter(any(conflict)) %>%
  ungroup() %>%
  select(`Medical Record Number`, Source_DB, Source_Instance,
         Harmonized_Instance, `Date of Admission`)
print(instance_order_conflict, n = 50)

# (e) implausible dates (discharge before admission, LOS > 180 d)
date_problems <- merged_main %>%
  mutate(LOS_days = as.numeric(
    as.Date(`Date of hospital discharge`) - as.Date(`Date of Admission`)
  )) %>%
  filter(LOS_days < 0 | LOS_days > 180) %>%
  select(Source_DB, `Medical Record Number`, `Patient Name`,
         `Date of Admission`, `Date of hospital discharge`, LOS_days)
print(date_problems, n = 50)

# (f) same name + birth date but different MRN -> possible MRN typo,
#     these patients will NOT be linked automatically
mrn_conflicts <- merged_main %>%
  filter(!is.na(`Patient Name`), !is.na(`Birth Date`)) %>%
  mutate(.name_key = str_squish(str_to_lower(`Patient Name`))) %>%
  group_by(.name_key, `Birth Date`) %>%
  filter(n_distinct(`Medical Record Number`, na.rm = TRUE) > 1) %>%
  ungroup() %>%
  select(Source_DB, `Medical Record Number`, `Patient Name`,
         `Birth Date`, `Date of Admission`) %>%
  arrange(`Patient Name`, `Birth Date`)
print(mrn_conflicts, n = 50)

# =============================================================================
# 9. RENAME SOURCE_DB AND REORDER COLUMNS
# =============================================================================

merged_main <- merged_main %>%
  mutate(
    Source_DB = case_when(
      Source_DB == "A" ~ "CRF 2025+",
      Source_DB == "B" ~ "CRF 2024-2025",
      Source_DB == "C" ~ "CRF 2018-2023",
      TRUE ~ Source_DB
    )
  )

relocation_map <- tribble(
  ~col,                          ~after,
  "Patient Initial",             "Patient initial",
  "Patient Name",                "Patient name",
  "Medical Record Number",       "Medical record number",
  "Birth Date",                  "Birth date",
  "Alertness",                   "Glasgow Coma Scale: Motoric",
  "Paresis/Paralysis (summary)", "Paresis_paralysis",
  "Seizure (summary)",           "Seizure_Awareness",
  "Treatment Plan",              "List of other treatments (physiotherapy, etc)"
)

place_after <- function(df, map) {
  for (i in seq_len(nrow(map))) {
    col <- map$col[i]; anchor <- map$after[i]
    if (col %in% names(df) && anchor %in% names(df) && col != anchor) {
      df <- relocate(df, all_of(col), .after = all_of(anchor))
    }
  }
  df
}

merged_main <- merged_main %>%
  relocate(any_of(c(
    "Source_DB", "Record ID", "Episode_ID", "Instance", "Harmonized_Instance",
    "Source_Instance", "Episode_Date", "Episode_Date_Source", "Episode_End",
    "Link_status", "Episode_n_records", "Episode_sources",
    "Cross_CRF_duplicate", "Same_source_duplicate"
  )), .before = 1) %>%
  place_after(relocation_map) %>%

cat(
  "Merged main rows:", nrow(merged_main),
  "| cols:", ncol(merged_main), "\n"
)


# =============================================================================
# 10. EXPORT
# =============================================================================

table(merged_main$Source_DB, merged_main$Episode_Date_Source)
# "CRF 2025+" row: 0 in "initial admission (B/C)"

nrow(same_source_same_date)                                     # no longer forced to 0
sum(merged_main$`Paresis/Paralysis (summary)` == "-", na.rm = TRUE)  # expect 0
sum(merged_main$Diagnosis == "|", na.rm = TRUE)                 # expect 0
table(merged_main$Instance, useNA = "ifany")                    # mostly 1, a few 2–6

write.xlsx(
  list(
    Merged_Data             = merged_main,
    link_summary            = link_summary,
    cross_crf_dups          = cross_crf_dups,
    same_source_same_date   = same_source_same_date,
    instance_order_conflict = instance_order_conflict,
    date_problems           = date_problems,
    mrn_conflicts           = mrn_conflicts
  ),
  "output/03_merged_main.xlsx",
  overwrite = TRUE,
  keepNA = TRUE
)

