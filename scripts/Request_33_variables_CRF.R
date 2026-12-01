# =============================================================================
# DATA REQUEST — 33 CRF VARIABLES (A. Demografi ... H. Terapi)
# Population: BRAIN METASTASIS, admitted 2022–2025 (see SETTINGS)
#
# Input : merged CRF (output of script 3 or, preferably, script 4 = coded)
# Output: one Excel workbook, one row per admission/episode
#           README          what was run and how to read it
#           Data            the requested variables, grouped A–H
#           Codebook        where every output column came from + QC
#           Completeness    % non-missing per variable, overall and per CRF
#
# Values are copied as recorded. The script does NOT recode answers
# (e.g. it does not turn missing into "No"). Only these are derived:
#   gcs_total            E+V+M, only when all three are valid numbers
#   age_at_admission     from birth date and episode admission date
#   age_check            flags |Age Year - age_at_admission| > 1
#
# Run from the project root (the folder that contains "output/"):
#   Rscript Request_33_variables_CRF.R
#   Rscript Request_33_variables_CRF.R path/to/input.xlsx path/to/output.xlsx
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(stringr)
  library(lubridate)
  library(openxlsx)
})

# Helpers live next to this script (works with Rscript, source() and RStudio)
script_dir <- local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) return(dirname(normalizePath(f[1])))
  of <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(of)) return(dirname(normalizePath(of)))
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- rstudioapi::getSourceEditorContext()$path
    if (nzchar(p)) return(dirname(p))
  }
  getwd()
})
helper_file <- file.path(script_dir, "crf_extract_helpers.R")
if (!file.exists(helper_file)) helper_file <- "crf_extract_helpers.R"
source(helper_file)

# =============================================================================
# SETTINGS
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)

in_file <- if (length(args) >= 1) args[1] else {
  # first file that exists; the coded file also gives the dx_* flags
  cands <- c("output/crf_merged_coded.xlsx",
             "output/neuro_oncology_crf_merged.xlsx",
             "output/neuro_oncology_crf_merged.csv")
  hit <- cands[file.exists(cands)][1]
  if (is.na(hit)) stop("No merged CRF file found. Looked for:\n  ",
                       paste(cands, collapse = "\n  "))
  hit
}

out_file <- if (length(args) >= 2) args[2] else
  "output/request_33_variables_brain_metastasis_2022-2025.xlsx"

# NULL = keep all CRF generations; or e.g. c("CRF 2025+", "CRF 2024-2025")
keep_sources <- NULL

# Admission-year filter on episode_admission_date (NULL = no limit)
year_from <- 2022
year_to   <- 2025

# Diagnosis filter:
#   "all"              = every diagnosis
#   "brain_metastasis" = definite brain metastasis only (see Codebook /
#                        column brain_metastasis); "possible" ones go to the
#                        Excluded sheet for manual review
dx_filter <- "brain_metastasis"

# Optional command-line overrides: <in> <out> <year_from> <year_to> <dx_filter>
# ("none" switches a year limit off)
num_or_null <- function(x) if (is.na(x) || tolower(x) == "none") NULL else as.integer(x)
if (length(args) >= 3) year_from <- num_or_null(args[3])
if (length(args) >= 4) year_to   <- num_or_null(args[4])
if (length(args) >= 5) dx_filter <- args[5]

# =============================================================================
# 1. LOAD
# =============================================================================

read_crf <- function(path) {
  if (str_detect(tolower(path), "\\.csv$")) {
    df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE,
                          na.strings = c("", "NA"), fileEncoding = "UTF-8-BOM")
    names(df) <- make_names_unique(names(df))
    df
  } else {
    sheets <- excel_sheets(path)
    sheet  <- if ("Data" %in% sheets) "Data" else 1
    # A rows come first and many B/C-only columns are empty for them:
    # a large guess_max stops readxl from guessing those as logical and
    # dropping the B/C text.
    # Repeated headers get a "...<position>" suffix (message silenced here;
    # the count is printed below).
    suppressMessages(read_excel(path, sheet = sheet, guess_max = 1e6))
  }
}

crf <- read_crf(in_file)
cat("Input :", in_file, "|", nrow(crf), "rows x", ncol(crf), "columns",
    "| repeated headers renamed:", sum(has_readxl_suffix(names(crf))), "\n")

if (!is.null(keep_sources) && "Source_DB" %in% names(crf)) {
  crf <- crf %>% filter(Source_DB %in% keep_sources)
  cat("Kept sources:", paste(keep_sources, collapse = ", "),
      "->", nrow(crf), "rows\n")
}

# =============================================================================
# 2. VARIABLE SPECIFICATION
#
# v(section, item_no, item, output_column, candidate names, type, only_source)
#
# Candidate names are tried in order; when several exist they are combined
# (first non-missing value per row). Name matching tolerates extra spaces,
# readxl/pandas duplicate suffixes and REDCap "_N" suffixes — see
# crf_extract_helpers.R. If a column comes out NOT FOUND, look at the
# "suggestion" column in the Codebook sheet and add the right name here.
# =============================================================================

spec <- list(

  # ---------------------------------------------------------------------------
  # IDENTIFIERS / EPISODE
  # ---------------------------------------------------------------------------
  v("ID", 0, "Source CRF",             "source_db",           "Source_DB"),
  v("ID", 0, "REDCap record",          "record_id",           "Record ID"),
  v("ID", 0, "Instance in source CRF", "source_instance",     c("Source_Instance", "Instance")),
  v("ID", 0, "Admission order (all CRFs)", "harmonized_instance", "Harmonized_Instance", type = "num"),
  v("ID", 0, "Episode admission date", "episode_admission_date",
    c("Episode_Admission_Date", "Episode_Date"), type = "date"),

  # ---------------------------------------------------------------------------
  # A. DATA DEMOGRAFI
  # ---------------------------------------------------------------------------
  v("A", 1, "Nama pasien",        "patient_name",    c("Patient Name", "Patient name")),
  v("A", 1, "Inisial pasien",     "patient_initial", c("Patient Initial", "Patient initial")),
  v("A", 2, "No. RM",             "mrn",             c("Medical Record Number", "Medical record number")),
  v("A", 3, "Tanggal admisi",     "date_of_admission",         "Date of Admission",         type = "date"),
  v("A", 3, "Tanggal admisi awal","date_of_initial_admission", "Date of Initial Admission", type = "date"),
  v("A", 4, "Usia (tahun)",       "age_year",  "Age Year",  type = "num"),
  v("A", 4, "Usia (bulan)",       "age_month", "Age Month", type = "num"),
  v("A", 4, "Usia (hari)",        "age_day",   "Age Day",   type = "num"),
  v("A", 4, "Tanggal lahir",      "birth_date", c("Birth Date", "Birth date"), type = "date"),
  v("A", 5, "Pendidikan",         "highest_education", "Highest education"),
  v("A", 6, "Jenis kelamin",      "sex", "Sex"),

  # ---------------------------------------------------------------------------
  # B. GEJALA KLINIS
  # ---------------------------------------------------------------------------
  v("B", 7,  "Main symptom",              "main_symptom",       "Main symptom at admission"),
  v("B", 7,  "Main symptom (other)",      "main_symptom_other", "Other Main symptom at admission"),
  v("B", 8,  "Loss of consciousness",     "loss_of_consciousness", "Loss of consciousness"),
  v("B", 8,  "Alertness (GCS string / kesadaran)", "alertness", "Alertness"),
  v("B", 9,  "Speech changes",            "speech_changes",
    c("Speech changes", "Speech changes (e.g. aphasia, slow communication, etc)")),
  v("B", 10, "Dysarthria",                "dysarthria", "Dysarthria"),
  v("B", 11, "Personality / behavioral changes", "personality_behavioral_changes",
    c("Personality / behavioral changes", "Personality/behavioral changes")),

  # ---------------------------------------------------------------------------
  # C. RIWAYAT PENYAKIT DAHULU
  # ---------------------------------------------------------------------------
  v("C", 12, "Diabetes mellitus",      "hx_diabetes_mellitus",     "Diabetes mellitus"),
  v("C", 13, "Renal insufficiency",    "hx_renal_insufficiency",   "Renal insufficiency"),
  v("C", 14, "Hepatic insufficiency",  "hx_hepatic_insufficiency", "Hepatic insufficiency"),
  v("C", 15, "Cardiovascular disease", "hx_cardiovascular_disease","Cardiovascular disease"),
  v("C", 16, "Sepsis",                 "hx_sepsis",                "Sepsis"),
  v("C", 17, "Trauma",                 "hx_trauma",                "Trauma"),
  v("C", 18, "Stroke",                 "hx_stroke",                "Stroke"),
  v("C", 19, "HIV / AIDS",             "hx_hiv_aids",              c("HIV / AIDS", "HIV/AIDS")),
  v("C", 20, "Other diseases",         "hx_others",                "Others"),
  v("C", 20, "Past history summary (CRF pre-2024)", "hx_past_history_summary", "Past History Summary"),
  v("C", 20, "History of cancer",      "hx_history_of_cancer",     "History of cancer"),
  v("C", 20, "History of cancer details", "hx_history_of_cancer_details", "History of cancer details"),

  # ---------------------------------------------------------------------------
  # D. STATUS KLINIS DAN FUNGSIONAL
  # ---------------------------------------------------------------------------
  v("D", 21, "GCS Eye",      "gcs_eye",    "Glasgow Coma Scale: Eye"),
  v("D", 21, "GCS Verbal",   "gcs_verbal", "Glasgow Coma Scale: Verbal"),
  v("D", 21, "GCS Motoric",  "gcs_motor",  c("Glasgow Coma Scale: Motoric", "Glasgow Coma Scale: Motor")),
  v("D", 22, "KPS admission (baseline)", "kps_admission",
    "Karnofsky Performance Scale (KPS) (0-100)", type = "num"),
  v("D", 22, "KPS at discharge",         "kps_discharge",
    "Karnofsky Performance Status Scale (KPS) at discharge", type = "num"),
  v("D", 23, "Barthel admission (baseline)", "barthel_admission",
    "Barthel Index (BI) (0-100)", type = "num"),
  v("D", 23, "Barthel at discharge",         "barthel_discharge",
    "Barthel Index at discharge", type = "num"),
  v("D", 24, "ADL",  "adl",  "ADL",  type = "num"),
  v("D", 25, "IADL", "iadl", "IADL", type = "num"),

  # ---------------------------------------------------------------------------
  # E. FUNGSI KOGNITIF
  # ---------------------------------------------------------------------------
  v("E", 26, "MMSE score",            "mmse_score", "Mini Mental State Examination (MMSE)", type = "num"),
  v("E", 26, "MMSE date",             "mmse_date",  "Date of Examination (MMSE)",           type = "date"),
  v("E", 26, "MMSE interpretation",   "mmse_result","Result/Interpretation (MMSE)"),
  v("E", 27, "MoCA-Ina score",        "moca_ina_score", "Montreal Cognitive Assessment (MoCA-Ina)", type = "num"),
  v("E", 27, "MoCA-Ina date",         "moca_ina_date",  "Date of Examination (MoCA-Ina)",           type = "date"),
  v("E", 27, "MoCA-Ina interpretation","moca_ina_result",
    c("Result/Interpretation (Moca-Ina)", "Result/Interpretation (MoCA-Ina)")),

  # ---------------------------------------------------------------------------
  # F. PEMERIKSAAN PENUNJANG — 28. CT scan kepala
  # ---------------------------------------------------------------------------
  v("F", 28, "Head CT scan",                "ct_head_ct_scan",      "Head CT Scan"),
  v("F", 28, "Head CT-Scan (2nd field)",    "ct_head_ct_scan_2",    "Head CT-Scan"),
  v("F", 28, "CT done during hospitalization", "ct_done_during_hospitalization",
    c("Is the CT scan done on/during hospitalization ?",
      "Is the CT scan done on/during hospitalization?")),
  v("F", 28, "CT date",                     "ct_date",              "Date of Examination", type = "date"),
  v("F", 28, "CT contrast",                 "ct_contrast",          "CT Contrast"),
  v("F", 28, "CT location (coded)",         "ct_location",          "CT_Location"),
  v("F", 28, "CT impression (kesan)",       "ct_impression",        "Interpretation  (kesan ekspertise)"),
  v("F", 28, "CT conclusion (kesimpulan)",  "ct_conclusion",        "Interpretation  (kesimpulan ekspertise)"),
  v("F", 28, "CT summary (CRF pre-2024)",   "ct_summary",           "CT Scan Summary"),
  v("F", 28, "CT tumor size (mm)",          "ct_tumor_size_mm",     "Tumor Size (mm)"),
  v("F", 28, "CT crossing midline",         "ct_crossing_midline",  "Crossing Midline"),
  v("F", 28, "CT ring enhancement",         "ct_ring_enhancement",  "Ring Enhancement"),
  v("F", 28, "CT contrast enhancement",     "ct_contrast_enhancement", "Contrast Enhancement"),
  v("F", 28, "CT vasogenic edema",          "ct_vasogenic_edema",   "Vasogenic Edema"),

  # ---------------------------------------------------------------------------
  # F. PEMERIKSAAN PENUNJANG — 29. MRI
  # ---------------------------------------------------------------------------
  v("F", 29, "Head MRI",                    "mri_head",             "Head Magnetic Resonance Imaging (MRI)"),
  v("F", 29, "Head MRI (2nd field)",        "mri_head_2",           "Head Magnetic Resonance Imaging (MRI)_36"),
  v("F", 29, "MRI done during hospitalization", "mri_done_during_hospitalization",
    c("Is the MRI done on/during hospitalization ?",
      "Is the MRI done on/during hospitalization?")),
  v("F", 29, "Head MRI date",               "mri_date",             "Date of Examination_37", type = "date"),
  v("F", 29, "MRI contrast",                "mri_contrast",         "MRI Contrast"),
  v("F", 29, "MRI location (coded)",        "mri_location",         "MRI_Location"),
  v("F", 29, "Head MRI impression (kesan)", "mri_impression",       "Interpretation  (Kesan Ekspertise).1"),
  v("F", 29, "Head MRI conclusion (kesimpulan)", "mri_conclusion",  "Interpretation  (Kesimpulan Ekspertise).1"),
  # Script 3 stored the DB B MRI interpretation in "Other Interpretation";
  # in DB A that column belongs to another field, so take it for DB B only.
  v("F", 29, "MRI interpretation (CRF 2024-2025)", "mri_interpretation_crf_2024_2025",
    "Other Interpretation", only_source = "CRF 2024-2025"),
  v("F", 29, "MRI summary (CRF pre-2024)",  "mri_summary",          "MRI Summary"),
  v("F", 29, "MRI tumor size (mm)",         "mri_tumor_size_mm",    "Tumor Size (mm)_62"),
  v("F", 29, "MRI tumor diameter",          "mri_tumor_diameter",   "Tumor diameter"),
  v("F", 29, "MRI orthogonal diameter",     "mri_orthogonal_diameter", "Orthogonal diameter"),
  v("F", 29, "MRI crossing midline",        "mri_crossing_midline", "Crossing midline.1"),
  v("F", 29, "MRI ring enhancement",        "mri_ring_enhancement", "Ring Enhancement_63"),
  v("F", 29, "MRI contrast enhancement",    "mri_contrast_enhancement", "Contrast enhancement.1"),
  v("F", 29, "MRI vasogenic edema",         "mri_vasogenic_edema",  "Vasogenic Edema_66"),
  v("F", 29, "Spinal MRI",                  "spinal_mri",           "Spinal Magnetic Resonance Imaging (MRI)"),
  v("F", 29, "Spinal MRI (2nd field)",      "spinal_mri_2",         "Spinal Magnetic Resonance Imaging (MRI)_69"),
  v("F", 29, "Spinal MRI date",             "spinal_mri_date",      "Date of Examination_70", type = "date"),
  v("F", 29, "Spinal MRI impression",       "spinal_mri_impression","Interpretation  (Kesan Ekspertise)_79"),
  v("F", 29, "Spinal MRI conclusion",       "spinal_mri_conclusion","Interpretation  (Kesimpulan Ekspertise)_80"),
  v("F", 29, "Post-op MRI performed",       "postop_mri_performed", "Postoperative MRI performed"),
  v("F", 29, "Post-op MRI date",            "postop_mri_date",      "Date of postoperative MRI (±1 day)", type = "date"),
  v("F", 29, "Residual tumor on post-op MRI","postop_mri_residual_tumor", "Residual tumor on postoperative MRI"),

  # ---------------------------------------------------------------------------
  # G. DIAGNOSIS
  # ---------------------------------------------------------------------------
  v("G", 30, "Diagnosis (combined)",    "diagnosis",             "Diagnosis"),
  v("G", 30, "Clinical diagnosis",      "clinical_diagnosis",    "Clinical Diagnosis"),
  v("G", 30, "Topical diagnosis",       "topical_diagnosis",     "Topical Diagnosis"),
  v("G", 30, "Aetiological diagnosis",  "aetiology_diagnosis",   "Diagnosis of Aetiology"),
  v("G", 30, "Other diagnosis",         "other_diagnosis",       "Other diagnosis (list)"),
  v("G", 30, "Histologic type (WHO CNS)","histologic_type",
    "Histologic Type (WHO Classification of tumours of the CNS)"),
  v("G", 30, "WHO grade",               "who_grade",             "Histologic Grade (WHO Histologic Grade)"),
  v("G", 30, "Tumor coding (CRF 2024-2025)", "tumor_coding",     "Tumor Coding"),
  v("G", 30, "Date of diagnosis",       "date_of_diagnosis",     "Date of diagnosis", type = "date"),
  # from script 4 (only present in crf_merged_coded.xlsx)
  v("G", 30, "All diagnosis text (script 4)", "dx_text_all",     "dx_text_all"),
  v("G", 30, "Coded diagnoses (script 4)",   "dx_all",          "dx_all"),
  v("G", 30, "Coded site (script 4)",        "dx_site",         "dx_site"),
  v("G", 30, "Coded origin (script 4)",      "dx_origin",       "dx_origin"),
  v("G", 30, "Uncertain wording flag",       "dx_uncertain",    "dx_uncertain", type = "num"),
  v("G", 30, "Negation/history wording flag","dx_negation_or_history", "dx_negation_or_history", type = "num"),
  v("G", 30, "Brain metastasis flag (script 4)", "dx_brain_metastasis",  "dx_brain_metastasis",  type = "num"),
  v("G", 30, "Metastasis, site not stated",      "dx_metastasis",        "dx_metastasis",        type = "num"),
  v("G", 30, "Spinal metastasis flag",           "dx_spinal_metastasis", "dx_spinal_metastasis", type = "num"),
  v("G", 30, "MESCC flag",                       "dx_mescc",             "dx_mescc",             type = "num"),
  v("G", 30, "Leptomeningeal metastasis flag",   "dx_leptomeningeal_metastasis", "dx_leptomeningeal_metastasis", type = "num"),
  v("G", 30, "Secondary CNS tumour flag",        "dx_secondary_cns",     "dx_secondary_cns",     type = "num"),

  # ---------------------------------------------------------------------------
  # H. TERAPI
  # ---------------------------------------------------------------------------
  v("H", 31, "Surgery",                   "surgery",              "Surgery"),
  v("H", 31, "Date of surgery",           "surgery_date",         "Date of surgery", type = "date"),
  v("H", 31, "Operation type/name",       "operation_type",       "Operation type/name"),
  v("H", 31, "Extent of resection",       "extent_of_resection",  "Extent of Resection"),
  v("H", 31, "Extent of resection (%)",   "extent_of_resection_pct", "Specify Extent of Resection (xx%)"),
  v("H", 31, "Procedure: resection",      "procedure_resection",  "Procedure (choice=Resection)"),
  v("H", 31, "Procedure: open biopsy",    "procedure_open_biopsy","Procedure (choice=Open biopsy)"),
  v("H", 31, "Procedure: stereotactic biopsy", "procedure_stereotactic_biopsy",
    "Procedure (choice=Stereotactic biopsy)"),
  v("H", 31, "Surgery summary (older CRFs)", "surgery_summary",   "Surgery Summary"),

  v("H", 32, "Radiation therapy",         "radiotherapy",         "Radiation therapy"),
  v("H", 32, "Date of radiation therapy", "radiotherapy_date",    "Date of radiation therapy", type = "date"),
  v("H", 32, "Date of 1st radiation",     "radiotherapy_first_date", "Date of 1st Radiation", type = "date"),
  v("H", 32, "Radiation type",            "radiotherapy_type",    "Radiation type"),
  v("H", 32, "Radiation dose",            "radiotherapy_dose",    "Dose specification"),
  v("H", 32, "Radiation treatment status","radiotherapy_status",  "Treatment Status"),
  v("H", 32, "Pre-section radiotherapy",  "radiotherapy_presection",
    "Pre-section Treatment (please select all that apply) (choice=Radiotherapy)"),
  v("H", 32, "Radiation summary (older CRFs)", "radiotherapy_summary", "Radiation Therapy Summary"),

  v("H", 33, "Chemotherapy",              "chemotherapy",         "Chemotherapy"),
  v("H", 33, "Date of chemotherapy",      "chemotherapy_date",    "Date of chemotherapy", type = "date"),
  v("H", 33, "Date of 1st chemotherapy",  "chemotherapy_first_date", "Date of 1st Chemotherapy", type = "date"),
  v("H", 33, "Chemotherapy agent",        "chemotherapy_agent",   "Chemotherapy agent"),
  v("H", 33, "Chemotherapy dose",         "chemotherapy_dose",    "Dose specification_88"),
  v("H", 33, "Route of administration",   "chemotherapy_route",   "Route of administration"),
  v("H", 33, "Duration and schedule",     "chemotherapy_schedule","Duration and schedule"),
  v("H", 33, "Chemotherapy status",       "chemotherapy_status",  "Treatment Status_89"),
  v("H", 33, "Pre-section chemotherapy",  "chemotherapy_presection",
    "Pre-section Treatment (please select all that apply) (choice=Chemotherapy)"),
  v("H", 33, "Chemotherapy summary (older CRFs)", "chemotherapy_summary", "Chemotherapy Summary"),
  v("H", 33, "Treatment plan (CRF pre-2024)",     "treatment_plan",       "Treatment Plan")
)

stopifnot(!any(duplicated(vapply(spec, `[[`, "", "out"))))

# =============================================================================
# 3. EXTRACT
# =============================================================================

res  <- extract_spec(crf, spec, source_col = "Source_DB")
out  <- res$data
book <- res$codebook

# =============================================================================
# 4. DERIVED VARIABLES
# =============================================================================

flag1 <- function(x) suppressWarnings(as.numeric(as.character(x))) %in% 1

out <- out %>%
  mutate(
    # Episode date: use the one from script 3 if present, else rebuild it
    episode_admission_date = coalesce(
      if (inherits(episode_admission_date, "Date")) episode_admission_date
      else as.Date(rep(NA, n())),
      if (inherits(date_of_admission, "Date")) date_of_admission
      else as.Date(rep(NA, n())),
      if (inherits(date_of_initial_admission, "Date")) date_of_initial_admission
      else as.Date(rep(NA, n()))
    ),

    gcs_total = gcs_total(gcs_eye, gcs_verbal, gcs_motor),

    age_at_admission = if (inherits(birth_date, "Date"))
      age_at(birth_date, episode_admission_date) else NA_real_,

    brain_metastasis = classify_brain_met(dx_brain_metastasis, dx_metastasis,
                                          dx_spinal_metastasis, dx_mescc,
                                          tumor_coding),

    # Leptomeningeal metastasis is CNS metastatic disease but not a
    # parenchymal brain metastasis: list it for manual review, don't keep it.
    brain_metastasis = if_else(
      brain_metastasis == "no" & flag1(dx_leptomeningeal_metastasis) &
        !flag1(dx_spinal_metastasis) & !flag1(dx_mescc),
      "possible", brain_metastasis
    ),

    # Why each admission got its brain_metastasis label
    brain_metastasis_basis = case_when(
      flag1(dx_brain_metastasis)                          ~ "coded brain metastasis",
      str_extract(as.character(tumor_coding), "[1-6]") %in% "5" ~ "Tumor Coding 5 (Brain Metas)",
      brain_metastasis == "possible" & flag1(dx_leptomeningeal_metastasis) ~ "leptomeningeal metastasis",
      brain_metastasis == "possible"                      ~ "'metastasis' without site",
      flag1(dx_mescc)                                     ~ "MESCC (spinal)",
      flag1(dx_spinal_metastasis) |
        str_extract(as.character(tumor_coding), "[1-6]") %in% "6" ~ "spinal metastasis",
      is_missing(dx_text_all)                             ~ "no diagnosis text",
      TRUE                                                ~ "other diagnosis"
    ),

    age_check = case_when(
      is.na(age_at_admission) | !is.numeric(age_year) | is.na(age_year) ~ NA_character_,
      abs(as.numeric(age_year) - age_at_admission) > 1 ~ "CHECK: Age Year differs from birth date",
      TRUE ~ "ok"
    )
  ) %>%
  relocate(gcs_total, .after = gcs_motor) %>%
  relocate(age_at_admission, age_check, .after = birth_date) %>%
  relocate(brain_metastasis, brain_metastasis_basis, .after = dx_origin)

derived <- tibble(
  section = c("D", "A", "A", "G", "G"),
  item_no = c(21, 4, 4, 30, 30),
  item    = c("GCS total (derived)", "Age at admission (derived)",
              "Age consistency check (derived)", "Brain metastasis (derived)",
              "Reason for brain metastasis label (derived)"),
  output_column = c("gcs_total", "age_at_admission", "age_check",
                    "brain_metastasis", "brain_metastasis_basis"),
  type    = c("num", "num", "text", "text", "text"),
  status  = "DERIVED",
  matched_columns = c("gcs_eye + gcs_verbal + gcs_motor",
                      "birth_date, episode_admission_date",
                      "age_year vs age_at_admission",
                      "dx_brain_metastasis, dx_metastasis, dx_spinal_metastasis, dx_mescc, dx_leptomeningeal_metastasis, tumor_coding",
                      "same flags + dx_text_all"),
  match_rule = c("sum only when E 1-4, V 1-5, M 1-6 (X/NT -> blank)",
                 "completed years; <0 or >120 -> blank",
                 "flag when difference > 1 year",
                 paste("definite = dx_brain_metastasis 1 or Tumor Coding 5;",
                       "possible = 'metastasis' without site or leptomeningeal metastasis,",
                       "not spinal/MESCC/code 6; no = rest"),
                 "which rule decided brain_metastasis")
)

# =============================================================================
# 4B. ROW FILTERS — admission year + diagnosis
# =============================================================================

if (identical(dx_filter, "brain_metastasis") &&
    book$status[book$output_column == "dx_brain_metastasis"] == "NOT FOUND") {
  stop("dx_filter = 'brain_metastasis' needs the dx_* columns from script 4.\n",
       "Use output/crf_merged_coded.xlsx as input.")
}

n_before <- nrow(out)
flt      <- filter_rows(out, year_from, year_to, dx_filter = dx_filter)
out      <- flt$kept
excluded <- flt$excluded %>%
  select(any_of(c("exclusion_reason", "source_db", "record_id", "mrn", "patient_name",
                  "harmonized_instance", "episode_admission_date",
                  "date_of_admission", "date_of_initial_admission",
                  "brain_metastasis", "brain_metastasis_basis", "dx_text_all",
                  "dx_all", "dx_site", "dx_uncertain", "dx_negation_or_history",
                  "clinical_diagnosis", "diagnosis", "tumor_coding")))

filter_txt <- paste0(
  "Admission year: ",
  if (is.null(year_from) && is.null(year_to)) "all" else
    paste0(if (is.null(year_from)) "..." else year_from, "-",
           if (is.null(year_to)) "..." else year_to),
  " | Diagnosis: ", dx_filter
)
cat("\nFilters ->", filter_txt, "\n")
cat("Kept", nrow(out), "of", n_before, "admissions; excluded", nrow(excluded), "\n")
if (nrow(excluded)) print(sort(table(excluded$exclusion_reason), decreasing = TRUE))

# Completeness numbers in the Codebook refer to the rows that were kept
book$n_nonmissing   <- vapply(book$output_column,
                              function(cl) as.integer(sum(!is_missing(out[[cl]]))),
                              integer(1), USE.NAMES = FALSE)
book$pct_nonmissing <- if (nrow(out)) round(100 * book$n_nonmissing / nrow(out), 1) else NA_real_
derived <- derived %>%
  mutate(n_nonmissing = vapply(output_column,
                               function(cl) as.integer(sum(!is_missing(out[[cl]]))),
                               integer(1), USE.NAMES = FALSE),
         pct_nonmissing = if (nrow(out)) round(100 * n_nonmissing / nrow(out), 1) else NA_real_)

book <- bind_rows(book, derived) %>%
  mutate(.ord = match(output_column, names(out))) %>%
  arrange(.ord) %>%
  select(-.ord)

# =============================================================================
# 5. QC SUMMARY
# =============================================================================

n_patients <- n_distinct(out$mrn[!is_missing(out$mrn)])

cat("\nRows (admissions):", nrow(out),
    "| patients with MRN:", n_patients, "\n")
if ("source_db" %in% names(out)) print(table(out$source_db, useNA = "ifany"))

not_found <- book %>% filter(status == "NOT FOUND")
empty     <- book %>% filter(status == "EMPTY")
as_text   <- book %>% filter(status == "OK (kept as text)")

cat("\nNOT FOUND (", nrow(not_found), "): ",
    paste(not_found$output_column, collapse = ", "),
    "\n  -> see Codebook sheet, column 'suggestion', and fix the names in SECTION 2\n",
    sep = "")
cat("Found but EMPTY (", nrow(empty), "): ",
    paste(empty$output_column, collapse = ", "), "\n", sep = "")
cat("Kept as text (non-numeric/non-date values present): ",
    paste(as_text$output_column, collapse = ", "), "\n", sep = "")

completeness <- pct_available_by_source(
  bind_cols(out, .src = out$source_db), ".src", names(out)
) %>%
  left_join(book %>% select(output_column, section, item_no, item),
            by = c("variable" = "output_column")) %>%
  relocate(section, item_no, item, .before = variable)

# =============================================================================
# 6. EXPORT
# =============================================================================

dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
options(openxlsx.dateFormat = "yyyy-mm-dd")

wb <- createWorkbook()

section_fill <- c(
  ID = "#D9D9D9", A = "#DDEBF7", B = "#E2EFDA", C = "#FFF2CC", D = "#FCE4D6",
  E = "#EDE1F5", F = "#DDF2F0", G = "#F8DCE4", H = "#E7E6E6"
)
section_title <- c(
  ID = "Identifiers", A = "A. Data Demografi", B = "B. Gejala Klinis",
  C = "C. Riwayat Penyakit Dahulu", D = "D. Status Klinis dan Fungsional",
  E = "E. Fungsi Kognitif", F = "F. Pemeriksaan Penunjang",
  G = "G. Diagnosis", H = "H. Terapi"
)
header_base <- createStyle(textDecoration = "bold", border = "Bottom",
                           wrapText = TRUE, valign = "top")

# ---- README -----------------------------------------------------------------
readme <- c(
  "DATA REQUEST — 33 CRF VARIABLES — BRAIN METASTASIS, ADMITTED 2022-2025",
  "",
  paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M")),
  paste("Input file:", in_file),
  paste("Filters:", filter_txt),
  paste("Admissions excluded by the filters:", nrow(excluded), "(listed with the reason in the 'Excluded' sheet)"),
  paste("Rows (one per admission/episode):", nrow(out)),
  paste("Patients with a medical record number:", n_patients),
  paste("CRF generations:", if ("source_db" %in% names(out))
    paste(names(table(out$source_db)), table(out$source_db), sep = " = ", collapse = "; ")
    else "n/a"),
  "",
  "HOW TO READ",
  "Data: one row per hospital admission. Use mrn + harmonized_instance to tell admissions of the same patient apart.",
  "Header colours group the columns by request section A–H.",
  "Codebook: for every column, the CRF field(s) it came from, how the name was matched, % filled, and QC notes.",
  "  status OK                 = found and filled",
  "  status OK (kept as text)  = some values are not plain numbers/dates (e.g. '24/30'); values kept exactly as recorded",
  "  status EMPTY              = field exists but has no data in this file",
  "  status NOT FOUND          = field name not in this file (see 'suggestion')",
  "  n_source_conflicts        = rows where two source fields for the same variable disagree",
  "Completeness: % of rows filled for every variable, overall and per CRF generation (kept rows only).",
  "Excluded: admissions removed by the year / diagnosis filters, with the reason.",
  "brain_metastasis: definite = coded brain metastasis (script 4) or Tumor Coding 5; possible = 'metastasis' with no site stated, or leptomeningeal metastasis (check by hand in the Excluded sheet); no = other diagnoses incl. MESCC / spinal metastasis.",
  "brain_metastasis_basis gives the rule behind each label; dx_text_all shows the full diagnosis text it was read from.",
  "The year filter uses episode_admission_date = Date of Admission, or Date of Initial Admission for the older CRFs.",
  "",
  "IMPORTANT",
  "Values are as recorded in the CRF. Blank means not recorded — it does not mean 'No'.",
  "The older CRFs (pre-2024, 2024-2025) do not have every field. Free-text '...Summary' columns carry their information.",
  "KPS and Barthel: *_admission = baseline at admission; *_discharge = at discharge.",
  "GCS: gcs_total is only calculated when E, V and M are all valid numbers (no 'X' / not testable).",
  "age_at_admission is calculated from birth_date; age_check flags rows where it disagrees with Age Year by more than 1 year.",
  "Identifiable data (name, MRN, birth date): store and share according to the ethics approval."
)
addWorksheet(wb, "README")
writeData(wb, "README", data.frame(README = readme))
setColWidths(wb, "README", cols = 1, widths = 120)
addStyle(wb, "README", createStyle(textDecoration = "bold", fontSize = 13),
         rows = 2, cols = 1)

# ---- Data -------------------------------------------------------------------
addWorksheet(wb, "Data")
writeData(wb, "Data", out, headerStyle = header_base)

col_section <- book$section[match(names(out), book$output_column)]
for (s in names(section_fill)) {
  cols <- which(col_section == s)
  if (length(cols)) {
    addStyle(wb, "Data",
             createStyle(fgFill = section_fill[[s]], textDecoration = "bold",
                         border = "Bottom", wrapText = TRUE, valign = "top"),
             rows = 1, cols = cols, gridExpand = TRUE)
  }
}
freezePane(wb, "Data", firstActiveRow = 2,
           firstActiveCol = which(names(out) == "patient_name") + 1)
addFilter(wb, "Data", rows = 1, cols = seq_along(out))
wide <- str_detect(names(out), "summary|impression|conclusion|interpretation|diagnosis|dx_all|history|plan")
setColWidths(wb, "Data", cols = seq_along(out), widths = ifelse(wide, 40, 16))
setRowHeights(wb, "Data", rows = 1, heights = 45)

# ---- Codebook ---------------------------------------------------------------
book_out <- book %>%
  mutate(section_name = unname(section_title[section])) %>%
  relocate(section_name, .after = section)

addWorksheet(wb, "Codebook")
writeData(wb, "Codebook", book_out, headerStyle = header_base)
freezePane(wb, "Codebook", firstActiveRow = 2, firstActiveCol = 6)
addFilter(wb, "Codebook", rows = 1, cols = seq_along(book_out))
setColWidths(wb, "Codebook", cols = seq_along(book_out),
             widths = c(8, 26, 8, 34, 32, 7, 18, 45, 20, 45, 16, 12, 12, 12, 45, 45))
status_col <- which(names(book_out) == "status")
status_fill <- c("NOT FOUND" = "#F4B6B6", "EMPTY" = "#FCE4B6",
                 "OK (kept as text)" = "#FFF2A8", "DERIVED" = "#D9E8F5")
for (st in names(status_fill)) {
  rows <- which(book_out$status == st) + 1
  if (length(rows)) addStyle(wb, "Codebook", createStyle(fgFill = status_fill[[st]]),
                             rows = rows, cols = status_col)
}

# ---- Completeness -----------------------------------------------------------
addWorksheet(wb, "Completeness")
writeData(wb, "Completeness", completeness, headerStyle = header_base)
freezePane(wb, "Completeness", firstActiveRow = 2, firstActiveCol = 5)
setColWidths(wb, "Completeness", cols = seq_along(completeness),
             widths = c(8, 8, 34, 34, rep(14, ncol(completeness) - 4)))
pct_cols <- which(!names(completeness) %in% c("section", "item_no", "item", "variable"))
conditionalFormatting(wb, "Completeness", cols = pct_cols,
                      rows = seq_len(nrow(completeness)) + 1,
                      type = "colourScale", style = c("#F8696B", "#FFEB84", "#63BE7B"),
                      rule = c(0, 50, 100))

# ---- Excluded ---------------------------------------------------------------
addWorksheet(wb, "Excluded")
writeData(wb, "Excluded", excluded, headerStyle = header_base)
freezePane(wb, "Excluded", firstActiveRow = 2)
if (ncol(excluded)) addFilter(wb, "Excluded", rows = 1, cols = seq_along(excluded))
setColWidths(wb, "Excluded", cols = seq_along(excluded),
             widths = ifelse(names(excluded) %in% c("exclusion_reason", "dx_text_all", "dx_all",
                                                    "clinical_diagnosis", "diagnosis"), 40, 16))

saveWorkbook(wb, out_file, overwrite = TRUE)
cat("\nSaved:", out_file, "\n")
