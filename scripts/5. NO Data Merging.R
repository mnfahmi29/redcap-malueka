# ============================================================
# NO DATA LOG
# Prospective + Retrospective only
# ============================================================

library(tidyverse)
library(readxl)
library(openxlsx)
library(janitor)


# ============================================================
# 1. READ BOTH SHEETS
# ============================================================

pro <- read_excel(
  "input/NO Data Log.xlsx",
  sheet = "Prospective"
)

# Check
dim(pro)

names(pro)

# ============================================================
# 2. CLEAN COLUMN NAMES
# ============================================================

pro <- pro %>%
  clean_names()

names(pro)


# ============================================================
# READ RETROSPECTIVE — AUTO-DETECT HEADER
# ============================================================

retro_raw <- read_excel(
  "input/NO Data Log.xlsx",
  sheet = "Retrospective",
  col_names = FALSE
)

mr_header_row <- which(
  apply(
    retro_raw,
    1,
    function(x) any(
      str_detect(
        as.character(x),
        regex("^MR Number$", ignore_case = TRUE)
      ),
      na.rm = TRUE
    )
  )
)

if (length(mr_header_row) == 0) {
  stop("Could not find the Retrospective header row containing 'MR Number'.")
}

cat(
  "Retrospective header detected at Excel row:",
  mr_header_row[1],
  "\n"
)

retro <- read_excel(
  "input/NO Data Log.xlsx",
  sheet = "Retrospective",
  skip = mr_header_row[1] - 1
) %>%
  clean_names()

dim(retro)
names(retro)


# ============================================================
# 3. ADD SOURCE
# ============================================================

pro <- pro %>%
  mutate(
    data_source = "Prospective",
    .before = 1
  )

retro <- retro %>%
  mutate(
    data_source = "Retrospective",
    .before = 1
  )


# ============================================================
# 4. STANDARDIZE MR NUMBER
# ============================================================

clean_mr <- function(x) {
  x <- x %>%
    as.character() %>%
    str_trim() %>%
    str_replace("\\.0$", "") %>%
    str_replace_all("[^0-9]", "") %>%
    na_if("")
  
  if_else(
    is.na(x),
    NA_character_,
    str_pad(x, width = 8, side = "left", pad = "0")
  )
}

pro <- pro %>%
  mutate(
    mr_number_clean = clean_mr(mr_number)
  )

retro <- retro %>%
  mutate(
    mr_number_clean = clean_mr(mr_number)
  )


# ============================================================
# 5. HARMONIZE PROSPECTIVE
# ============================================================

pro_harmonized <- pro %>%
  transmute(
    
    # --------------------------------------------------------
    # SOURCE / IDENTIFICATION
    # --------------------------------------------------------
    data_source,
    mr_number = mr_number_clean,
    sample_code,
    age,
    sex,
    
    # --------------------------------------------------------
    # HISTOPATHOLOGY
    # --------------------------------------------------------
    histologic_type,
    who_grade,
    histopathology_expertise,
    integrated_diagnosis,
    histology_1,
    morphology,
    histology_2,
    cns_who_grade,
    
    # --------------------------------------------------------
    # MOLECULAR
    # --------------------------------------------------------
    ki67 = ihc_ki_67,
    gfap_ihc = ihc_gfap,
    
    idh1_ihc = ihc_idh1,
    idh1_rflp,
    idh1_sequencing,
    idh2_sequencing,
    idh_status,
    
    mgmt_ihc = ihc_mgmt,
    mgmt_qpcr = q_pcr_mgmt,
    mgmt_msp = msp_mgmt,
    
    atrx_ihc = ihc_atrx,
    p53_ihc = ihc_p53,
    
    # --------------------------------------------------------
    # ADMISSION / KPS
    # --------------------------------------------------------
    date_initial_admission = date_of_initial_admission,
    kps_admission = kps_at_admission,
    
    # --------------------------------------------------------
    # COMPLETE BLOOD COUNT
    # --------------------------------------------------------
    haemoglobin = haemoglobin_g_d_l,
    haematocrit = haematocrit_percent,
    platelets = platelets_10_3_m_l,
    rbc = rbc_count_10_6_m_l,
    wbc = wbc_count_10_3_m_l,
    
    neutrophil_percent = percent_neu,
    lymphocyte_percent = percent_lim,
    monocyte_percent = percent_mono,
    eosinophil_percent = percent_eos,
    basophil_percent = percent_bas,
    
    neutrophil_absolute = neu_10_3_m_l,
    lymphocyte_absolute = lim_10_3_m_l,
    monocyte_absolute = mono_10_3_m_l,
    eosinophil_absolute = eos_10_3_m_l,
    basophil_absolute = bas_10_3_m_l,
    
    nlr,
    
    # --------------------------------------------------------
    # BIOCHEMISTRY
    # --------------------------------------------------------
    bun = bun_mg_d_l,
    creatinine = creatinine_mg_d_l,
    random_blood_glucose = random_blood_glucose_mg_d_l,
    
    sodium = natrium_mmol_l,
    potassium = kalium_mmol_l,
    chloride = chloride_mmol_l,
    
    d_dimer = d_dimer_mcg_l,
    
    # --------------------------------------------------------
    # IMAGING
    # --------------------------------------------------------
    tumor_location,
    
    tumor_side =
      tumor_side_1_left_2_right_3_bilateral_4_midline,
    
    lobe_involvement =
      lobe_involvement_1_single_lobe_2_multiple_lobes,
    
    frontal_lobe_involvement,
    temporal_lobe_involvement,
    parietal_lobe_involvement,
    insular_lobe_involvement,
    occipital_lobe_involvement,
    cerebellar_involvement,
    
    corpus_callosum_involvement =
      corpus_callosum_involvement_yes_no,
    
    ganglia_basal_involvement =
      ganglia_basal_involvement_yes_no,
    
    thalamus_involvement =
      thalamus_involvement_yes_no,
    
    hypothalamus_involvement =
      hypothalamus_involvement_yes_no,
    
    brainstem_involvement =
      pons_brain_stem_involvement_yes_no,
    
    ventricle_involvement =
      ventricle_involvement_yes_no,
    
    lesion,
    midline_shifting,
    distance_midline_shift_cm =
      distance_of_midline_shifting_cm,
    
    herniation,
    distance_herniation_cm =
      distance_of_herniation_cm,
    
    other_herniation,
    
    # --------------------------------------------------------
    # TUMOR SIZE
    # --------------------------------------------------------
    tumor_size_preop = tumor_size_cm_pre_op,
    tumor_size_1d_preop = tumor_size_1d_cm_pre_op,
    tumor_size_2d_preop = tumor_size_2d_cm2_pre_op,
    tumor_volume_3d_preop = tumor_volume_3d_cm3_pre_op,
    
    tumor_size_postop = tumor_size_cm_post_op,
    tumor_size_1d_postop = tumor_size_1d_cm_post_op,
    tumor_size_2d_postop = tumor_size_2d_cm2_post_op,
    tumor_volume_3d_postop = tumor_volume_3d_cm3_post_op,
    
    # --------------------------------------------------------
    # TREATMENT
    # --------------------------------------------------------
    chemotherapy,
    chemotherapy_dosage,
    radiotherapy,
    radiotherapy_dosage,
    
    # --------------------------------------------------------
    # DISCHARGE
    # --------------------------------------------------------
    date_discharge = date_of_discharge,
    condition_discharge = condition_at_discharge,
    kps_discharge = kps_at_discharge,
    
    # --------------------------------------------------------
    # LAST FOLLOW-UP / DEATH
    # --------------------------------------------------------
    date_last_followup_death =
      date_of_last_follow_up_death,
    
    condition_last_followup =
      condition_at_last_fol_up,
    
    kps_last_followup =
      kps_at_last_fol_up,
    
    followup_definition = "Last follow-up / death"
  )


# ============================================================
# HARMONIZE RETROSPECTIVE
# ============================================================

retro_harmonized <- retro %>%
  transmute(
    
    # --------------------------------------------------------
    # SOURCE / IDENTIFICATION
    # --------------------------------------------------------
    data_source,
    mr_number = mr_number_clean,
    sample_code,
    age,
    sex,
    
    # --------------------------------------------------------
    # HISTOPATHOLOGY
    # --------------------------------------------------------
    histologic_type,
    who_grade,
    
    # Not available in Retrospective
    histopathology_expertise = NA_character_,
    integrated_diagnosis = NA_character_,
    histology_1 = NA_character_,
    morphology = NA_character_,
    histology_2 = NA_character_,
    cns_who_grade = NA_character_,
    
    # --------------------------------------------------------
    # MOLECULAR
    # --------------------------------------------------------
    ki67 = ki_67,
    
    # Not available in Retrospective
    gfap_ihc = NA_character_,
    
    idh1_ihc,
    
    # Not available
    idh1_rflp = NA_character_,
    
    idh1_sequencing,
    idh2_sequencing,
    
    # No integrated IDH-status field
    idh_status = NA_character_,
    
    mgmt_ihc,
    
    # Not available
    mgmt_qpcr = NA_character_,
    mgmt_msp = NA_character_,
    atrx_ihc = NA_character_,
    p53_ihc = NA_character_,
    
    # --------------------------------------------------------
    # ADMISSION / KPS
    # --------------------------------------------------------
    date_initial_admission =
      date_of_initial_admission,
    
    kps_admission =
      kps_at_admission,
    
    # --------------------------------------------------------
    # COMPLETE BLOOD COUNT
    # --------------------------------------------------------
    haemoglobin =
      haemoglobin_g_d_l,
    
    haematocrit =
      haematocrit_percent,
    
    platelets =
      platelets_10_3_u_l,
    
    rbc =
      rbc_count_10_6_u_l,
    
    wbc =
      wbc_count_10_3_u_l,
    
    neutrophil_percent =
      percent_neu,
    
    lymphocyte_percent =
      percent_lim,
    
    monocyte_percent =
      percent_mono,
    
    eosinophil_percent =
      percent_eos,
    
    basophil_percent =
      percent_bas,
    
    # Absolute differential counts not available
    neutrophil_absolute = NA_character_,
    lymphocyte_absolute = NA_character_,
    monocyte_absolute = NA_character_,
    eosinophil_absolute = NA_character_,
    basophil_absolute = NA_character_,
    
    nlr,
    
    # --------------------------------------------------------
    # BIOCHEMISTRY
    # --------------------------------------------------------
    bun =
      bun_mg_d_l,
    
    creatinine =
      creatinine_mg_d_l,
    
    random_blood_glucose =
      random_blood_glucose_mg_d_l,
    
    sodium =
      natrium_mmol_l,
    
    potassium =
      kalium_mmol_l,
    
    chloride =
      chloride_mmol_l,
    
    d_dimer,
    
    # --------------------------------------------------------
    # IMAGING — LOCATION
    # --------------------------------------------------------
    tumor_location,
    
    # Detailed location variables are not available
    tumor_side = NA_character_,
    lobe_involvement = NA_character_,
    
    frontal_lobe_involvement = NA_character_,
    temporal_lobe_involvement = NA_character_,
    parietal_lobe_involvement = NA_character_,
    insular_lobe_involvement = NA_character_,
    occipital_lobe_involvement = NA_character_,
    cerebellar_involvement = NA_character_,
    
    corpus_callosum_involvement = NA_character_,
    ganglia_basal_involvement = NA_character_,
    thalamus_involvement = NA_character_,
    hypothalamus_involvement = NA_character_,
    brainstem_involvement = NA_character_,
    ventricle_involvement = NA_character_,
    
    lesion = NA_character_,
    
    midline_shifting = NA_character_,
    distance_midline_shift_cm = NA_character_,
    
    herniation = NA_character_,
    distance_herniation_cm = NA_character_,
    other_herniation = NA_character_,
    
    # --------------------------------------------------------
    # IMAGING — TUMOR SIZE
    # --------------------------------------------------------
    
    # Original field = p x l x t, so preserve separately
    tumor_size_preop =
      ukuran_tumor_pre_op_pxlxt_cm,
    
    # No dedicated 1D field
    tumor_size_1d_preop = NA_character_,
    
    tumor_size_2d_preop =
      ukuran_tumor_2d_cm2_pre_op,
    
    tumor_volume_3d_preop =
      volume_tumor_3d_pre_op,
    
    tumor_size_postop =
      ukuran_tumor_post_op,
    
    # No dedicated 1D postoperative field
    tumor_size_1d_postop = NA_character_,
    
    tumor_size_2d_postop =
      ukuran_tumor_2d_cm2_post_op,
    
    tumor_volume_3d_postop =
      volume_tumor_3d_post_op,
    
    # --------------------------------------------------------
    # TREATMENT
    # --------------------------------------------------------
    # Not available in supplied Retrospective fields
    chemotherapy = NA_character_,
    chemotherapy_dosage = NA_character_,
    
    radiotherapy = NA_character_,
    radiotherapy_dosage = NA_character_,
    
    # --------------------------------------------------------
    # DISCHARGE
    # --------------------------------------------------------
    date_discharge =
      date_of_discharge,
    
    condition_discharge =
      condition_at_discharge,
    
    kps_discharge =
      kps_at_discharge,
    
    # --------------------------------------------------------
    # FOLLOW-UP / OUTCOME
    # --------------------------------------------------------
    # Retrospective only provides the available follow-up,
    # not explicitly "last follow-up/death"
    date_last_followup_death =
      date_of_follow_up,
    
    condition_last_followup =
      condition_at_follow_up,
    
    kps_last_followup =
      kps_at_july_follow_up,
    
    followup_definition = "Single follow-up (July KPS); not necessarily last / death"
  )

# ============================================================
# 7. STANDARDIZE TYPES + MERGE PROSPECTIVE & RETROSPECTIVE
# ============================================================

# ------------------------------------------------------------
# 7A. Check type differences before conversion
# ------------------------------------------------------------

type_check <- tibble(
  variable = names(pro_harmonized),
  
  prospective_type = sapply(
    pro_harmonized,
    function(x) class(x)[1]
  ),
  
  retrospective_type = sapply(
    retro_harmonized,
    function(x) class(x)[1]
  )
) %>%
  filter(
    prospective_type != retrospective_type
  )

type_check


# ------------------------------------------------------------
# 7B. Convert harmonized extraction to character
# ------------------------------------------------------------
# This is intentional:
# source Excel files contain mixed numeric/text/categorical
# values. Character format prevents loss during row binding.

pro_harmonized <- pro_harmonized %>%
  mutate(
    across(
      everything(),
      as.character
    )
  )

retro_harmonized <- retro_harmonized %>%
  mutate(
    across(
      everything(),
      as.character
    )
  )


# ------------------------------------------------------------
# 7C. Confirm schemas are identical
# ------------------------------------------------------------

setdiff(
  names(pro_harmonized),
  names(retro_harmonized)
)

setdiff(
  names(retro_harmonized),
  names(pro_harmonized)
)


# ------------------------------------------------------------
# 7D. Merge
# ------------------------------------------------------------

no_data_merged <- bind_rows(
  pro_harmonized,
  retro_harmonized
)


# ------------------------------------------------------------
# 7E. Check result
# ------------------------------------------------------------

dim(no_data_merged)

table(
  no_data_merged$data_source,
  useNA = "ifany"
)

glimpse(no_data_merged)


# ============================================================
# 8. CHECK DUPLICATE MR
# ============================================================

duplicate_mr <- no_data_merged %>%
  filter(
    !is.na(mr_number),
    mr_number != ""
  ) %>%
  count(
    mr_number,
    sort = TRUE
  ) %>%
  filter(n > 1)


# Full records of duplicated MR
duplicate_detail <- no_data_merged %>%
  semi_join(
    duplicate_mr,
    by = "mr_number"
  ) %>%
  arrange(
    mr_number,
    data_source
  )


# Determine whether duplication is within or across sources
duplicate_source_summary <- no_data_merged %>%
  filter(
    !is.na(mr_number),
    mr_number != ""
  ) %>%
  group_by(mr_number) %>%
  summarise(
    n_records = n(),
    n_sources = n_distinct(data_source),
    
    sources = paste(
      sort(unique(data_source)),
      collapse = " + "
    ),
    
    .groups = "drop"
  ) %>%
  filter(n_records > 1) %>%
  mutate(
    duplicate_type = case_when(
      n_sources > 1 ~ "Across Prospective + Retrospective",
      n_sources == 1 ~ "Within same source"
    )
  ) %>%
  arrange(
    desc(n_sources),
    desc(n_records),
    mr_number
  )


# Check
duplicate_mr
duplicate_source_summary

View(duplicate_detail)


# ============================================================
# 9. MISSINGNESS
# ============================================================

missingness <- no_data_merged %>%
  summarise(
    across(
      everything(),
      ~ sum(
        is.na(.) |
          trimws(as.character(.)) == ""
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  mutate(
    n_total = nrow(no_data_merged),
    
    n_available =
      n_total - n_missing,
    
    pct_missing = round(
      100 * n_missing / n_total,
      1
    ),
    
    pct_available = round(
      100 * n_available / n_total,
      1
    )
  ) %>%
  arrange(desc(pct_missing))


# ============================================================
# 10. QUICK QC
# ============================================================

cat("Total records:", nrow(no_data_merged), "\n")
cat("Total variables:", ncol(no_data_merged), "\n")
cat("Unique non-missing MR:",
    n_distinct(
      no_data_merged$mr_number[
        !is.na(no_data_merged$mr_number) &
          no_data_merged$mr_number != ""
      ]
    ),
    "\n"
)

cat("Duplicated MR:", nrow(duplicate_mr), "\n")

table(
  duplicate_source_summary$duplicate_type,
  useNA = "ifany"
)

head(missingness, 20)

# ============================================================
# 11. CLASSIFY DUPLICATES
# ============================================================

duplicate_classification <- duplicate_detail %>%
  group_by(
    data_source,
    mr_number
  ) %>%
  summarise(
    
    n_records = n(),
    
    n_sample_codes =
      n_distinct(sample_code, na.rm = TRUE),
    
    sample_codes =
      paste(
        unique(
          na.omit(sample_code)
        ),
        collapse = " | "
      ),
    
    n_histologic_types =
      n_distinct(
        histologic_type,
        na.rm = TRUE
      ),
    
    histologic_types =
      paste(
        unique(
          na.omit(histologic_type)
        ),
        collapse = " | "
      ),
    
    n_admission_dates =
      n_distinct(
        date_initial_admission,
        na.rm = TRUE
      ),
    
    admission_dates =
      paste(
        unique(
          na.omit(date_initial_admission)
        ),
        collapse = " | "
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    
    likely_repeated_record =
      n_sample_codes <= 1 &
      n_histologic_types <= 1 &
      n_admission_dates <= 1,
    
    duplicate_interpretation =
      case_when(
        
        n_sample_codes > 1 ~
          "Same MR, different sample code",
        
        n_admission_dates > 1 ~
          "Same MR, different admission",
        
        n_histologic_types > 1 ~
          "Same MR, different histology",
        
        TRUE ~
          "Potential duplicate record - inspect manually"
      )
  )

duplicate_classification

View(duplicate_classification)

# ============================================================
# 12. FLAG REPEATED MR — DO NOT DEDUPLICATE
# ============================================================

no_data_merged <- no_data_merged %>%
  group_by(mr_number) %>%
  mutate(
    n_records_same_mr = case_when(
      is.na(mr_number) | mr_number == "" ~ NA_integer_,
      TRUE ~ n()
    ),
    
    repeated_mr = case_when(
      is.na(mr_number) | mr_number == "" ~ NA,
      n() > 1 ~ TRUE,
      TRUE ~ FALSE
    ),
    
    record_sequence = case_when(
      is.na(mr_number) | mr_number == "" ~ NA_integer_,
      TRUE ~ row_number()
    )
  ) %>%
  ungroup()


# ============================================================
# 13. FINAL QC
# ============================================================

cat("Total records:", nrow(no_data_merged), "\n")
cat("Total variables:", ncol(no_data_merged), "\n")

cat(
  "Prospective:",
  sum(no_data_merged$data_source == "Prospective", na.rm = TRUE),
  "\n"
)

cat(
  "Retrospective:",
  sum(no_data_merged$data_source == "Retrospective", na.rm = TRUE),
  "\n"
)

cat(
  "Repeated MR:",
  n_distinct(
    no_data_merged$mr_number[
      no_data_merged$repeated_mr %in% TRUE
    ]
  ),
  "\n"
)


# ============================================================
# 14. RECALCULATE MISSINGNESS
# ============================================================

missingness <- no_data_merged %>%
  summarise(
    across(
      everything(),
      ~ sum(
        is.na(.) |
          trimws(as.character(.)) == ""
      )
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  mutate(
    n_total = nrow(no_data_merged),
    n_available = n_total - n_missing,
    
    pct_missing = round(
      100 * n_missing / n_total,
      1
    ),
    
    pct_available = round(
      100 * n_available / n_total,
      1
    )
  ) %>%
  arrange(desc(pct_missing))


# ============================================================
# 15. SAVE FINAL WORKBOOK
# ============================================================

dir.create(
  "output",
  showWarnings = FALSE,
  recursive = TRUE
)

wb <- createWorkbook()


# ------------------------------------------------------------
# Main merged dataset
# ------------------------------------------------------------

addWorksheet(
  wb,
  "NO_data_merged"
)

writeData(
  wb,
  "NO_data_merged",
  no_data_merged
)

freezePane(
  wb,
  "NO_data_merged",
  firstRow = TRUE
)

addFilter(
  wb,
  "NO_data_merged",
  rows = 1,
  cols = 1:ncol(no_data_merged)
)

setColWidths(
  wb,
  "NO_data_merged",
  cols = 1:ncol(no_data_merged),
  widths = "auto"
)


# ------------------------------------------------------------
# Duplicate MR summary
# ------------------------------------------------------------

addWorksheet(
  wb,
  "duplicate_MR"
)

writeData(
  wb,
  "duplicate_MR",
  duplicate_mr
)


# ------------------------------------------------------------
# Duplicate classification
# ------------------------------------------------------------

addWorksheet(
  wb,
  "duplicate_classification"
)

writeData(
  wb,
  "duplicate_classification",
  duplicate_classification
)


# ------------------------------------------------------------
# Full records belonging to repeated MR
# ------------------------------------------------------------

duplicate_detail_final <- no_data_merged %>%
  filter(repeated_mr %in% TRUE) %>%
  arrange(
    mr_number,
    record_sequence
  )

addWorksheet(
  wb,
  "duplicate_detail"
)

writeData(
  wb,
  "duplicate_detail",
  duplicate_detail_final
)


# ------------------------------------------------------------
# Missingness
# ------------------------------------------------------------

addWorksheet(
  wb,
  "missingness"
)

writeData(
  wb,
  "missingness",
  missingness
)


# ------------------------------------------------------------
# Type differences before character conversion
# ------------------------------------------------------------

addWorksheet(
  wb,
  "type_check"
)

writeData(
  wb,
  "type_check",
  type_check
)


# ============================================================
# SAVE
# ============================================================

saveWorkbook(
  wb,
  "output/NO_data_merged_harmonized.xlsx",
  overwrite = TRUE
)

cat(
  "\nSaved:",
  "output/NO_data_merged_harmonized.xlsx",
  "\n"
)


