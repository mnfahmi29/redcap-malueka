library(dplyr)
library(readxl)
library(tidyr)
library(writexl)
library(stringr)
library(rlang)

# Load long form data
df <- read_excel("output/01_redcap_cleaned.xlsx")

# ============================================================
# HELPER FUNCTIONS
# ============================================================

checkbox_to01 <- function(x) {
  case_when(
    x == "Checked"   ~ 1L,
    x == "Unchecked" ~ 0L,
    TRUE             ~ 0L 
  )
}

yn_na_to_no <- function(x) {
  case_when(
    x %in% c("Checked", "Yes","Y") ~ "Yes",
    x %in% c("Unchecked", "No","N") ~ "No",
    TRUE ~ as.character(x)
  )
}

to_num <- function(x) {
  suppressWarnings(
    as.numeric(str_replace(as.character(x), ",", "."))
  )
}

# ============================================================
# 1. PARESIS / PARALYSIS STANDARDIZATION
# ============================================================

paresis_cols   <- grep("^Paresis / paralysis", names(df), value = TRUE)
seizure_cols   <- grep("^Seizure \\(choice=", names(df), value = TRUE)
awareness_cols <- grep("^Awareness \\(choice=", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(c(paresis_cols, seizure_cols, awareness_cols)),
           checkbox_to01)
  )

# ============================================================
# 2. PARESIS / PARALYSIS SUMMARY
# ============================================================

df <- df %>%
  rowwise() %>%
  mutate(
    Paresis_paralysis := {
      vals    <- c_across(all_of(paresis_cols))
      on_cols <- paresis_cols[which(vals == 1)]
      
      if (length(on_cols) == 0) {
        "no"
      } else {
        base_labels <- on_cols %>%
          str_remove("^Paresis / paralysis \\(choice=") %>%
          str_remove("\\)$")
        
        base_labels <- case_when(
          base_labels %in% c("paraparesis superior", "paraparesis inferior") ~
            "paraparesis",
          TRUE ~ base_labels
        )
        
        paste(unique(base_labels), collapse = "; ")
      }
    }
  ) %>%
  ungroup()

# ============================================================
# 3. SEIZURE + AWARENESS SUMMARY
# ============================================================

df <- df %>%
  rowwise() %>%
  mutate(
    Seizure_Awareness := {
      # Seizure part
      seiz_vals <- c_across(all_of(seizure_cols))
      seiz_on   <- seizure_cols[which(seiz_vals == 1)]
      
      seiz_labels <- if (length(seiz_on) == 0) character(0) else
        seiz_on %>%
        str_remove("^Seizure \\(choice=") %>%
        str_remove("\\)$")
      
      # Awareness part
      aw_labels <- character(0)
      if (length(awareness_cols) > 0) {
        aw_vals <- c_across(all_of(awareness_cols))
        aw_on   <- awareness_cols[which(aw_vals == 1)]
        
        aw_labels <- if (length(aw_on) == 0) character(0) else
          aw_on %>%
          str_remove("^Awareness \\(choice=") %>%
          str_remove("\\)$")
      }
      
      # Build final string
      if (length(seiz_labels) == 0 || all(seiz_labels == "No seizure")) {
        "no seizure"
      } else {
        seiz_text <- paste(setdiff(seiz_labels, "No seizure"),
                           collapse = "; ")
        
        aw_text <- if (length(aw_labels) == 0) {
          "awareness NA"
        } else {
          paste(aw_labels, collapse = "; ")
        }
        
        paste0(seiz_text, " (", aw_text, ")")
      }
    }
  ) %>%
  ungroup()

# ============================================================
# 4. PAST MEDICAL HISTORY CALIBRATION
# ============================================================

past_hist_cols <- grep("^(Diabetes mellitus|Renal insufficiency|Hepatic insufficiency|Cardiovascular disease|Sepsis|Trauma|Stroke|HIV / AIDS|Others|History of cancer)_",
                       names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(past_hist_cols), yn_na_to_no)
  )

# ============================================================
# 5. SMOKING STATUS CALIBRATION
# ============================================================

smoking_cols <- grep("^Smoking currently_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(smoking_cols),
           ~ case_when(
             .x %in% c("Not smoking","No","None") ~ "No",
             .x %in% c("Yes","Smoking")           ~ "Yes",
             is.na(.x)                            ~ "No",
             TRUE                                 ~ as.character(.x)
           ))
  )

# Occupational Exposure
occ_cols <- grep("^Occupational Exposure \\(choice=", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(occ_cols), yn_na_to_no)
  )

# ============================================================
# 6. ALCOHOL CONSUMPTION CALIBRATION
# ============================================================

alcohol_type_cols <- grep("^Alcohol Type \\((Traditional|Western)", 
                          names(df), value = TRUE)

df <- df %>% 
  mutate(
    across(all_of(alcohol_type_cols), yn_na_to_no)
  )

alcohol_total_cc_cols  <- grep("^Total Alcohol Consumption \\(cc/day\\)_", names(df), value = TRUE)
alcohol_total_gr_cols  <- grep("^Total Alcohol Consumption \\(gr/day\\)_", names(df), value = TRUE)
alcohol_years_cols     <- grep("^Number of years drinking alcohol_", names(df), value = TRUE)

# Only create alcohol summaries if columns exist
if (length(alcohol_total_cc_cols) > 0 || length(alcohol_total_gr_cols) > 0) {
  df <- df %>%
    mutate(
      Alcohol_yes = if_else(
        rowSums(
          cbind(
            as.matrix(select(., all_of(alcohol_total_cc_cols))),
            as.matrix(select(., all_of(alcohol_total_gr_cols)))
          ),
          na.rm = TRUE
        ) > 0,
        "Yes", "No"
      )
    )
}

if (length(alcohol_years_cols) > 0) {
  df <- df %>%
    mutate(
      Alcohol_years = coalesce(!!!syms(alcohol_years_cols))
    )
}

# ============================================================
# 7. CONTRACEPTIVE USE CALIBRATION
# ============================================================

contraceptive_type_cols <- grep(
  "^Type\\(s\\) of contraceptive\\(s\\) \\(choice=",
  names(df),
  value = TRUE
)

df <- df %>%
  mutate(
    across(all_of(contraceptive_type_cols), checkbox_to01)
  )

# Build combined contraceptive column
df <- df %>%
  rowwise() %>%
  mutate(
    Contraceptive_types := {
      vals <- c_across(all_of(contraceptive_type_cols))
      chosen_idx <- which(vals == 1)
      
      if (length(chosen_idx) == 0) {
        NA_character_
      } else {
        chosen_names <- contraceptive_type_cols[chosen_idx]
        labels <- sub("^Type\\(s\\) of contraceptive\\(s\\) \\(choice=", "", chosen_names)
        labels <- sub("\\)$", "", labels)
        paste(labels, collapse = ", ")
      }
    },
    Contraceptive_yes := if_else(is.na(Contraceptive_types), "No", "Yes")
  ) %>%
  ungroup()

# ============================================================
# 8. BODY TEMPERATURE CORRECTION
# ============================================================

temp_cols <- grep("^Body Temperature_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(temp_cols), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  mutate(
    across(
      all_of(temp_cols),
      ~ case_when(
        !is.na(.x) & .x >= 350 & .x <= 450 ~ .x / 10,
        TRUE ~ .x
      )
    )
  )

# ============================================================
# 9. BMI AND BSA CORRECTION
# ============================================================

bmi_cols <- grep("^Body Mass Index \\(BMI\\)_", names(df), value = TRUE)
bsa_cols <- grep("^Body Surface Area \\(BSA\\)_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(c(bmi_cols, bsa_cols)), ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  mutate(
    across(
      all_of(bmi_cols),
      ~ case_when(
        !is.na(.x) & .x >= 1000 ~ .x / 100,
        !is.na(.x) & .x >= 100  ~ .x / 10,
        TRUE                    ~ .x
      ),
      .names = "{.col}_corr"
    ),
    across(
      all_of(bsa_cols),
      ~ case_when(
        !is.na(.x) & .x >= 100 ~ .x / 100,
        !is.na(.x) & .x >= 10  ~ .x / 10,
        TRUE                   ~ .x
      ),
      .names = "{.col}_corr"
    )
  )

# ============================================================
# 10. CRANIAL NERVES ASSESSMENT
# ============================================================

cn_right_cols   <- grep("^CN [IVX]+ Right/Left \\(choice=Right\\)_",   names(df), value = TRUE)
cn_left_cols    <- grep("^CN [IVX]+ Right/Left \\(choice=Left\\)_",    names(df), value = TRUE)
cn_unknown_cols <- grep("^CN [IVX]+ Right/Left \\(choice=Unknown\\)_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(cn_right_cols),   checkbox_to01),
    across(all_of(cn_left_cols),    checkbox_to01),
    across(all_of(cn_unknown_cols), checkbox_to01)
  )

# Build CN deficit summaries for each nerve
nerves <- c("I","II","III","IV","V","VI","VII","VIII","IX","X","XI","XII")

for (n in nerves) {
  r_col <- paste0("CN ", n, " Right/Left (choice=Right)_1")
  l_col <- paste0("CN ", n, " Right/Left (choice=Left)_1")
  u_col <- paste0("CN ", n, " Right/Left (choice=Unknown)_1")
  def_col <- paste0("CN ", n, " Deficits")
  
  if (r_col %in% names(df)) {
    df <- df %>%
      mutate(
        !!def_col := case_when(
          !is.na(.data[[r_col]]) & .data[[r_col]] == 1 & !is.na(.data[[l_col]]) & .data[[l_col]] == 1 ~ "Both",
          !is.na(.data[[r_col]]) & .data[[r_col]] == 1 & (!is.na(.data[[l_col]]) & .data[[l_col]] == 0 | is.na(.data[[l_col]])) ~ "Right",
          (!is.na(.data[[r_col]]) & .data[[r_col]] == 0 | is.na(.data[[r_col]])) & !is.na(.data[[l_col]]) & .data[[l_col]] == 1 ~ "Left",
          !is.na(.data[[u_col]]) & .data[[u_col]] == 1 ~ "Unknown",
          TRUE ~ "No"
        )
      )
  }
}

# ============================================================
# 11. PAPILLEDEMA CALIBRATION
# ============================================================

pap_cols <- grep("^Papilledema_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(
      all_of(pap_cols),
      ~ case_when(
        is.na(.x)       ~ "No",
        .x == "Unknown" ~ "No",
        TRUE            ~ as.character(.x)
      )
    )
  )

# ============================================================
# 12. VISION LOSS CALIBRATION
# ============================================================

loss_vision_complete_cols <- grep("^Loss of Vision: Complete_", names(df), value = TRUE)
loss_vision_partial_cols  <- grep("^Loss of vision: Partial_", names(df), value = TRUE)

if (length(loss_vision_complete_cols) > 0 || length(loss_vision_partial_cols) > 0) {
  df <- df %>%
    mutate(
      Loss_vision_any = case_when(
        (!is.na(loss_vision_complete_cols[1]) & .data[[loss_vision_complete_cols[1]]] == "Yes") |
          (!is.na(loss_vision_partial_cols[1]) & .data[[loss_vision_partial_cols[1]]] == "Yes") ~ "Yes",
        TRUE ~ "No"
      ),
      Loss_vision_type = case_when(
        !is.na(loss_vision_complete_cols[1]) & .data[[loss_vision_complete_cols[1]]] == "Yes" ~ "Complete",
        !is.na(loss_vision_partial_cols[1]) & .data[[loss_vision_partial_cols[1]]] == "Yes" ~ "Partial",
        TRUE ~ "None"
      )
    )
}

# ============================================================
# 13. SENSORY DEFICIT CALIBRATION
# ============================================================

sens_cols <- grep("^Sensory deficits_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(sens_cols),
           ~ if_else(is.na(.x), "No", as.character(.x)))
  )

# ============================================================
# 14. LAB VALUES CORRECTION
# ============================================================

lab_patterns <- paste0(
  "^(Haemoglobin|Haematocrit|Red blood cell|White blood cell|",
  "Neutrophils|Lymphoblasts|Monocytes|Eosinophils|Basophils|",
  "Serum albumin|Serum globulin|Creatinine|",
  "APTT|PT \\(|PT control|INR|",
  "Potassium|Magnesium|Calcium)"
)

lab_cols_all <- grep(lab_patterns, names(df), value = TRUE)

# Check what text values would be lost by coercion (inspect once, then comment out)
lab_text_lost <- lapply(df[lab_cols_all], function(x) {
  v <- as.character(x)
  sort(unique(v[!is.na(v) & trimws(v) != "" & is.na(to_num(v))]))
})
print(Filter(length, lab_text_lost))

df <- df %>%
  mutate(across(all_of(lab_cols_all), to_num))

lab_before <- df %>%
  select(all_of(lab_cols_all))

### CBC / Differential
hb_cols  <- grep("^Haemoglobin \\(g/dL\\)_",                            names(df), value = TRUE)
hct_cols <- grep("^Haematocrit \\(%\\)_",                               names(df), value = TRUE)
rbc_cols <- grep("^Red blood cell \\(RBC\\) count \\(10\\^6/mcL\\)_",   names(df), value = TRUE)
wbc_cols <- grep("^White blood cell \\(WBC\\) count \\(10\\^3/mcL\\)_", names(df), value = TRUE)
neu_cols  <- grep("^Neutrophils \\(%Neu\\)_",   names(df), value = TRUE)
lym_cols  <- grep("^Lymphoblasts \\(%Lim\\)_",  names(df), value = TRUE)
mono_cols <- grep("^Monocytes \\(%Mono\\)_",    names(df), value = TRUE)
eos_cols  <- grep("^Eosinophils \\(%Eos\\)_",   names(df), value = TRUE)
bas_cols  <- grep("^Basophils \\(%Bas\\)_",     names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(hb_cols),
           ~ if_else(!is.na(.x) & .x > 50, .x/10, .x)),
    across(all_of(hct_cols),
           ~ if_else(!is.na(.x) & .x > 80, .x/10, .x)),
    across(all_of(rbc_cols),
           ~ if_else(!is.na(.x) & .x > 20, .x/100, .x)),
    across(all_of(wbc_cols),
           ~ if_else(!is.na(.x) & .x > 50, .x/10, .x)),
    across(all_of(c(neu_cols, lym_cols, mono_cols, eos_cols, bas_cols)),
           ~ if_else(!is.na(.x) & .x > 100, .x/10, .x))
  )

### Biochemistry / Proteins
alb_cols  <- grep("^Serum albumin \\(g/dL\\)_",  names(df), value = TRUE)
glob_cols <- grep("^Serum globulin \\(g/dL\\)_", names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(c(alb_cols, glob_cols)),
           ~ suppressWarnings(as.numeric(.x)))
  ) %>%
  mutate(
    across(all_of(alb_cols),
           ~ if_else(!is.na(.x) & .x > 50, .x / 100, .x)),
    across(all_of(glob_cols),
           ~ if_else(!is.na(.x) & .x > 50, .x / 100, .x))
  )

### Creatinine
# REDCap DB A contains severe scaling mismatch:
# Stored: 32–119 mg/dL
# Expected: 0.32–1.19 mg/dL
#
# Divide values >10 by 100.
# Values already in the expected range are left unchanged.

creatinine_cols <- grep(
  "^Creatinine",
  names(df),
  value = TRUE
)

df <- df %>%
  mutate(
    across(
      all_of(creatinine_cols),
      ~ if_else(
        !is.na(.x) & .x > 10,
        .x / 100,
        .x
      )
    )
  )

### Coagulation
aptt_cols  <- grep("^APTT \\(seconds\\)_",         names(df), value = TRUE)
apttc_cols <- grep("^APTT control \\(seconds\\)_", names(df), value = TRUE)
pt_cols    <- grep("^PT \\(seconds\\)_",           names(df), value = TRUE)
ptc_cols   <- grep("^PT control \\(seconds\\)_",   names(df), value = TRUE)
inr_cols   <- grep("^INR \\(seconds\\)_",          names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(c(aptt_cols, apttc_cols)),
           ~ if_else(!is.na(.x) & .x > 100, .x/10, .x)),
    across(all_of(c(pt_cols, ptc_cols)),
           ~ if_else(!is.na(.x) & .x > 50, .x/10, .x)),
    across(all_of(inr_cols),
           ~ case_when(
             !is.na(.x) & .x > 10 ~ .x/100,
             !is.na(.x) & .x > 5  ~ .x/10,
             TRUE ~ .x
           ))
  )

### Electrolytes
k_cols  <- grep("^Potassium \\(K\\) \\(mmol/L\\)_", names(df), value = TRUE)
mg_cols <- grep("^Magnesium \\(Mg\\) \\(mEq/L\\)_",   names(df), value = TRUE)
ca_cols <- grep("^Calcium \\(Ca\\) \\(mmol/L\\)_",    names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(k_cols),
           ~ if_else(!is.na(.x) & .x > 15, .x/10, .x)),
    across(all_of(mg_cols),
           ~ if_else(!is.na(.x) & .x > 10, .x/100, .x)),
    across(all_of(ca_cols),
           ~ case_when(
             !is.na(.x) & .x > 100 ~ .x/100,
             !is.na(.x) & .x > 5   ~ .x/10,
             TRUE ~ .x
           ))
  )


### Body Temperature

temperature_cols <- grep(
  "^Body Temperature_",
  names(df),
  value = TRUE
)

# Retain only numeric columns
temperature_cols <- temperature_cols[
  vapply(df[temperature_cols], is.numeric, logical(1))
]

df <- df %>%
  mutate(
    across(
      all_of(temperature_cols),
      ~ case_when(
        !is.na(.x) & .x >= 350 & .x <= 450 ~ .x / 10,
        TRUE ~ .x
      )
    )
  )

### rescaling
rescale_log <- bind_rows(
  lapply(lab_cols_all, function(col) {
    
    idx <- which(
      !is.na(lab_before[[col]]) &
        !is.na(df[[col]]) &
        lab_before[[col]] != df[[col]]
    )
    
    if (length(idx) == 0) return(NULL)
    
    tibble(
      row        = idx,
      `Record ID` = df$`Record ID`[idx],
      Instance   = df$Instance[idx],
      variable   = col,
      original   = lab_before[[col]][idx],
      corrected  = df[[col]][idx]
    )
  })
)

cat("Lab values rescaled:", nrow(rescale_log), "\n")

# Review especially creatinine with original 10–20: could be real (ESRD)
rescale_log %>% filter(str_detect(variable, "Creatinine"), original <= 20)


# ============================================================
# 15. CT BRAIN LOCATION EXTRACTION
# ============================================================

ct_loc_cols_all <- grep(
  paste0(
    "^Cerebrum (Frontal Lobe|Parietal Lobe|Temporal Lobe|Occipital Lobe|Central Lobe / Insula) \\(choice=",
    "|^Brain Stem / Truncus Cerebri \\(choice=",
    "|^Cerebellum \\(choice="
  ),
  names(df),
  value = TRUE
)

if (length(ct_loc_cols_all) > 0) {
  df <- df %>%
    mutate(across(all_of(ct_loc_cols_all), checkbox_to01))
  
  make_loc_labels <- function(cols) {
    labs <- gsub("_\\d+$", "", cols)
    labs <- sub("^(.+?) \\(choice=", "\\1 (", labs)
    labs <- sub("\\)$", ")", labs)
    labs
  }
  
  df <- df %>%
    rowwise() %>%
    mutate(
      CT_Location := {
        on <- ct_loc_cols_all[which(c_across(all_of(ct_loc_cols_all)) == 1)]
        if (length(on) == 0) NA_character_ else paste(make_loc_labels(on), collapse = ", ")
      }
    ) %>%
    ungroup()
}

# ============================================================
# 16. MRI LOCATION EXTRACTION
# ============================================================

mri_loc_cols_all <- grep(
  "^Location \\(choice=(Intraaxial|Extraaxial|Supratentorial|Infratentorial|Unknown)\\)_",
  names(df),
  value = TRUE
)

if (length(mri_loc_cols_all) > 0) {
  df <- df %>%
    mutate(across(all_of(mri_loc_cols_all), checkbox_to01))
  
  mri_label <- function(colname) {
    base <- gsub("_\\d+$", "", colname)
    base <- sub("Location \\(choice=", "", base)
    base <- sub("\\)$", "", base)
    base
  }
  
  df <- df %>%
    rowwise() %>%
    mutate(
      MRI_Location := {
        checked <- mri_loc_cols_all[which(c_across(all_of(mri_loc_cols_all)) == 1)]
        if (length(checked) == 0) "Unknown" else paste(mri_label(checked), collapse = ", ")
      }
    ) %>%
    ungroup()
}

# ============================================================
# 17. OTHER MEDICATIONS SUMMARY
# ============================================================

med_choice_cols_all <- grep(
  "^Other Medicines Given During Hopitalization \\(choice=",
  names(df),
  value = TRUE
)

if (length(med_choice_cols_all) > 0) {
  df <- df %>%
    mutate(across(all_of(med_choice_cols_all), checkbox_to01))
  
  med_name_from_choice <- function(colname) {
    base <- gsub("_\\d+$", "", colname)
    base <- sub("Other Medicines Given During Hopitalization \\(choice=", "", base)
    base <- sub("\\)$", "", base)
    base
  }
  
  df <- df %>%
    rowwise() %>%
    mutate(
      Other_Meds_Summary := {
        vals <- c_across(all_of(med_choice_cols_all))
        names_checked <- med_choice_cols_all[which(vals == 1)]
        
        if (length(names_checked) == 0) {
          NA_character_
        } else {
          meds <- character(0)
          for (colname in names_checked) {
            med <- med_name_from_choice(colname)
            if (!(med %in% c("Other", "Unknown"))) {
              meds <- c(meds, med)
            }
          }
          if (length(meds) == 0) NA_character_ else paste(meds, collapse = "; ")
        }
      }
    ) %>%
    ungroup()
}

# ============================================================
# 18. DATE PARSING
# ============================================================

date_cols <- grep("Date of Admission|Date of First Symptoms|Birth Date|Date of hospital discharge", 
                  names(df), value = TRUE)

df <- df %>%
  mutate(
    across(all_of(date_cols),
           ~ as.POSIXct(.x, format = "%d/%m/%Y %H:%M:%S"))
  )

# ============================================================
# COLUMN RELOCATION - Place new summaries after source columns
# ============================================================

relocate_after_pattern <- function(data, new_cols, pattern) {
  # new_cols: character vector (one or more column names)
  # pattern : regex to find the *source* block to sit after
  block_cols <- grep(pattern, names(data), value = TRUE)
  if (length(block_cols) == 0) return(data)  # nothing matched → do nothing
  
  anchor <- tail(block_cols, 1)  # last column of that block
  relocate(data, all_of(new_cols), .after = all_of(anchor))
}

# Relocate new summaries after their source columns
if ("Paresis_paralysis" %in% names(df)) {
  df <- relocate_after_pattern(df, "Paresis_paralysis", "^Paresis / paralysis")
}

if ("Seizure_Awareness" %in% names(df)) {
  df <- relocate_after_pattern(df, "Seizure_Awareness", "^Seizure \\(choice=")
}

if ("Contraceptive_types" %in% names(df) || "Contraceptive_yes" %in% names(df)) {
  cols_to_relocate <- intersect(c("Contraceptive_types", "Contraceptive_yes"), names(df))
  df <- relocate_after_pattern(df, cols_to_relocate, "^Type\\(s\\) of contraceptive")
}

if ("Alcohol_yes" %in% names(df) || "Alcohol_years" %in% names(df)) {
  cols_to_relocate <- intersect(c("Alcohol_yes", "Alcohol_years"), names(df))
  df <- relocate_after_pattern(df, cols_to_relocate, "^Total Alcohol Consumption")
}

if ("CT_Location" %in% names(df)) {
  df <- relocate_after_pattern(df, "CT_Location", "^Cerebrum|^Brain Stem|^Cerebellum")
}

if ("MRI_Location" %in% names(df)) {
  df <- relocate_after_pattern(df, "MRI_Location", "^Location \\(choice=(Intraaxial|Extraaxial)")
}

if ("Other_Meds_Summary" %in% names(df)) {
  df <- relocate_after_pattern(df, "Other_Meds_Summary", "^Other Medicines Given During Hopitalization")
}

# ============================================================
# RELOCATE STATIC VARIABLES
# ============================================================

static_cols_to_move <- c("Patient initial", "Patient name", "Medical record number", 
                         "Sex", "Place of Birth", "Birth date")

# Only relocate if they exist
static_cols_exist <- intersect(static_cols_to_move, names(df))

if (length(static_cols_exist) > 0) {
  df <- df %>%
    relocate(all_of(static_cols_exist), .after = `Complete?_1`)
}

# ============================================================
# EXPORT
# ============================================================

write_xlsx(
  list(
    Data        = df,
    rescale_log = rescale_log
  ),
  "output/02_redcap_cleaned_calibrated.xlsx"
)

cat("Cleaning complete. Exported to output/02_redcap_cleaned_calibrated.xlsx\n")

