library(readxl)
library(dplyr)
library(stringr)
library(purrr)
library(openxlsx)

# ============================================================
# 1. READ MERGED DATABASE
# ============================================================

# input = output of trial 3.R (merged A + B + C, sheet "Merged_Data")
input_file <- "output/03_merged_main.xlsx"

df <- read_excel(input_file, sheet = "Merged_Data", guess_max = 10000)

diagnosis_cols <- c(
  "Clinical Diagnosis",
  "Topical Diagnosis",
  "Diagnosis of Aetiology",
  "Other diagnosis (list)",
  "Tumor Coding",
  "Diagnosis"
)

diagnosis_cols <- intersect(diagnosis_cols, names(df))

message(
  "Diagnosis columns found: ",
  paste(diagnosis_cols, collapse = ", ")
)


# ============================================================
# 2. COMBINE ALL DIAGNOSIS FIELDS PER ROW
# ============================================================
# IMPORTANT:
# We search ALL diagnosis fields, not only Diagnosis.

df <- df %>%
  mutate(
    dx_text_all = pmap_chr(
      select(., all_of(diagnosis_cols)),
      function(...) {
        x <- c(...)
        x <- as.character(x)
        x <- x[!is.na(x) & str_trim(x) != ""]
        
        if (length(x) == 0) {
          NA_character_
        } else {
          paste(unique(x), collapse = " | ")
        }
      }
    ),
    
    dx_text_clean = dx_text_all %>%
      str_to_lower() %>%
      str_squish()
  )

# ============================================================
# 3. DIAGNOSIS DICTIONARY
# ============================================================

dx_patterns <- list(
  
  glioblastoma =
    "glioblastoma|\\bgbm\\b|gliosarcoma|giant cell gbm",
  
  astrocytoma =
    "astrocytoma|astrocitoma|astrositoma|\\bpxa\\b|pilocytic",
  
  oligodendroglioma =
    "oligodendroglioma",
  
  glioma =
    paste0(
      "\\bglioma\\b|\\bgliomas\\b|",
      "\\bhgg\\b|\\blgg\\b|",
      "glioblastoma|\\bgbm\\b|",
      "astrocytoma|astrocitoma|astrositoma|",
      "oligodendroglioma|gliosarcoma"
    ),
  
  meningioma =
    "meningioma|meningiomas|meningiom\\b|meningoma|meningeoma|meningothelial",
  
  ependymoma =
    "ependymoma|ependymomas|ependymom\\b|subependymoma",
  
  pcnsl =
    paste0(
      "\\bpcnsl\\b|",
      "primary cns lymphoma|",
      "primary central nervous system lymphoma|",
      "cns lymphoma|cns limfoma"
    ),
  
  schwannoma =
    paste0(
      "schwannoma|schwanoma|schwanom\\b|",
      "neurinoma|neurilemoma|acoustic neuroma"
    ),
  
  pituitary_adenoma =
    paste0(
      "pituitary adenoma|pituitary macroadenoma|",
      "adenoma hipofis|adenoma hypofis|",
      "macroadenoma|makroadenoma|",
      "microadenoma|mikroadenoma"
    ),
  
  craniopharyngioma =
    "craniopharyngioma|kraniofaringioma|craniopharyngoma|kraniopharyngioma",
  
  cavernoma =
    "\\bcavernoma\\b|\\bkavernoma\\b|cavernous malformation|cavernous hemangioma",
  
  hemangioblastoma =
    "hemangioblastoma|hemangioblastom\\b|hemiangioblastom",
  
  medulloblastoma =
    "medulloblastoma|meduloblastoma|medulloblastom\\b|meduloblastom\\b",
  
  chordoma =
    "\\bchordoma\\b",
  
  germinoma =
    "\\bgerminoma\\b",
  
  pineoblastoma =
    "\\bpineoblastoma\\b",
  
  pineocytoma =
    "\\bpineocytoma\\b",
  
  neurocytoma =
    "\\bneurocytoma\\b|central neurocytoma",
  
  sft_hpc =
    "solitary fibrous tumor|hemangiopericytoma|\\bsft\\b",
  
  neurofibroma =
    "\\bneurofibroma\\b",
  
  brain_metastasis =
    paste0(
      "brain metastasi|brain metastase|brain metastases|",
      "metastasi[ss]? (otak|cerebri)|",
      "metastase (otak|cerebri)"
    ),
  
  spinal_metastasis =
    paste0(
      "vertebral metastasi|vertebral metastase|",
      "spinal metastasi|spinal metastase|",
      "skeletal metastasi"
    ),
  
  mescc =
    "\\bmescc\\b|metastatic epidural spinal cord compression",
  
  leptomeningeal_metastasis =
    "leptomeningeal metastasi|leptomeningeal metastase",
  
  metastasis =
    "\\bmetastasis\\b|\\bmetastase\\b|\\bmetastases\\b|\\bmetastatik\\b",
  
  pneumonia =
    paste0(
      "pneumonia|pneumoni\\b|pnemonia|",
      "bronchopneumonia|bronkopneumonia|",
      "\\bhap\\b|\\bvap\\b"
    ),
  
  sepsis =
    "sepsis|septic|septik|septicemia|septikemia|syok sepsis|septic shock",
  
  hydrocephalus =
    "hydrocephalus|hidrosefalus",
  
  brain_abscess =
    "brain abscess|abses cerebri",
  
  meningitis =
    "\\bmeningitis\\b",
  
  encephalitis =
    "encephalitis|ensefalitis",
  
  stroke =
    "\\bstroke\\b|infark cerebri|ischemic stroke|stroke infark",
  
  dvt =
    "\\bdvt\\b|deep vein thrombosis",
  
  pulmonary_embolism =
    "pulmonary embolism",
  
  aki =
    "\\baki\\b|acute kidney injury"
)

# ============================================================
# 4. CREATE MULTI-LABEL DIAGNOSIS VARIABLES
# ============================================================

for (dx in names(dx_patterns)) {
  
  new_col <- paste0("dx_", dx)
  
  df[[new_col]] <- if_else(
    is.na(df$dx_text_clean),
    0L,
    as.integer(
      str_detect(
        df$dx_text_clean,
        regex(dx_patterns[[dx]], ignore_case = TRUE)
      )
    )
  )
}

uncertain_pattern <- paste0(
  "\\bsusp|suspect|suspek|curiga|",
  "\\bdd\\b|\\bddx\\b|differential|",
  "r/o|rule out|",
  "probable|possible|kemungkinan|",
  "\\?"
)

negation_history_pattern <- paste0(
  "\\bno metasta|\\bnon[- ]?metasta|tidak ada|tanpa|",
  "riwayat|history of|\\bh/o\\b"
)

df <- df %>%
  mutate(
    dx_uncertain = as.integer(
      !is.na(dx_text_clean) &
        str_detect(dx_text_clean, regex(uncertain_pattern, ignore_case = TRUE))
    ),
    dx_negation_or_history = as.integer(
      !is.na(dx_text_clean) &
        str_detect(dx_text_clean, regex(negation_history_pattern, ignore_case = TRUE))
    )
  )

cat("\nRows with uncertainty wording:", sum(df$dx_uncertain), "\n")
cat("Rows with negation/history wording:", sum(df$dx_negation_or_history), "\n")

# ============================================================
# 5. SITE CLASSIFICATION: BRAIN / SPINE
# ============================================================

# Logic:
# 1. Some diagnoses intrinsically indicate brain or spine.
# 2. Tumors that can occur in BOTH brain and spine
#    (e.g. meningioma, schwannoma, ependymoma)
#    require explicit anatomical wording.
# 3. Explicit spinal meningioma -> Spine
# 4. Explicit intracranial/parietal meningioma -> Brain
# 5. Meningioma without location -> Unspecified


# ------------------------------------------------------------
# 5A. Explicit SPINAL tumor-location patterns
# ------------------------------------------------------------

spinal_location <- paste0(
  "spinal|",
  "spine|",
  "vertebral|",
  "vertebra|",
  "cervical|",
  "cervicalis|",
  "thoracic|",
  "thoracal|",
  "thoracolumbar|",
  "lumbar|",
  "lumbal|",
  "lumbosacral|",
  "sacral|",
  "sacrum|",
  "medulla spinalis|",
  "spinal cord|",
  "intradural|",
  "extramedullary"
)

dual_site_tumor <- paste0(
  "meningioma|",
  "meningiom|",
  "schwannoma|",
  "schwanoma|",
  "schwanom|",
  "ependymoma|",
  "ependymom|",
  "hemangioblastoma|",
  "hemangioblastom"
)

spinal_tumor_pattern <- paste0(
  "(",
  spinal_location,
  ").{0,40}(",
  dual_site_tumor,
  ")|(",
  dual_site_tumor,
  ").{0,40}(",
  spinal_location,
  ")|",
  "\\bmescc\\b|",
  "metastatic epidural spinal cord compression|",
  "spinal metastasi|",
  "spinal metastase|",
  "spinal metastasis|",
  "vertebral metastasi|",
  "vertebral metastase|",
  "vertebral metastasis"
)


# ------------------------------------------------------------
# 5B. Explicit BRAIN / INTRACRANIAL tumor-location patterns
# ------------------------------------------------------------

brain_location <- paste0(
  "brain|",
  "otak|",
  "cerebr|",
  "intracranial|",
  "intrakranial|",
  "frontal|",
  "temporal|",
  "parietal|",
  "occipital|",
  "cerebell|",
  "brainstem|",
  "brain stem|",
  "suprasellar|",
  "sellar|",
  "sella|",
  "\\bcpa\\b|",
  "pontine|",
  "thalam|",
  "ventric"
)

brain_tumor_pattern <- paste0(
  "(",
  brain_location,
  ").{0,40}(",
  dual_site_tumor,
  ")|(",
  dual_site_tumor,
  ").{0,40}(",
  brain_location,
  ")"
)


# ------------------------------------------------------------
# 5C. Detect EXPLICIT tumor site
# ------------------------------------------------------------

df <- df %>%
  mutate(
    
    dx_explicit_brain = as.integer(
      !is.na(dx_text_clean) &
        str_detect(
          dx_text_clean,
          regex(
            brain_tumor_pattern,
            ignore_case = TRUE
          )
        )
    ),
    
    dx_explicit_spine = as.integer(
      !is.na(dx_text_clean) &
        str_detect(
          dx_text_clean,
          regex(
            spinal_tumor_pattern,
            ignore_case = TRUE
          )
        )
    )
  )


# ------------------------------------------------------------
# 5D. Diagnoses that INTRINSICALLY establish site
# ------------------------------------------------------------

df <- df %>%
  mutate(
    
    # These diagnoses are treated as BRAIN in this database
    dx_intrinsic_brain = as.integer(
      dx_glioma == 1 |
        dx_glioblastoma == 1 |
        dx_astrocytoma == 1 |
        dx_oligodendroglioma == 1 |
        dx_medulloblastoma == 1 |
        dx_pituitary_adenoma == 1 |
        dx_craniopharyngioma == 1 |
        dx_brain_metastasis == 1
    ),
    
    # These diagnoses establish SPINAL involvement
    dx_intrinsic_spine = as.integer(
      dx_mescc == 1 |
        dx_spinal_metastasis == 1
    )
  )


# ------------------------------------------------------------
# 5E. Final BRAIN / SPINE binary variables
# ------------------------------------------------------------

df <- df %>%
  mutate(
    
    dx_site_brain = as.integer(
      dx_explicit_brain == 1 |
        dx_intrinsic_brain == 1
    ),
    
    dx_site_spine = as.integer(
      dx_explicit_spine == 1 |
        dx_intrinsic_spine == 1
    )
  )


# ------------------------------------------------------------
# 5F. Final site category
# ------------------------------------------------------------

df <- df %>%
  mutate(
    
    dx_site = case_when(
      
      dx_site_brain == 1 &
        dx_site_spine == 1 ~ "Brain + Spine",
      
      dx_site_brain == 1 ~ "Brain",
      
      dx_site_spine == 1 ~ "Spine",
      
      TRUE ~ "Unspecified"
    )
  )


# ------------------------------------------------------------
# 5G. QC
# ------------------------------------------------------------

cat("\n===== SITE CLASSIFICATION =====\n")

print(
  table(
    df$dx_site,
    useNA = "ifany"
  )
)

cat("\n===== BRAIN FLAG =====\n")

print(
  table(
    df$dx_site_brain,
    useNA = "ifany"
  )
)

cat("\n===== SPINE FLAG =====\n")

print(
  table(
    df$dx_site_spine,
    useNA = "ifany"
  )
)


# ------------------------------------------------------------
# 5H. QC: tumor diagnoses by assigned site
# ------------------------------------------------------------

site_qc <- df %>%
  filter(
    dx_glioma == 1 |
      dx_meningioma == 1 |
      dx_schwannoma == 1 |
      dx_ependymoma == 1 |
      dx_mescc == 1 |
      dx_brain_metastasis == 1 |
      dx_spinal_metastasis == 1
  ) %>%
  select(
    any_of(c("Source_DB", "Patient Name", "Medical Record Number")),
    dx_text_all,
    dx_glioma,
    dx_meningioma,
    dx_schwannoma,
    dx_ependymoma,
    dx_brain_metastasis,
    dx_spinal_metastasis,
    dx_mescc,
    dx_explicit_brain,
    dx_explicit_spine,
    dx_intrinsic_brain,
    dx_intrinsic_spine,
    dx_site_brain,
    dx_site_spine,
    dx_site
  )

# ============================================================
# 6. PRIMARY / SECONDARY
# ============================================================

primary_dx_cols <- c(
  "dx_glioma",
  "dx_glioblastoma",
  "dx_astrocytoma",
  "dx_oligodendroglioma",
  "dx_meningioma",
  "dx_ependymoma",
  "dx_pcnsl",
  "dx_schwannoma",
  "dx_pituitary_adenoma",
  "dx_craniopharyngioma",
  "dx_cavernoma",
  "dx_hemangioblastoma",
  "dx_medulloblastoma",
  "dx_chordoma",
  "dx_germinoma",
  "dx_pineoblastoma",
  "dx_pineocytoma",
  "dx_neurocytoma",
  "dx_sft_hpc",
  "dx_neurofibroma"
)

secondary_dx_cols <- c(
  "dx_brain_metastasis",
  "dx_spinal_metastasis",
  "dx_mescc",
  "dx_leptomeningeal_metastasis",
  "dx_metastasis"
)

df <- df %>%
  mutate(
    
    dx_primary_cns = as.integer(
      rowSums(across(all_of(primary_dx_cols)), na.rm = TRUE) > 0
    ),
    
    dx_secondary_cns = as.integer(
      rowSums(across(all_of(secondary_dx_cols)), na.rm = TRUE) > 0
    ),
    
    dx_origin = case_when(
      dx_primary_cns == 1 & dx_secondary_cns == 1 ~ "Primary + Secondary",
      dx_primary_cns == 1 ~ "Primary",
      dx_secondary_cns == 1 ~ "Secondary",
      TRUE ~ NA_character_
    )
  )

# trial 3 output has no "Tumor Coding" column -> QC by source instead
if ("Tumor Coding" %in% names(df)) {
  coding_qc <- df %>%
    filter(!is.na(`Tumor Coding`)) %>%
    mutate(tumor_code = str_extract(as.character(`Tumor Coding`), "[1-6]")) %>%
    count(
      tumor_code,
      dx_glioma, dx_meningioma,
      dx_brain_metastasis, dx_spinal_metastasis,
      dx_site
    ) %>%
    arrange(tumor_code, desc(n))
} else {
  coding_qc <- df %>%
    count(Source_DB, dx_origin, dx_site) %>%
    arrange(Source_DB, desc(n))
}

print(coding_qc, n = Inf)

# ============================================================
# 7. COLLAPSE CODED DIAGNOSES
# ============================================================

dx_binary_cols <- paste0("dx_", names(dx_patterns))

pretty_names <- str_to_title(
  str_replace_all(names(dx_patterns), "_", " ")
)

df$dx_all <- apply(
  df[, dx_binary_cols, drop = FALSE],
  1,
  function(x) {
    
    found <- pretty_names[which(x == 1)]
    
    if (length(found) == 0) {
      NA_character_
    } else {
      paste(found, collapse = "; ")
    }
  }
)

# ============================================================
# 8. MOVE CODED VARIABLES BESIDE "Diagnosis"
# ============================================================

coded_cols <- c(
  "dx_text_all",
  "dx_text_clean",
  "dx_all",
  
  "dx_uncertain", 
  "dx_negation_or_history",
  
  "dx_site",
  "dx_site_brain",
  "dx_site_spine",
  
  # QC variables
  "dx_explicit_brain",
  "dx_explicit_spine",
  "dx_intrinsic_brain",
  "dx_intrinsic_spine",
  
  "dx_origin",
  "dx_primary_cns",
  "dx_secondary_cns",
  
  dx_binary_cols
)

coded_cols <- intersect(coded_cols, names(df))

dx_anchor_cols <- intersect(
  c("Diagnosis", "Clinical Diagnosis", "Topical Diagnosis",
    "Diagnosis of Aetiology", "Other diagnosis (list)", "Tumor Coding"),
  names(df)
)

if (length(dx_anchor_cols) > 0) {
  
  diagnosis_position <- max(match(dx_anchor_cols, names(df)))
  
  before_cols <- names(df)[seq_len(diagnosis_position)]
  
  after_cols <- setdiff(
    names(df),
    c(before_cols, coded_cols)
  )
  
  df <- df %>%
    select(
      all_of(before_cols),
      all_of(coded_cols),
      all_of(after_cols)
    )
}

# ============================================================
# 9. WRITE CODED DATABASE TO NEW FILE
# ============================================================

coded_output_file <- "output/crf_merged_coded.xlsx"

write.xlsx(
  list(
    Data      = df,
    site_qc   = site_qc,
    coding_qc = coding_qc
  ),
  coded_output_file,
  overwrite = TRUE
)

message(
  "Diagnosis coding added to: ",
  coded_output_file
)