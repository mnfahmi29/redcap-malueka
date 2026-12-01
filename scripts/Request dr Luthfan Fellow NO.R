# ============================================================
# INSTALL PACKAGES
# Run this section ONLY ONCE
# ============================================================

install.packages(c(
  "tidyverse",
  "readxl",
  "openxlsx",
  "janitor"
))


# ============================================================
# LOAD PACKAGES
# Run this every new R session
# ============================================================

library(tidyverse)
library(readxl)
library(openxlsx)
library(janitor)

# ============================================================
# 1. READ CODED MERGED DATABASE
# ============================================================

db <- read_excel(
  "output/crf_merged_coded.xlsx"
)

dim(db)
names(db)


# ============================================================
# 2. CHECK GLIOMA + GLIOMA SUBTYPES
# ============================================================

# Individual frequency
table(db$dx_glioma, useNA = "ifany")
table(db$dx_glioblastoma, useNA = "ifany")
table(db$dx_astrocytoma, useNA = "ifany")
table(db$dx_oligodendroglioma, useNA = "ifany")


# Combined summary
db %>%
  summarise(
    n_total = n(),
    n_glioma = sum(dx_glioma == 1, na.rm = TRUE),
    n_glioblastoma = sum(dx_glioblastoma == 1, na.rm = TRUE),
    n_astrocytoma = sum(dx_astrocytoma == 1, na.rm = TRUE),
    n_oligodendroglioma = sum(dx_oligodendroglioma == 1, na.rm = TRUE)
  )


# Check combinations of glioma subtype coding
db %>%
  count(
    dx_glioma,
    dx_glioblastoma,
    dx_astrocytoma,
    dx_oligodendroglioma,
    sort = TRUE
  )


# ============================================================
# 3. IDENTIFY GLIOMA PATIENTS
# ============================================================

glioma_patient_ids <- db %>%
  filter(
    dx_glioma == 1 |
      dx_glioblastoma == 1 |
      dx_astrocytoma == 1 |
      dx_oligodendroglioma == 1
  ) %>%
  distinct(`Record ID`)


# ============================================================
# 3B. RETAIN ALL ADMISSION INSTANCES
#     FOR GLIOMA PATIENTS
# ============================================================

glioma <- db %>%
  semi_join(
    glioma_patient_ids,
    by = "Record ID"
  )

# ============================================================
# 4. DIAGNOSIS VARIABLES TO RETAIN
# ============================================================

dx_vars <- c(
  
  # Original / harmonized diagnosis
  "Diagnosis",
  "dx_text_all",
  "dx_all",
  
  # Site
  "dx_site",
  "dx_site_brain",
  "dx_site_spine",
  "dx_explicit_brain",
  "dx_intrinsic_brain",
  
  # Origin
  "dx_origin",
  "dx_primary_cns",
  "dx_secondary_cns",
  
  # Glioma family
  "dx_glioma",
  "dx_glioblastoma",
  "dx_astrocytoma",
  "dx_oligodendroglioma",
  
  # Important differential / overlap flags
  "dx_ependymoma",
  "dx_brain_metastasis",
  "dx_metastasis"
)


# ============================================================
# 5. REQUESTED CLINICAL VARIABLES
# ============================================================

clinical_vars <- c(
  
  # ----------------------------------------------------------
  # IDENTIFICATION / ADMISSION INSTANCE
  # ----------------------------------------------------------
  "Record ID",
  "Instance",
  "Repeat Instrument",
  "Sample number (leave empty)",
  
  "Patient Name",
  "Patient name",
  "Medical Record Number",
  "Medical record number",
  
  # ----------------------------------------------------------
  # DEMOGRAPHICS
  # ----------------------------------------------------------
  "Date of Admission",
  "Date of Initial Admission",
  "Age Year",
  "Birth Date",
  "Birth date",
  "Sex",
  
  # ----------------------------------------------------------
  # COMPLETE BLOOD COUNT / DLO
  # ----------------------------------------------------------
  "Routine Blood Examination, Date of Sampling",
  "Haemoglobin (g/dL)",
  "Haematocrit (%)",
  "Red blood cell (RBC) count (10^6/mcL)",
  "White blood cell (WBC) count (10^3/mcL)",
  "Neutrophils (%Neu)",
  "Lymphoblasts (%Lim)",
  "Monocytes (%Mono)",
  "Eosinophils (%Eos)",
  "Basophils (%Bas)",
  "Platelets (10^3/mcL)",
  
  # ----------------------------------------------------------
  # GDS / RENAL
  # ----------------------------------------------------------
  "Biochemistry, Date of Sampling",
  "Random blood glucose (mg/dL)",
  "BUN (mg/dL)",
  "Creatinine (mg/dL)",
  
  # ----------------------------------------------------------
  # D-DIMER
  # ----------------------------------------------------------
  "Coagulation, Date of Sampling",
  "D-Dimer (mcg/L)",
  
  # ----------------------------------------------------------
  # ELECTROLYTES
  # ----------------------------------------------------------
  "Electrolytes, Date of Sampling",
  "Sodium (Na) (mmol/L)",
  "Potassium (K) (mmol/L)",
  "Chloride (Cl) (mmol/L)",
  
  # ----------------------------------------------------------
  # IMAGING — GLIOMA SIZE / LOCATION
  # ----------------------------------------------------------
  "Tumor Size (mm)_62",
  "Tumor diameter",
  "Orthogonal diameter",
  "MRI_Location",
  "MRI Summary",
  
  # ----------------------------------------------------------
  # EXTENT OF RESECTION
  # ----------------------------------------------------------
  "Extent of Resection",
  "Specify Extent of Resection (xx%)",
  "Residual tumor on postoperative MRI",
  "Postoperative MRI performed",
  "Date of postoperative MRI (±1 day)",
  "Specify the extent and the follow up",
  "Surgery Summary",
  
  # ----------------------------------------------------------
  # KPS
  # ----------------------------------------------------------
  "Karnofsky Performance Scale (KPS) (0-100)",
  "Karnofsky Performance Status Scale (KPS) at discharge",
  
  # ----------------------------------------------------------
  # HISTOLOGY / GRADE
  # ----------------------------------------------------------
  "Histologic Type (WHO Classification of tumours of the CNS)",
  "Histologic Grade (WHO Histologic Grade)",
  "Tumor Coding",
  
  # ----------------------------------------------------------
  # MOLECULAR
  # MGMT NOT INCLUDED — separate molecular database
  # ----------------------------------------------------------
  "IDH1/2 Mutation",
  "Specify IDH1/2 Mutation: Present",
  "IDH1 R132H Immunohistochemistry",
  "1p/19q Deletion",
  
  # ----------------------------------------------------------
  # RADIOTHERAPY
  # ----------------------------------------------------------
  "Radiation therapy",
  "Date of radiation therapy",
  "Date of 1st Radiation",
  "Radiation type",
  "Dose specification",
  "Treatment Status",
  "Radiation Therapy Summary",
  
  # ----------------------------------------------------------
  # CHEMOTHERAPY
  # ----------------------------------------------------------
  "Chemotherapy",
  "Date of chemotherapy",
  "Date of 1st Chemotherapy",
  "Chemotherapy agent",
  "Dose specification_88",
  "Route of administration",
  "Duration and schedule",
  "Treatment Status_89",
  "Chemotherapy Summary",
  
  # ----------------------------------------------------------
  # OUTCOME
  # ----------------------------------------------------------
  "Date of hospital discharge",
  "Condition at discharge",
  "Date Deceased",
  
  "Follow Up",
  "Treatment Complication",
  "Specify Treatment Complication",
  
  "Operative Status",
  "POD",
  
  "Return to Theatre",
  "Return to Teather",
  "Specify the cause",
  
  "Treatment Plan"
)


# ============================================================
# 6. CHECK WHICH VARIABLES EXIST
# ============================================================

requested_vars <- unique(c(dx_vars, clinical_vars))

variable_check <- tibble(
  variable = requested_vars,
  available = requested_vars %in% names(glioma)
)

variable_check %>%
  filter(!available) %>%
  print(n = Inf)


# ============================================================
# 7. RE-EXTRACT GLIOMA + RELATED VARIABLES
# ============================================================

glioma_extract <- glioma %>%
  select(any_of(requested_vars))

glioma_extract %>%
  select(
    `Record ID`,
    `Instance`,
    `Repeat Instrument`,
    any_of(c(
      "Patient Name",
      "Patient name",
      "Medical Record Number",
      "Medical record number",
      "Date of Admission",
      "Date of Initial Admission"
    ))
  ) %>%
  arrange(
    `Record ID`,
    `Instance`
  ) %>%
  print(n = 50)


# ============================================================
# 8. QUICK QC OF GLIOMA DIAGNOSIS
# ============================================================

glioma_extract %>%
  count(
    dx_glioblastoma,
    dx_astrocytoma,
    dx_oligodendroglioma,
    sort = TRUE
  )

# Look for potentially conflicting coding
glioma_qc <- glioma_extract %>%
  filter(
    dx_secondary_cns == 1 |
      dx_brain_metastasis == 1 |
      dx_metastasis == 1 |
      dx_ependymoma == 1
  )

nrow(glioma_qc)


# ============================================================
# 9. MISSINGNESS
# ============================================================

missingness <- glioma_extract %>%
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
    n_total = nrow(glioma_extract),
    pct_missing = round(
      100 * n_missing / n_total,
      1
    )
  ) %>%
  arrange(desc(pct_missing))


# ============================================================
# 10. SAVE EXCEL
# ============================================================

dir.create(
  "output",
  showWarnings = FALSE
)

wb <- createWorkbook()

addWorksheet(wb, "glioma_data")
writeData(
  wb,
  "glioma_data",
  glioma_extract
)

addWorksheet(wb, "variable_check")
writeData(
  wb,
  "variable_check",
  variable_check
)

addWorksheet(wb, "missingness")
writeData(
  wb,
  "missingness",
  missingness
)

addWorksheet(wb, "diagnosis_QC")
writeData(
  wb,
  "diagnosis_QC",
  glioma_qc
)

saveWorkbook(
  wb,
  "output/glioma_data_request.xlsx",
  overwrite = TRUE
)

# ============================================================
# ============================================================
# ============================================================
# 11. READ HARMONIZED NO DATA
# ============================================================

no_data <- read_excel(
  "output/NO_data_merged_harmonized.xlsx",
  sheet = "NO_data_merged"
) %>%
  clean_names()


# ============================================================
# 12. CLEAN MR
# ============================================================

clean_mr <- function(x) {
  x %>%
    as.character() %>%
    str_trim() %>%
    str_replace("\\.0$", "") %>%
    str_replace_all("[^0-9]", "") %>%
    na_if("")
}


# Glioma MR from the original CRF
glioma <- glioma %>%
  mutate(
    mr_number_clean = clean_mr(
      coalesce(
        as.character(`Medical Record Number`),
        as.character(`Medical record number`)
      )
    )
  )


# NO Data MR
no_data <- no_data %>%
  mutate(
    mr_number_clean = clean_mr(mr_number)
  )


# ============================================================
# 13. CREATE GLIOMA MR LIST
# ============================================================

glioma_mr <- glioma %>%
  filter(!is.na(mr_number_clean)) %>%
  distinct(mr_number_clean)


# ============================================================
# 14. EXTRACT ONLY REQUESTED NO DATA VARIABLES
# ============================================================

no_molecular_vars <- c(
  
  # Identification / linkage
  "data_source",
  "mr_number",
  "mr_number_clean",
  "sample_code",
  
  # Tumor histology and grade
  "histopathology_expertise",
  "histologic_type",
  "who_grade",
  "integrated_diagnosis",
  "histology_1",
  "morphology",
  "histology_2",
  "cns_who_grade",
  
  # 1p/19q
  "codeletion_1p19q",
  
  # IDH
  "idh1_ihc",
  "idh1_rflp",
  "idh1_sequencing",
  "idh2_sequencing",
  "idh_status",
  
  # MGMT
  "mgmt_ihc",
  "mgmt_qpcr",
  "mgmt_msp"
)


glioma_no_molecular <- no_data %>%
  
  # Include ONLY MR belonging to glioma request
  semi_join(
    glioma_mr,
    by = "mr_number_clean"
  ) %>%
  
  # Keep only requested variables
  select(
    any_of(no_molecular_vars)
  )


# ============================================================
# 15. QC
# ============================================================

cat(
  "Unique glioma MR:",
  nrow(glioma_mr),
  "\n"
)

cat(
  "NO Data records matched:",
  nrow(glioma_no_molecular),
  "\n"
)

cat(
  "Unique MR matched:",
  n_distinct(
    glioma_no_molecular$mr_number_clean
  ),
  "\n"
)

table(
  glioma_no_molecular$data_source,
  useNA = "ifany"
)

# ============================================================
# 16. SAVE MOLECULAR / HISTOLOGY SUPPLEMENT
# ============================================================

wb_no <- createWorkbook()

addWorksheet(
  wb_no,
  "glioma_molecular"
)

writeData(
  wb_no,
  "glioma_molecular",
  glioma_no_molecular
)

freezePane(
  wb_no,
  "glioma_molecular",
  firstRow = TRUE
)

addFilter(
  wb_no,
  "glioma_molecular",
  rows = 1,
  cols = 1:ncol(glioma_no_molecular)
)

saveWorkbook(
  wb_no,
  "output/glioma_NO_molecular_request.xlsx",
  overwrite = TRUE
)

