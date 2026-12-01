# Neuro-Oncology CRF Database: data management scripts

R scripts that turn the neuro-oncology case report forms (CRFs) into one harmonised, diagnosis-coded master database, and that produce data extracts for clinicians and researchers.

**Maintainer:** Muhammad Nur Fahmi, CRF Data Manager, Neuro-Oncology
**Contact:** mnfahmi29 · Data requests via WhatsApp: [+62859106790585](https://wa.me/62859106790585)
**Last updated:** 1 December 2026

---

## Role: CRF data manager

I am responsible for the neuro-oncology CRF data from collection to the extract a researcher receives:

| Area | What I do | Scripts |
|---|---|---|
| **Data capture** | Maintain the current CRF in REDCap (CRF 2025+); export the data; keep track of the older CRF versions (2018–2024 and 2024–2025). | — |
| **Cleaning & calibration** | Reshape the REDCap export to one row per admission; standardise checkbox, yes/no and free-text answers; correct unit and decimal errors in vital signs and laboratory values; log every correction. | 1, 2 |
| **Harmonisation** | Map the three CRF generations onto one schema (CRF 2025+ as reference), keep the older free-text summaries where no structured field exists, and link admissions of the same patient across CRFs by medical record number. | 3 |
| **Diagnosis coding** | Turn free-text diagnoses into coded flags (tumour type, brain/spine site, primary/secondary) so cohorts can be selected reproducibly. | 4 |
| **Linked datasets** | Harmonise the NO Data Log (histopathology and molecular markers, prospective and retrospective) and link it to the CRF by medical record number. | 5 |
| **Data requests** | Turn a clinician's request into a reproducible extract: define the population, select and check the variables, report missing data and exclusions, deliver a documented Excel file. | Request scripts |
| **Quality control** | Duplicate and episode checks, type checks, completeness tables, rescaling logs, automated tests for the extraction code. | All |
| **Data protection** | Identifiable data (name, medical record number, birth date) stays within the team; extracts contain only what the approved request needs. | All |

---

## Data sources

| Label in data (`Source_DB`) | Period | Source file | Notes |
|---|---|---|---|
| `CRF 2025+` (DB A) | 2025 onwards | `input/Book280926.xlsx` (REDCap export) | Current CRF. Structured fields, repeat instances = admissions. **Reference schema.** |
| `CRF 2024-2025` (DB B) | 2024–2025 | `input/g24_long.xlsx` | Older CRF. Several items are free text (e.g. paresis, seizure, cancer history, treatment). |
| `CRF pre-2024` (DB C) | 2018–2024 | `input/g18_long.xlsx` | Oldest, least granular CRF. Symptoms, history, deficits and imaging mostly as summaries. |
| NO Data Log | — | `input/NO Data Log.xlsx` (sheets *Prospective*, *Retrospective*) | Histopathology and molecular markers (IDH, MGMT, ATRX, p53, Ki-67), tumour size, treatment, follow-up. |

---

## Pipeline

```
input/Book280926.xlsx ─► 1._redcap_to_long_form.R ─► output/01_redcap_cleaned.xlsx
                                                          │
                          2._callibration.R ◄─────────────┘
                                 │
                                 ▼
                     output/02_redcap_cleaned_calibrated.xlsx  (DB A)
                                 │
input/g24_long.xlsx (DB B) ──────┤
input/g18_long.xlsx (DB C) ──────┤
                                 ▼
                     3._merging_g18_and_g25.R ─► output/neuro_oncology_crf_merged.xlsx
                                                          │
                          4._coding_the_diagnosis.R ◄─────┘
                                 │
                                 ▼
                     output/crf_merged_coded.xlsx   ◄══ DATA MASTER (input for requests)
                                 │
                                 ▼
                         Data request extracts
                                 ▲
input/NO Data Log.xlsx ─► 5._NO_Data_Merging.R ─► output/NO_data_merged_harmonized.xlsx
```

**Run order:** 1 → 2 → 3 → 4 (→ 5 when the NO Data Log changes) → request script.
Every script reads from and writes to `output/`, relative to the project root. Open the `.Rproj` first.

---

## Folder structure

```
redcap02/
├── redcap02.Rproj
├── input/                     raw exports (never edited by the scripts)
├── output/                    everything the scripts produce
└── scripts/
    ├── 1._redcap_to_long_form.R
    ├── 2._callibration.R
    ├── 3._merging_g18_and_g25.R
    ├── 4._coding_the_diagnosis.R
    ├── 5._NO_Data_Merging.R
    ├── Request_*.R            one script per data request
    ├── crf_extract_helpers.R
    └── tests/
```

---

## Requirements

R 4.x and:

```r
install.packages(c("tidyverse", "readxl", "writexl", "openxlsx", "janitor",
                   "lubridate", "rlang", "purrr", "testthat"))
```

---

## Core pipeline

### 1. `1._redcap_to_long_form.R`: REDCap export → one row per admission

- **In:** `input/Book280926.xlsx` · **Out:** `output/01_redcap_cleaned.xlsx`
- Collapses the REDCap rows of each `Record ID` × `Repeat Instance` into one row (first non-missing value per field).
- Attaches the static patient fields (initials, name, medical record number, sex, place and date of birth) to every admission.
- Drops records that have demographics but no admission instance (listed in the console).
- Renames `Repeat Instance` → `Instance`.

### 2. `2._callibration.R`: cleaning and calibration of DB A

- **In:** `output/01_redcap_cleaned.xlsx` · **Out:** `output/02_redcap_cleaned_calibrated.xlsx` (sheets `Data`, `rescale_log`)
- **Checkbox fields** (paresis, seizure, awareness, contraceptives, cranial nerves, CT/MRI location, medications): `Checked`/`Unchecked` → 1/0.
- **New summary columns:** `Paresis_paralysis`, `Seizure_Awareness`, `Contraceptive_types`, `Contraceptive_yes`, `Alcohol_yes`, `Alcohol_years`, `CN <nerve> Deficits` (Right / Left / Both / Unknown / No), `Loss_vision_any`, `Loss_vision_type`, `CT_Location`, `MRI_Location`, `Other_Meds_Summary`. Each is placed next to its source fields.
- **Yes/No harmonisation:** past medical history, smoking, occupational exposure, alcohol type, papilledema, sensory deficits.
- **Unit / decimal corrections:** body temperature (e.g. 365 → 36.5), BMI and BSA (`_corr` columns), haemoglobin, haematocrit, RBC, WBC, differential count, albumin, globulin, creatinine, APTT/PT/INR, potassium, magnesium, calcium.
- **`rescale_log` sheet:** every corrected laboratory value, with record, instance, original and corrected value.
- Parses admission, symptom-onset, birth and discharge dates.

### 3. `3._merging_g18_and_g25.R`: harmonise and merge the three CRF generations

- **In:** `output/02_redcap_cleaned_calibrated.xlsx`, `input/g24_long.xlsx`, `input/g18_long.xlsx`
- **Out:** `output/neuro_oncology_crf_merged.xlsx` (sheets `Merged_Data`, `Core_QC`)
- Unit of analysis is the **hospital admission**. Follow-up-only fields are removed; inpatient and discharge KPS/Barthel and `Date Deceased` are kept.
- DB A names are the reference. DB B and DB C fields are mapped onto them: identifiers, dates, symptoms, history, lifestyle, neurological examination, GCS, laboratory, imaging, diagnosis, treatment, discharge.
- Information that only exists as free text in the older CRFs is kept as **legacy summary columns**, e.g. `Past History Summary`, `Neurological Deficit Summary`, `CT Scan Summary`, `MRI Summary`, `Surgery Summary`, `Radiation Therapy Summary`, `Chemotherapy Summary`, `Treatment Plan`, `Onset_raw` / `Onset_days`.
- Medical record numbers are standardised (digits only, padded to 8).
- GCS is rebuilt as an `E V M` string (`Alertness`) and as separate components.
- **Episode linkage:** `Episode_Admission_Date` = `Date of Admission`, or `Date of Initial Admission` for DB B/C. `Harmonized_Instance` numbers each patient's admissions chronologically across all three CRFs. The original REDCap instance is kept as `Source_Instance`.
- **QC:** column-type audit, patients with several records, possible duplicate admissions (same MRN + same date), completeness of core variables per CRF.

### 4. `4._coding_the_diagnosis.R`: diagnosis coding

- **In:** `output/neuro_oncology_crf_merged.xlsx` · **Out:** `output/crf_merged_coded.xlsx` (sheets `Data`, `site_qc`, `coding_qc`), the **data master**
- `dx_text_all`: all diagnosis fields of an admission in one text; `dx_text_clean` is the lower-case version.
- **Diagnosis flags (0/1),** matched with English and Indonesian spellings:
  - primary CNS tumours: glioblastoma, astrocytoma, oligodendroglioma, glioma (family), meningioma, ependymoma, PCNSL, schwannoma, pituitary adenoma, craniopharyngioma, cavernoma, hemangioblastoma, medulloblastoma, chordoma, germinoma, pineoblastoma, pineocytoma, neurocytoma, SFT/HPC, neurofibroma
  - secondary: brain metastasis, spinal metastasis, MESCC, leptomeningeal metastasis, metastasis (site not stated)
  - complications / comorbidity: pneumonia, sepsis, hydrocephalus, brain abscess, meningitis, encephalitis, stroke, DVT, pulmonary embolism, AKI
- **Wording flags:** `dx_uncertain` (susp., DD, r/o, probable, ?) and `dx_negation_or_history` (no metastasis, riwayat, history of).
- **Site:** `dx_site` = Brain / Spine / Brain + Spine / Unspecified. Tumours that occur in both (meningioma, schwannoma, ependymoma, hemangioblastoma) need an explicit location word.
- **Origin:** `dx_origin` = Primary / Secondary / Primary + Secondary.
- `dx_all`: readable list of all coded diagnoses.
- `coding_qc` compares the coding with `Tumor Coding` 1–6 from CRF 2024-2025.

### 5. `5._NO_Data_Merging.R`: NO Data Log (histopathology and molecular)

- **In:** `input/NO Data Log.xlsx` · **Out:** `output/NO_data_merged_harmonized.xlsx`
- Reads the *Prospective* sheet and the *Retrospective* sheet (header row found automatically by `MR Number`).
- Harmonises both onto one schema: histopathology and WHO grade, molecular markers (Ki-67, GFAP, IDH1/2 by IHC/RFLP/sequencing, MGMT by IHC/qPCR/MSP, ATRX, p53), blood count and biochemistry, tumour location and involvement, midline shift and herniation, tumour size before and after surgery, chemo- and radiotherapy, discharge, follow-up.
- `followup_definition` records that the Retrospective follow-up is a single (July) follow-up, not necessarily the last follow-up or death.
- Repeated medical record numbers are **flagged, not removed** (`repeated_mr`, `record_sequence`) and classified (different sample, different admission, different histology, or possible duplicate).
- **Sheets:** `NO_data_merged`, `duplicate_MR`, `duplicate_classification`, `duplicate_detail`, `missingness`, `type_check`.

---

## Data requests

**To request data, contact me on WhatsApp: [+62859106790585](https://wa.me/62859106790585)**

Please include:
- the research question or purpose and the ethics approval;
- the population (diagnosis, period, first or all admissions);
- the variables needed and their timepoint (admission, discharge);
- whether identifiers (name, medical record number, birth date) are really needed.

### Types of extract delivered so far

| Population | Contents |
|---|---|
| All admissions up to a cut-off date | Full coded database; summary per CRF; admissions without a date and implausible dates listed separately. |
| Glioma (all admissions of glioma patients) | Demographics, laboratory, tumour size and location, extent of resection, KPS, histology and grade, IDH and 1p/19q, radio- and chemotherapy, outcome; plus histology and molecular markers from the NO Data Log. |
| MESCC (first admission per patient) | Worst MRC motor grade (0–2 / 3–4 / 5), pneumonia and sepsis, spinal level, vital signs, KPS, past history, laboratory and treatment. |
| Brain metastasis, admitted 2022–2025 | 33 variables in sections A–H (demographics, symptoms, past history, clinical/functional status, cognitive function, CT/MRI, diagnosis, therapy). |

### What every extract contains
- **Data:** one row per admission (or per patient, if requested).
- **Codebook / variable check:** where each variable comes from and how complete it is.
- **Completeness / missingness:** % filled, overall and per CRF generation.
- **Excluded:** admissions outside the request, with the reason.

### How a request is handled
1. Agree on population, variables and timepoints.
2. Write a request script from the template; every extract is reproducible.
3. Check variable matching, completeness and exclusions.
4. Remove identifiers the request does not need.
5. Deliver the workbook and log the request.

---

## Conventions

| Topic | Convention |
|---|---|
| Patient key | `Medical Record Number`: digits only, left-padded to 8 characters. `Record ID` exists only in CRF 2025+. |
| Admission key | `Medical Record Number` + `Harmonized_Instance` (chronological across all CRFs). |
| Admission date | `Episode_Admission_Date` = `Date of Admission` (DB A), or `Date of Initial Admission` (DB B/C). |
| Missing data | Blank = not recorded. Script 2 is the only place that fills blanks: checkbox fields → 0, and smoking, papilledema ("Unknown" too) and sensory deficits → "No". |
| Timepoints | KPS and Barthel: `(0-100)` = admission; `at discharge` = discharge. |
| Reading the master | Always `read_excel(..., guess_max = 1e6)`. DB A rows come first, and with the default guess, readxl drops DB B/C text. |
| Raw data | `input/` files are never overwritten. |

---

## Open issues (code review, 30 Nov 2026)

| # | Script | Issue | Effect | Fix |
|---|---|---|---|---|
| 1 | 3 | `merged_main` is used but never built (`bind_rows()` of the three databases is missing) | Fails in a fresh R session | Add `merged_main <- bind_rows(dba_final, dbb_final, dbc_final)` before the instance section |
| 2 | 3 | `final_type_check` is not recalculated after the 47A fixes | `stop()` can fire on conflicts that were already fixed | Recalculate after re-harmonising |
| 3 | 3 | DB A paresis/seizure summaries look for `"checked"`, but script 2 already turned them into 0/1 | `Paresis/Paralysis (summary)` and `Seizure (summary)` empty for DB A | Use `Paresis_paralysis` / `Seizure_Awareness` from script 2 |
| 4 | 3 | DB B `Other Interpretation` (MRI interpretation) not in `legacy_keep` | DB B MRI interpretation lost | Add it to `legacy_keep` |
| 5 | 4 | `read_excel()` uses the default `guess_max = 1000` | Pre-2024-only columns (e.g. `CT Scan Summary`, `MRI Summary`, `Past History Summary`) probably emptied | `read_excel(output_file, guess_max = 1e6)` |
| 6 | 4 | `dx_uncertain` / `dx_negation_or_history` are not applied to the flags | "susp. metastasis", "DD glioma vs metastasis", "no metastasis" still coded 1 | Decide a rule; at least review flagged rows |
| 7 | 2 | Date parsing `"%d/%m/%Y %H:%M:%S"` turns text dates without a time into NA | Possible loss of dates | Drop section 18 (script 3 parses dates) |
| 8 | 2 | Temperature, BMI and BSA use `as.numeric()` | Comma decimals (`36,5`) become NA | Use `to_num()` |
| 9 | 2 | Calcium > 5 divided by 10 | Total calcium in mg/dL looks like ionised calcium | Review `rescale_log` |
| 10 | Request: glioma | Glioma selection by `Record ID`, which is NA for DB B/C; `Instance` was renamed | All DB B/C rows join; script stops at `Instance` | Select by medical record number; use `Source_Instance` / `Harmonized_Instance` |
| 11 | Request: glioma / 5 | `codeletion_1p19q` not carried by script 5 | 1p/19q missing from the molecular supplement | Add it to both harmonised sheets in script 5 |
| 12 | Request: MESCC | `distinct()` on a missing MRN keeps only one patient without an MRN | Patients without an MRN lost | Filter or handle missing MRN |

---

## Data protection

The master database and most extracts contain names, medical record numbers and birth dates.

- Keep `input/` and `output/` out of shared drives and version control.
- Share an extract only with the approved requester, and only the variables the approved request needs.
- Remove `patient_name`, `mrn`, `record_id` and `birth_date` (or replace them with a study ID) when the analysis does not need them.
