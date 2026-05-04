#' #' Process Raw NID Data for a Single Facility
#' #'
#' #' This function reads raw NID data in one of six country formats (Nigeria,
#' #' Tanzania, Malawi, Ethiopia, Kenya, or a generic standard format),
#' #' applies format‑specific cleaning, creates common diagnostic indicators,
#' #' and optionally writes two CSV files to a `datawarehouse` directory.
#' #'
#' #' The function is robust to missing columns: any required column that is not
#' #' present in the input data will be added as `NA` with a warning.
#' #'
#' #' @param data A data frame containing the raw NID records.
#' #' @param format Character string specifying the data format. One of
#' #'   `"ng"`, `"tz"`, `"mw"`, `"et"`, `"ke"`, or `"standard"`.
#' #' @param install_date Optional. A Date object or character string in
#' #'   `"YYYY-MM-DD"` format. If provided, the `in_rec_typ` column is set to 1
#' #'   for admissions before this date and 2 for admissions on or after.
#' #' @param output_dir Optional path to a directory where the processed data
#' #'   will be written. If `NULL`, the data is only returned. The directory
#' #'   `datawarehouse` will be created inside `output_dir` if it doesn't exist.
#' #' @param exclude_low_admissions Logical. If `TRUE`, facilities with fewer
#' #'   than 10 total admissions are removed. Default `FALSE` (not recommended
#' #'   for a single facility).
#' #'
#' #' @return A data frame with the processed NID data (final version). The
#' #'   intermediate raw dataset is returned invisibly if written to disk.
#' #' @export
#' #'
#' #' @importFrom dplyr %>% mutate case_when if_else select across all_of any_of rowwise
#' #' @importFrom tidyr replace_na
#' #' @importFrom lubridate year as.Date
#' #' @importFrom stringr str_detect str_c
#' #' @importFrom data.table as.data.table
#' process_nid_data <- function(data,
#'                              format = c("ng", "tz", "mw", "et", "ke", "standard"),
#'                              install_date = NULL,
#'                              output_dir = NULL,
#'                              exclude_low_admissions = FALSE) {
#'   
#'   format <- match.arg(format)
#'   
#'   # Step 1: Format‑specific preprocessing (no derived variables yet)
#'   processed <- switch(
#'     format,
#'     ng = preprocess_standard(data, country = "Nigeria"),
#'     tz = preprocess_standard(data, country = "Tanzania"),
#'     mw = preprocess_standard(data, country = "Malawi"),
#'     et = preprocess_standard(data, country = "Ethiopia"),
#'     ke = preprocess_kenya(data),
#'     standard = preprocess_standard(data, country = "Other")
#'   )
#'   
#'   # Step 2: Add derived diagnostic variables (common to standard formats)
#'   # Kenya already has its own derived variables from preprocess_kenya
#'   if (format != "ke") {
#'     cat('   Adding derived diagnostic variables to the formatted facility data', sep = '\n')
#'     processed <- add_derived_diagnostic_vars(processed)
#'     cat('   ....derived diagnostic variables successfully added to the formatted facility data', sep = '\n')
#'     cat(' ', sep = '\n')
#'   }
#'   
#'   # Step 3: Write the intermediate "raw" dataset (overall_raw_nid.csv)
#'   if (!is.null(output_dir)) {
#'     cat('   Writing the facility raw NID file to datawarehouse folder ', sep = '\n')
#'     raw_dir <- file.path(output_dir, "datawarehouse")
#'     if (!dir.exists(raw_dir)) dir.create(raw_dir, recursive = TRUE)
#'     write.csv(processed, file.path(raw_dir, "facility_raw_nid_data.csv"),
#'               row.names = FALSE)
#'   }
#'   
#'   # Step 4: Complete the remaining common processing
#'   processed <- common_processing(processed, install_date, exclude_low_admissions)
#'   
#'   # Step 5: Write the final dataset (overall_nid_for_nestit.csv)
#'   if (!is.null(output_dir)) {
#'     cat('   Writing the facility NID file to datawarehouse folder ', sep = '\n')
#'     final_dir <- file.path(output_dir, "datawarehouse")
#'     if (!dir.exists(final_dir)) dir.create(final_dir, recursive = TRUE)
#'     write.csv(processed, file.path(final_dir, "facility_nid_data.csv"),
#'               row.names = FALSE)
#'   }
#'   
#'   invisible(processed)
#' }
#' 
#' # =============================================================================
#' # Helper: Standard format (Nigeria, Tanzania, Malawi, Ethiopia, Other)
#' # =============================================================================
#' #' Preprocess data in the standard NID format
#' #'
#' #' This function selects the required columns, converts dates, and adds a country
#' #' column. Any missing required columns are added as `NA` with a warning.
#' #'
#' #' @param data Input data frame
#' #' @param country Character string naming the country (e.g., "Nigeria", "Other")
#' #' @return A data frame with standard column set and a `country` column
#' 
#' preprocess_standard <- function(data, country) {
#'   cat('   Loading and formatting facility data into the standard NID format', sep = '\n')
#'   # Define the exact column set expected for standard NID
#'   required_cols <- c(
#'     "in_recid", "in_sex", "in_facid", "in_frm_dt", "in_doa", "in_dis_dod", "in_dob",
#'     "in_dis_stat", "in_bwt", "in_bwt_doc", "in_bloc",
#'     "in_admwt", "in_admwt_doc", "in_rec_typ", "in_dis_ref",
#'     "in_tob", "in_toa", "in_cp_stdt_1",
#'     "in_cp_sttm_1", "in_cp_endt_1", "in_cp_entm_1",
#'     "in_admreas_1", "in_admreas_2", "in_admreas_3",
#'     "in_dx_prim_1", "in_dx_prim_2", "in_dx_prim_3",
#'     "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
#'     "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
#'     "in_dx_sec_1", "in_dx_sec_2", "in_dx_sec_3",
#'     "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
#'     "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
#'     "in_tmp_adm_doc", "in_tmp_adm_cel",
#'     "in_tmp_lo_doc", "in_tmp_lo_cel",
#'     "in_glu_adm_doc", "in_o2_satur_adm_doc",
#'     "in_cp_admin", "in_o2_lo", "in_o2_lo_doc", "in_o2_admin", "in_rds",
#'     "in_pt_admin", "in_bil_doc", "in_bil_hi", "in_bil_hi_doc",
#'     "in_csf_doc", "in_bld_doc", "in_abx_admin",
#'     "in_bmlk_stdt", "in_fed_dis", "in_dis_wt",
#'     "in_aed_admin", "in_iv_admin", "in_kmc_admin", "in_kmc_stdt", "in_kmc_endt",
#'     "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
#'     "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3",
#'     "in_o2_satur_adm", "in_tx_admin"
#'   )
#'   
#'   # Identify missing columns and add them as NA
#'   missing_cols <- setdiff(required_cols, names(data))
#'   if (length(missing_cols) > 0) {
#'     warning("The following required columns are missing and will be added as NA: ",
#'             paste(missing_cols, collapse = ", "))
#'     for (col in missing_cols) {
#'       data[[col]] <- NA
#'     }
#'   }
#'   
#'   # Select only the columns we need (use any_of to avoid errors if some are still missing)
#'   data <- data %>%
#'     dplyr::select(dplyr::any_of(required_cols))
#'   
#'   # Convert date columns (if they exist)
#'   date_cols <- intersect(c("in_frm_dt", "in_doa", "in_dis_dod", "in_dob"), names(data))
#'   for (col in date_cols) {
#'     data[[col]] <- as.Date(data[[col]], format = "%Y-%m-%d")
#'   }
#'   
#'   # Add country column
#'   data$country <- country
#'   cat('   ....Facility data successfully formatted', sep = '\n')
#'   cat(' ', sep = '\n')
#'   
#'   return(data)
#'   
#' }
#' 
#' # =============================================================================
#' # Helper: Kenya format (full replication of original Kenya block)
#' # =============================================================================
#' #' Preprocess data from Kenya (special string‑based diagnosis detection)
#' #'
#' #' This function applies the original Kenya‑specific cleaning and derivation.
#' #' It already creates all derived variables (`respdist2`, `in_sep_dash`, etc.)
#' #' and returns a data frame compatible with the common processing step.
#' #'
#' #' @param data Raw Kenya NID data frame
#' #' @return A processed data frame with standard column names and derived indicators
#' preprocess_kenya <- function(data) {
#'   cat('   Loading and formatting facility data into the standard NID format', sep = '\n')
#'   # --- Step 1: Select columns and rename to standard names ---
#'   ke_raw_nid <- data %>%
#'     dplyr::select(
#'       id, child_sex, hosp_id, date_today, date_adm, date_discharge, date_of_birth,
#'       t_birth, t_adm, cpap_start, cpap_start_time, cpap_stop, cpap_end_time,
#'       outcome, birth_wt, bba,
#'       primary_disch_diagnosis, disch_diag_1, disch_diag_2, disch_diag_3, disch_diag_4, disch_diag_5,
#'       other_discharge_diag_1, other_discharge_diag_2, other_discharge_diag_3, other_discharge_diag_4, 
#'       other_discharge_diag_5, other_discharge_diag_unlisted,
#'       pry_adm_diag, adm_diag_1, adm_diag_2, adm_diag_3, other_admission_diag_1, other_admission_diag_2,
#'       other_admission_diag_3, other_admission_diag_4, other_admission_diag_5,
#'       temperature_degrees_celciu, lowest_temperature,
#'       glucose, oxygen_saturation_measured,
#'       cpap, oxygen_admin, lowest_oxygen_saturation,
#'       grunting, indrawing,
#'       phototherapy, photo_therapy_on_any_other, bilirubin, in_bil_hi, bilirubin_hi_unit,
#'       lp, blood_culture_ordered, blood_culture_result, pen, genta, amp,
#'       amikacin, ceftr, cefta, discharge_weight,
#'       phenobarb, fluid_feed_monitoring_chart,
#'       k_mother_care,
#'       oxygen_saturation,
#'       exchange_transfusion
#'     )
#'   
#'   # Rename columns to standard NID names
#'   new_names <- c(
#'     in_recid = "id", in_sex = "child_sex", in_frm_dt = "date_today",
#'     in_doa = "date_adm", in_dis_dod = "date_discharge",
#'     in_bwt = "birth_wt", in_dob = "date_of_birth",
#'     in_tmp_adm_cel = "temperature_degrees_celciu",
#'     in_glu_adm_doc = "glucose", in_o2_satur_adm_doc = "oxygen_saturation_measured",
#'     in_cp_admin = "cpap", in_o2_admin = "oxygen_admin",
#'     in_bil_doc = "bilirubin",
#'     in_dis_wt = "discharge_weight", in_kmc_admin = "k_mother_care",
#'     in_o2_satur_adm = "oxygen_saturation",
#'     in_tmp_lo_cel = "lowest_temperature",
#'     in_o2_lo = "lowest_oxygen_saturation",
#'     in_cp_stdt_1 = "cpap_start",
#'     in_cp_sttm_1 = "cpap_start_time",
#'     in_cp_endt_1 = "cpap_stop",
#'     in_cp_entm_1 = "cpap_end_time",
#'     in_bld_doc = "blood_culture_result"
#'   )
#'   ke_raw_nid <- dplyr::rename(ke_raw_nid, dplyr::all_of(new_names))
#'   
#'   # --- Add missing columns and handle facility IDs ---
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_facid = NA, .after = 1)
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_facid = dplyr::case_when(
#'         hosp_id == "hosp1" ~ 272,
#'         hosp_id == "hosp8" ~ 241,
#'         hosp_id == "hosp9" ~ 244,
#'         hosp_id == "hosp12" ~ 240,
#'         hosp_id == "hosp11" ~ 251,
#'         hosp_id == "hosp2" ~ 252,
#'         hosp_id == "hosp3" ~ 253,
#'         hosp_id == "hosp7" ~ 255,
#'         hosp_id == "hosp4" ~ 258,
#'         hosp_id == "hosp5" ~ 263,
#'         hosp_id == "hosp6" ~ 271,
#'         hosp_id == "hosp10" ~ 276,
#'         hosp_id == "hosp13" ~ 217,
#'         TRUE ~ NA_integer_
#'       ),
#'       in_dis_ref = NA
#'     )
#'   ke_raw_nid <- ke_raw_nid[!is.na(ke_raw_nid$in_facid), ]
#'   ke_raw_nid$in_facid <- as.integer(ke_raw_nid$in_facid)
#'   
#'   # Ensure in_recid is character
#'   ke_raw_nid$in_recid <- as.character(ke_raw_nid$in_recid)
#'   
#'   # --- Date cleaning ---
#'   ke_raw_nid$in_frm_dt <- ifelse(stringr::str_detect(ke_raw_nid$in_frm_dt, "[:alpha:]"), NA, ke_raw_nid$in_frm_dt)
#'   ke_raw_nid$in_frm_dt <- ifelse(!stringr::str_detect(ke_raw_nid$in_frm_dt, "^20"), NA, ke_raw_nid$in_frm_dt)
#'   ke_raw_nid$in_frm_dt <- as.Date(ke_raw_nid$in_frm_dt, "%Y-%m-%d")
#'   ke_raw_nid$in_doa <- as.Date(ke_raw_nid$in_doa, "%Y-%m-%d")
#'   ke_raw_nid$in_dis_dod <- as.Date(ke_raw_nid$in_dis_dod, "%Y-%m-%d")
#'   ke_raw_nid$in_dob <- as.Date(ke_raw_nid$in_dob, "%Y-%m-%d")
#'   
#'   # Time columns
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_tob = ifelse(t_birth == "-1", NA_character_, t_birth),
#'       in_toa = ifelse(t_adm == "-1", NA_character_, t_adm),
#'       in_cp_sttm_1 = ifelse(in_cp_sttm_1 == "-1", NA_character_, in_cp_sttm_1),
#'       in_cp_entm_1 = ifelse(in_cp_entm_1 == "-1", NA_character_, in_cp_entm_1)
#'     ) %>%
#'     dplyr::mutate(
#'       dplyr::across(c(in_tob, in_toa, in_cp_sttm_1, in_cp_entm_1),
#'                     ~ gsub("[^0-9:]", "", .))
#'     )
#'   
#'   # Outcome mapping
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_dis_stat = NA, .after = "in_dis_dod")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_dis_stat = dplyr::case_when(
#'         outcome %in% c(1, 3, 4) ~ 1,
#'         outcome == 2 ~ 0,
#'         outcome %in% c(-1, NA) ~ -1
#'       )
#'     )
#'   
#'   # Birth weight: convert kg to g if <=10
#'   ke_raw_nid$in_bwt <- ifelse(ke_raw_nid$in_bwt <= 10 & ke_raw_nid$in_bwt >= 0,
#'                               ke_raw_nid$in_bwt * 1000,
#'                               ke_raw_nid$in_bwt)
#'   ke_raw_nid$in_bwt <- as.integer(ke_raw_nid$in_bwt)
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bwt_doc = NA, .after = "in_bwt")
#'   ke_raw_nid$in_bwt_doc <- ifelse(!is.na(ke_raw_nid$in_bwt), 1, 0)
#'   
#'   # Discharge weight
#'   ke_raw_nid$in_dis_wt <- ifelse(ke_raw_nid$in_dis_wt <= 10 & ke_raw_nid$in_dis_wt >= 0,
#'                                  ke_raw_nid$in_dis_wt * 1000,
#'                                  ke_raw_nid$in_dis_wt)
#'   ke_raw_nid$in_dis_wt <- ifelse(ke_raw_nid$in_dis_wt < 0 | is.na(ke_raw_nid$in_dis_wt),
#'                                  NA, ke_raw_nid$in_dis_wt)
#'   ke_raw_nid$in_dis_wt <- as.integer(ke_raw_nid$in_dis_wt)
#'   
#'   # Inborn/Outborn
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bloc = NA, .after = "in_bwt_doc")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_bloc = dplyr::case_when(
#'         bba == 0 ~ 1,
#'         bba == 1 ~ 2,
#'         bba %in% c(-1, NA) ~ -1
#'       )
#'     )
#'   
#'   # ----- String detection for discharge diagnoses (primary and secondary) -----
#'   # Define keyword lists (same as original Kenya script)
#'   congenital_strings <- tolower(c("Congenital malformation|malformations|Down syndrome|Spina bifida|Cleft|
#'                                 Cleft palate|Cleft lip|Talipes equinovarus|
#'                                 CTEV|congenital anomalies|Hydrocephalus|Cerebral palsy|
#'                                 Bell palsy|Facial palsy|hernia|Hypermobility|
#'                                 congenital anemias|Anencephaly|Encephalocele|Microcephaly|
#'                                 hydrocephalus|Spinal dysraphism|glaucoma|Choanal|atresia|
#'                                 underdevelopment|Agenesis|laryngomalicia|Ankyloglossia|
#'                                 tracheo oesophageal|fistula|stenosis|Imperforate|Hirschsprung|
#'                                 Hypospadias|deformities|deformity|Polydactyly|extra digits|Omphalocele|
#'                                 Prune belly|Undescended testicle|Cryptorchism|Cryptorchidism|Epispadias|
#'                                 Achondroplasia|Exomphalos|Gastroschisis|Pierre Robin|defect|Q68.2|
#'                                 Impervious|Phocomelia|Macrostomia|developmental anomaly|Patent arterial|
#'                                 clawfoot|prepuce|trisomy|myelomeningocele|dysmorphic|Undescended testicle|
#'                                 Disorders of refraction|Epidermolysis|Cephalocele|Holoprosencephaly|Dandy-Walker|
#'                                 Hyperdontia|macroglossia|Transposition|Coarctation|Cloacal exstrophy|
#'                                 hydronephrosis|Micropenis|agenesis|dysplasia|calcaneovalgus|microcephaly|
#'                                 Malformative disorders|structural anomalies|Autism spectrum|tympanic membrane|
#'                                 bone growth|Hypertrophy of vulva|Oligohydramnios|Macrocheilia|laryngocele|
#'                                 Dextrocardia|Hypoplastic|Bifid|Polysyndactyly|Amelia|Tibial|Aplasia|holoprosencephaly|
#'                                 microphthalmia|Achondroplasia|dysplasias|craniosynostoses|Arthrogryposis|multiplex congenita|
#'                                 Marfan syndrome|Genetically determined|trisomies|Duplications|Turner syndrome| 
#'                                 Dysphasia"))
#'   congenital_strings <- gsub("\\n\\s+", "", congenital_strings)
#'   
#'   prem_lbw_strings <- tolower(c("Other preterm infants|Premature|Preterm newborn|prematurity|
#'                               Preterm spontaneous labour|Preterm delivery|Premature labour|
#'                               premature rapture of membranes|Premature rupture of membranes|
#'                               Extreme immaturity|Extreme prematurity|Preterm labour or delivery|
#'                               preterm infants|low birth weight|KA21|Preterm newborn|
#'                               Small for gestational age|KA20|P05|Fetal growth retardation|Slow fetal growth|
#'                               Other apnoea of newborn|Apnoea prematurity|Necrotizing enterocolitis|
#'                               Necrotizing enterocolitis-NEC|Necrotising enterocolitis|
#'                               Respiratory distress syndrome|Respiratory distress|P22.0|P22.9|KB23.0Z|KB23.Z|
#'                               Newborn RDS|respiratory distress|P22.8|CB00"))
#'   prem_lbw_strings <- gsub("\\n\\s+", "", prem_lbw_strings)
#'   
#'   infections_strings <- tolower(c("Sepsis|Infections|Meningitis|Conjunctivitis|
#'                                Pneumonia|Bronchopneumonia|Septic Pustules|
#'                                syphilis|HIV positive|Aspiration pneumonia|
#'                                tetanus|Candidal stomatitis|Impetigo|infections of skin|
#'                                Pneumonitis|pulmonitis|Hepatitis|dacryocystitis|
#'                                urinary tract infection|Rash|Skin Infection|
#'                                Risk of sepsis|exposure to human immunodeficiency virus(HIV)|
#'                                HIV:Exposed|PMTCT+|Tetanus neonatorum|hepatitis|Skin rashes|
#'                                Streptococcus|Klebsiella pneumoniae|Staphylococcus|NNS|
#'                                Escherichia coli|candidiasis|Varicella without complication|chicken pox|
#'                                pneumonitis|infection of skin|KA60|Acute sinusitis|Infected hydrocele|
#'                                Human immunodeficiency|Bacterial|Rubella|Fungal pneumonia|
#'                                Staphylococcal|cytomegalovirus|tuberculosis|COVID-19-virus|U07.1|
#'                                Rat-bite fevers|Meningococcaemia|Lymphocytic choriomeningitis|
#'                                Erythema infectiosum|Foot and mouth|Scabies|Infectious keratitis|
#'                                keratitis|Bronchiolitis|Herpes simplex|Follicular cysts|septic"))
#'   infections_strings <- gsub("\\n\\s+", "", infections_strings)
#'   
#'   intrapartum_strings <- tolower(c("meconium|Hypoxic ischaemic encephalopathy|P91.6|Soft tissue injury|Shoulder dystocia|
#'                                  birth injury|birth injuries|Cephalhaematoma|Caput Succedaneum|Erb paralysis|Liquor aspiration|
#'                                  aspiration of amniotic fluid|Fracture|dislocation|aspiration syndrome|hyperextension|
#'                                  Birth asphyxia|asphyxia|Birth trauma|aspiration of milk|intraventicular haemorrhage|
#'                                  Erb palsy|Erb paralysis|Traumatic|Obstructed labour|aspiration of blood|Injury|Injuries|cord around neck|
#'                                  malpresentation before labour"))
#'   intrapartum_strings <- gsub("\\n\\s+", "", intrapartum_strings)
#'   
#'   jaundice_strings <- tolower(c("jaundice|hyperbilirubinaemia|bilirubin metabolism|KA87|P59"))
#'   jaundice_strings <- gsub("\\n\\s+", "", jaundice_strings)
#'   
#'   # Replace blanks, 1s, -1s with 77 in discharge diagnosis columns
#'   discharge_dx_cols <- c("disch_diag_1", "disch_diag_2", "disch_diag_3", "disch_diag_4", "disch_diag_5")
#'   other_discharge_dx_cols <- c("other_discharge_diag_1", "other_discharge_diag_2", "other_discharge_diag_3",
#'                                "other_discharge_diag_4", "other_discharge_diag_5", "other_discharge_diag_unlisted")
#'   all_discharge_dx_cols <- c("primary_disch_diagnosis", discharge_dx_cols, other_discharge_dx_cols)
#'   
#'   ke_raw_nid[, all_discharge_dx_cols][ke_raw_nid[, all_discharge_dx_cols] %in% c("", "-1", "1")] <- "77"
#'   for (col in all_discharge_dx_cols) {
#'     ke_raw_nid <- ke_raw_nid %>%
#'       dplyr::mutate(!!rlang::sym(col) := ifelse(nchar(!!rlang::sym(col)) == 1, "77", !!rlang::sym(col)))
#'   }
#'   
#'   # Cascade primary diagnosis
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_dx_prim_1 = NA, .before = "in_tmp_adm_cel")
#'   cascade_primary <- function(df) {
#'     df <- df %>%
#'       dplyr::mutate(
#'         in_dx_prim_2 = dplyr::case_when(
#'           stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'           stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'           stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'           stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'           stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'           TRUE ~ ifelse(primary_disch_diagnosis != "77", 6, NA_real_)
#'         )
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_3 = dplyr::if_else(!is.na(in_dx_prim_2), in_dx_prim_2,
#'                                       dplyr::case_when(
#'                                         stringr::str_detect(tolower(disch_diag_1), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'                                         stringr::str_detect(tolower(disch_diag_1), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'                                         stringr::str_detect(tolower(disch_diag_1), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'                                         stringr::str_detect(tolower(disch_diag_1), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'                                         stringr::str_detect(tolower(disch_diag_1), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'                                         TRUE ~ ifelse(disch_diag_1 != "77", 6, NA_real_)
#'                                       ))
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_4 = dplyr::if_else(!is.na(in_dx_prim_3), in_dx_prim_3,
#'                                       dplyr::case_when(
#'                                         stringr::str_detect(tolower(disch_diag_2), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'                                         stringr::str_detect(tolower(disch_diag_2), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'                                         stringr::str_detect(tolower(disch_diag_2), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'                                         stringr::str_detect(tolower(disch_diag_2), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'                                         stringr::str_detect(tolower(disch_diag_2), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'                                         TRUE ~ ifelse(disch_diag_2 != "77", 6, NA_real_)
#'                                       ))
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_5 = dplyr::if_else(!is.na(in_dx_prim_4), in_dx_prim_4,
#'                                       dplyr::case_when(
#'                                         stringr::str_detect(tolower(disch_diag_3), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'                                         stringr::str_detect(tolower(disch_diag_3), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'                                         stringr::str_detect(tolower(disch_diag_3), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'                                         stringr::str_detect(tolower(disch_diag_3), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'                                         stringr::str_detect(tolower(disch_diag_3), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'                                         TRUE ~ ifelse(disch_diag_3 != "77", 6, NA_real_)
#'                                       ))
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_6 = dplyr::if_else(!is.na(in_dx_prim_5), in_dx_prim_5,
#'                                       dplyr::case_when(
#'                                         stringr::str_detect(tolower(disch_diag_4), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'                                         stringr::str_detect(tolower(disch_diag_4), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'                                         stringr::str_detect(tolower(disch_diag_4), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'                                         stringr::str_detect(tolower(disch_diag_4), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'                                         stringr::str_detect(tolower(disch_diag_4), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'                                         TRUE ~ ifelse(disch_diag_4 != "77", 6, NA_real_)
#'                                       ))
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_7 = dplyr::if_else(!is.na(in_dx_prim_6), in_dx_prim_6,
#'                                       dplyr::case_when(
#'                                         stringr::str_detect(tolower(disch_diag_5), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'                                         stringr::str_detect(tolower(disch_diag_5), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'                                         stringr::str_detect(tolower(disch_diag_5), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'                                         stringr::str_detect(tolower(disch_diag_5), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'                                         stringr::str_detect(tolower(disch_diag_5), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'                                         TRUE ~ ifelse(disch_diag_5 != "77", 6, NA_real_)
#'                                       ))
#'       ) %>%
#'       dplyr::mutate(
#'         in_dx_prim_1 = in_dx_prim_7
#'       ) %>%
#'       dplyr::select(-dplyr::starts_with("in_dx_prim_2"), -dplyr::starts_with("in_dx_prim_3"),
#'                     -dplyr::starts_with("in_dx_prim_4"), -dplyr::starts_with("in_dx_prim_5"),
#'                     -dplyr::starts_with("in_dx_prim_6"), -dplyr::starts_with("in_dx_prim_7"))
#'     return(df)
#'   }
#'   ke_raw_nid <- cascade_primary(ke_raw_nid)
#'   
#'   # Secondary diagnosis
#'   for (i in 1:5) {
#'     col_name <- paste0("other_discharge_diag_", i)
#'     new_col <- paste0("sec_dx_", i)
#'     ke_raw_nid <- ke_raw_nid %>%
#'       dplyr::mutate(
#'         !!new_col := dplyr::case_when(
#'           is.na(!!rlang::sym(col_name)) ~ NA_real_,
#'           !!rlang::sym(col_name) %in% c("0", "77") ~ 77,
#'           stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'           stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'           stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'           stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'           stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'           TRUE ~ 6
#'         )
#'       )
#'   }
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       sec_dx_other = dplyr::case_when(
#'         is.na(other_discharge_diag_unlisted) ~ NA_real_,
#'         other_discharge_diag_unlisted %in% c("0", "77") ~ 77,
#'         stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
#'         stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
#'         stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
#'         stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
#'         stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
#'         TRUE ~ 6
#'       )
#'     )
#'   
#'   sec_dx_cols <- c("sec_dx_1", "sec_dx_2", "sec_dx_3", "sec_dx_4", "sec_dx_5", "sec_dx_other")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::rowwise() %>%
#'     dplyr::mutate(
#'       in_dx_sec_1 = {
#'         pri <- in_dx_prim_1
#'         vals <- dplyr::c_across(dplyr::all_of(sec_dx_cols))
#'         vals_valid <- vals[!is.na(vals) & vals != 77]
#'         vals_valid <- vals_valid[vals_valid != pri]
#'         if (length(vals_valid) > 0) vals_valid[1] else 77
#'       }
#'     ) %>%
#'     dplyr::ungroup() %>%
#'     dplyr::mutate(in_dx_sec_1 = ifelse(in_dx_sec_1 == 77, -1, in_dx_sec_1))
#'   
#'   # String detection for clinical indicators
#'   rds_strings <- tolower(c("Respiratory distress syndrome|Respiratory distress of newborn|P22.0|
#'                          P22.9|KB23.0Z|KB23.Z|Newborn RDS|Other respiratory distress of newborn|
#'                          P22.8|Acute respiratory distress syndrome|CB00|respiratory distress"))
#'   rds_strings <- gsub("\\n\\s+", "", rds_strings)
#'   
#'   sepsis_strings <- tolower(c('Meningitis|Bacterial|Sepsis|Aspiration pneumonia|Septic shock|Pneumonia|Bronchopneumonia|T81.4|
#'                             KA60|Z20.89|Risk of sepsis|Septic Pustules|CA40.0Z|choriomeningitis'))
#'   sepsis_strings <- gsub("\\n\\s+", "", sepsis_strings)
#'   
#'   all_dx_cols <- c('pry_adm_diag', 'adm_diag_1', 'adm_diag_2', 'adm_diag_3',
#'                    'other_admission_diag_1', 'other_admission_diag_2', 'other_admission_diag_3',
#'                    'other_admission_diag_4', 'other_admission_diag_5', all_discharge_dx_cols)
#'   
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       RDS = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(rds_strings, collapse = "|"))))),
#'       respdist2 = ifelse(RDS > 0, 1, NA),
#'       Sepsis = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(sepsis_strings, collapse = "|"))))),
#'       in_sep_dash = ifelse(Sepsis > 0, 1, NA),
#'       Jaundice_anytime = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(jaundice_strings, collapse = "|"))))),
#'       jaund = ifelse(Jaundice_anytime > 0, 1, NA),
#'       Jaundice_at_discharge = rowSums(dplyr::across(dplyr::all_of(all_discharge_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(jaundice_strings, collapse = "|"))))),
#'       pathological_jaund = ifelse(Jaundice_at_discharge > 0, 1, NA)
#'     )
#'   
#'   # Add columns that are present in standard NID but not in Kenya
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_rds = NA, .after = "in_o2_admin")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_rds = dplyr::case_when(
#'         indrawing %in% c(2, 3) | grunting == 1 ~ 1,
#'         (indrawing == 1 & grunting == 0) | (indrawing == -1 & grunting == 0) |
#'           (indrawing == 1 & grunting == -1) | (indrawing == 1 & is.na(grunting)) |
#'           (is.na(indrawing) & grunting == 0) ~ 0,
#'         (indrawing == -1 & grunting == -1) | (is.na(indrawing) & grunting == -1) |
#'           (indrawing == -1 & is.na(grunting)) ~ -1
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_pt_admin = NA, .after = "in_rds")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_pt_admin = dplyr::case_when(
#'         phototherapy == 1 | photo_therapy_on_any_other == 1 ~ 1,
#'         (phototherapy == 2 & photo_therapy_on_any_other == 2) |
#'           (phototherapy == 2 & is.na(photo_therapy_on_any_other)) |
#'           (is.na(phototherapy) & photo_therapy_on_any_other == 2) ~ 0
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_csf_doc = NA, .after = "in_bil_hi")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_csf_doc = dplyr::case_when(
#'         lp == 1 ~ 3,
#'         lp == 0 ~ 0,
#'         lp == -1 ~ -1
#'       )
#'     )
#'   
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_bld_doc = dplyr::case_when(
#'         in_bld_doc == 0 ~ 1,
#'         in_bld_doc == 1 ~ 2,
#'         in_bld_doc == -1 ~ 3
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_abx_admin = NA, .after = "in_bld_doc")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_abx_admin = dplyr::case_when(
#'         pen == 1 | genta == 1 | ceftr == 1 | amikacin == 1 | cefta == 1 | amp == 1 ~ 1,
#'         pen == 0 & genta == 0 & ceftr == 0 & amikacin == 0 & cefta == 0 & amp == 0 ~ 0
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_iv_admin = NA, .before = "in_kmc_admin")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_iv_admin = dplyr::case_when(
#'         fluid_feed_monitoring_chart == 1 ~ 1,
#'         fluid_feed_monitoring_chart == 2 ~ 0
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_aed_admin = NA, .before = "in_iv_admin")
#'   ke_raw_nid$in_aed_admin <- ifelse(ke_raw_nid$phenobarb == 1, 1, 0)
#'   
#'   # Bilirubin unit conversion (micromol/L to mg/dL)
#'   ke_raw_nid <- data.table::as.data.table(ke_raw_nid) %>%
#'     dplyr::mutate(
#'       bilirubin_hi_unit_label = dplyr::case_when(
#'         bilirubin_hi_unit == 1 ~ "micromol/l",
#'         bilirubin_hi_unit == 2 ~ "mg/dl",
#'         bilirubin_hi_unit == -1 ~ NA_character_
#'       )
#'     ) %>%
#'     dplyr::mutate(
#'       in_bil_hi_standard = dplyr::case_when(
#'         !is.na(in_bil_hi) & in_bil_hi >= 0 &
#'           !is.na(bilirubin_hi_unit_label) & grepl("micromol/l", tolower(bilirubin_hi_unit_label)) ~ in_bil_hi / 17.1,
#'         !is.na(in_bil_hi) & in_bil_hi >= 0 &
#'           grepl("mg/dl", tolower(bilirubin_hi_unit_label)) ~ as.numeric(in_bil_hi),
#'         TRUE ~ NA_real_
#'       )
#'     ) %>%
#'     dplyr::select(-in_bil_hi, -bilirubin_hi_unit_label) %>%
#'     dplyr::rename(in_bil_hi = in_bil_hi_standard)
#'   
#'   # Add in_tmp_lo_doc and in_o2_lo_doc
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_tmp_lo_doc = NA, .after = "in_tmp_adm_cel")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_tmp_lo_doc = dplyr::case_when(
#'         !is.na(in_tmp_lo_cel) & in_tmp_lo_cel != -1 ~ 1,
#'         is.na(in_tmp_lo_cel) | in_tmp_lo_cel == -1 ~ 0
#'       )
#'     )
#'   
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_o2_lo_doc = NA, .after = "in_cp_admin")
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::mutate(
#'       in_o2_lo_doc = dplyr::case_when(
#'         !is.na(in_o2_lo) & in_o2_lo != -1 ~ 1,
#'         is.na(in_o2_lo) | in_o2_lo == -1 ~ 0
#'       )
#'     )
#'   
#'   # Add requires_exch_transfusion and in_tx_admin
#'   ke_raw_nid$requires_exch_transfusion <- NA
#'   ke_raw_nid$in_tx_admin <- ifelse(ke_raw_nid$pathological_jaund == 1 & ke_raw_nid$exchange_transfusion == 1, 2, NA)
#'   
#'   # Add missing columns that are in standard NID
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_tmp_adm_doc = NA, .before = "in_tmp_adm_cel")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bmlk_stdt = "-999", in_fed_dis = -999, .after = "in_abx_admin")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_admwt = as.integer(-999), .after = "in_bwt")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_admwt_doc = as.integer(-999), .after = "in_bwt_doc")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_rec_typ = as.integer(-999), .after = "in_bloc")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_kmc_stdt = NA, .after = "in_bwt_doc")
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, in_kmc_endt = NA, .after = "in_bwt_doc")
#'   
#'   # Set requires_phototherapy = jaund
#'   ke_raw_nid$requires_phototherapy <- ke_raw_nid$jaund
#'   
#'   # Remove temporary columns
#'   ke_raw_nid <- ke_raw_nid %>%
#'     dplyr::select(-c(
#'       hosp_id, primary_disch_diagnosis, outcome, bba, t_birth, t_adm,
#'       disch_diag_1, disch_diag_2, disch_diag_3, disch_diag_4, disch_diag_5,
#'       other_discharge_diag_1, other_discharge_diag_2, other_discharge_diag_3,
#'       other_discharge_diag_4, other_discharge_diag_5, other_discharge_diag_unlisted,
#'       pry_adm_diag, adm_diag_1, adm_diag_2, adm_diag_3,
#'       other_admission_diag_1, other_admission_diag_2, other_admission_diag_3,
#'       other_admission_diag_4, other_admission_diag_5,
#'       grunting, indrawing, phototherapy, photo_therapy_on_any_other, phenobarb,
#'       blood_culture_ordered, lp, cefta, ceftr, genta, amikacin, amp, pen,
#'       fluid_feed_monitoring_chart,
#'       Jaundice_anytime, RDS, Sepsis, bilirubin_hi_unit, Jaundice_at_discharge,
#'       sec_dx_1, sec_dx_2, sec_dx_3, sec_dx_4, sec_dx_5, sec_dx_other,
#'       exchange_transfusion
#'     ))
#'   
#'   # Add country
#'   ke_raw_nid <- tibble::add_column(ke_raw_nid, country = "Kenya", .after = "in_facid")
#'   cat('   ....Facility data successfully formatted', sep = '\n')
#'   cat(' ', sep = '\n')
#'   
#'   return(ke_raw_nid)
#'   
#' }
#' 
#' # =============================================================================
#' # Helper: Add derived diagnostic variables (common to standard formats)
#' # =============================================================================
#' #' Add derived diagnostic variables for standard NID data
#' #'
#' #' This function creates variables such as `respdist2`, `in_sep_dash`, `jaund`,
#' #' `pathological_jaund`, `requires_phototherapy`, and `requires_exch_transfusion`
#' #' based on the original numeric codes. It safely handles missing columns by
#' #' adding them as `NA` with a warning.
#' #'
#' #' @param data A data frame from `preprocess_standard`
#' #' @return A data frame with added derived variables and removed original diagnostic columns
#' add_derived_diagnostic_vars <- function(data) {
#'   
#'   # Ensure all needed columns exist; if not, create them with NA
#'   needed_cols <- c("in_admreas_1", "in_admreas_2", "in_admreas_3", "in_rds",
#'                    "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
#'                    "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
#'                    "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
#'                    "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
#'                    "in_dx_prim_1", "in_dx_prim_2", "in_dx_prim_3",
#'                    "in_dx_sec_1", "in_dx_sec_2", "in_dx_sec_3",
#'                    "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
#'                    "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3")
#'   
#'   for (col in needed_cols) {
#'     if (!col %in% names(data)) {
#'       warning("Column '", col, "' not found. Adding as NA.")
#'       data[[col]] <- NA
#'     }
#'   }
#'   
#'   data <- data %>%
#'     dplyr::mutate(
#'       respdist2 = ifelse(
#'         (in_admreas_1 == 5 | in_admreas_2 == 5 | in_admreas_3 == 5) |
#'           (in_rds == 1) |
#'           (in_dx_prim_prem_1 == 1 | in_dx_prim_prem_2 == 1 | in_dx_prim_prem_3 == 1) |
#'           (in_dx_sec_prem_1 == 1 | in_dx_sec_prem_2 == 1 | in_dx_sec_prem_3 == 1),
#'         1, NA_real_
#'       ),
#'       in_sep_dash = ifelse(
#'         (in_admreas_1 == 19 | in_admreas_2 == 19 | in_admreas_3 == 19) |
#'           (in_dx_prim_if_1 %in% 1:5 | in_dx_prim_if_1 == 9) |
#'           (in_dx_prim_if_2 %in% 1:5 | in_dx_prim_if_2 == 9) |
#'           (in_dx_prim_if_3 %in% 1:5 | in_dx_prim_if_3 == 9) |
#'           (in_dx_sec_if_1 %in% 1:5 | in_dx_sec_if_1 == 9) |
#'           (in_dx_sec_if_2 %in% 1:5 | in_dx_sec_if_2 == 9) |
#'           (in_dx_sec_if_3 %in% 1:5 | in_dx_sec_if_3 == 9),
#'         1, NA_real_
#'       ),
#'       jaund = ifelse(
#'         (in_admreas_1 == 9 | in_admreas_2 == 9 | in_admreas_3 == 9) |
#'           (in_dx_prim_1 == 5 | in_dx_prim_2 == 5 | in_dx_prim_3 == 5) |
#'           (in_dx_sec_1 == 5 | in_dx_sec_2 == 5 | in_dx_sec_3 == 5),
#'         1, NA_real_
#'       ),
#'       pathological_jaund = ifelse(
#'         (in_dx_prim_1 == 5 | in_dx_prim_2 == 5 | in_dx_prim_3 == 5) |
#'           (in_dx_sec_1 == 5 | in_dx_sec_2 == 5 | in_dx_sec_3 == 5),
#'         1, NA_real_
#'       ),
#'       requires_phototherapy = ifelse(
#'         (in_dx_prim_jnd_1 == 1 | in_dx_prim_jnd_2 == 1 | in_dx_prim_jnd_3 == 1) |
#'           (in_dx_sec_jnd_1 == 1 | in_dx_sec_jnd_2 == 1 | in_dx_sec_jnd_3 == 1),
#'         1, NA_real_
#'       ),
#'       requires_exch_transfusion = ifelse(
#'         (in_dx_prim_jnd_1 == 2 | in_dx_prim_jnd_2 == 2 | in_dx_prim_jnd_3 == 2) |
#'           (in_dx_sec_jnd_1 == 2 | in_dx_sec_jnd_2 == 2 | in_dx_sec_jnd_3 == 2),
#'         1, NA_real_
#'       )
#'     ) %>%
#'     dplyr::select(-dplyr::any_of(c(
#'       "in_admreas_1", "in_admreas_2", "in_admreas_3",
#'       "in_dx_prim_2", "in_dx_prim_3",
#'       "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
#'       "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
#'       "in_dx_sec_2", "in_dx_sec_3",
#'       "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
#'       "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
#'       "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
#'       "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3"
#'     )))
#'   
#'   return(data)
#'   
#' }
#' 
#' # =============================================================================
#' # Helper: Complete common processing (validity, derived variables, etc.)
#' # =============================================================================
#' #' Apply common processing to any NID data frame
#' #'
#' #' This function adds data validity flags, derived indicators (hypoxia,
#' #' confirmed infection, length of stay), handles the installation date,
#' #' filters records, and creates categorical variables.
#' #'
#' #' @param data A processed data frame (either from standard or Kenya pipeline)
#' #' @param install_date Optional installation date
#' #' @param exclude_low_admissions Logical, whether to exclude facilities with <10 admissions
#' #' @return A data frame with additional columns: in_bil_hi_doc, loO2, conf_inf,
#' #'   days_admission, bwcat_new, admwtcat_new, outcome_label, etc.
#' 
#' common_processing <- function(data, install_date, exclude_low_admissions) {
#'   
#'   cat('   Performing other common preprocessing tasks on the Facility data', sep = '\n')
#'   data <- data %>%
#'     dplyr::mutate(
#'       # Validity flags (only bilirubin and O2 keep range checks)
#'       in_bil_hi_doc = dplyr::case_when(
#'         !is.na(in_bil_hi) & in_bil_hi >= 0 & in_bil_hi <= 40 ~ 1,
#'         is.na(in_bil_hi) | in_bil_hi < 0 | in_bil_hi > 40 ~ 0
#'       ),
#'       in_o2_lo_doc = ifelse(!is.na(in_o2_lo) & in_o2_lo >= 50 & in_o2_lo <= 100, 1, 0),
#'       
#'       # REVERTED: simple documentation flags (not range checks)
#'       in_bwt_doc = ifelse(!is.na(in_bwt), 1, 0),
#'       in_tmp_adm_doc = ifelse(!is.na(in_tmp_adm_cel), 1, 0),
#'       in_tmp_lo_doc = ifelse(!is.na(in_tmp_lo_cel), 1, 0),
#'       
#'       # Hypoxia and infection
#'       loO2 = ifelse(in_o2_lo < 90 & in_o2_lo_doc == 1, 1, NA),
#'       conf_inf = ifelse(in_bld_doc == 2 | in_csf_doc == 2, 1, NA),
#'       days_admission = as.numeric(in_dis_dod - in_doa)
#'     )
#'   
#'   # Installation date
#'   if (!is.null(install_date)) {
#'     install_date <- as.Date(install_date)
#'     data$install_date <- install_date
#'     data$in_rec_typ <- ifelse(data$in_doa < install_date, 1, 2)
#'   } else {
#'     data$install_date <- NA
#'   }
#'   
#'   # Filter dates
#'   data <- data %>%
#'     dplyr::filter(lubridate::year(in_doa) >= 2018 & lubridate::year(in_doa) <= lubridate::year(Sys.Date()))
#'   
#'   data$year_month_of_adm <- zoo::as.yearmon(data$in_doa)
#'   
#'   # CORRECTED outcome mapping (original order)
#'   data <- data %>%
#'     dplyr::mutate(
#'       outcome = dplyr::case_when(
#'         in_dis_stat == 0 ~ 1,        # Dead
#'         in_dis_stat == 1 ~ 2,        # Alive
#'         in_dis_stat == -1 ~ 3,       # Not recorded
#'         in_dis_stat == -3 ~ 4,       # Not readable
#'         TRUE ~ 3
#'       ),
#'       outcome_label = factor(
#'         dplyr::case_when(
#'           outcome == 1 ~ "Dead",
#'           outcome == 2 ~ "Alive",
#'           outcome == 3 ~ "Not recorded",
#'           outcome == 4 ~ "Not readable"
#'         ),
#'         levels = c("Dead", "Alive", "Not recorded", "Not readable")
#'       )
#'     )
#'   
#'   # Diagnosis categories
#'   data <- data %>%
#'     dplyr::mutate(
#'       final_diagnosis_primary_cat1 = ifelse(is.na(in_dx_prim_1), -1, in_dx_prim_1),
#'       final_diagnosis_secondary_cat1 = ifelse(is.na(in_dx_sec_1), -1, in_dx_sec_1)
#'     )
#'   
#'   # Installation phase
#'   data <- data %>%
#'     dplyr::mutate(
#'       installation_phase = dplyr::case_when(
#'         !is.na(install_date) & install_date < as.Date("2024-09-01") ~ "Phase I",
#'         !is.na(install_date) & install_date >= as.Date("2024-09-01") ~ "Phase II",
#'         TRUE ~ NA_character_
#'       )
#'     )
#'   if ("in_facid" %in% names(data)) {
#'     data <- data %>%
#'       dplyr::mutate(
#'         installation_phase = dplyr::case_when(
#'           in_facid == 138 ~ "Phase I",
#'           in_facid %in% c(412, 413) ~ "Phase II",
#'           TRUE ~ installation_phase
#'         )
#'       )
#'   }
#'   
#'   # Birth weight and admission weight categories (unchanged)
#'   data <- data %>%
#'     dplyr::mutate(
#'       bwcat_new = dplyr::case_when(
#'         in_bwt >= 400 & in_bwt <= 999 ~ 1,
#'         in_bwt >= 1000 & in_bwt <= 1499 ~ 2,
#'         in_bwt >= 1500 & in_bwt <= 1999 ~ 3,
#'         in_bwt >= 2000 & in_bwt <= 2499 ~ 4,
#'         in_bwt >= 2500 & in_bwt <= 4000 ~ 5,
#'         in_bwt >= 4001 & in_bwt <= 6000 ~ 6,
#'         TRUE ~ 7
#'       ),
#'       bwcat_new = factor(bwcat_new, levels = 1:7,
#'                          labels = c('<1000','1000-1499','1500-1999','2000-2499',
#'                                     '2500-4000','4001+','Not recorded')),
#'       admwtcat_new = dplyr::case_when(
#'         in_admwt >= 400 & in_admwt <= 999 ~ 1,
#'         in_admwt >= 1000 & in_admwt <= 1499 ~ 2,
#'         in_admwt >= 1500 & in_admwt <= 1999 ~ 3,
#'         in_admwt >= 2000 & in_admwt <= 2499 ~ 4,
#'         in_admwt >= 2500 & in_admwt <= 4000 ~ 5,
#'         in_admwt >= 4001 & in_admwt <= 6000 ~ 6,
#'         TRUE ~ 7
#'       ),
#'       admwtcat_new = factor(admwtcat_new, levels = 1:7,
#'                             labels = c('<1000','1000-1499','1500-1999','2000-2499',
#'                                        '2500-4000','4001+','Not recorded'))
#'     )
#'   cat('   ....common preprocessing tasks successfully completed', sep = '\n')
#'   cat(' ', sep = '\n')
#'   
#'   return(data)
#' }
#------------------------------------
# Call the function

# Load the helper functions (now in package)
# source(paste0(getwd(),'/handler_helpers.R'))  # now part of package
# Load the function (if not in a package)
#source("R/process_nid.R")


#' Process Raw NID Data for a Single Facility
#'
#' This function reads raw NID data in one of six country formats (Nigeria,
#' Tanzania, Malawi, Ethiopia, Kenya, or a generic standard format),
#' applies format‑specific cleaning, creates common diagnostic indicators,
#' and optionally writes two CSV files to a `datawarehouse` directory.
#'
#' The function is robust to missing columns: any required column that is not
#' present in the input data will be added as `NA` with a warning.
#'
#' @param data A data frame containing the raw NID records.
#' @param format Character string specifying the data format. One of
#'   `"ng"`, `"tz"`, `"mw"`, `"et"`, `"ke"`, or `"standard"`.
#' @param install_date Optional. A Date object or character string in
#'   `"YYYY-MM-DD"` format. If provided, the `in_rec_typ` column is set to 1
#'   for admissions before this date and 2 for admissions on or after.
#' @param output_dir Optional path to a directory where the processed data
#'   will be written. If `NULL`, the data is only returned. The directory
#'   `datawarehouse` will be created inside `output_dir` if it doesn't exist.
#' @param exclude_low_admissions Logical. If `TRUE`, facilities with fewer
#'   than 10 total admissions are removed. Default `FALSE` (not recommended
#'   for a single facility).
#'
#' @return A data frame with the processed NID data (final version). The
#'   intermediate raw dataset is returned invisibly if written to disk.
#' @export
#'
#' @importFrom dplyr %>% mutate case_when if_else select across all_of any_of rowwise
#' @importFrom tidyr replace_na
#' @importFrom lubridate year as.Date
#' @importFrom stringr str_detect str_c
#' @importFrom data.table as.data.table
process_nid_data <- function(data,
                             format = c("ng", "tz", "mw", "et", "ke", "standard"),
                             install_date = NULL,
                             output_dir = NULL,
                             exclude_low_admissions = FALSE) {
  
  format <- match.arg(format)
  
  # Step 1: Format‑specific preprocessing (no derived variables yet)
  processed <- switch(
    format,
    ng = preprocess_standard(data, country = "Nigeria"),
    tz = preprocess_standard(data, country = "Tanzania"),
    mw = preprocess_standard(data, country = "Malawi"),
    et = preprocess_standard(data, country = "Ethiopia"),
    ke = preprocess_kenya(data),
    standard = preprocess_standard(data, country = "Other")
  )
  
  # Step 2: Add derived diagnostic variables (common to standard formats)
  # Kenya already has its own derived variables from preprocess_kenya
  if (format != "ke") {
    cat('   Adding derived diagnostic variables to the formatted facility data', sep = '\n')
    processed <- add_derived_diagnostic_vars(processed)
    cat('   ....derived diagnostic variables successfully added to the formatted facility data', sep = '\n')
    cat(' ', sep = '\n')
  }
  
  # Step 3: Write the intermediate "raw" dataset (overall_raw_nid.csv)
  if (!is.null(output_dir)) {
    cat('   Writing the facility raw NID file to datawarehouse folder ', sep = '\n')
    raw_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(raw_dir)) dir.create(raw_dir, recursive = TRUE)
    write.csv(processed, file.path(raw_dir, "facility_raw_nid_data.csv"),
              row.names = FALSE)
  }
  
  # Step 4: Complete the remaining common processing
  processed <- common_processing(processed, install_date, exclude_low_admissions)
  
  # Step 5: Write the final dataset (overall_nid_for_nestit.csv)
  if (!is.null(output_dir)) {
    cat('   Writing the facility NID file to datawarehouse folder ', sep = '\n')
    final_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(final_dir)) dir.create(final_dir, recursive = TRUE)
    write.csv(processed, file.path(final_dir, "facility_nid_data.csv"),
              row.names = FALSE)
  }
  
  invisible(processed)
}

# =============================================================================
# Helper: Standard format (Nigeria, Tanzania, Malawi, Ethiopia, Other)
# =============================================================================
#' Preprocess data in the standard NID format
#'
#' This function selects the required columns, converts dates, and adds a country
#' column. Any missing required columns are added as `NA` with a warning.
#'
#' @param data Input data frame
#' @param country Character string naming the country (e.g., "Nigeria", "Other")
#' @return A data frame with standard column set and a `country` column

preprocess_standard <- function(data, country) {
  cat('   Loading and formatting facility data into the standard NID format', sep = '\n')
  # Define the exact column set expected for standard NID
  required_cols <- c(
    "in_recid", "in_sex", "in_facid", "in_frm_dt", "in_doa", "in_dis_dod", "in_dob",
    "in_dis_stat", "in_bwt", "in_bwt_doc", "in_bloc",
    "in_admwt", "in_admwt_doc", "in_rec_typ", "in_dis_ref",
    "in_tob", "in_toa", "in_cp_stdt_1",
    "in_cp_sttm_1", "in_cp_endt_1", "in_cp_entm_1",
    "in_admreas_1", "in_admreas_2", "in_admreas_3",
    "in_dx_prim_1", "in_dx_prim_2", "in_dx_prim_3",
    "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
    "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
    "in_dx_sec_1", "in_dx_sec_2", "in_dx_sec_3",
    "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
    "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
    "in_tmp_adm_doc", "in_tmp_adm_cel",
    "in_tmp_lo_doc", "in_tmp_lo_cel",
    "in_glu_adm_doc", "in_o2_satur_adm_doc",
    "in_cp_admin", "in_o2_lo", "in_o2_lo_doc", "in_o2_admin", "in_rds",
    "in_pt_admin", "in_bil_doc", "in_bil_hi", "in_bil_hi_doc",
    "in_csf_doc", "in_bld_doc", "in_abx_admin",
    "in_bmlk_stdt", "in_fed_dis", "in_dis_wt",
    "in_aed_admin", "in_iv_admin", "in_kmc_admin", "in_kmc_stdt", "in_kmc_endt",
    "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
    "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3",
    "in_o2_satur_adm", "in_tx_admin"
  )
  
  # Identify missing columns and add them as NA
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    warning("The following required columns are missing and will be added as NA: ",
            paste(missing_cols, collapse = ", "))
    for (col in missing_cols) {
      data[[col]] <- NA
    }
  }
  
  # Select only the columns we need (use any_of to avoid errors if some are still missing)
  data <- data %>%
    dplyr::select(dplyr::any_of(required_cols))
  
  # Convert date columns (if they exist)
  date_cols <- intersect(c("in_frm_dt", "in_doa", "in_dis_dod", "in_dob"), names(data))
  for (col in date_cols) {
    data[[col]] <- as.Date(data[[col]], format = "%Y-%m-%d")
  }
  
  # Add country column
  data$country <- country
  cat('   ....Facility data successfully formatted', sep = '\n')
  cat(' ', sep = '\n')
  
  return(data)
  
}

# =============================================================================
# Helper: Kenya format (full replication of original Kenya block)
# =============================================================================
#' Preprocess data from Kenya (special string‑based diagnosis detection)
#'
#' This function applies the original Kenya‑specific cleaning and derivation.
#' It already creates all derived variables (`respdist2`, `in_sep_dash`, etc.)
#' and returns a data frame compatible with the common processing step.
#'
#' @param data Raw Kenya NID data frame
#' @return A processed data frame with standard column names and derived indicators
preprocess_kenya <- function(data) {
  cat('   Loading and formatting facility data into the standard NID format', sep = '\n')
  # --- Step 1: Select columns and rename to standard names ---
  ke_raw_nid <- data %>%
    dplyr::select(
      id, child_sex, hosp_id, date_today, date_adm, date_discharge, date_of_birth,
      t_birth, t_adm, cpap_start, cpap_start_time, cpap_stop, cpap_end_time,
      outcome, birth_wt, bba,
      primary_disch_diagnosis, disch_diag_1, disch_diag_2, disch_diag_3, disch_diag_4, disch_diag_5,
      other_discharge_diag_1, other_discharge_diag_2, other_discharge_diag_3, other_discharge_diag_4, 
      other_discharge_diag_5, other_discharge_diag_unlisted,
      pry_adm_diag, adm_diag_1, adm_diag_2, adm_diag_3, other_admission_diag_1, other_admission_diag_2,
      other_admission_diag_3, other_admission_diag_4, other_admission_diag_5,
      temperature_degrees_celciu, lowest_temperature,
      glucose, oxygen_saturation_measured,
      cpap, oxygen_admin, lowest_oxygen_saturation,
      grunting, indrawing,
      phototherapy, photo_therapy_on_any_other, bilirubin, in_bil_hi, bilirubin_hi_unit,
      lp, blood_culture_ordered, blood_culture_result, pen, genta, amp,
      amikacin, ceftr, cefta, discharge_weight,
      phenobarb, fluid_feed_monitoring_chart,
      k_mother_care,
      oxygen_saturation,
      exchange_transfusion
    )
  
  # Rename columns to standard NID names
  new_names <- c(
    in_recid = "id", in_sex = "child_sex", in_frm_dt = "date_today",
    in_doa = "date_adm", in_dis_dod = "date_discharge",
    in_bwt = "birth_wt", in_dob = "date_of_birth",
    in_tmp_adm_cel = "temperature_degrees_celciu",
    in_glu_adm_doc = "glucose", in_o2_satur_adm_doc = "oxygen_saturation_measured",
    in_cp_admin = "cpap", in_o2_admin = "oxygen_admin",
    in_bil_doc = "bilirubin",
    in_dis_wt = "discharge_weight", in_kmc_admin = "k_mother_care",
    in_o2_satur_adm = "oxygen_saturation",
    in_tmp_lo_cel = "lowest_temperature",
    in_o2_lo = "lowest_oxygen_saturation",
    in_cp_stdt_1 = "cpap_start",
    in_cp_sttm_1 = "cpap_start_time",
    in_cp_endt_1 = "cpap_stop",
    in_cp_entm_1 = "cpap_end_time",
    in_bld_doc = "blood_culture_result"
  )
  ke_raw_nid <- dplyr::rename(ke_raw_nid, dplyr::all_of(new_names))
  
  # --- Add missing columns and handle facility IDs ---
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_facid = NA, .after = 1)
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_facid = dplyr::case_when(
        hosp_id == "hosp1" ~ 272,
        hosp_id == "hosp8" ~ 241,
        hosp_id == "hosp9" ~ 244,
        hosp_id == "hosp12" ~ 240,
        hosp_id == "hosp11" ~ 251,
        hosp_id == "hosp2" ~ 252,
        hosp_id == "hosp3" ~ 253,
        hosp_id == "hosp7" ~ 255,
        hosp_id == "hosp4" ~ 258,
        hosp_id == "hosp5" ~ 263,
        hosp_id == "hosp6" ~ 271,
        hosp_id == "hosp10" ~ 276,
        hosp_id == "hosp13" ~ 217,
        TRUE ~ NA_integer_
      ),
      in_dis_ref = NA
    )
  ke_raw_nid <- ke_raw_nid[!is.na(ke_raw_nid$in_facid), ]
  ke_raw_nid$in_facid <- as.integer(ke_raw_nid$in_facid)
  
  # Ensure in_recid is character
  ke_raw_nid$in_recid <- as.character(ke_raw_nid$in_recid)
  
  # --- Date cleaning ---
  ke_raw_nid$in_frm_dt <- ifelse(stringr::str_detect(ke_raw_nid$in_frm_dt, "[:alpha:]"), NA, ke_raw_nid$in_frm_dt)
  ke_raw_nid$in_frm_dt <- ifelse(!stringr::str_detect(ke_raw_nid$in_frm_dt, "^20"), NA, ke_raw_nid$in_frm_dt)
  ke_raw_nid$in_frm_dt <- as.Date(ke_raw_nid$in_frm_dt, "%Y-%m-%d")
  ke_raw_nid$in_doa <- as.Date(ke_raw_nid$in_doa, "%Y-%m-%d")
  ke_raw_nid$in_dis_dod <- as.Date(ke_raw_nid$in_dis_dod, "%Y-%m-%d")
  ke_raw_nid$in_dob <- as.Date(ke_raw_nid$in_dob, "%Y-%m-%d")
  
  # Time columns
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_tob = ifelse(t_birth == "-1", NA_character_, t_birth),
      in_toa = ifelse(t_adm == "-1", NA_character_, t_adm),
      in_cp_sttm_1 = ifelse(in_cp_sttm_1 == "-1", NA_character_, in_cp_sttm_1),
      in_cp_entm_1 = ifelse(in_cp_entm_1 == "-1", NA_character_, in_cp_entm_1)
    ) %>%
    dplyr::mutate(
      dplyr::across(c(in_tob, in_toa, in_cp_sttm_1, in_cp_entm_1),
                    ~ gsub("[^0-9:]", "", .))
    )
  
  # Outcome mapping
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_dis_stat = NA, .after = "in_dis_dod")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_dis_stat = dplyr::case_when(
        outcome %in% c(1, 3, 4) ~ 1,
        outcome == 2 ~ 0,
        outcome %in% c(-1, NA) ~ -1
      )
    )
  
  # Birth weight: convert kg to g if <=10
  ke_raw_nid$in_bwt <- ifelse(ke_raw_nid$in_bwt <= 10 & ke_raw_nid$in_bwt >= 0,
                              ke_raw_nid$in_bwt * 1000,
                              ke_raw_nid$in_bwt)
  ke_raw_nid$in_bwt <- as.integer(ke_raw_nid$in_bwt)
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bwt_doc = NA, .after = "in_bwt")
  ke_raw_nid$in_bwt_doc <- ifelse(!is.na(ke_raw_nid$in_bwt), 1, 0)
  
  # Discharge weight
  ke_raw_nid$in_dis_wt <- ifelse(ke_raw_nid$in_dis_wt <= 10 & ke_raw_nid$in_dis_wt >= 0,
                                 ke_raw_nid$in_dis_wt * 1000,
                                 ke_raw_nid$in_dis_wt)
  ke_raw_nid$in_dis_wt <- ifelse(ke_raw_nid$in_dis_wt < 0 | is.na(ke_raw_nid$in_dis_wt),
                                 NA, ke_raw_nid$in_dis_wt)
  ke_raw_nid$in_dis_wt <- as.integer(ke_raw_nid$in_dis_wt)
  
  # Inborn/Outborn
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bloc = NA, .after = "in_bwt_doc")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_bloc = dplyr::case_when(
        bba == 0 ~ 1,
        bba == 1 ~ 2,
        bba %in% c(-1, NA) ~ -1
      )
    )
  
  # ----- String detection for discharge diagnoses (primary and secondary) -----
  # Define keyword lists (same as original Kenya script)
  congenital_strings <- tolower(c("Congenital malformation|malformations|Down syndrome|Spina bifida|Cleft|
                                Cleft palate|Cleft lip|Talipes equinovarus|
                                CTEV|congenital anomalies|Hydrocephalus|Cerebral palsy|
                                Bell palsy|Facial palsy|hernia|Hypermobility|
                                congenital anemias|Anencephaly|Encephalocele|Microcephaly|
                                hydrocephalus|Spinal dysraphism|glaucoma|Choanal|atresia|
                                underdevelopment|Agenesis|laryngomalicia|Ankyloglossia|
                                tracheo oesophageal|fistula|stenosis|Imperforate|Hirschsprung|
                                Hypospadias|deformities|deformity|Polydactyly|extra digits|Omphalocele|
                                Prune belly|Undescended testicle|Cryptorchism|Cryptorchidism|Epispadias|
                                Achondroplasia|Exomphalos|Gastroschisis|Pierre Robin|defect|Q68.2|
                                Impervious|Phocomelia|Macrostomia|developmental anomaly|Patent arterial|
                                clawfoot|prepuce|trisomy|myelomeningocele|dysmorphic|Undescended testicle|
                                Disorders of refraction|Epidermolysis|Cephalocele|Holoprosencephaly|Dandy-Walker|
                                Hyperdontia|macroglossia|Transposition|Coarctation|Cloacal exstrophy|
                                hydronephrosis|Micropenis|agenesis|dysplasia|calcaneovalgus|microcephaly|
                                Malformative disorders|structural anomalies|Autism spectrum|tympanic membrane|
                                bone growth|Hypertrophy of vulva|Oligohydramnios|Macrocheilia|laryngocele|
                                Dextrocardia|Hypoplastic|Bifid|Polysyndactyly|Amelia|Tibial|Aplasia|holoprosencephaly|
                                microphthalmia|Achondroplasia|dysplasias|craniosynostoses|Arthrogryposis|multiplex congenita|
                                Marfan syndrome|Genetically determined|trisomies|Duplications|Turner syndrome| 
                                Dysphasia"))
  congenital_strings <- gsub("\\n\\s+", "", congenital_strings)
  
  prem_lbw_strings <- tolower(c("Other preterm infants|Premature|Preterm newborn|prematurity|
                              Preterm spontaneous labour|Preterm delivery|Premature labour|
                              premature rapture of membranes|Premature rupture of membranes|
                              Extreme immaturity|Extreme prematurity|Preterm labour or delivery|
                              preterm infants|low birth weight|KA21|Preterm newborn|
                              Small for gestational age|KA20|P05|Fetal growth retardation|Slow fetal growth|
                              Other apnoea of newborn|Apnoea prematurity|Necrotizing enterocolitis|
                              Necrotizing enterocolitis-NEC|Necrotising enterocolitis|
                              Respiratory distress syndrome|Respiratory distress|P22.0|P22.9|KB23.0Z|KB23.Z|
                              Newborn RDS|respiratory distress|P22.8|CB00"))
  prem_lbw_strings <- gsub("\\n\\s+", "", prem_lbw_strings)
  
  infections_strings <- tolower(c("Sepsis|Infections|Meningitis|Conjunctivitis|
                               Pneumonia|Bronchopneumonia|Septic Pustules|
                               syphilis|HIV positive|Aspiration pneumonia|
                               tetanus|Candidal stomatitis|Impetigo|infections of skin|
                               Pneumonitis|pulmonitis|Hepatitis|dacryocystitis|
                               urinary tract infection|Rash|Skin Infection|
                               Risk of sepsis|exposure to human immunodeficiency virus(HIV)|
                               HIV:Exposed|PMTCT+|Tetanus neonatorum|hepatitis|Skin rashes|
                               Streptococcus|Klebsiella pneumoniae|Staphylococcus|NNS|
                               Escherichia coli|candidiasis|Varicella without complication|chicken pox|
                               pneumonitis|infection of skin|KA60|Acute sinusitis|Infected hydrocele|
                               Human immunodeficiency|Bacterial|Rubella|Fungal pneumonia|
                               Staphylococcal|cytomegalovirus|tuberculosis|COVID-19-virus|U07.1|
                               Rat-bite fevers|Meningococcaemia|Lymphocytic choriomeningitis|
                               Erythema infectiosum|Foot and mouth|Scabies|Infectious keratitis|
                               keratitis|Bronchiolitis|Herpes simplex|Follicular cysts|septic"))
  infections_strings <- gsub("\\n\\s+", "", infections_strings)
  
  intrapartum_strings <- tolower(c("meconium|Hypoxic ischaemic encephalopathy|P91.6|Soft tissue injury|Shoulder dystocia|
                                 birth injury|birth injuries|Cephalhaematoma|Caput Succedaneum|Erb paralysis|Liquor aspiration|
                                 aspiration of amniotic fluid|Fracture|dislocation|aspiration syndrome|hyperextension|
                                 Birth asphyxia|asphyxia|Birth trauma|aspiration of milk|intraventicular haemorrhage|
                                 Erb palsy|Erb paralysis|Traumatic|Obstructed labour|aspiration of blood|Injury|Injuries|cord around neck|
                                 malpresentation before labour"))
  intrapartum_strings <- gsub("\\n\\s+", "", intrapartum_strings)
  
  jaundice_strings <- tolower(c("jaundice|hyperbilirubinaemia|bilirubin metabolism|KA87|P59"))
  jaundice_strings <- gsub("\\n\\s+", "", jaundice_strings)
  
  # Replace blanks, 1s, -1s with 77 in discharge diagnosis columns
  discharge_dx_cols <- c("disch_diag_1", "disch_diag_2", "disch_diag_3", "disch_diag_4", "disch_diag_5")
  other_discharge_dx_cols <- c("other_discharge_diag_1", "other_discharge_diag_2", "other_discharge_diag_3",
                               "other_discharge_diag_4", "other_discharge_diag_5", "other_discharge_diag_unlisted")
  all_discharge_dx_cols <- c("primary_disch_diagnosis", discharge_dx_cols, other_discharge_dx_cols)
  
  ke_raw_nid[, all_discharge_dx_cols][ke_raw_nid[, all_discharge_dx_cols] %in% c("", "-1", "1")] <- "77"
  for (col in all_discharge_dx_cols) {
    ke_raw_nid <- ke_raw_nid %>%
      dplyr::mutate(!!rlang::sym(col) := ifelse(nchar(!!rlang::sym(col)) == 1, "77", !!rlang::sym(col)))
  }
  
  # Cascade primary diagnosis
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_dx_prim_1 = NA, .before = "in_tmp_adm_cel")
  cascade_primary <- function(df) {
    df <- df %>%
      dplyr::mutate(
        in_dx_prim_2 = dplyr::case_when(
          stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
          stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
          stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
          stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
          stringr::str_detect(tolower(primary_disch_diagnosis), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
          TRUE ~ ifelse(primary_disch_diagnosis != "77", 6, NA_real_)
        )
      ) %>%
      dplyr::mutate(
        in_dx_prim_3 = dplyr::if_else(!is.na(in_dx_prim_2), in_dx_prim_2,
                                      dplyr::case_when(
                                        stringr::str_detect(tolower(disch_diag_1), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
                                        stringr::str_detect(tolower(disch_diag_1), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
                                        stringr::str_detect(tolower(disch_diag_1), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
                                        stringr::str_detect(tolower(disch_diag_1), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
                                        stringr::str_detect(tolower(disch_diag_1), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
                                        TRUE ~ ifelse(disch_diag_1 != "77", 6, NA_real_)
                                      ))
      ) %>%
      dplyr::mutate(
        in_dx_prim_4 = dplyr::if_else(!is.na(in_dx_prim_3), in_dx_prim_3,
                                      dplyr::case_when(
                                        stringr::str_detect(tolower(disch_diag_2), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
                                        stringr::str_detect(tolower(disch_diag_2), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
                                        stringr::str_detect(tolower(disch_diag_2), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
                                        stringr::str_detect(tolower(disch_diag_2), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
                                        stringr::str_detect(tolower(disch_diag_2), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
                                        TRUE ~ ifelse(disch_diag_2 != "77", 6, NA_real_)
                                      ))
      ) %>%
      dplyr::mutate(
        in_dx_prim_5 = dplyr::if_else(!is.na(in_dx_prim_4), in_dx_prim_4,
                                      dplyr::case_when(
                                        stringr::str_detect(tolower(disch_diag_3), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
                                        stringr::str_detect(tolower(disch_diag_3), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
                                        stringr::str_detect(tolower(disch_diag_3), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
                                        stringr::str_detect(tolower(disch_diag_3), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
                                        stringr::str_detect(tolower(disch_diag_3), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
                                        TRUE ~ ifelse(disch_diag_3 != "77", 6, NA_real_)
                                      ))
      ) %>%
      dplyr::mutate(
        in_dx_prim_6 = dplyr::if_else(!is.na(in_dx_prim_5), in_dx_prim_5,
                                      dplyr::case_when(
                                        stringr::str_detect(tolower(disch_diag_4), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
                                        stringr::str_detect(tolower(disch_diag_4), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
                                        stringr::str_detect(tolower(disch_diag_4), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
                                        stringr::str_detect(tolower(disch_diag_4), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
                                        stringr::str_detect(tolower(disch_diag_4), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
                                        TRUE ~ ifelse(disch_diag_4 != "77", 6, NA_real_)
                                      ))
      ) %>%
      dplyr::mutate(
        in_dx_prim_7 = dplyr::if_else(!is.na(in_dx_prim_6), in_dx_prim_6,
                                      dplyr::case_when(
                                        stringr::str_detect(tolower(disch_diag_5), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
                                        stringr::str_detect(tolower(disch_diag_5), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
                                        stringr::str_detect(tolower(disch_diag_5), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
                                        stringr::str_detect(tolower(disch_diag_5), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
                                        stringr::str_detect(tolower(disch_diag_5), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
                                        TRUE ~ ifelse(disch_diag_5 != "77", 6, NA_real_)
                                      ))
      ) %>%
      dplyr::mutate(
        in_dx_prim_1 = in_dx_prim_7
      ) %>%
      dplyr::select(-dplyr::starts_with("in_dx_prim_2"), -dplyr::starts_with("in_dx_prim_3"),
                    -dplyr::starts_with("in_dx_prim_4"), -dplyr::starts_with("in_dx_prim_5"),
                    -dplyr::starts_with("in_dx_prim_6"), -dplyr::starts_with("in_dx_prim_7"))
    return(df)
  }
  ke_raw_nid <- cascade_primary(ke_raw_nid)
  
  # Secondary diagnosis
  for (i in 1:5) {
    col_name <- paste0("other_discharge_diag_", i)
    new_col <- paste0("sec_dx_", i)
    ke_raw_nid <- ke_raw_nid %>%
      dplyr::mutate(
        !!new_col := dplyr::case_when(
          is.na(!!rlang::sym(col_name)) ~ NA_real_,
          !!rlang::sym(col_name) %in% c("0", "77") ~ 77,
          stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
          stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
          stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
          stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
          stringr::str_detect(tolower(!!rlang::sym(col_name)), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
          TRUE ~ 6
        )
      )
  }
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      sec_dx_other = dplyr::case_when(
        is.na(other_discharge_diag_unlisted) ~ NA_real_,
        other_discharge_diag_unlisted %in% c("0", "77") ~ 77,
        stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(congenital_strings, collapse = "|")) ~ 1,
        stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(prem_lbw_strings, collapse = "|")) ~ 2,
        stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(infections_strings, collapse = "|")) ~ 3,
        stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(intrapartum_strings, collapse = "|")) ~ 4,
        stringr::str_detect(tolower(other_discharge_diag_unlisted), stringr::str_c(jaundice_strings, collapse = "|")) ~ 5,
        TRUE ~ 6
      )
    )
  
  sec_dx_cols <- c("sec_dx_1", "sec_dx_2", "sec_dx_3", "sec_dx_4", "sec_dx_5", "sec_dx_other")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      in_dx_sec_1 = {
        pri <- in_dx_prim_1
        vals <- dplyr::c_across(dplyr::all_of(sec_dx_cols))
        vals_valid <- vals[!is.na(vals) & vals != 77]
        vals_valid <- vals_valid[vals_valid != pri]
        if (length(vals_valid) > 0) vals_valid[1] else 77
      }
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(in_dx_sec_1 = ifelse(in_dx_sec_1 == 77, -1, in_dx_sec_1))
  
  # String detection for clinical indicators
  rds_strings <- tolower(c("Respiratory distress syndrome|Respiratory distress of newborn|P22.0|
                         P22.9|KB23.0Z|KB23.Z|Newborn RDS|Other respiratory distress of newborn|
                         P22.8|Acute respiratory distress syndrome|CB00|respiratory distress"))
  rds_strings <- gsub("\\n\\s+", "", rds_strings)
  
  sepsis_strings <- tolower(c('Meningitis|Bacterial|Sepsis|Aspiration pneumonia|Septic shock|Pneumonia|Bronchopneumonia|T81.4|
                            KA60|Z20.89|Risk of sepsis|Septic Pustules|CA40.0Z|choriomeningitis'))
  sepsis_strings <- gsub("\\n\\s+", "", sepsis_strings)
  
  all_dx_cols <- c('pry_adm_diag', 'adm_diag_1', 'adm_diag_2', 'adm_diag_3',
                   'other_admission_diag_1', 'other_admission_diag_2', 'other_admission_diag_3',
                   'other_admission_diag_4', 'other_admission_diag_5', all_discharge_dx_cols)
  
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      RDS = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(rds_strings, collapse = "|"))))),
      respdist2 = ifelse(RDS > 0, 1, NA),
      Sepsis = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(sepsis_strings, collapse = "|"))))),
      in_sep_dash = ifelse(Sepsis > 0, 1, NA),
      Jaundice_anytime = rowSums(dplyr::across(dplyr::all_of(all_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(jaundice_strings, collapse = "|"))))),
      jaund = ifelse(Jaundice_anytime > 0, 1, NA),
      Jaundice_at_discharge = rowSums(dplyr::across(dplyr::all_of(all_discharge_dx_cols), ~ as.numeric(stringr::str_detect(tolower(.), stringr::str_c(jaundice_strings, collapse = "|"))))),
      pathological_jaund = ifelse(Jaundice_at_discharge > 0, 1, NA)
    )
  
  # Add columns that are present in standard NID but not in Kenya
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_rds = NA, .after = "in_o2_admin")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_rds = dplyr::case_when(
        indrawing %in% c(2, 3) | grunting == 1 ~ 1,
        (indrawing == 1 & grunting == 0) | (indrawing == -1 & grunting == 0) |
          (indrawing == 1 & grunting == -1) | (indrawing == 1 & is.na(grunting)) |
          (is.na(indrawing) & grunting == 0) ~ 0,
        (indrawing == -1 & grunting == -1) | (is.na(indrawing) & grunting == -1) |
          (indrawing == -1 & is.na(grunting)) ~ -1
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_pt_admin = NA, .after = "in_rds")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_pt_admin = dplyr::case_when(
        phototherapy == 1 | photo_therapy_on_any_other == 1 ~ 1,
        (phototherapy == 2 & photo_therapy_on_any_other == 2) |
          (phototherapy == 2 & is.na(photo_therapy_on_any_other)) |
          (is.na(phototherapy) & photo_therapy_on_any_other == 2) ~ 0
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_csf_doc = NA, .after = "in_bil_hi")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_csf_doc = dplyr::case_when(
        lp == 1 ~ 3,
        lp == 0 ~ 0,
        lp == -1 ~ -1
      )
    )
  
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_bld_doc = dplyr::case_when(
        in_bld_doc == 0 ~ 1,
        in_bld_doc == 1 ~ 2,
        in_bld_doc == -1 ~ 3
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_abx_admin = NA, .after = "in_bld_doc")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_abx_admin = dplyr::case_when(
        pen == 1 | genta == 1 | ceftr == 1 | amikacin == 1 | cefta == 1 | amp == 1 ~ 1,
        pen == 0 & genta == 0 & ceftr == 0 & amikacin == 0 & cefta == 0 & amp == 0 ~ 0
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_iv_admin = NA, .before = "in_kmc_admin")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_iv_admin = dplyr::case_when(
        fluid_feed_monitoring_chart == 1 ~ 1,
        fluid_feed_monitoring_chart == 2 ~ 0
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_aed_admin = NA, .before = "in_iv_admin")
  ke_raw_nid$in_aed_admin <- ifelse(ke_raw_nid$phenobarb == 1, 1, 0)
  
  # Bilirubin unit conversion (micromol/L to mg/dL)
  ke_raw_nid <- data.table::as.data.table(ke_raw_nid) %>%
    dplyr::mutate(
      bilirubin_hi_unit_label = dplyr::case_when(
        bilirubin_hi_unit == 1 ~ "micromol/l",
        bilirubin_hi_unit == 2 ~ "mg/dl",
        bilirubin_hi_unit == -1 ~ NA_character_
      )
    ) %>%
    dplyr::mutate(
      in_bil_hi_standard = dplyr::case_when(
        !is.na(in_bil_hi) & in_bil_hi >= 0 &
          !is.na(bilirubin_hi_unit_label) & grepl("micromol/l", tolower(bilirubin_hi_unit_label)) ~ in_bil_hi / 17.1,
        !is.na(in_bil_hi) & in_bil_hi >= 0 &
          grepl("mg/dl", tolower(bilirubin_hi_unit_label)) ~ as.numeric(in_bil_hi),
        TRUE ~ NA_real_
      )
    ) %>%
    dplyr::select(-in_bil_hi, -bilirubin_hi_unit_label) %>%
    dplyr::rename(in_bil_hi = in_bil_hi_standard)
  
  # Add in_tmp_lo_doc and in_o2_lo_doc
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_tmp_lo_doc = NA, .after = "in_tmp_adm_cel")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_tmp_lo_doc = dplyr::case_when(
        !is.na(in_tmp_lo_cel) & in_tmp_lo_cel != -1 ~ 1,
        is.na(in_tmp_lo_cel) | in_tmp_lo_cel == -1 ~ 0
      )
    )
  
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_o2_lo_doc = NA, .after = "in_cp_admin")
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::mutate(
      in_o2_lo_doc = dplyr::case_when(
        !is.na(in_o2_lo) & in_o2_lo != -1 ~ 1,
        is.na(in_o2_lo) | in_o2_lo == -1 ~ 0
      )
    )
  
  # Add requires_exch_transfusion and in_tx_admin
  ke_raw_nid$requires_exch_transfusion <- NA
  ke_raw_nid$in_tx_admin <- ifelse(ke_raw_nid$pathological_jaund == 1 & ke_raw_nid$exchange_transfusion == 1, 2, NA)
  
  # Add missing columns that are in standard NID
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_tmp_adm_doc = NA, .before = "in_tmp_adm_cel")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_bmlk_stdt = "-999", in_fed_dis = -999, .after = "in_abx_admin")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_admwt = as.integer(-999), .after = "in_bwt")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_admwt_doc = as.integer(-999), .after = "in_bwt_doc")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_rec_typ = as.integer(-999), .after = "in_bloc")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_kmc_stdt = NA, .after = "in_bwt_doc")
  ke_raw_nid <- tibble::add_column(ke_raw_nid, in_kmc_endt = NA, .after = "in_bwt_doc")
  
  # Set requires_phototherapy = jaund
  ke_raw_nid$requires_phototherapy <- ke_raw_nid$jaund
  
  # Remove temporary columns
  ke_raw_nid <- ke_raw_nid %>%
    dplyr::select(-c(
      hosp_id, primary_disch_diagnosis, outcome, bba, t_birth, t_adm,
      disch_diag_1, disch_diag_2, disch_diag_3, disch_diag_4, disch_diag_5,
      other_discharge_diag_1, other_discharge_diag_2, other_discharge_diag_3,
      other_discharge_diag_4, other_discharge_diag_5, other_discharge_diag_unlisted,
      pry_adm_diag, adm_diag_1, adm_diag_2, adm_diag_3,
      other_admission_diag_1, other_admission_diag_2, other_admission_diag_3,
      other_admission_diag_4, other_admission_diag_5,
      grunting, indrawing, phototherapy, photo_therapy_on_any_other, phenobarb,
      blood_culture_ordered, lp, cefta, ceftr, genta, amikacin, amp, pen,
      fluid_feed_monitoring_chart,
      Jaundice_anytime, RDS, Sepsis, bilirubin_hi_unit, Jaundice_at_discharge,
      sec_dx_1, sec_dx_2, sec_dx_3, sec_dx_4, sec_dx_5, sec_dx_other,
      exchange_transfusion
    ))
  
  # Add country
  ke_raw_nid <- tibble::add_column(ke_raw_nid, country = "Kenya", .after = "in_facid")
  cat('   ....Facility data successfully formatted', sep = '\n')
  cat(' ', sep = '\n')
  
  return(ke_raw_nid)
  
}

# =============================================================================
# Helper: Add derived diagnostic variables (common to standard formats)
# =============================================================================
#' Add derived diagnostic variables for standard NID data
#'
#' This function creates variables such as `respdist2`, `in_sep_dash`, `jaund`,
#' `pathological_jaund`, `requires_phototherapy`, and `requires_exch_transfusion`
#' based on the original numeric codes. It safely handles missing columns by
#' adding them as `NA` with a warning.
#'
#' @param data A data frame from `preprocess_standard`
#' @return A data frame with added derived variables and removed original diagnostic columns
add_derived_diagnostic_vars <- function(data) {
  
  # Ensure all needed columns exist; if not, create them with NA
  needed_cols <- c("in_admreas_1", "in_admreas_2", "in_admreas_3", "in_rds",
                   "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
                   "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
                   "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
                   "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
                   "in_dx_prim_1", "in_dx_prim_2", "in_dx_prim_3",
                   "in_dx_sec_1", "in_dx_sec_2", "in_dx_sec_3",
                   "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
                   "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3")
  
  for (col in needed_cols) {
    if (!col %in% names(data)) {
      warning("Column '", col, "' not found. Adding as NA.")
      data[[col]] <- NA
    }
  }
  
  data <- data %>%
    dplyr::mutate(
      respdist2 = ifelse(
        (in_admreas_1 == 5 | in_admreas_2 == 5 | in_admreas_3 == 5) |
          (in_rds == 1) |
          (in_dx_prim_prem_1 == 1 | in_dx_prim_prem_2 == 1 | in_dx_prim_prem_3 == 1) |
          (in_dx_sec_prem_1 == 1 | in_dx_sec_prem_2 == 1 | in_dx_sec_prem_3 == 1),
        1, NA_real_
      ),
      in_sep_dash = ifelse(
        (in_admreas_1 == 19 | in_admreas_2 == 19 | in_admreas_3 == 19) |
          (in_dx_prim_if_1 %in% 1:5 | in_dx_prim_if_1 == 9) |
          (in_dx_prim_if_2 %in% 1:5 | in_dx_prim_if_2 == 9) |
          (in_dx_prim_if_3 %in% 1:5 | in_dx_prim_if_3 == 9) |
          (in_dx_sec_if_1 %in% 1:5 | in_dx_sec_if_1 == 9) |
          (in_dx_sec_if_2 %in% 1:5 | in_dx_sec_if_2 == 9) |
          (in_dx_sec_if_3 %in% 1:5 | in_dx_sec_if_3 == 9),
        1, NA_real_
      ),
      jaund = ifelse(
        (in_admreas_1 == 9 | in_admreas_2 == 9 | in_admreas_3 == 9) |
          (in_dx_prim_1 == 5 | in_dx_prim_2 == 5 | in_dx_prim_3 == 5) |
          (in_dx_sec_1 == 5 | in_dx_sec_2 == 5 | in_dx_sec_3 == 5),
        1, NA_real_
      ),
      pathological_jaund = ifelse(
        (in_dx_prim_1 == 5 | in_dx_prim_2 == 5 | in_dx_prim_3 == 5) |
          (in_dx_sec_1 == 5 | in_dx_sec_2 == 5 | in_dx_sec_3 == 5),
        1, NA_real_
      ),
      requires_phototherapy = ifelse(
        (in_dx_prim_jnd_1 == 1 | in_dx_prim_jnd_2 == 1 | in_dx_prim_jnd_3 == 1) |
          (in_dx_sec_jnd_1 == 1 | in_dx_sec_jnd_2 == 1 | in_dx_sec_jnd_3 == 1),
        1, NA_real_
      ),
      requires_exch_transfusion = ifelse(
        (in_dx_prim_jnd_1 == 2 | in_dx_prim_jnd_2 == 2 | in_dx_prim_jnd_3 == 2) |
          (in_dx_sec_jnd_1 == 2 | in_dx_sec_jnd_2 == 2 | in_dx_sec_jnd_3 == 2),
        1, NA_real_
      )
    ) %>%
    dplyr::select(-dplyr::any_of(c(
      "in_admreas_1", "in_admreas_2", "in_admreas_3",
      "in_dx_prim_2", "in_dx_prim_3",
      "in_dx_prim_if_1", "in_dx_prim_if_2", "in_dx_prim_if_3",
      "in_dx_prim_prem_1", "in_dx_prim_prem_2", "in_dx_prim_prem_3",
      "in_dx_sec_2", "in_dx_sec_3",
      "in_dx_sec_if_1", "in_dx_sec_if_2", "in_dx_sec_if_3",
      "in_dx_sec_prem_1", "in_dx_sec_prem_2", "in_dx_sec_prem_3",
      "in_dx_prim_jnd_1", "in_dx_prim_jnd_2", "in_dx_prim_jnd_3",
      "in_dx_sec_jnd_1", "in_dx_sec_jnd_2", "in_dx_sec_jnd_3"
    )))
  
  return(data)
  
}

# =============================================================================
# Helper: Complete common processing (validity, derived variables, etc.)
# =============================================================================
#' Apply common processing to any NID data frame
#'
#' This function adds data validity flags, derived indicators (hypoxia,
#' confirmed infection, length of stay), handles the installation date,
#' filters records, and creates categorical variables.
#'
#' @param data A processed data frame (either from standard or Kenya pipeline)
#' @param install_date Optional installation date
#' @param exclude_low_admissions Logical, whether to exclude facilities with <10 admissions
#' @return A data frame with additional columns: in_bil_hi_doc, loO2, conf_inf,
#'   days_admission, bwcat_new, admwtcat_new, outcome_label, etc.

common_processing <- function(data, install_date, exclude_low_admissions) {
  
  cat('   Performing other common preprocessing tasks on the Facility data', sep = '\n')
  data <- data %>%
    dplyr::mutate(
      # Validity flags (only bilirubin and O2 keep range checks)
      in_bil_hi_doc = dplyr::case_when(
        !is.na(in_bil_hi) & in_bil_hi >= 0 & in_bil_hi <= 40 ~ 1,
        is.na(in_bil_hi) | in_bil_hi < 0 | in_bil_hi > 40 ~ 0
      ),
      in_o2_lo_doc = ifelse(!is.na(in_o2_lo) & in_o2_lo >= 50 & in_o2_lo <= 100, 1, 0),
      
      # REVERTED: simple documentation flags (not range checks)
      in_bwt_doc = ifelse(!is.na(in_bwt), 1, 0),
      in_tmp_adm_doc = ifelse(!is.na(in_tmp_adm_cel), 1, 0),
      in_tmp_lo_doc = ifelse(!is.na(in_tmp_lo_cel), 1, 0),
      
      # Hypoxia and infection
      loO2 = ifelse(in_o2_lo < 90 & in_o2_lo_doc == 1, 1, NA),
      conf_inf = ifelse(in_bld_doc == 2 | in_csf_doc == 2, 1, NA),
      days_admission = as.numeric(in_dis_dod - in_doa)
    )
  
  # Installation date
  if (!is.null(install_date)) {
    install_date <- as.Date(install_date)
    data$install_date <- install_date
    data$in_rec_typ <- ifelse(data$in_doa < install_date, 1, 2)
  } else {
    data$install_date <- NA
  }
  
  # Filter dates
  data <- data %>%
    dplyr::filter(lubridate::year(in_doa) >= 2018 & lubridate::year(in_doa) <= lubridate::year(Sys.Date()))
  
  data$year_month_of_adm <- zoo::as.yearmon(data$in_doa)
  
  # CORRECTED outcome mapping (original order)
  data <- data %>%
    dplyr::mutate(
      outcome = dplyr::case_when(
        in_dis_stat == 0 ~ 1,        # Dead
        in_dis_stat == 1 ~ 2,        # Alive
        in_dis_stat == -1 ~ 3,       # Not recorded
        in_dis_stat == -3 ~ 4,       # Not readable
        TRUE ~ 3
      ),
      outcome_label = factor(
        dplyr::case_when(
          outcome == 1 ~ "Dead",
          outcome == 2 ~ "Alive",
          outcome == 3 ~ "Not recorded",
          outcome == 4 ~ "Not readable"
        ),
        levels = c("Dead", "Alive", "Not recorded", "Not readable")
      )
    )
  
  # Diagnosis categories
  data <- data %>%
    dplyr::mutate(
      final_diagnosis_primary_cat1 = ifelse(is.na(in_dx_prim_1), -1, in_dx_prim_1),
      final_diagnosis_secondary_cat1 = ifelse(is.na(in_dx_sec_1), -1, in_dx_sec_1)
    )
  
  # Installation phase
  data <- data %>%
    dplyr::mutate(
      installation_phase = dplyr::case_when(
        !is.na(install_date) & install_date < as.Date("2024-09-01") ~ "Phase I",
        !is.na(install_date) & install_date >= as.Date("2024-09-01") ~ "Phase II",
        TRUE ~ NA_character_
      )
    )
  if ("in_facid" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        installation_phase = dplyr::case_when(
          in_facid == 138 ~ "Phase I",
          in_facid %in% c(412, 413) ~ "Phase II",
          TRUE ~ installation_phase
        )
      )
  }
  
  # Birth weight and admission weight categories (unchanged)
  data <- data %>%
    dplyr::mutate(
      bwcat_new = dplyr::case_when(
        in_bwt >= 400 & in_bwt <= 999 ~ 1,
        in_bwt >= 1000 & in_bwt <= 1499 ~ 2,
        in_bwt >= 1500 & in_bwt <= 1999 ~ 3,
        in_bwt >= 2000 & in_bwt <= 2499 ~ 4,
        in_bwt >= 2500 & in_bwt <= 4000 ~ 5,
        in_bwt >= 4001 & in_bwt <= 6000 ~ 6,
        TRUE ~ 7
      ),
      bwcat_new = factor(bwcat_new, levels = 1:7,
                         labels = c('<1000','1000-1499','1500-1999','2000-2499',
                                    '2500-4000','4001+','Not recorded')),
      admwtcat_new = dplyr::case_when(
        in_admwt >= 400 & in_admwt <= 999 ~ 1,
        in_admwt >= 1000 & in_admwt <= 1499 ~ 2,
        in_admwt >= 1500 & in_admwt <= 1999 ~ 3,
        in_admwt >= 2000 & in_admwt <= 2499 ~ 4,
        in_admwt >= 2500 & in_admwt <= 4000 ~ 5,
        in_admwt >= 4001 & in_admwt <= 6000 ~ 6,
        TRUE ~ 7
      ),
      admwtcat_new = factor(admwtcat_new, levels = 1:7,
                            labels = c('<1000','1000-1499','1500-1999','2000-2499',
                                       '2500-4000','4001+','Not recorded'))
    )
  cat('   ....common preprocessing tasks successfully completed', sep = '\n')
  cat(' ', sep = '\n')
  
  return(data)
}

# Define paths – but now you will read the data for a single facility
#1. Try: Malawi-Nigeria-Ethiopia-Tanzania
#data_file <- paste0(getwd(), "/malawi_102.csv")

#2. Try: Kenya
data_file <- paste0(getwd(), "/kenya_240.csv")

raw_data <- read.csv(data_file)

# Installation date for the facility (e.g., from a config file)
install_date <- "2019-10-25"

# Process the data
cat(' ', sep = '\n')
cat('\033[34m 1. Standardize the facility NID variables..,\033[0m', sep = '\n')

source(paste0(getwd(),'/handler_helpers.R'))

processed <- process_nid_data(
  data = raw_data,
  format = "ke",
  install_date = as.Date(install_date),
  output_dir = getwd()   # creates ./datawarehouse/ with both CSV files
)
cat('  \033[34m NID data Standardization successfully completed..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

#------------------------------------