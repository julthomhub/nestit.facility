#' Process facility‑level clinical indicators (full set)
#'
#' This function reads `facility_nid_data.csv` and creates all facility‑level
#' clinical indicator summaries, including monthly performance, CPAP usage,
#' time to CPAP, thermal status, KMC initiation, coverage goals, and blood
#' culture testing. It also generates optional ggplot2 plots for each facility.
#'
#' @param overall_nid_data Optional data frame (output of `facility_nid_data.csv`).
#'   If `NULL`, the function reads from `data_path`.
#' @param data_path Path to the directory containing `facility_nid_data.csv`
#'   and `coverage_goals_2025.csv`. Ignored if `overall_nid_data` is provided.
#' @param output_dir Base directory for writing outputs. CSV files are written
#'   to `{output_dir}/datawarehouse/`.
#' @param start_date Optional start date for filtering (Date). Default = 12 months ago.
#' @param end_date Optional end date for filtering (Date). Default = Sys.Date().
#' @param return_plots Logical; if `TRUE`, return a list of ggplot objects,
#'   one per facility, for four indicator types.
#'
#' @return A list with components:
#'   \item{facility_monthly_data}{Data frame with facility‑month aggregated indicators (long format).}
#'   \item{facility_cpap_done}{CPAP usage and deaths by birth weight category.}
#'   \item{facility_birth_to_cpap}{Time from birth to CPAP initiation (categorical).}
#'   \item{facility_adm_to_cpap}{Time from admission to CPAP initiation (categorical).}
#'   \item{facility_hypo_severity}{Thermal status categories at admission.}
#'   \item{facility_kmc_initiation}{Time from birth to KMC initiation (categorical).}
#'   \item{facility_coverage_goal}{Facility‑level progress towards 2025 coverage goals (if file exists).}
#'   \item{facility_remain_indicators}{Run‑chart data for all remaining indicators.}
#'   \item{facility_blood_culture_test}{Facility‑month indicator of blood culture performed.}
#'   \item{plots}{List of ggplot objects (if `return_plots = TRUE`) with sub‑lists:
#'     `clinical_run_charts`, `cpap_done`, `birth_to_cpap`, `thermal_status`.}
#'
#' @export
process_facility_clinical_indicators <- function(overall_nid_data = NULL,
                                                 data_path = NULL,
                                                 output_dir = NULL,
                                                 start_date = NULL,
                                                 end_date = NULL,
                                                 return_plots = TRUE) {
  
  # ---- 0. Set default date range ----
  if (is.null(start_date)) {
    start_date <- Sys.Date() - 365
  } else {
    start_date <- as.Date(start_date)
  }
  if (is.null(end_date)) {
    end_date <- Sys.Date()
  } else {
    end_date <- as.Date(end_date)
  }
  
  # ---- 1. Load data ----
  if (is.null(overall_nid_data)) {
    if (is.null(data_path)) {
      stop("Either 'overall_nid_data' or 'data_path' must be provided.")
    }
    nid_path <- file.path(data_path, "facility_nid_data.csv")
    if (!file.exists(nid_path)) {
      stop("facility_nid_data.csv not found at ", nid_path)
    }
    overall_nid_data <- read.csv(nid_path, stringsAsFactors = FALSE)
  }
  
  # ---- 2. Prepare base dataframe ----
  dframe <- overall_nid_data %>%
    dplyr::select(in_facid, country, in_doa, in_dob, in_dis_dod, in_admwt, in_admwt_doc,
                  in_bwt, in_bwt_doc, in_bloc, in_tmp_adm_doc, in_tmp_adm_cel,
                  in_tmp_lo_doc, in_tmp_lo_cel, in_glu_adm_doc, in_o2_satur_adm_doc,
                  in_cp_admin, in_o2_lo, in_o2_lo_doc, in_o2_admin, in_pt_admin,
                  in_bil_doc, in_csf_doc, in_bld_doc, in_abx_admin, in_kmc_admin,
                  respdist2, in_rds, in_sep_dash, jaund, loO2, admwtcat_new, bwcat_new,
                  in_rec_typ, requires_phototherapy, installation_phase, in_kmc_stdt) %>%
    dplyr::filter(!is.na(in_facid), in_rec_typ == 2) %>%
    dplyr::distinct()
  
  # Admission weight strategy
  dframe$bwcat_new <- ifelse(dframe$admwtcat_new == "Not recorded",
                             dframe$bwcat_new, dframe$admwtcat_new)
  
  # Date handling
  dframe$in_doa <- as.Date(dframe$in_doa)
  dframe <- dframe %>% dplyr::filter(in_doa >= start_date & in_doa <= end_date)
  dframe$date <- zoo::as.yearmon(dframe$in_doa)
  
  # Not‑hypothermic indicators
  dframe <- dframe %>%
    dplyr::mutate(
      not_hypotherm_adm = dplyr::case_when(
        in_tmp_adm_cel >= 36.5 & in_tmp_adm_doc == 1 ~ 1,
        in_tmp_adm_cel < 36.5 & in_tmp_adm_doc == 1 ~ 0,
        in_tmp_adm_doc == 0 ~ NA_real_),
      not_hypotherm_dur = dplyr::case_when(
        in_tmp_lo_cel != "Invalid" & (in_tmp_lo_cel >= 36.5 & in_tmp_lo_doc == 1) ~ 1,
        in_tmp_lo_cel != "Invalid" & (in_tmp_lo_cel < 36.5 & in_tmp_lo_doc == 1) ~ 0,
        in_tmp_lo_doc == 0 ~ NA_real_)
    )
  
  # ---- 3. Aggregate by facility and month ----
  bymonth <- dframe %>%
    dplyr::group_by(in_facid, date, country, installation_phase) %>%
    dplyr::summarise(
      admissions = dplyr::n(),
      gluc.numer = sum(in_glu_adm_doc == 1, na.rm = TRUE),
      glucose = gluc.numer / admissions,
      pulseox.numer = sum(in_o2_satur_adm_doc == 1, na.rm = TRUE),
      pulseox = pulseox.numer / admissions,
      temp_adm_doc = sum(in_tmp_adm_doc == 1, na.rm = TRUE),
      temp = temp_adm_doc / admissions,
      admwt_doc = sum(admwtcat_new != "Not recorded", na.rm = TRUE),
      adm_weight = admwt_doc / admissions,
      bwt_doc = sum(bwcat_new != "Not recorded", na.rm = TRUE),
      bwt = bwt_doc / admissions,
      bw_less1500 = sum(bwcat_new == "1000-1499", na.rm = TRUE),
      denom_cpap_treat = sum((bwcat_new == "1500-1999" & respdist2 == 1 & loO2 == 1) |
                               (bwcat_new == "1500-1999" & in_rds == 1 & country == "Kenya"), na.rm = TRUE),
      cpap.numer1499 = sum(in_cp_admin == 1 & bwcat_new == "1000-1499", na.rm = TRUE),
      cpap_proph = cpap.numer1499 / bw_less1500,
      cpap.numer1999 = sum((in_cp_admin == 1 & bwcat_new == "1500-1999" & respdist2 == 1 & loO2 == 1) |
                             (in_cp_admin == 1 & bwcat_new == "1500-1999" & in_rds == 1 & country == "Kenya"), na.rm = TRUE),
      cpap_treat = cpap.numer1999 / denom_cpap_treat,
      cpap.combo.denom = sum(bwcat_new == "1000-1499" |
                               (bwcat_new == "1500-1999" & respdist2 == 1 & loO2 == 1) |
                               (bwcat_new == "1500-1999" & in_rds == 1 & country == "Kenya"), na.rm = TRUE),
      cpap.combo.numer = sum(in_cp_admin == 1 & (bwcat_new == "1000-1499" |
                                                   (bwcat_new == "1500-1999" & respdist2 == 1 & loO2 == 1) |
                                                   (bwcat_new == "1500-1999" & in_rds == 1 & country == "Kenya")), na.rm = TRUE),
      cpap.combo = cpap.combo.numer / cpap.combo.denom,
      kmc.denom = sum(bwcat_new %in% c("1000-1499", "1500-1999"), na.rm = TRUE),
      kmc.numer = sum(in_kmc_admin == 1 & bwcat_new %in% c("1000-1499", "1500-1999"), na.rm = TRUE),
      kmc = kmc.numer / kmc.denom,
      kmc2000.denom = sum(bwcat_new == "2000-2499", na.rm = TRUE),
      kmc2000.numer = sum(in_kmc_admin == 1 & bwcat_new == "2000-2499", na.rm = TRUE),
      kmc2000 = kmc2000.numer / kmc2000.denom,
      temp_doc_dur_stay = sum(in_tmp_lo_doc == 1, na.rm = TRUE),
      hyp.anytime.numer = sum(not_hypotherm_dur == 1, na.rm = TRUE),
      hyp_dur_stay = hyp.anytime.numer / temp_doc_dur_stay,
      hypothermia.numer = sum(not_hypotherm_adm == 1, na.rm = TRUE),
      hypothermia.denom = temp_adm_doc,
      hyp_on_adm = hypothermia.numer / temp_adm_doc,
      inborn = sum(in_bloc == 1 & in_tmp_adm_doc == 1, na.rm = TRUE),
      outborn = sum(in_bloc == 2 & in_tmp_adm_doc == 1, na.rm = TRUE),
      hyp.inb.numer = sum(not_hypotherm_adm == 1 & in_bloc == 1, na.rm = TRUE),
      hyp_adm_inb = hyp.inb.numer / inborn,
      hyp.out.numer = sum(not_hypotherm_adm == 1 & in_bloc == 2, na.rm = TRUE),
      hyp_adm_out = hyp.out.numer / outborn,
      phototherapy.numer = sum(in_pt_admin == 1 & requires_phototherapy == 1, na.rm = TRUE),
      phototherapy.denom = sum(requires_phototherapy == 1, na.rm = TRUE),
      phototherapy = phototherapy.numer / phototherapy.denom,
      sepsis.dx = sum(in_sep_dash == 1, na.rm = TRUE),
      abx.sepsis = sum(in_sep_dash == 1 & in_abx_admin == 1, na.rm = TRUE),
      abx.sepsis.prop = abx.sepsis / sepsis.dx,
      abx = sum(in_abx_admin == 1, na.rm = TRUE),
      culture.abx = sum(in_abx_admin == 1 & (in_csf_doc > 0 | in_bld_doc > 0), na.rm = TRUE),
      culture.abx.prop = culture.abx / abx,
      bld.denom = sum(in_bld_doc > 0, na.rm = TRUE),
      bld.numer = sum(in_bld_doc %in% c(1, 2), na.rm = TRUE),
      bld_recd = bld.numer / bld.denom,
      .groups = "drop"
    )
  
  # ---- 4. Facility‑level long format for pathways ----
  pathways <- list(
    glucose = list(col = "glucose", numer = "gluc.numer", denom = "admissions"),
    pulseox = list(col = "pulseox", numer = "pulseox.numer", denom = "admissions"),
    temp = list(col = "temp", numer = "temp_adm_doc", denom = "admissions"),
    cpap_combo = list(col = "cpap.combo", numer = "cpap.combo.numer", denom = "cpap.combo.denom"),
    cpap_proph = list(col = "cpap_proph", numer = "cpap.numer1499", denom = "bw_less1500"),
    cpap_treat = list(col = "cpap_treat", numer = "cpap.numer1999", denom = "denom_cpap_treat"),
    hyp_dur = list(col = "hyp_dur_stay", numer = "hyp.anytime.numer", denom = "temp_doc_dur_stay"),
    hyp_on_adm = list(col = "hyp_on_adm", numer = "hypothermia.numer", denom = "hypothermia.denom"),
    hyp_inb = list(col = "hyp_adm_inb", numer = "hyp.inb.numer", denom = "inborn"),
    hyp_out = list(col = "hyp_adm_out", numer = "hyp.out.numer", denom = "outborn"),
    photo = list(col = "phototherapy", numer = "phototherapy.numer", denom = "phototherapy.denom"),
    kmc = list(col = "kmc", numer = "kmc.numer", denom = "kmc.denom"),
    kmc2000 = list(col = "kmc2000", numer = "kmc2000.numer", denom = "kmc2000.denom"),
    abx_sepsis = list(col = "abx.sepsis.prop", numer = "abx.sepsis", denom = "sepsis.dx"),
    culture_abx = list(col = "culture.abx.prop", numer = "culture.abx", denom = "abx"),
    bld_recd = list(col = "bld_recd", numer = "bld.numer", denom = "bld.denom"),
    adm_weight = list(col = "adm_weight", numer = "admwt_doc", denom = "admissions"),
    bwt = list(col = "bwt", numer = "bwt_doc", denom = "admissions")
  )
  
  facility_clinical_long <- dplyr::bind_rows(lapply(names(pathways), function(p) {
    df <- bymonth %>%
      dplyr::mutate(
        pathway = p,
        n_value = .data[[pathways[[p]]$denom]],
        percent = .data[[pathways[[p]]$col]],
        count = .data[[pathways[[p]]$numer]]
      ) %>%
      dplyr::select(in_facid, date, country, installation_phase, pathway, n_value, percent, count)
    return(df)
  })) %>%
    dplyr::filter(!is.na(percent), n_value > 0)
  
  # Add descriptive labels and targets
  facility_clinical_long <- facility_clinical_long %>%
    dplyr::mutate(
      indicator.label = dplyr::case_when(
        pathway == "glucose" ~ "Glucose monitored at admission",
        pathway == "pulseox" ~ "Pulse oximeter used at admission",
        pathway == "temp" ~ "Temperature taken at admission",
        pathway == "cpap_combo" ~ "CPAP for eligible babies",
        pathway == "cpap_proph" ~ "CPAP 1000-1499g (prophylactic for all)",
        pathway == "cpap_treat" ~ "CPAP 1500-1999g with symptoms",
        pathway == "hyp_dur" ~ "Not hypothermic after admission",
        pathway == "hyp_on_adm" ~ "Not hypothermic at admission",
        pathway == "hyp_inb" ~ "Not hypothermic at admission, inborn",
        pathway == "hyp_out" ~ "Not hypothermic at admission, outborn",
        pathway == "photo" ~ "Phototherapy for clinical jaundice",
        pathway == "kmc" ~ "KMC 1000-1999g",
        pathway == "kmc2000" ~ "KMC 2000-2499g",
        pathway == "abx_sepsis" ~ "Antibiotics for babies with clinical sepsis",
        pathway == "culture_abx" ~ "Culture done for babies on antibiotics",
        pathway == "bld_recd" ~ "Blood culture results recorded",
        pathway == "adm_weight" ~ "Weight taken at admission",
        pathway == "bwt" ~ "Weight taken at birth",
        TRUE ~ pathway
      ),
      target = dplyr::case_when(
        pathway %in% c("glucose", "kmc", "kmc2000") ~ 0.75,
        pathway == "photo" ~ 0.90,
        TRUE ~ 1.00
      )
    )
  
  # ---- 5. Facility‑level CPAP done data ----
  cpap_done_basic <- overall_nid_data %>%
    dplyr::select(in_facid, country, in_doa, in_dis_dod, admwtcat_new, bwcat_new,
                  in_cp_admin, outcome_label) %>%
    dplyr::filter(in_doa >= start_date & in_doa <= end_date) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(in_doa),
      bwcat_new = dplyr::case_when(
        bwcat_new == "Not recorded" ~ "Not recorded",
        bwcat_new == "4000+" ~ "4000g+",
        TRUE ~ paste0(bwcat_new, "g")
      ),
      admwtcat_new = dplyr::case_when(
        admwtcat_new == "Not recorded" ~ "Not recorded",
        admwtcat_new == "4000+" ~ "4000g+",
        TRUE ~ paste0(admwtcat_new, "g")
      ),
      bwcat_new = ifelse(admwtcat_new == "Not recorded", bwcat_new, admwtcat_new)
    ) %>%
    dplyr::filter(in_cp_admin == 1) %>%
    dplyr::group_by(in_facid, month, bwcat_new) %>%
    dplyr::summarise(
      deaths = sum(outcome_label == "Dead", na.rm = TRUE),
      cpap_done = dplyr::n(),
      .groups = "drop"
    )
  
  cpap_done_all <- cpap_done_basic %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::summarise(
      bwcat_new = "All",
      deaths = sum(deaths),
      cpap_done = sum(cpap_done),
      .groups = "drop"
    )
  facility_cpap_done <- dplyr::bind_rows(cpap_done_basic, cpap_done_all) %>%
    dplyr::mutate(rate = deaths / cpap_done)
  
  # ---- 6. Time to CPAP from birth and admission (1000‑1999g) ----
  cpap_time_data <- overall_nid_data %>%
    dplyr::select(in_facid, country, in_doa, in_dob, in_toa, in_tob, in_bloc,
                  in_bwt, bwcat_new, in_admwt, admwtcat_new, in_cp_admin,
                  in_cp_stdt_1, in_cp_sttm_1, in_cp_endt_1, in_cp_entm_1,
                  in_dis_stat, in_dis_dod) %>%
    dplyr::filter(in_doa >= start_date & in_doa <= end_date) %>%
    dplyr::mutate(
      in_dob = as.Date(in_dob),
      in_doa = as.Date(in_doa),
      in_cp_stdt_1 = as.Date(in_cp_stdt_1),
      in_tob = as.character(in_tob),
      in_toa = as.character(in_toa),
      in_cp_sttm_1 = as.character(in_cp_sttm_1),
      in_cp_entm_1 = as.character(in_cp_entm_1)
    ) %>%
    dplyr::filter(in_bwt >= 1000 & in_bwt < 2000, in_cp_admin == 1) %>%
    dplyr::mutate(
      datetime_birth = lubridate::as_datetime(in_dob) + lubridate::hours(0),
      datetime_admission = lubridate::as_datetime(in_doa) + lubridate::hours(0),
      datetime_cpap_start = lubridate::as_datetime(in_cp_stdt_1) + lubridate::hours(0),
      birth_to_cpap = as.numeric(difftime(datetime_cpap_start, datetime_birth, units = "hours")),
      admission_to_cpap = as.numeric(difftime(datetime_cpap_start, datetime_admission, units = "hours"))
    ) %>%
    dplyr::filter(birth_to_cpap >= 0, admission_to_cpap >= 0)
  
  facility_birth_to_cpap <- cpap_time_data %>%
    dplyr::mutate(
      birth_to_cpap_cat = dplyr::case_when(
        birth_to_cpap <= 1 ~ "≤1 Hrs",
        birth_to_cpap > 1 & birth_to_cpap <= 4 ~ "1-4 Hrs",
        birth_to_cpap > 4 & birth_to_cpap <= 12 ~ "4-12 Hrs",
        birth_to_cpap > 12 & birth_to_cpap <= 24 ~ "12-24 Hrs",
        birth_to_cpap > 24 ~ ">24 Hrs",
        TRUE ~ "Missing data"
      ),
      birth_to_cpap_cat = factor(birth_to_cpap_cat,
                                 levels = c("Missing data", ">24 Hrs", "12-24 Hrs",
                                            "4-12 Hrs", "1-4 Hrs", "≤1 Hrs"))
    ) %>%
    dplyr::count(in_facid, country, month = zoo::as.yearmon(in_doa), birth_to_cpap_cat) %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::mutate(total_record = sum(n), prop = n / total_record) %>%
    dplyr::ungroup()
  
  facility_adm_to_cpap <- cpap_time_data %>%
    dplyr::mutate(
      adm_to_cpap_cat = dplyr::case_when(
        admission_to_cpap <= 1 ~ "≤1 Hrs",
        admission_to_cpap > 1 & admission_to_cpap <= 4 ~ "1-4 Hrs",
        admission_to_cpap > 4 & admission_to_cpap <= 12 ~ "4-12 Hrs",
        admission_to_cpap > 12 & admission_to_cpap <= 24 ~ "12-24 Hrs",
        admission_to_cpap > 24 ~ ">24 Hrs",
        TRUE ~ "Missing data"
      ),
      adm_to_cpap_cat = factor(adm_to_cpap_cat,
                               levels = c("Missing data", ">24 Hrs", "12-24 Hrs",
                                          "4-12 Hrs", "1-4 Hrs", "≤1 Hrs"))
    ) %>%
    dplyr::count(in_facid, country, month = zoo::as.yearmon(in_doa), adm_to_cpap_cat) %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::mutate(total_record = sum(n), prop = n / total_record) %>%
    dplyr::ungroup()
  
  # ---- 7. Hypothermia severity ----
  facility_hypo_severity <- overall_nid_data %>%
    dplyr::select(in_facid, country, installation_phase, in_doa, in_tmp_adm_cel) %>%
    dplyr::filter(in_doa >= start_date & in_doa <= end_date,
                  in_tmp_adm_cel >= 30 & in_tmp_adm_cel <= 43) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(in_doa),
      temp_category = dplyr::case_when(
        in_tmp_adm_cel >= 37.5 ~ "Fever ≥37.5°C",
        in_tmp_adm_cel >= 36.5 & in_tmp_adm_cel < 37.5 ~ "Normal 36.5–37.4°C",
        in_tmp_adm_cel >= 36.0 & in_tmp_adm_cel < 36.5 ~ "Mild Hypothermia 36–36.4°C",
        in_tmp_adm_cel >= 32.0 & in_tmp_adm_cel < 36.0 ~ "Moderate Hypothermia 32–35.9°C",
        in_tmp_adm_cel < 32.0 ~ "Severe Hypothermia <32°C",
        TRUE ~ NA_character_
      ),
      temp_category = factor(temp_category,
                             levels = c("Fever ≥37.5°C", "Normal 36.5–37.4°C",
                                        "Mild Hypothermia 36–36.4°C",
                                        "Moderate Hypothermia 32–35.9°C",
                                        "Severe Hypothermia <32°C"))
    ) %>%
    dplyr::filter(!is.na(temp_category)) %>%
    dplyr::group_by(in_facid, country, installation_phase, month, temp_category) %>%
    dplyr::summarise(temp_record = dplyr::n(), .groups = "drop_last") %>%
    dplyr::mutate(total_record = sum(temp_record), percent = temp_record / total_record) %>%
    dplyr::ungroup()
  
  # ---- 8. KMC initiation time ----
  kmc_data <- dframe %>%
    dplyr::mutate(
      kmc_eligible = ifelse(bwcat_new %in% c("1000-1499", "1500-1999", "2000-2499"), 1, 0)
    ) %>%
    dplyr::filter(kmc_eligible == 1, in_kmc_admin == 1) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(in_doa),
      in_kmc_stdt = as.Date(in_kmc_stdt),
      in_dob = as.Date(in_dob),
      time_to_kmc = as.numeric(difftime(in_kmc_stdt, in_dob, units = "days")),
      time_cat = dplyr::case_when(
        time_to_kmc == 0 ~ "Same day KMC",
        time_to_kmc > 0 & time_to_kmc <= 3 ~ "Early KMC (1–3 days)",
        time_to_kmc > 3 & time_to_kmc <= 7 ~ "Delayed KMC (3–7 days)",
        time_to_kmc > 7 ~ "Late KMC (>7 days)",
        TRUE ~ "Missing data"
      ),
      time_cat = factor(time_cat,
                        levels = c("Missing data", "Late KMC (>7 days)",
                                   "Delayed KMC (3–7 days)",
                                   "Early KMC (1–3 days)", "Same day KMC"))
    ) %>%
    dplyr::filter(!is.na(time_cat)) %>%
    dplyr::count(in_facid, country, month, time_cat) %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::mutate(total_babies = sum(n), prop = n / total_babies) %>%
    dplyr::ungroup()
  
  facility_kmc_initiation <- kmc_data
  
  # ---- 9. Coverage goals (2025) ----
  coverage_goals_path <- file.path(data_path, "coverage_goals_2025.csv")
  if (file.exists(coverage_goals_path)) {
    fac_goal_2025 <- read.csv(coverage_goals_path, stringsAsFactors = FALSE)
    coverage_rate <- bymonth %>%
      dplyr::select(in_facid, country, date, installation_phase,
                    cpap.combo.denom, cpap.combo.numer, cpap.combo,
                    kmc.denom, kmc.numer, kmc,
                    hypothermia.denom, hypothermia.numer, hyp_on_adm,
                    phototherapy.denom, phototherapy.numer, phototherapy) %>%
      dplyr::rename(
        cpap.denom = cpap.combo.denom, cpap.numer = cpap.combo.numer, cpap.ratio = cpap.combo,
        hypothermia.ratio = hyp_on_adm, phototherapy.ratio = phototherapy, kmc.ratio = kmc
      ) %>%
      tidyr::pivot_longer(
        cols = matches("\\.denom$|\\.numer$|\\.ratio$"),
        names_to = c("indicator", ".value"),
        names_pattern = "(.*)\\.(.*)"
      ) %>%
      dplyr::rename(value = ratio) %>%
      dplyr::filter(indicator %in% c("cpap", "hypothermia", "kmc", "phototherapy"))
    
    facility_coverage_goal <- coverage_rate %>%
      dplyr::left_join(fac_goal_2025, by = c("in_facid", "country", "indicator")) %>%
      dplyr::mutate(
        reach_target = ifelse(value >= goal2025, 1, 0),
        indicator.label = dplyr::case_when(
          indicator == "cpap" ~ "CPAP for eligible babies",
          indicator == "hypothermia" ~ "Not hypothermic at admission",
          indicator == "kmc" ~ "KMC for 1000-1999g babies",
          indicator == "phototherapy" ~ "Phototherapy for clinical jaundice"
        )
      )
  } else {
    facility_coverage_goal <- NULL
    warning("coverage_goals_2025.csv not found – coverage goal data not created.")
  }
  
  # ---- 10. Remaining indicators run‑chart data ----
  facility_remain_indicators <- bymonth %>%
    dplyr::select(in_facid, date, country, installation_phase,
                  glucose, pulseox, temp, adm_weight, bwt, cpap.combo, cpap_proph, cpap_treat,
                  phototherapy, hyp_dur_stay, hyp_on_adm, hyp_adm_inb, hyp_adm_out,
                  kmc, kmc2000, abx.sepsis.prop, culture.abx.prop, bld_recd) %>%
    tidyr::pivot_longer(
      cols = c(glucose, pulseox, temp, adm_weight, bwt, cpap.combo, cpap_proph, cpap_treat,
               phototherapy, hyp_dur_stay, hyp_on_adm, hyp_adm_inb, hyp_adm_out,
               kmc, kmc2000, abx.sepsis.prop, culture.abx.prop, bld_recd),
      names_to = "indicator",
      values_to = "percent"
    ) %>%
    dplyr::mutate(
      indicator.label = dplyr::case_when(
        indicator == "cpap.combo" ~ "CPAP for eligible babies",
        indicator == "cpap_proph" ~ "CPAP 1000-1499g (prophylactic for all)",
        indicator == "cpap_treat" ~ "CPAP 1500-1999g with symptoms",
        indicator == "phototherapy" ~ "Phototherapy for clinical jaundice",
        indicator == "hyp_dur_stay" ~ "Not hypothermic after admission",
        indicator == "hyp_on_adm" ~ "Not hypothermic at admission",
        indicator == "hyp_adm_inb" ~ "Not hypothermic at admission, inborn",
        indicator == "hyp_adm_out" ~ "Not hypothermic at admission, outborn",
        indicator == "kmc" ~ "KMC 1000-1999g",
        indicator == "kmc2000" ~ "KMC 2000-2499g",
        indicator == "abx.sepsis.prop" ~ "Antibiotics for babies with clinical sepsis",
        indicator == "bld_recd" ~ "Blood culture results recorded",
        indicator == "culture.abx.prop" ~ "Culture done for babies on antibiotics",
        indicator == "glucose" ~ "Glucose monitored at admission",
        indicator == "pulseox" ~ "Pulse oximeter used at admission",
        indicator == "temp" ~ "Temperature taken at admission",
        indicator == "adm_weight" ~ "Weight taken at admission",
        indicator == "bwt" ~ "Weight taken at birth"
      ),
      target = dplyr::case_when(
        indicator %in% c("kmc2000", "kmc", "glucose") ~ 0.75,
        indicator == "phototherapy" ~ 0.90,
        TRUE ~ 1.00
      )
    )
  
  # ---- 11. Facility‑level blood culture test data ----
  facility_blood_culture_test <- dframe %>%
    dplyr::select(in_facid, date, country, installation_phase, in_bld_doc) %>%
    dplyr::mutate(did_blood_test = ifelse(in_bld_doc > 0, 1, 0)) %>%
    dplyr::group_by(date, country, in_facid, installation_phase) %>%
    dplyr::summarise(
      number_of_blood_tests = sum(did_blood_test, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(month = as.Date(date))  # keep as yearmon for consistency
  
  # ---- 12. Write CSV outputs ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(facility_clinical_long,
              file.path(out_dir, "facility_clinical_long.csv"), row.names = FALSE)
    write.csv(facility_cpap_done,
              file.path(out_dir, "facility_cpap_done.csv"), row.names = FALSE)
    write.csv(facility_birth_to_cpap,
              file.path(out_dir, "facility_birth_to_cpap.csv"), row.names = FALSE)
    write.csv(facility_adm_to_cpap,
              file.path(out_dir, "facility_adm_to_cpap.csv"), row.names = FALSE)
    write.csv(facility_hypo_severity,
              file.path(out_dir, "facility_hypo_severity.csv"), row.names = FALSE)
    write.csv(facility_kmc_initiation,
              file.path(out_dir, "facility_kmc_initiation.csv"), row.names = FALSE)
    if (!is.null(facility_coverage_goal))
      write.csv(facility_coverage_goal,
                file.path(out_dir, "facility_coverage_goal.csv"), row.names = FALSE)
    write.csv(facility_remain_indicators,
              file.path(out_dir, "facility_remain_indicators.csv"), row.names = FALSE)
    write.csv(facility_blood_culture_test,
              file.path(out_dir, "facility_blood_culture_test.csv"), row.names = FALSE)
  }
  
  # ---- 13. Generate facility plots (optional) ----
  plots <- list()
  if (return_plots) {
    # Use facility_clinical_long which now has indicator.label and target
    plot_data <- facility_clinical_long
    facility_ids <- unique(plot_data$in_facid)
    clinical_plots <- list()
    cpap_plots <- list()
    btc_plots <- list()
    thermal_plots <- list()
    
    indicator_order <- c(
      "Glucose monitored at admission",
      "Pulse oximeter used at admission",
      "Temperature taken at admission",
      "Weight taken at admission",
      "Weight taken at birth",
      "CPAP for eligible babies",
      "CPAP 1000-1499g (prophylactic for all)",
      "CPAP 1500-1999g with symptoms",
      "Phototherapy for clinical jaundice",
      "Not hypothermic after admission",
      "Not hypothermic at admission",
      "Not hypothermic at admission, inborn",
      "Not hypothermic at admission, outborn",
      "KMC 1000-1999g",
      "KMC 2000-2499g",
      "Antibiotics for babies with clinical sepsis",
      "Culture done for babies on antibiotics",
      "Blood culture results recorded"
    )
    
    for (fac in facility_ids) {
      fac_data <- plot_data %>% dplyr::filter(in_facid == fac)
      if (nrow(fac_data) == 0) next
      
      p <- ggplot2::ggplot(fac_data,
                           ggplot2::aes(x = date, y = percent, group = 1)) +
        ggplot2::geom_line(color = "steelblue", linewidth = 0.8) +
        ggplot2::geom_point(size = 1.5, color = "steelblue") +
        ggplot2::geom_hline(ggplot2::aes(yintercept = target), linetype = "dashed", color = "red") +
        zoo::scale_x_yearmon(name = "Month",
                             breaks = unique(fac_data$date),
                             labels = format(unique(fac_data$date), "%b '%y")) +
        ggplot2::scale_y_continuous(name = "Percent",
                                    labels = scales::percent_format(accuracy = 1),
                                    limits = c(0, 1)) +
        ggplot2::labs(title = paste("Facility", fac, "Clinical Indicators")) +
        ggplot2::theme_bw() +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 7),
          strip.text = ggplot2::element_text(size = 8),
          plot.title = ggplot2::element_text(size = 12, face = "bold")
        ) +
        ggplot2::facet_wrap(~ factor(indicator.label, levels = indicator_order), ncol = 3)
      clinical_plots[[as.character(fac)]] <- p
      
      # CPAP done bar plot
      cpap_fac <- facility_cpap_done %>% dplyr::filter(in_facid == fac)
      if (nrow(cpap_fac) > 0) {
        cpap_long <- cpap_fac %>%
          tidyr::pivot_longer(cols = c(cpap_done, deaths),
                              names_to = "type", values_to = "count") %>%
          dplyr::mutate(type = factor(type, levels = c("cpap_done", "deaths"),
                                      labels = c("Number of CPAPs done", "Number of deaths")))
        p_cpap <- ggplot2::ggplot(cpap_long,
                                  ggplot2::aes(x = month, y = count, fill = type)) +
          ggplot2::geom_bar(stat = "identity", position = "identity") +
          ggplot2::scale_fill_manual(values = c("Number of CPAPs done" = "#1F449C",
                                                "Number of deaths" = "#F05039")) +
          ggplot2::geom_text(data = subset(cpap_long, type == "Number of CPAPs done"),
                             ggplot2::aes(label = ifelse(count > 0, count, "")),
                             vjust = -0.2, size = 2.5) +
          ggplot2::geom_text(data = subset(cpap_long, type == "Number of deaths"),
                             ggplot2::aes(label = ifelse(count > 0, count, "")),
                             vjust = 0.5, size = 2.5, color = "white") +
          zoo::scale_x_yearmon(name = "Month",
                               breaks = unique(cpap_long$month),
                               labels = format(unique(cpap_long$month), "%b '%y")) +
          ggplot2::labs(title = paste("Facility", fac, "CPAP usage and mortality"),
                        fill = "") +
          ggplot2::theme_bw() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                         legend.position = "top") +
          ggplot2::facet_wrap(~ bwcat_new, ncol = 2)
        cpap_plots[[as.character(fac)]] <- p_cpap
      }
      
      # Birth to CPAP time plot
      btc_fac <- facility_birth_to_cpap %>% dplyr::filter(in_facid == fac)
      if (nrow(btc_fac) > 0) {
        p_btc <- ggplot2::ggplot(btc_fac,
                                 ggplot2::aes(x = month, y = prop, fill = birth_to_cpap_cat)) +
          ggplot2::geom_bar(stat = "identity", position = "stack", color = "white") +
          ggplot2::geom_text(ggplot2::aes(label = n),
                             position = ggplot2::position_stack(vjust = 0.5),
                             size = 2.5, color = "black") +
          ggplot2::scale_fill_manual(values = c("Missing data" = "#BFBFBF",
                                                ">24 Hrs" = "#E57A77",
                                                "12-24 Hrs" = "#eebab4",
                                                "4-12 Hrs" = "#FED976",
                                                "1-4 Hrs" = "#7ca1cc",
                                                "≤1 Hrs" = "#3d65a5"),
                                     name = "Time to CPAP") +
          ggplot2::scale_y_continuous(labels = scales::percent_format()) +
          zoo::scale_x_yearmon(name = "Month",
                               breaks = unique(btc_fac$month),
                               labels = format(unique(btc_fac$month), "%b '%y")) +
          ggplot2::labs(title = paste("Facility", fac, "Time from birth to CPAP initiation")) +
          ggplot2::theme_bw() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                         legend.position = "top")
        btc_plots[[as.character(fac)]] <- p_btc
      }
      
      # Thermal status plot
      thermal_fac <- facility_hypo_severity %>% dplyr::filter(in_facid == fac)
      if (nrow(thermal_fac) > 0) {
        p_thermal <- ggplot2::ggplot(thermal_fac,
                                     ggplot2::aes(x = month, y = percent, fill = temp_category)) +
          ggplot2::geom_bar(stat = "identity", position = "fill") +
          ggplot2::geom_text(ggplot2::aes(label = ifelse(percent > 0.05,
                                                         scales::percent(percent, 1), "")),
                             position = ggplot2::position_stack(vjust = 0.5),
                             size = 2.5, color = "black") +
          ggplot2::scale_fill_manual(name = "Temperature category",
                                     values = c("Fever ≥37.5°C" = "#9B59B6",
                                                "Normal 36.5–37.4°C" = "#2ECC71",
                                                "Mild Hypothermia 36–36.4°C" = "#F1C40F",
                                                "Moderate Hypothermia 32–35.9°C" = "#E67E22",
                                                "Severe Hypothermia <32°C" = "#8B0000")) +
          ggplot2::scale_y_continuous(labels = scales::percent_format()) +
          zoo::scale_x_yearmon(name = "Month",
                               breaks = unique(thermal_fac$month),
                               labels = format(unique(thermal_fac$month), "%b '%y")) +
          ggplot2::labs(title = paste("Facility", fac, "Thermal status at admission")) +
          ggplot2::theme_bw() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                         legend.position = "top")
        thermal_plots[[as.character(fac)]] <- p_thermal
      }
    }
    
    plots <- list(
      clinical_run_charts = clinical_plots,
      cpap_done = cpap_plots,
      birth_to_cpap = btc_plots,
      thermal_status = thermal_plots
    )
  }
  
  # ---- 14. Return ----
  result <- list(
    facility_monthly_data = facility_clinical_long,
    facility_cpap_done = facility_cpap_done,
    facility_birth_to_cpap = facility_birth_to_cpap,
    facility_adm_to_cpap = facility_adm_to_cpap,
    facility_hypo_severity = facility_hypo_severity,
    facility_kmc_initiation = facility_kmc_initiation,
    facility_coverage_goal = facility_coverage_goal,
    facility_remain_indicators = facility_remain_indicators,
    facility_blood_culture_test = facility_blood_culture_test
  )
  if (return_plots) {
    result$plots <- plots
  }
  return(result)
}
# ------------------------------------------------------------------------------
# Example usage (as in the original script)
cat(' ', sep = '\n')
cat('\033[34m 1. Generating Clinical Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))

res <- process_facility_clinical_indicators(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m Clinical Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

# Access data
head(res$facility_blood_culture_test)

# Draw a clinical run chart for facility 272
grid::grid.draw(res$plots$clinical_run_charts[["272"]])
