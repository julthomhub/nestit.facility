#' Process Raw Context Tracker Data for a Single Facility
#'
#' Reads raw context tracker data (any of the six country formats), applies
#' cleaning, splits into weekly and monthly data frames, and writes CSV files.
#'
#' @param data A data frame containing the raw context tracker records.
#' @param format Character string: `"ng"`, `"tz"`, `"mw"`, `"et"`, `"ke"`, or `"standard"`.
#' @param install_date A Date object or character string in `"YYYY-MM-DD"` format.
#'   Used to compute `installation_phase`.
#' @param output_dir Optional path where `datawarehouse` subfolder will be created.
#'   If `NULL`, no files are written.
#'
#' @return A list with two data frames: `weekly_context` and `monthly_context`.
#' @export
#'
#' @importFrom dplyr %>% mutate case_when select filter rename distinct_at group_by
#' @importFrom dplyr slice_max ungroup left_join across any_of
#' @importFrom tidyr replace_na
#' @importFrom lubridate as.Date day
#' @importFrom zoo as.yearmon
#' @importFrom rlang sym
process_context_data <- function(data,
                                 format = c("ng", "tz", "mw", "et", "ke", "standard"),
                                 install_date,
                                 output_dir = NULL) {
  
  format <- match.arg(format)
  
  # Step 1 – Format‑specific preprocessing (rename facility ID column)
  data <- preprocess_context_standard(data, format)
  
  # Step 2 – Common cleaning, splitting, and final renaming
  result <- common_context_processing(data, install_date)
  
  # Step 3 – Write CSV files if output_dir provided
  if (!is.null(output_dir)) {
    cat('   Writing facility context tracker files to datawarehouse folder\n')
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(result$weekly_context,
              file.path(out_dir, "weekly_context.csv"), row.names = FALSE)
    write.csv(result$monthly_context,
              file.path(out_dir, "monthly_context.csv"), row.names = FALSE)
  }
  
  invisible(result)
}

# ----------------------------------------------------------------------
# Helper: Standard preprocessing (rename facility ID, add missing columns)
# ----------------------------------------------------------------------
preprocess_context_standard <- function(data, format) {
  cat('   Loading and formatting facility context tracker data\n')
  
  # Map format to facility ID column name
  facid_col <- switch(
    format,
    ng = "tr_id_facid_nga",
    tz = "tr_id_facid_tz",
    mw = "tr_id_facid_mw",
    et = "tr_id_facid_et",
    ke = "tr_id_facid_ke",
    standard = "in_facid"
  )
  
  if (format != "standard") {
    if (!facid_col %in% names(data)) {
      warning("Facility ID column '", facid_col, "' not found. Adding as NA.")
      data[[facid_col]] <- NA
    }
    data <- data %>% dplyr::rename(in_facid = !!rlang::sym(facid_col))
  } else if (!"in_facid" %in% names(data)) {
    stop("For 'standard' format, data must contain a column 'in_facid'.")
  }
  
  # Required columns (exactly as in original select lists)
  required_cols <- c(
    "tr_id_dtfrm", "tr_id_ctry", "tr_id_wkmo", "context_tracker_complete",
    "tr_wk_pw", "tr_wk_h2o", "tr_wk_td_rn_exc", "tr_wk_lstn_rn_exc",
    "tr_hr_rost_dr", "tr_hr_rost_dr_trn", "tr_hr_td_dr_phy", "tr_hr_lstn_dr_phy",
    "tr_hr_td_co_phy", "tr_hr_lstn_co_phy", "tr_hr_rost_rn", "tr_hr_rost_rn_trn",
    "tr_cot_num",
    "tr_cons_tmp_pr_rsus", "tr_cons_tmp_icb_pr", "tr_cons_gn_sucth", "tr_cons_o2_can_nu",
    "tr_cons_gn_po2", "tr_cons_cp_cpg", "tr_cons_pt_biltst", "tr_cons_gn_glc_cons",
    "tr_hr_td_bmet_phy", "tr_hr_td_bmet_trn", "tr_hr_lstn_bmet_phy",
    "tr_eqt_tmp_rsus_avl", "tr_eqt_tmp_rsus_fc",
    "tr_eqt_tmp_icb_avl", "tr_eqt_tmp_icb_fc",
    "tr_eqt_gn_dthm_avl", "tr_eqt_gn_dthm_fc",
    "tr_eqt_tmp_ht",
    "tr_eqt_tmp_rmht_avl", "tr_eqt_tmp_rmht_fc",
    "tr_eqt_o2_sucm_avl", "tr_eqt_o2_sucm_fc",
    "tr_eqt_o2_o2cr_avl", "tr_eqt_o2_o2cr_fc",
    "tr_eqt_o2_o2cy_avl", "tr_eqt_o2_o2cy_fc",
    "tr_eqt_o2_o2fs_avl", "tr_eqt_o2_o2fs_fc",
    "tr_eqt_o2_prt_avl", "tr_eqt_o2_prt_fc",
    "tr_eqt_gn_po2_avl", "tr_eqt_gn_po2_fc",
    "tr_eqt_cp_cp_avl", "tr_eqt_cp_cp_fc",
    "tr_eqt_pt_avl", "tr_eqt_pt_fc",
    "tr_eqt_pt_lm_avl", "tr_eqt_pt_lm_fc",
    "tr_eqt_pt_bilm_avl", "tr_eqt_pt_bilm_fc",
    "tr_eqt_iv_sypivp_avl", "tr_eqt_iv_sypivp_fc",
    "tr_eqt_gn_glc_avl", "tr_eqt_gn_glc_fc",
    "tr_eqt_gn_hbm_avl", "tr_eqt_gn_hbm_fc",
    "tr_eqt_gn_dscl_avl", "tr_eqt_gn_dscl_fc",
    "tr_id_tm",
    "tr_p_epin", "tr_p_amino", "tr_p_amox", "tr_p_amp", "tr_p_caff",
    "tr_p_crpn", "tr_p_dext_10", "tr_p_gent", "lab_p_phno", "tr_p_vitk"
  )
  
  # Add missing columns as NA
  missing <- setdiff(required_cols, names(data))
  if (length(missing) > 0) {
    warning("Missing columns added as NA: ", paste(missing, collapse = ", "))
    for (col in missing) data[[col]] <- NA
  }
  
  # Select only required columns (plus in_facid)
  data <- data %>% dplyr::select(dplyr::any_of(c("in_facid", required_cols)))
  
  # Convert tr_id_ctry numeric code to country name
  if ("tr_id_ctry" %in% names(data) && is.numeric(data$tr_id_ctry)) {
    data <- data %>%
      dplyr::mutate(
        country = dplyr::case_when(
          tr_id_ctry == 1 ~ "Malawi",
          tr_id_ctry == 2 ~ "Kenya",
          tr_id_ctry == 3 ~ "Tanzania",
          tr_id_ctry == 4 ~ "Nigeria",
          tr_id_ctry == 5 ~ "Ethiopia",
          TRUE ~ as.character(tr_id_ctry)
        )
      ) %>%
      dplyr::select(-tr_id_ctry)
  } else if ("tr_id_ctry" %in% names(data)) {
    data <- data %>% dplyr::rename(country = tr_id_ctry)
  } else {
    data$country <- NA_character_
  }
  
  cat('   ....Facility context tracker data successfully formatted\n\n')
  return(data)
}

# ----------------------------------------------------------------------
# Helper: Common processing (date conversion, splitting, duplication, renaming)
# ----------------------------------------------------------------------
common_context_processing <- function(data, install_date) {
  cat('   Performing common preprocessing on context tracker data\n')
  
  # 1. Convert dates and create month
  data <- data %>%
    dplyr::mutate(
      tr_id_dtfrm = as.Date(tr_id_dtfrm),
      month = zoo::as.yearmon(tr_id_dtfrm)
    )
  
  # 2. Replace -1 with NA
  data[data == -1] <- NA
  
  # 3. Split into weekly and monthly data frames
  weekly_raw <- data %>%
    dplyr::filter(tr_id_wkmo == 1) %>%
    dplyr::select(tr_id_dtfrm, country, in_facid,
                  tr_wk_pw, tr_wk_h2o, tr_wk_td_rn_exc, tr_wk_lstn_rn_exc,
                  tr_id_tm)
  
  monthly_raw <- data %>%
    dplyr::filter(tr_id_wkmo == 2) %>%
    dplyr::select(-dplyr::any_of(c("tr_wk_pw", "tr_wk_h2o",
                                   "tr_wk_td_rn_exc", "tr_wk_lstn_rn_exc")))
  
  # 4. Clean weekly data
  weekly <- weekly_raw %>%
    # Remove duplicate rows based on all columns except timestamp
    dplyr::distinct_at(dplyr::vars(-tr_id_tm), .keep_all = TRUE) %>%
    # Remove rows where all four weekly variables are NA
    dplyr::mutate(all_na = rowSums(is.na(dplyr::across(c(tr_wk_pw, tr_wk_h2o,
                                                         tr_wk_td_rn_exc, tr_wk_lstn_rn_exc)))) == 4) %>%
    dplyr::filter(!all_na) %>%
    dplyr::select(-all_na) %>%
    # For duplicates on same facility and date, keep the latest timestamp
    dplyr::group_by(in_facid, tr_id_dtfrm) %>%
    dplyr::slice_max(order_by = tr_id_tm, with_ties = FALSE) %>%
    dplyr::ungroup()
  
  # 5. Clean monthly data
  monthly <- monthly_raw %>%
    dplyr::filter(context_tracker_complete != 0) %>%   # 0 = incomplete form
    dplyr::distinct() %>%
    dplyr::group_by(in_facid, tr_id_dtfrm) %>%
    dplyr::mutate(dupe = n() > 1) %>%
    dplyr::ungroup()
  
  # Adjust month for entries submitted on the 1st-5th of the month
  monthly <- monthly %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::mutate(dup.month = n() > 1) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      month = ifelse(dup.month & lubridate::day(tr_id_dtfrm) <= 5,
                     month - 1/12, month)
    ) %>%
    dplyr::mutate(month = zoo::as.yearmon(month))
  
  # For each facility and adjusted month, keep the latest entry
  monthly <- monthly %>%
    dplyr::group_by(in_facid, month) %>%
    dplyr::filter(tr_id_dtfrm == max(tr_id_dtfrm, na.rm = TRUE)) %>%
    dplyr::ungroup()
  
  # 6. Compute bed capacity (inf_nu_cap) – sum of cots, radiant warmers, incubators
  monthly <- monthly %>%
    dplyr::mutate(
      inf_nu_cap = dplyr::case_when(
        !is.na(tr_cot_num) & !is.na(tr_eqt_tmp_rsus_avl) & !is.na(tr_eqt_tmp_icb_avl) ~
          tr_cot_num + tr_eqt_tmp_rsus_avl + tr_eqt_tmp_icb_avl,
        TRUE ~ NA_real_
      )
    )
  
  # 7. Add installation phase (using the provided install_date)
  install_date <- as.Date(install_date)
  add_phase <- function(df) {
    df %>%
      dplyr::mutate(
        installation_phase = dplyr::case_when(
          in_facid == 138 ~ "Phase I",
          in_facid %in% c(412, 413) ~ "Phase II",
          install_date < as.Date("2024-09-01") ~ "Phase I",
          TRUE ~ "Phase II"
        )
      )
  }
  
  weekly <- weekly %>% add_phase()
  monthly <- monthly %>% add_phase()
  
  # 8. FINAL RENAMING (CRITICAL: matches original output)
  #    Weekly: rename 'tr_id_dtfrm' -> 'date', 'tr_wk_pw' -> 'ev_pw'
  weekly <- weekly %>%
    dplyr::rename(date = tr_id_dtfrm, ev_pw = tr_wk_pw)
  
  cat('   ....common preprocessing tasks completed\n\n')
  
  list(weekly_context = weekly, monthly_context = monthly)
}

# ----------------------------------------------------------------------
# Example usage (for a single facility, e.g., Kenya)
# ----------------------------------------------------------------------

# Read raw context tracker data for a facility (e.g., from Kenya)
raw_context <- read.csv("kenya_240_context_tracker.csv")

cat(' ', sep = '\n')
cat('\033[34m 2. Standardize the facility Context tracker variables..,\033[0m', sep = '\n')
# Process it
source(paste0(getwd(),'/handler_helpers.R'))

result <- process_context_data(
  data = raw_context,
  format = "ke",
  install_date = "2019-10-25",
  output_dir = getwd()   # saves to ./datawarehouse/weekly_context.csv and monthly_context.csv
)
cat('  \033[34m Context tracker data Standardization successfully completed..,\033[0m', sep = '\n')
cat(' ', sep = '\n')