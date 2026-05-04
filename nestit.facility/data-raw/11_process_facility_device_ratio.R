#' Process facility‑level device ratio and utilisation data
#'
#' @param nid_data Optional facility NID data frame. If `NULL`, reads from `data_path/facility_nid_data.csv`.
#' @param device_data Optional device_data.csv. If `NULL`, reads from `data_path/device_data_240.csv`.
#' @param monthly_context_data Optional monthly_context.csv. If `NULL`, reads from `data_path/monthly_context.csv`.
#' @param weekly_context_data Optional weekly_context.csv. If `NULL`, reads from `data_path/weekly_context.csv`.
#' @param hadli_uti_archive_data Optional hadli_archive_uti_data.csv. If `NULL`, reads from `data_path/hadli_archive_uti_data_240.csv`.
#' @param data_path Base directory containing the CSV files (typically the `datawarehouse` folder).
#' @param output_dir Output directory for writing CSV files (creates `datawarehouse` subfolder).
#' @param install_date Installation date (Date or "YYYY-MM-DD") – data before this date is excluded.
#' @param start_date Start date for filtering (Date). Default = 12 months ago.
#' @param end_date End date for filtering (Date). Default = Sys.Date().
#' @param return_plots Logical; if `TRUE`, return a list of `ggplot` objects for each indicator.
#'
#' @return A list with components: `device_baby_data`, `intermittent_device_nurse`, `cpap_type_data`, `hadli_utilization`, `plots`.
#'
#' @export
process_facility_device_ratio <- function(nid_data = NULL,
                                          device_data = NULL,
                                          monthly_context_data = NULL,
                                          weekly_context_data = NULL,
                                          hadli_uti_archive_data = NULL,
                                          data_path = NULL,
                                          output_dir = NULL,
                                          install_date = NULL,
                                          start_date = NULL,
                                          end_date = NULL,
                                          return_plots = TRUE) {
  
  # ---- Helper to read CSV ----
  read_if_null <- function(arg, filename) {
    if (!is.null(arg)) return(arg)
    if (is.null(data_path)) return(NULL)
    path <- file.path(data_path, filename)
    if (file.exists(path)) return(read.csv(path, stringsAsFactors = FALSE))
    return(NULL)
  }
  
  # ---- Load raw data ----
  nid <- read_if_null(nid_data, "facility_nid_data.csv")
  device <- read_if_null(device_data, "device_data_240.csv")
  monthly_ctx <- read_if_null(monthly_context_data, "monthly_context.csv")
  weekly_ctx <- read_if_null(weekly_context_data, "weekly_context.csv")
  hadli_uti_arc <- read_if_null(hadli_uti_archive_data, "hadli_archive_uti_data_240.csv")
  
  if (is.null(nid)) stop("facility_nid_data.csv required")
  if (is.null(device) && is.null(monthly_ctx))
    warning("Neither device_data.csv nor monthly_context.csv found – device counts may be missing")
  
  # ---- Date ranges ----
  if (is.null(start_date)) start_date <- Sys.Date() - 365 else start_date <- as.Date(start_date)
  if (is.null(end_date)) end_date <- Sys.Date() else end_date <- as.Date(end_date)
  if (!is.null(install_date)) install_date <- as.Date(install_date)
  
  # ---- Ensure all date columns are Date class ----
  nid <- nid %>%
    dplyr::mutate(
      in_doa = as.Date(in_doa),
      in_dis_dod = as.Date(in_dis_dod)
    )
  
  # Filter to date range and installation
  nid <- nid %>%
    dplyr::filter(in_doa >= start_date, in_doa <= end_date)
  if (!is.null(install_date)) {
    nid <- nid %>% dplyr::filter(in_doa >= install_date)
  }
  
  # ----------------------------------------------------------------------------
  # 1. Continuously used devices (CPAP, Phototherapy) vs eligible babies
  # ----------------------------------------------------------------------------
  eligible_baby <- nid %>%
    dplyr::filter(in_rec_typ == 2) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(in_doa),
      bwcat_new = factor(bwcat_new)
    ) %>%
    dplyr::filter(month >= zoo::as.yearmon("2021-09-01"),
                  month >= zoo::as.yearmon(start_date),
                  month <= zoo::as.yearmon(end_date))
  
  compute_eligible_daily <- function(df, device_type) {
    if (device_type == "CPAP") {
      eligible <- df %>%
        dplyr::filter(
          bwcat_new == "1000-1499" |
            (bwcat_new == "1500-1999" & respdist2 == 1 & loO2 == 1) |
            (bwcat_new == "1500-1999" & in_rds == 1 & country == "Kenya")
        )
    } else if (device_type == "phototherapy") {
      eligible <- df %>% dplyr::filter(requires_phototherapy == 1)
    } else {
      return(NULL)
    }
    if (nrow(eligible) == 0) return(NULL)
    
    eligible <- eligible %>%
      dplyr::mutate(
        in_doa = as.Date(in_doa),
        in_dis_dod = as.Date(in_dis_dod),
        in_dis_dod = dplyr::if_else(is.na(in_dis_dod) | in_dis_dod > end_date,
                                    end_date, in_dis_dod),
        length_of_stay = as.numeric(in_dis_dod - in_doa + 1)
      )
    
    if (device_type == "CPAP") {
      eligible <- eligible %>% dplyr::mutate(length_of_stay = dplyr::if_else(length_of_stay <= 6, length_of_stay, 7))
    } else {
      eligible <- eligible %>% dplyr::mutate(length_of_stay = dplyr::if_else(length_of_stay <= 3, length_of_stay, 4))
    }
    eligible <- eligible %>% dplyr::mutate(in_dis_dod = in_doa + length_of_stay - 1)
    
    start_daily <- max(min(eligible$in_doa, na.rm = TRUE), as.Date("2021-12-01"))
    dates <- seq.Date(from = start_daily, to = end_date, by = "day")
    if (length(dates) == 0) return(NULL)
    census <- sapply(dates, function(d) sum(eligible$in_doa <= d & eligible$in_dis_dod >= d, na.rm = TRUE))
    daily <- data.frame(in_facid = unique(eligible$in_facid), date = dates, max_baby_in_ward = census)
    daily <- daily %>%
      dplyr::mutate(month = zoo::as.yearmon(date)) %>%
      dplyr::group_by(month) %>%
      dplyr::summarise(max_baby_in_ward = max(max_baby_in_ward, na.rm = TRUE), .groups = "drop")
    return(daily)
  }
  
  eligible_cpap <- compute_eligible_daily(eligible_baby, "CPAP")
  eligible_photo <- compute_eligible_daily(eligible_baby, "phototherapy")
  
  # ---- Helper to get device counts, correctly mapping column names ----
  get_device_counts <- function(device_var, device_name) {
    dev_all <- NULL
    
    # device_data uses column name directly (e.g., "md_eqt_cp_cp_fc", "md_eqt_pt_fc")
    if (!is.null(device)) {
      dev_old <- device %>%
        dplyr::select(in_facid, month = month, !!rlang::sym(device_var)) %>%
        dplyr::filter(!is.na(month)) %>%
        dplyr::mutate(month = zoo::as.yearmon(month))
      dev_all <- dplyr::bind_rows(dev_all, dev_old)
    }
    
    # monthly_context uses "tr_" + the core name (remove "md_")
    if (!is.null(monthly_ctx)) {
      core_name <- sub("^md_", "", device_var)   # e.g., "eqt_cp_cp_fc"
      ctx_col <- paste0("tr_", core_name)        # e.g., "tr_eqt_cp_cp_fc"
      dev_new <- monthly_ctx %>%
        dplyr::select(tr_id_dtfrm, in_facid, !!rlang::sym(ctx_col)) %>%
        dplyr::mutate(month = zoo::as.yearmon(tr_id_dtfrm)) %>%
        dplyr::group_by(in_facid, month) %>%
        dplyr::summarise(!!device_var := ceiling(mean(!!rlang::sym(ctx_col), na.rm = TRUE)), .groups = "drop")
      dev_new <- dev_new %>% dplyr::rename(number_of_device = all_of(device_var))
      dev_all <- dplyr::bind_rows(dev_all, dev_new)
    }
    
    if (is.null(dev_all) || nrow(dev_all) == 0) return(NULL)
    dev_all <- dev_all %>% dplyr::distinct()
    if (!is.null(install_date)) {
      dev_all <- dev_all %>% dplyr::filter(month >= zoo::as.yearmon(install_date))
    }
    return(dev_all)
  }
  
  cpap_dev <- get_device_counts(device_var = "md_eqt_cp_cp_fc", device_name = "CPAP")
  photo_dev <- get_device_counts(device_var = "md_eqt_pt_fc", device_name = "Phototherapy")
  
  merge_device_baby <- function(baby_df, dev_df, dev_name) {
    if (is.null(baby_df) || nrow(baby_df) == 0) return(NULL)
    if (is.null(dev_df) || nrow(dev_df) == 0) {
      dev_df <- data.frame(month = unique(baby_df$month), number_of_device = NA)
      dev_df$month <- zoo::as.yearmon(dev_df$month)
    }
    baby_df <- baby_df %>% dplyr::mutate(month = zoo::as.yearmon(month))
    dev_df <- dev_df %>% dplyr::mutate(month = zoo::as.yearmon(month))
    df <- baby_df %>%
      dplyr::full_join(dev_df, by = "month") %>%
      dplyr::mutate(
        device_baby_diff = number_of_device - max_baby_in_ward,
        days_of_not_enough = dplyr::if_else(device_baby_diff < 0, 1, 0),
        target = dplyr::case_when(
          is.na(device_baby_diff) ~ "Missing data",
          device_baby_diff >= 0 ~ "Enough devices every day",
          device_baby_diff < 0 & days_of_not_enough <= 10 ~ "Not enough for 10 or fewer days",
          device_baby_diff < 0 ~ "Not enough for more than 10 days"
        ),
        device = dev_name
      ) %>%
      dplyr::select(month, max_baby_in_ward, number_of_device, device_baby_diff, target, device)
    return(df)
  }
  
  cpab_baby <- merge_device_baby(eligible_cpap, cpap_dev, "CPAP")
  photo_baby <- merge_device_baby(eligible_photo, photo_dev, "Phototherapy")
  device_baby_data <- dplyr::bind_rows(cpab_baby, photo_baby)
  
  # ----------------------------------------------------------------------------
  # 2. Intermittent devices (glucometer, pulse oximeter) per daytime nurse
  # ----------------------------------------------------------------------------
  nurse_weekly <- NULL
  if (!is.null(weekly_ctx)) {
    nurse_weekly <- weekly_ctx %>%
      dplyr::select(date, in_facid, tr_wk_td_rn_exc) %>%
      dplyr::filter(!is.na(tr_wk_td_rn_exc), tr_wk_td_rn_exc >= 0) %>%
      dplyr::mutate(month = zoo::as.yearmon(date), date = as.Date(date))
  }
  
  get_intermittent_device <- function(dev_col) {
    if (is.null(monthly_ctx)) return(NULL)
    # dev_col is "md_eqt_gn_glc_fc" -> core = "eqt_gn_glc_fc", ctx_col = "tr_eqt_gn_glc_fc"
    core_name <- sub("^md_", "", dev_col)
    ctx_col <- paste0("tr_", core_name)
    df <- monthly_ctx %>%
      dplyr::select(tr_id_dtfrm, in_facid, !!rlang::sym(ctx_col)) %>%
      dplyr::filter(!!rlang::sym(ctx_col) >= 0) %>%
      dplyr::mutate(month = zoo::as.yearmon(tr_id_dtfrm)) %>%
      dplyr::group_by(in_facid, month) %>%
      dplyr::summarise(!!dev_col := ceiling(mean(!!rlang::sym(ctx_col), na.rm = TRUE)), .groups = "drop")
    if (!is.null(device)) {
      old_dev <- device %>%
        dplyr::select(in_facid, month = month, !!rlang::sym(dev_col)) %>%
        dplyr::filter(!is.na(month)) %>%
        dplyr::mutate(month = zoo::as.yearmon(month))
      df <- dplyr::bind_rows(df, old_dev) %>% dplyr::distinct()
    }
    if (!is.null(install_date)) {
      df <- df %>% dplyr::filter(month >= zoo::as.yearmon(install_date))
    }
    return(df)
  }
  
  glucometer_monthly <- get_intermittent_device("md_eqt_gn_glc_fc")
  pulseox_monthly <- get_intermittent_device("md_eqt_gn_po2_fc")
  
  nurse_monthly <- NULL
  if (!is.null(nurse_weekly)) {
    nurse_monthly <- nurse_weekly %>%
      dplyr::group_by(month) %>%
      dplyr::summarise(hr_nu_td_rnexc_tot = ceiling(mean(tr_wk_td_rn_exc, na.rm = TRUE)), .groups = "drop")
  }
  
  inter_dev <- function(dev_df, dev_name) {
    if (is.null(dev_df) || nrow(dev_df) == 0) return(NULL)
    if (is.null(nurse_monthly) || nrow(nurse_monthly) == 0) return(NULL)
    df <- dev_df %>%
      dplyr::inner_join(nurse_monthly, by = "month") %>%
      dplyr::mutate(
        device_to_nurse_rt = !!rlang::sym(dev_name) / hr_nu_td_rnexc_tot,
        ratio_range = dplyr::case_when(
          device_to_nurse_rt == 0 ~ "Zero functional devices",
          device_to_nurse_rt > 0 & device_to_nurse_rt < 1/3 ~ "1 device for 4 or more nurses",
          device_to_nurse_rt >= 1/3 & !is.infinite(device_to_nurse_rt) ~ "1 device for 3 or fewer nurses",
          is.infinite(device_to_nurse_rt) ~ "Zero nurses",
          TRUE ~ "Missing data"
        ),
        device = dev_name
      ) %>%
      dplyr::select(month, hr_nu_td_rnexc_tot, number_of_device = !!rlang::sym(dev_name),
                    device_to_nurse_rt, ratio_range, device)
    return(df)
  }
  
  glu_data <- inter_dev(glucometer_monthly, "md_eqt_gn_glc_fc")
  pulse_data <- inter_dev(pulseox_monthly, "md_eqt_gn_po2_fc")
  intermittent_device_nurse <- dplyr::bind_rows(glu_data, pulse_data)
  
  # ----------------------------------------------------------------------------
  # 3. CPAP types (from NID data)
  # ----------------------------------------------------------------------------
  cpap_type_data <- nid %>%
    dplyr::filter(in_cp_admin == 1, !is.na(in_cp_typ)) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(in_doa),
      cpap_type = dplyr::case_when(
        in_cp_typ == 1 ~ "Improvised bubble CPAP with 100% oxygen",
        in_cp_typ == 2 ~ "CPAP blends oxygen",
        in_cp_typ == 3 ~ "CPAP blends oxygen and humidifies",
        in_cp_typ == 4 ~ "CPAP blends oxygen, humidifies and heats",
        in_cp_typ == 5 ~ "Mechanical ventilator on nasal CPAP mode",
        TRUE ~ "Not documented"
      )
    ) %>%
    dplyr::group_by(month, cpap_type) %>%
    dplyr::summarise(type_cnt = dplyr::n(), .groups = "drop") %>%
    dplyr::group_by(month) %>%
    dplyr::mutate(total_cnt = sum(type_cnt), type_ratio = type_cnt / total_cnt) %>%
    dplyr::ungroup()
  
  # ----------------------------------------------------------------------------
  # 4. Hadli device utilisation (if archive exists)
  # ----------------------------------------------------------------------------
  hadli_utilization <- NULL
  if (!is.null(hadli_uti_arc) && nrow(hadli_uti_arc) > 0) {
    hadli_uti_arc <- hadli_uti_arc %>%
      dplyr::mutate(
        Date = as.Date(Date),
        month = zoo::as.yearmon(Date),
        HoursOn = as.numeric(HoursOn)
      ) %>%
      dplyr::filter(month >= zoo::as.yearmon(start_date), month <= zoo::as.yearmon(end_date))
    
    if (!is.null(install_date)) {
      hadli_uti_arc <- hadli_uti_arc %>% dplyr::filter(Date >= install_date)
    }
    
    hadli_utilization <- hadli_uti_arc %>%
      dplyr::group_by(DeviceName, month) %>%
      dplyr::summarise(
        recorded_days = dplyr::n_distinct(Date),
        recorded_devices = dplyr::n_distinct(AssetTag),
        working_hours = sum(HoursOn, na.rm = TRUE),
        total_hours = 24 * recorded_days * recorded_devices,
        utilization = ifelse(total_hours == 0, NA_real_, working_hours / total_hours),
        uti_percent = ifelse(!is.na(utilization), paste0(round(utilization * 100, 1), "%"), NA_character_),
        .groups = "drop"
      ) %>%
      dplyr::filter(!is.na(utilization))
  }
  
  # ----------------------------------------------------------------------------
  # 5. Write CSV outputs
  # ----------------------------------------------------------------------------
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    if (!is.null(device_baby_data)) write.csv(device_baby_data, file.path(out_dir, "facility_device_baby.csv"), row.names = FALSE)
    if (!is.null(intermittent_device_nurse)) write.csv(intermittent_device_nurse, file.path(out_dir, "facility_intermittent_device_nurse.csv"), row.names = FALSE)
    if (!is.null(cpap_type_data)) write.csv(cpap_type_data, file.path(out_dir, "facility_cpap_type.csv"), row.names = FALSE)
    if (!is.null(hadli_utilization)) write.csv(hadli_utilization, file.path(out_dir, "facility_hadli_utilization.csv"), row.names = FALSE)
  }
  
  # ----------------------------------------------------------------------------
  # 6. Generate plots (single facility)
  # ----------------------------------------------------------------------------
  plots <- list()
  if (return_plots) {
    if (!is.null(device_baby_data) && nrow(device_baby_data) > 0) {
      p1 <- ggplot2::ggplot(device_baby_data, ggplot2::aes(x = month)) +
        ggplot2::geom_line(ggplot2::aes(y = number_of_device, color = "Functional Devices"), linewidth = 0.8) +
        ggplot2::geom_point(ggplot2::aes(y = number_of_device, color = "Functional Devices")) +
        ggplot2::geom_line(ggplot2::aes(y = max_baby_in_ward, color = "Eligible babies"), linewidth = 0.8) +
        ggplot2::geom_point(ggplot2::aes(y = max_baby_in_ward, color = "Eligible babies")) +
        ggplot2::facet_wrap(~ device, scales = "free_y", ncol = 1) +
        ggplot2::labs(title = paste("Facility", unique(device_baby_data$in_facid), "Device vs Eligible Babies"),
                      y = "Count", x = "Month") +
        ggplot2::scale_color_manual(values = c("Functional Devices" = "blue", "Eligible babies" = "black")) +
        zoo::scale_x_yearmon() +
        ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top")
      plots$device_baby <- p1
    }
    
    if (!is.null(intermittent_device_nurse) && nrow(intermittent_device_nurse) > 0) {
      p2 <- ggplot2::ggplot(intermittent_device_nurse, ggplot2::aes(x = month, y = device_to_nurse_rt)) +
        ggplot2::geom_line() +
        ggplot2::geom_point() +
        ggplot2::geom_hline(yintercept = 1/3, linetype = "dashed", color = "blue") +
        ggplot2::facet_wrap(~ device, scales = "free_y", ncol = 1,
                            labeller = labeller(device = c("md_eqt_gn_glc_fc" = "Glucometer", "md_eqt_gn_po2_fc" = "Pulse Oximeter"))) +
        ggplot2::labs(title = paste("Facility", unique(intermittent_device_nurse$in_facid), "Device per Nurse (Daytime)"),
                      y = "Device : Nurse ratio", x = "Month") +
        zoo::scale_x_yearmon() +
        ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top")
      plots$intermittent <- p2
    }
    
    if (!is.null(cpap_type_data) && nrow(cpap_type_data) > 0) {
      p3 <- ggplot2::ggplot(cpap_type_data, ggplot2::aes(x = month, y = type_ratio, fill = cpap_type)) +
        ggplot2::geom_bar(stat = "identity", position = "fill", color = "white") +
        ggplot2::scale_fill_manual(values = c("CPAP blends oxygen, humidifies and heats" = "#0000FF",
                                              "CPAP blends oxygen and humidifies" = "#1f449c",
                                              "CPAP blends oxygen" = "#7ca1cc",
                                              "Mechanical ventilator on nasal CPAP mode" = "#cc99ff",
                                              "Improvised bubble CPAP with 100% oxygen" = "#EEBAB4",
                                              "Not documented" = "#BFBFBF")) +
        ggplot2::labs(title = paste("Facility", unique(cpap_type_data$in_facid), "CPAP Types Used"),
                      y = "Proportion", x = "Month", fill = "CPAP type") +
        zoo::scale_x_yearmon() +
        ggplot2::theme_bw() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
      plots$cpap_type <- p3
    }
    
    if (!is.null(hadli_utilization) && nrow(hadli_utilization) > 0) {
      p4 <- ggplot2::ggplot(hadli_utilization, ggplot2::aes(x = month, y = utilization, color = DeviceName)) +
        ggplot2::geom_line(linewidth = 0.8) +
        ggplot2::geom_point() +
        ggplot2::geom_hline(yintercept = 0.8, linetype = "dashed", color = "red") +
        ggplot2::labs(title = paste("Facility", unique(hadli_utilization$in_facid), "Hadli Device Utilisation"),
                      y = "Utilisation", x = "Month") +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        zoo::scale_x_yearmon() +
        ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top")
      plots$hadli <- p4
    }
  }
  
  # ----------------------------------------------------------------------------
  # Return
  # ----------------------------------------------------------------------------
  list(
    device_baby_data = device_baby_data,
    intermittent_device_nurse = intermittent_device_nurse,
    cpap_type_data = cpap_type_data,
    hadli_utilization = hadli_utilization,
    plots = if (return_plots) plots else NULL
  )
}

# Example usage (as in the original script)
cat(' ', sep = '\n')

cat('\033[34m 1. Generating Device Ratio Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))
# Installation date for the facility (e.g., from a config file)
install_date <- "2019-10-25"

res <- process_facility_device_ratio(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  install_date = as.Date("2019-10-25"),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m The Device Ratio Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n') 

# View data
head(res$device_baby_data)

# Draw CPAP type plot
grid::grid.draw(res$plots$cpap_type)
