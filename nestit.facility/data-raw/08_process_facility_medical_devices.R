#' Process facility‑level medical device (functionality, consumables, PPM) data
#'
#' @param monthly_context_data Optional data frame (output of `monthly_context.csv`).
#'   If `NULL`, the function reads from `data_path`.
#' @param ppm_data Optional data frame with PPM information (columns: `in_facid`, `month`,
#'   `device`, `ppm_new`). If `NULL`, the function assumes no PPM data and skips PPM outputs.
#' @param data_path Path to the directory containing `monthly_context.csv`.
#'   Ignored if `monthly_context_data` is provided.
#' @param output_dir Base directory for writing outputs. CSV files are written
#'   to `{output_dir}/datawarehouse/`.
#' @param install_date Installation date for the facility (Date or character "YYYY-MM-DD").
#'   Data before this date will be excluded. Default = NULL (no filtering by installation).
#' @param start_date Optional start date for filtering (Date). Default = 12 months ago.
#'   Applied after installation date filtering.
#' @param end_date Optional end date for filtering (Date). Default = Sys.Date().
#' @param return_plots Logical; if `TRUE`, return a list of ggplot objects,
#'   one per facility, for device functionality, consumables, and PPM.
#'
#' @return A list with components:
#'   \item{facility_device_functionality}{Data frame (facility‑month‑device) of counts and percent functional.}
#'   \item{facility_consumables}{Data frame (facility‑month‑consumable) of availability status.}
#'   \item{facility_ppm}{Data frame (facility‑month‑device) of PPM completion status (if provided).}
#'   \item{plots}{List of lists: `device_bar`, `consumables_tile`, `ppm_tile` (if `return_plots = TRUE`).}
#'
#' @export
process_facility_medical_devices <- function(monthly_context_data = NULL,
                                             ppm_data = NULL,
                                             data_path = NULL,
                                             output_dir = NULL,
                                             install_date = NULL,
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
  end_month <- zoo::as.yearmon(end_date)
  start_month <- zoo::as.yearmon(start_date)
  
  # ---- Installation date handling ----
  install_month <- NULL
  if (!is.null(install_date)) {
    install_date <- as.Date(install_date)
    install_month <- zoo::as.yearmon(install_date)
  }
  
  # ---- 1. Load monthly context (device availability/functionality) ----
  if (is.null(monthly_context_data)) {
    if (is.null(data_path)) {
      stop("Either 'monthly_context_data' or 'data_path' must be provided.")
    }
    ctx_path <- file.path(data_path, "monthly_context.csv")
    if (!file.exists(ctx_path)) {
      stop("monthly_context.csv not found at ", ctx_path)
    }
    monthly_context_data <- read.csv(ctx_path, stringsAsFactors = FALSE)
  }
  
  # Required columns in monthly_context.csv
  req_cols <- c("in_facid", "country", "month", "installation_phase",
                "tr_eqt_gn_glc_avl", "tr_eqt_gn_glc_fc",   # glucometer
                "tr_eqt_gn_po2_avl", "tr_eqt_gn_po2_fc",   # pulse oximeter
                "tr_eqt_cp_cp_avl", "tr_eqt_cp_cp_fc",     # CPAP
                "tr_eqt_o2_o2cr_avl", "tr_eqt_o2_o2cr_fc", # O2 concentrator
                "tr_eqt_tmp_rsus_avl", "tr_eqt_tmp_rsus_fc", # radiant warmer
                "tr_eqt_pt_avl", "tr_eqt_pt_fc",           # phototherapy
                "tr_eqt_o2_o2cy_avl", "tr_eqt_o2_o2cy_fc", # O2 cylinder
                "tr_eqt_pt_bilm_avl", "tr_eqt_pt_bilm_fc", # bilirubinometer
                "tr_eqt_gn_dscl_avl", "tr_eqt_gn_dscl_fc", # digital scale
                # Consumables
                "tr_cons_gn_glc_cons", "tr_cons_gn_po2", "tr_cons_cp_cpg",
                "tr_cons_o2_can_nu", "tr_cons_tmp_pr_rsus")
  missing <- setdiff(req_cols, names(monthly_context_data))
  if (length(missing) > 0) {
    stop("monthly_context.csv missing required columns: ", paste(missing, collapse=", "))
  }
  
  # Convert month to yearmon
  monthly_context_data$month <- zoo::as.yearmon(monthly_context_data$month)
  
  # Apply installation date filter (if provided)
  if (!is.null(install_month)) {
    monthly_context_data <- monthly_context_data %>%
      dplyr::filter(month >= install_month)
  }
  
  # Apply start/end date filters
  monthly_context_data <- monthly_context_data %>%
    dplyr::filter(month >= start_month & month <= end_month)
  
  # ---- 2. Device functionality (facility‑month‑device) ----
  device_pairs <- list(
    Glucometer = c("tr_eqt_gn_glc_fc", "tr_eqt_gn_glc_avl"),
    "Pulse oximeter" = c("tr_eqt_gn_po2_fc", "tr_eqt_gn_po2_avl"),
    CPAP = c("tr_eqt_cp_cp_fc", "tr_eqt_cp_cp_avl"),
    "Oxygen concentrator" = c("tr_eqt_o2_o2cr_fc", "tr_eqt_o2_o2cr_avl"),
    "Radiant warmer" = c("tr_eqt_tmp_rsus_fc", "tr_eqt_tmp_rsus_avl"),
    Phototherapy = c("tr_eqt_pt_fc", "tr_eqt_pt_avl"),
    "Oxygen cylinder" = c("tr_eqt_o2_o2cy_fc", "tr_eqt_o2_o2cy_avl"),
    Bilirubinometer = c("tr_eqt_pt_bilm_fc", "tr_eqt_pt_bilm_avl"),
    "Digital weighing scale" = c("tr_eqt_gn_dscl_fc", "tr_eqt_gn_dscl_avl")
  )
  
  facility_device <- lapply(names(device_pairs), function(dev) {
    fc_col <- device_pairs[[dev]][1]
    avl_col <- device_pairs[[dev]][2]
    monthly_context_data %>%
      dplyr::select(in_facid, country, month, installation_phase, !!fc_col, !!avl_col) %>%
      dplyr::rename(fc = !!fc_col, avl = !!avl_col) %>%
      dplyr::mutate(device = dev, percent = fc / avl) %>%
      dplyr::filter(!is.na(avl), avl > 0)  # keep only months with available devices
  }) %>% dplyr::bind_rows()
  
  # Add "Not functional" rows for stacked bar plots
  facility_device_long <- facility_device %>%
    dplyr::mutate(
      functional = fc,
      not_functional = avl - fc,
      group = "Functional"
    ) %>%
    tidyr::pivot_longer(cols = c(functional, not_functional),
                        names_to = "status", values_to = "count") %>%
    dplyr::mutate(
      status = ifelse(status == "functional", "Functional", "Not functional"),
      percent = count / avl,
      percent_label = ifelse(is.na(percent), NA, scales::percent(percent, accuracy = 1))
    )
  
  # ---- 3. Consumables availability ----
  consumable_pairs <- list(
    "Glucometer strips" = "tr_cons_gn_glc_cons",
    "Pulse oximeter probes" = "tr_cons_gn_po2",
    "CPAP nasal prongs" = "tr_cons_cp_cpg",
    "Oxygen nasal prongs" = "tr_cons_o2_can_nu",
    "Radiant warmer probes" = "tr_cons_tmp_pr_rsus"
  )
  
  facility_consumables <- lapply(names(consumable_pairs), function(cons) {
    col <- consumable_pairs[[cons]]
    monthly_context_data %>%
      dplyr::select(in_facid, country, month, installation_phase, !!col) %>%
      dplyr::rename(availability = !!col) %>%
      dplyr::mutate(
        consumable = cons,
        ltd_avl = dplyr::case_when(
          availability == "1" ~ "Available",
          availability == "2" ~ "Limited supply",
          availability == "0" ~ "Consumables not available",
          is.na(availability) | availability == 0 ~ "Missing data"
        )
      ) %>%
      dplyr::select(-availability)
  }) %>% dplyr::bind_rows()
  
  # ---- 4. PPM data (if provided) ----
  facility_ppm <- NULL
  if (!is.null(ppm_data)) {
    required_ppm <- c("in_facid", "month", "device", "ppm_new")
    if (all(required_ppm %in% names(ppm_data))) {
      ppm_data$month <- zoo::as.yearmon(ppm_data$month)
      # Apply installation filter if install_month provided
      if (!is.null(install_month)) {
        ppm_data <- ppm_data %>% dplyr::filter(month >= install_month)
      }
      facility_ppm <- ppm_data %>%
        dplyr::filter(month >= start_month & month <= end_month) %>%
        dplyr::mutate(
          ppm_new = dplyr::case_when(
            is.na(ppm_new) ~ "Missing data",
            TRUE ~ ppm_new
          )
        )
    } else {
      warning("ppm_data missing required columns. PPM data will be skipped.")
    }
  }
  
  # ---- 5. Write CSV outputs ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(facility_device, file.path(out_dir, "facility_device_functionality.csv"), row.names = FALSE)
    write.csv(facility_consumables, file.path(out_dir, "facility_consumables.csv"), row.names = FALSE)
    if (!is.null(facility_ppm))
      write.csv(facility_ppm, file.path(out_dir, "facility_ppm.csv"), row.names = FALSE)
  }
  
  # ---- 6. Generate facility plots ----
  plots <- list(device_bar = list(), consumables_tile = list(), ppm_tile = list())
  if (return_plots) {
    # Device functionality stacked bar plots
    for (fac in unique(facility_device_long$in_facid)) {
      fac_data <- facility_device_long %>% dplyr::filter(in_facid == fac)
      if (nrow(fac_data) == 0) next
      p <- ggplot2::ggplot(fac_data,
                           ggplot2::aes(x = month, y = count, fill = status)) +
        ggplot2::geom_bar(stat = "identity", position = "stack", color = "white") +
        ggplot2::geom_text(ggplot2::aes(label = percent_label),
                           position = ggplot2::position_stack(vjust = 0.5),
                           size = 2.5, color = "black") +
        ggplot2::scale_fill_manual(values = c("Functional" = "#2C77B9",
                                              "Not functional" = "#E57A77")) +
        zoo::scale_x_yearmon(name = "Month",
                             breaks = unique(fac_data$month),
                             labels = format(unique(fac_data$month), "%b '%y")) +
        ggplot2::scale_y_continuous(name = "Number of devices") +
        ggplot2::labs(title = paste("Facility", fac, "Device Functionality"),
                      fill = NULL) +
        ggplot2::theme_bw() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                       legend.position = "top") +
        ggplot2::facet_wrap(~ device, ncol = 3)
      plots$device_bar[[as.character(fac)]] <- p
    }
    
    # Consumables tile plots
    for (fac in unique(facility_consumables$in_facid)) {
      fac_data <- facility_consumables %>% dplyr::filter(in_facid == fac)
      if (nrow(fac_data) == 0) next
      consum_order <- rev(c("Glucometer strips", "Pulse oximeter probes", "CPAP nasal prongs",
                            "Oxygen nasal prongs", "Radiant warmer probes"))
      p <- ggplot2::ggplot(fac_data,
                           ggplot2::aes(x = month, y = factor(consumable, levels = consum_order),
                                        fill = factor(ltd_avl, levels = c("Missing data", "Consumables not available",
                                                                          "Limited supply", "Available")))) +
        ggplot2::geom_tile(color = "white") +
        ggplot2::scale_fill_manual(name = "Availability",
                                   values = consum_avl_colors) +
        zoo::scale_x_yearmon(name = "Month",
                             breaks = unique(fac_data$month),
                             labels = format(unique(fac_data$month), "%b '%y")) +
        ggplot2::labs(title = paste("Facility", fac, "Consumable Availability"),
                      y = "Consumable") +
        ggplot2::theme_bw() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                       legend.position = "top") +
        ggplot2::geom_text(ggplot2::aes(label = ltd_avl), size = 2.5, color = "black")
      plots$consumables_tile[[as.character(fac)]] <- p
    }
    
    # PPM tile plots (if PPM data available)
    if (!is.null(facility_ppm)) {
      device_order <- c("Glucometer", "Pulse oximeter", "CPAP", "Oxygen concentrator",
                        "Radiant warmer", "Phototherapy")
      for (fac in unique(facility_ppm$in_facid)) {
        fac_data <- facility_ppm %>% dplyr::filter(in_facid == fac)
        if (nrow(fac_data) == 0) next
        p <- ggplot2::ggplot(fac_data,
                             ggplot2::aes(x = month, y = factor(device, levels = rev(device_order)),
                                          fill = factor(ppm_new, levels = c("Missing data", "No", "Yes")))) +
          ggplot2::geom_tile(color = "white") +
          ggplot2::scale_fill_manual(name = "PPM completed?",
                                     values = ppm_colors) +
          zoo::scale_x_yearmon(name = "Month",
                               breaks = unique(fac_data$month),
                               labels = format(unique(fac_data$month), "%b '%y")) +
          ggplot2::labs(title = paste("Facility", fac, "Planned Preventive Maintenance (PPM)"),
                        y = "Device category") +
          ggplot2::theme_bw() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 8),
                         legend.position = "top") +
          ggplot2::geom_text(ggplot2::aes(label = ppm_new), size = 2.5, color = "black")
        plots$ppm_tile[[as.character(fac)]] <- p
      }
    }
  }
  
  # ---- 7. Return ----
  result <- list(
    facility_device_functionality = facility_device,
    facility_consumables = facility_consumables
  )
  if (!is.null(facility_ppm)) result$facility_ppm <- facility_ppm
  if (return_plots) result$plots <- plots
  return(result)
}
  
  
  # Example usage (as in the original script)
  cat(' ', sep = '\n')
  cat('\033[34m 1. Generating Clinical Indicators..,\033[0m', sep = '\n')
  source(paste0(getwd(),'/handler_helpers.R'))
  # Installation date for the facility (e.g., from a config file)
  install_date <- "2019-10-25"
  
  res <- process_facility_medical_devices(
    data_path = paste0(getwd(), "/datawarehouse"),
    output_dir = getwd(),
    start_date = starting_reporting_period_date,
    end_date = ending_reporting_period_date %m+% months(1),
    install_date = as.Date(install_date),
    return_plots = TRUE
  )
  
  cat('  \033[34m Clinical Indicators successfully generated..,\033[0m', sep = '\n')
  cat(' ', sep = '\n') 
  
  # View facility device summary
  head(res$facility_device_functionality)
  
  # Display device functionality stacked bar for facility 272
  grid::grid.draw(res$plots$device_bar[["240"]])
  
  # Consumables tile plot
  grid::grid.draw(res$plots$consumables_tile[["240"]])
  