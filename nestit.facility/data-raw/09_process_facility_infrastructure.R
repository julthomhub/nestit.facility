#' Process facility‑level infrastructure data (single facility)
#'
#' This function processes data for a single facility. It computes bed occupancy,
#' power outages, and Hadli power events. An installation date can be provided
#' to filter all data.
#'
#' @param nid_data Optional data frame (`facility_nid_data.csv`). If `NULL`, reads from `data_path`.
#' @param monthly_context_data Optional (`monthly_context.csv`). If `NULL`, reads from `data_path`.
#' @param qi_temp_bed_data Optional (`qi_temp_bed.csv`). If `NULL`, reads from `data_path`.
#' @param weekly_context_data Optional (`weekly_context.csv`). If `NULL`, reads from `data_path`.
#' @param nu_event_log_power_data Optional (`nu_event_log_power_240.csv`). If `NULL`, reads from `data_path`.
#' @param hadli_archive_data Optional (`hadli_archive_power_data_240.csv`). If `NULL`, reads from `data_path`.
#' @param hadli_api_key_data Optional (`Hadli_Api_key_240.csv`). If `NULL`, reads from `data_path`.
#' @param hadli_earliest_data Optional (`Hadli_fac_earlist_date.csv`). If `NULL`, reads from `data_path`.
#' @param data_path Base directory containing the CSV files (typically the folder that contains `datawarehouse` subfolder).
#' @param output_dir Output directory for writing CSV files (creates `datawarehouse` subfolder).
#' @param install_date Installation date (Date or "YYYY-MM-DD") – data before this date is excluded.
#' @param start_date Start date for filtering (Date). Default = 12 months ago.
#' @param end_date End date for filtering (Date). Default = Sys.Date().
#' @param return_plots Logical; if `TRUE`, return ggplot objects for the facility.
#'
#' @return A list with components:
#'   \item{bed_occupancy}{Data frame with monthly bed occupancy, capacity, classification.}
#'   \item{power_outages}{Quarterly summary of weeks with/without power outage (if applicable).}
#'   \item{hadli_power}{Monthly Hadli power events by duration category and outage type.}
#'   \item{plots}{List of ggplot objects (if `return_plots = TRUE`) with elements
#'     `bed_occupancy`, `power_outages`, `hadli_power`.}
#' @export
process_facility_infrastructure <- function(nid_data = NULL,
                                            monthly_context_data = NULL,
                                            qi_temp_bed_data = NULL,
                                            weekly_context_data = NULL,
                                            nu_event_log_power_data = NULL,
                                            hadli_archive_data = NULL,
                                            hadli_api_key_data = NULL,
                                            hadli_earliest_data = NULL,
                                            data_path = NULL,
                                            output_dir = NULL,
                                            install_date = NULL,
                                            start_date = NULL,
                                            end_date = NULL,
                                            return_plots = TRUE) {
  
  # ---- Helper to read CSV if not provided ----
  read_if_null <- function(arg, filename) {
    if (!is.null(arg)) return(arg)
    if (is.null(data_path)) return(NULL)
    path <- file.path(data_path, filename)
    if (file.exists(path)) return(read.csv(path, stringsAsFactors = FALSE))
    return(NULL)
  }
  
  # ---- Load data ----
  nid <- read_if_null(nid_data, "facility_nid_data.csv")
  monthly_ctx <- read_if_null(monthly_context_data, "monthly_context.csv")
  qi_bed <- read_if_null(qi_temp_bed_data, "qi_temp_bed.csv")
  weekly_power <- read_if_null(weekly_context_data, "weekly_context.csv")
  nu_power <- read_if_null(nu_event_log_power_data, "nu_event_log_power_240.csv")
  hadli_archive <- read_if_null(hadli_archive_data, "hadli_archive_power_data_240.csv")
  hadli_keys <- read_if_null(hadli_api_key_data, "Hadli_Api_key_240.csv")
  hadli_earliest <- read_if_null(hadli_earliest_data, "Hadli_fac_earlist_date.csv")
  
  if (is.null(nid)) stop("facility_nid_data.csv required")
  if (is.null(monthly_ctx) && is.null(qi_bed))
    warning("No bed capacity data – bed occupancy incomplete")
  if (is.null(weekly_power) && is.null(nu_power))
    warning("No power outage data – power outages will be empty")
  
  # ---- Date ranges ----
  if (is.null(start_date)) start_date <- Sys.Date() - 365 else start_date <- as.Date(start_date)
  if (is.null(end_date)) end_date <- Sys.Date() else end_date <- as.Date(end_date)
  if (!is.null(install_date)) install_date <- as.Date(install_date)
  
  # ---- Prepare NID data ----
  nid <- nid %>%
    dplyr::select(in_facid, country, in_doa, in_dis_dod) %>%
    dplyr::filter(!is.na(in_facid), in_facid != 137) %>%
    dplyr::mutate(in_doa = as.Date(in_doa), in_dis_dod = as.Date(in_dis_dod)) %>%
    dplyr::filter(in_doa >= start_date, in_doa <= end_date)
  
  if (!is.null(install_date)) nid <- nid %>% dplyr::filter(in_doa >= install_date)
  
  # ---- Bed occupancy computation (single facility) ----
  bed_occupancy <- data.frame()
  if (nrow(nid) > 0) {
    # Daily census
    daily <- nid %>%
      dplyr::mutate(
        in_dis_dod = ifelse(is.na(in_dis_dod) | in_dis_dod > Sys.Date(), Sys.Date(), in_dis_dod)
      )
    lower_bound <- if (!is.null(install_date)) install_date else min(daily$in_doa, na.rm = TRUE)
    dates <- seq.Date(max(lower_bound, min(daily$in_doa, na.rm = TRUE)), end_date, by = "day")
    census <- sapply(dates, function(d) sum(daily$in_doa <= d & daily$in_dis_dod >= d, na.rm = TRUE))
    daily_census <- data.frame(in_facid = unique(nid$in_facid), date = dates, max_baby_in_ward = census)
    
    # Aggregate to monthly
    month_max <- daily_census %>%
      dplyr::mutate(month = zoo::as.yearmon(date)) %>%
      dplyr::group_by(in_facid, month) %>%
      dplyr::summarise(max_baby_in_ward = max(max_baby_in_ward, na.rm = TRUE), .groups = "drop") %>%
      dplyr::mutate(date = as.Date(month))
    
    # Bed capacity: combine monthly_context and QI backups (with NULL safety)
    bed_cap <- data.frame()
    if (!is.null(monthly_ctx) && nrow(monthly_ctx) > 0) {
      bed_cap <- monthly_ctx %>%
        dplyr::select(in_facid, month, inf_nu_cap) %>%
        dplyr::mutate(month = zoo::as.yearmon(month))
    }
    if (!is.null(qi_bed) && nrow(qi_bed) > 0) {
      qi_bed_clean <- qi_bed %>%
        dplyr::select(in_facid, month, inf_nu_cap) %>%
        dplyr::mutate(month = zoo::as.yearmon(as.Date(month, "%m/%d/%Y")))
      bed_cap <- dplyr::bind_rows(bed_cap, qi_bed_clean)
    }
    
    if (nrow(bed_cap) > 0) {
      bed_cap <- bed_cap %>%
        dplyr::distinct() %>%
        dplyr::arrange(in_facid, month)
      
      all_months <- seq(min(bed_cap$month, na.rm = TRUE), max(bed_cap$month, na.rm = TRUE), by = 1/12)
      all_fac <- unique(bed_cap$in_facid)
      full_grid <- expand.grid(in_facid = all_fac, month = all_months) %>% dplyr::arrange(in_facid, month)
      bed_cap <- full_grid %>%
        dplyr::left_join(bed_cap, by = c("in_facid", "month")) %>%
        dplyr::group_by(in_facid) %>%
        tidyr::fill(inf_nu_cap, .direction = "down") %>%
        dplyr::ungroup()
    } else {
      # No capacity data – create placeholder to keep the join working
      bed_cap <- data.frame(in_facid = unique(nid$in_facid), month = month_max$month, inf_nu_cap = NA)
    }
    
    bed_occupancy <- month_max %>%
      dplyr::left_join(bed_cap, by = c("in_facid", "month")) %>%
      dplyr::mutate(
        target_90_percent = 0.9 * inf_nu_cap,
        bed_baby_diff = target_90_percent - max_baby_in_ward,
        target = dplyr::case_when(
          is.na(bed_baby_diff) ~ "Missing data",
          bed_baby_diff >= 0 ~ "Enough beds every day",
          bed_baby_diff < 0 ~ "Not enough beds",
          TRUE ~ NA_character_
        ),
        installation_phase = ifelse(in_facid %in% c(138,412,413), "Phase II", "Phase I")
      ) %>%
      dplyr::arrange(date)
  }
  
  # ---- Power outages (non‑Hadli) ----
  power_data <- NULL
  if (!is.null(weekly_power) && nrow(weekly_power) > 0) {
    power_data <- weekly_power %>%
      dplyr::select(in_facid, date, ev_pw) %>%
      dplyr::mutate(date = as.Date(date))
  }
  if (!is.null(nu_power) && nrow(nu_power) > 0) {
    nu_clean <- nu_power %>%
      dplyr::select(in_facid, date, ev_pw) %>%
      dplyr::mutate(date = as.Date(date, format = "%d/%m/%Y"))
    power_data <- dplyr::bind_rows(power_data, nu_clean)
  }
  
  power_outages <- NULL
  if (!is.null(power_data) && nrow(power_data) > 0) {
    power_data <- power_data %>%
      dplyr::filter(!is.na(in_facid), in_facid != 137, date >= start_date, date <= end_date) %>%
      dplyr::mutate(week_start_date = lubridate::floor_date(date, "week", week_start = 1))
    
    if (!is.null(install_date)) power_data <- power_data %>% dplyr::filter(date >= install_date)
    
    # Exclude facilities with Hadli (if known)
    hadli_fac <- unique(hadli_keys$in_facid)
    if (length(hadli_fac) > 0) power_data <- power_data %>% dplyr::filter(!in_facid %in% hadli_fac)
    
    weekly_status <- power_data %>%
      dplyr::group_by(in_facid, week_start_date) %>%
      dplyr::summarise(
        ev_pw = dplyr::case_when(
          any(ev_pw == 1, na.rm = TRUE) ~ 1,
          any(ev_pw == 0, na.rm = TRUE) ~ 0,
          TRUE ~ -1
        ),
        .groups = "drop"
      ) %>%
      dplyr::mutate(status = dplyr::case_when(
        ev_pw == 0 ~ "No power outage",
        ev_pw == 1 ~ "Power outage reported",
        ev_pw == -1 ~ "Missing data for the week"
      ))
    
    power_outages <- weekly_status %>%
      dplyr::mutate(quarter = zoo::as.yearqtr(week_start_date)) %>%
      dplyr::group_by(in_facid, quarter, status) %>%
      dplyr::summarise(ev_pw_counts = dplyr::n(), .groups = "drop") %>%
      tidyr::complete(in_facid, quarter, status, fill = list(ev_pw_counts = 0))
  }
  
  # ---- Hadli power events ----
  hadli_power <- NULL
  if (!is.null(hadli_archive) && nrow(hadli_archive) > 0 && !is.null(hadli_keys)) {
    hadli_power <- hadli_archive %>%
      dplyr::mutate(
        Start = as.POSIXct(Start, format = "%m/%d/%Y %I:%M:%S %p", tz = "UTC"),
        End = as.POSIXct(End, format = "%m/%d/%Y %I:%M:%S %p", tz = "UTC"),
        PowerEventMinutes = as.integer(PowerEventMinutes),
        month = zoo::as.yearmon(Start)
      ) %>%
      dplyr::filter(month >= zoo::as.yearmon(start_date), month <= zoo::as.yearmon(end_date))
    
    if (!is.null(install_date)) hadli_power <- hadli_power %>% dplyr::filter(as.Date(Start) >= install_date)
    
    hadli_power <- hadli_power %>%
      dplyr::mutate(
        group = dplyr::case_when(
          PowerEventMinutes <= 2 ~ "1-2 min",
          PowerEventMinutes <= 5 ~ "3-5 min",
          PowerEventMinutes <= 10 ~ "6-10 min",
          TRUE ~ ">10 min"
        ),
        outage_status = dplyr::case_when(
          MaxPower == 0 & MinPower == 0 ~ "Blackout",
          MaxPower <= 200 ~ "Brownout",
          MaxPower >= 265 ~ "Surge",
          TRUE ~ NA_character_
        )
      ) %>%
      dplyr::filter(!is.na(outage_status)) %>%
      dplyr::group_by(in_facid, country, month, outage_status, group) %>%
      dplyr::summarise(freq = dplyr::n(), longest_power_outage = max(PowerEventMinutes, na.rm = TRUE), .groups = "drop")
    
    # Fill missing combos
    all_status <- c("Blackout", "Brownout", "Surge")
    all_group <- c("1-2 min", "3-5 min", "6-10 min", ">10 min")
    hadli_power <- hadli_power %>%
      tidyr::complete(in_facid, month, outage_status, group, fill = list(freq = 0, longest_power_outage = 0))
    
    if (!is.null(hadli_earliest) && nrow(hadli_earliest) > 0) {
      hadli_earliest <- hadli_earliest %>%
        dplyr::mutate(earlist_date = zoo::as.yearmon(earlist_date, format = "%m/%d/%Y"))
      hadli_power <- hadli_power %>%
        dplyr::left_join(hadli_earliest, by = "in_facid") %>%
        dplyr::filter(month >= earlist_date) %>%
        dplyr::select(-earlist_date)
    }
  }
  
  # ---- Write CSV outputs ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    if (nrow(bed_occupancy) > 0) write.csv(bed_occupancy, file.path(out_dir, "facility_bed_occupancy.csv"), row.names = FALSE)
    if (!is.null(power_outages)) write.csv(power_outages, file.path(out_dir, "facility_power_outages.csv"), row.names = FALSE)
    if (!is.null(hadli_power)) write.csv(hadli_power, file.path(out_dir, "facility_hadli_power.csv"), row.names = FALSE)
  }
  
  # ---- Generate plots (single facility) ----
  plots <- list()
  if (return_plots) {
    if (nrow(bed_occupancy) > 0) {
      p_bed <- ggplot2::ggplot(bed_occupancy, ggplot2::aes(x = date)) +
        ggplot2::geom_line(ggplot2::aes(y = max_baby_in_ward, color = "Babies in the ward"), linewidth = 0.8) +
        ggplot2::geom_line(ggplot2::aes(y = inf_nu_cap, color = "Maximum capacity"), linewidth = 1) +
        ggplot2::geom_line(ggplot2::aes(y = target_90_percent, color = "Target ≤ 90%"), linewidth = 1, linetype = "longdash") +
        ggplot2::scale_color_manual(values = c("Babies in the ward" = "black", "Maximum capacity" = "blue", "Target ≤ 90%" = "#009988")) +
        ggplot2::labs(title = paste("Facility", unique(bed_occupancy$in_facid), "Bed Occupancy"), y = "Count", x = "") +
        ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top")
      plots$bed_occupancy <- p_bed
    }
    
    if (!is.null(power_outages) && nrow(power_outages) > 0) {
      p_power <- ggplot2::ggplot(power_outages, ggplot2::aes(x = quarter, y = ev_pw_counts, fill = status)) +
        ggplot2::geom_bar(stat = "identity", position = "stack") +
        ggplot2::scale_fill_manual(values = c("No power outage" = "#2C77B9", "Power outage reported" = "#E57A77", "Missing data for the week" = "#BFBFBF")) +
        ggplot2::labs(title = paste("Facility", unique(power_outages$in_facid), "Electrical Power Outages"), y = "Number of weeks", x = "Quarter") +
        ggplot2::theme_bw() +
        ggplot2::theme(legend.position = "top")
      plots$power_outages <- p_power
    }
    
    if (!is.null(hadli_power) && nrow(hadli_power) > 0) {
      p_hadli <- ggplot2::ggplot(hadli_power, ggplot2::aes(x = month, y = freq)) +
        ggplot2::geom_line() +
        ggplot2::geom_point() +
        ggplot2::facet_grid(outage_status ~ group) +
        ggplot2::labs(title = paste("Facility", unique(hadli_power$in_facid), "Power Quality Events (Hadli)"), y = "Number of events", x = "Month") +
        ggplot2::theme_bw() +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
      plots$hadli_power <- p_hadli
    }
  }
  
  # ---- Return ----
  list(
    bed_occupancy = bed_occupancy,
    power_outages = power_outages,
    hadli_power = hadli_power,
    plots = if (return_plots) plots else NULL
  )
}
# Example usage (as in the original script)
cat(' ', sep = '\n')
cat('\033[34m 1. Generating Infrastructure Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))
# Installation date for the facility (e.g., from a config file)
install_date <- "2019-10-25"

res <- process_facility_infrastructure(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  install_date = as.Date(install_date),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m The Infrastructure Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n') 

# Access facility bed occupancy data
head(res$bed_occupancy)

# Draw bed occupancy plot for facility 240
grid::grid.draw(res$plots$bed_occupancy)
