#' Process facility‑level baby‑to‑nurse ratio and nurse training data
#'
#' This function reads HR data from weekly context tracker and older QI visits,
#' computes the baby‑to‑nurse ratio (daytime and nighttime) for a single
#' facility, and also returns the proportion of trained nurses over time.
#'
#' @param weekly_context_data Optional data frame (output of `weekly_context.csv`).
#'   If `NULL`, reads from `data_path`.
#' @param inf_bdo_data Optional data frame (output of `facility_bed_occupancy.csv`).
#'   Contains `max_baby_in_ward`. If `NULL`, reads from `data_path`.
#' @param device_data Optional data frame (`device_data_240.csv`) with old QI nurse counts.
#' @param monthly_context_data Optional (`monthly_context.csv`) for nurse training.
#' @param data_path Base directory containing the CSV files (ignored if individual
#'   data arguments provided).
#' @param output_dir Output directory for writing CSV files (creates `datawarehouse`
#'   subfolder).
#' @param install_date Installation date (Date or "YYYY-MM-DD") – data before
#'   this date is excluded.
#' @param start_date Start date for filtering (Date). Default = 12 months ago.
#' @param end_date End date for filtering (Date). Default = Sys.Date().
#' @param return_plots Logical; if `TRUE`, return a `ggplot` object for the
#'   baby‑to‑nurse ratio.
#'
#' @return A list with components:
#'   \item{facility_b2n_data}{Data frame with monthly baby‑to‑nurse ratios,
#'         containing columns: `month`, `day_or_night`, `number_of_nurse`,
#'         `inf_nu_cap_by_num` (babies), `baby_to_nurse_rt`, `target` (always 4).}
#'   \item{facility_nurse_trained}{Data frame with monthly trained nurse fractions:
#'         `month`, `tr_hr_rost_rn` (total nurses), `tr_hr_rost_rn_trn` (trained),
#'         `fraction_trained`, `fraction_label`.}
#'   \item{plots}{A `ggplot` object (if `return_plots = TRUE`) showing the ratio
#'         over time, faceted by day/night, with a target line at 4.}
#' @export
process_facility_hr_ratio <- function(weekly_context_data = NULL,
                                      inf_bdo_data = NULL,
                                      device_data = NULL,
                                      monthly_context_data = NULL,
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
  weekly <- read_if_null(weekly_context_data, "weekly_context.csv")
  inf_bdo <- read_if_null(inf_bdo_data, "facility_bed_occupancy.csv")
  devices <- read_if_null(device_data, "device_data_240.csv")
  monthly_ctx <- read_if_null(monthly_context_data, "monthly_context.csv")
  
  if (is.null(weekly) && is.null(devices))
    stop("At least one of weekly_context.csv or device_data.csv required")
  if (is.null(inf_bdo)) stop("facility_bed_occupancy.csv required")
  
  # ---- Date ranges ----
  if (is.null(start_date)) start_date <- Sys.Date() - 365 else start_date <- as.Date(start_date)
  if (is.null(end_date)) end_date <- Sys.Date() else end_date <- as.Date(end_date)
  if (!is.null(install_date)) install_date <- as.Date(install_date)
  
  # ---- 1. Process old QI data (device_data.csv) ----
  hr_old <- NULL
  if (!is.null(devices)) {
    devices <- devices %>%
      dplyr::mutate(
        quarter = zoo::as.yearqtr(quarter, "Q%q %Y"),
        visit_date = as.Date(visit_date, "%m/%d/%Y"),
        month = zoo::as.yearmon(visit_date),
        date = visit_date
      )
    
    daytime_old <- devices %>%
      dplyr::select(in_facid, inf_nu_cap_by_num, hr_nu_td_rnexc_tot, country, month, date) %>%
      dplyr::mutate(day_or_night = "Daytime") %>%
      dplyr::rename(number_of_nurse = hr_nu_td_rnexc_tot) %>%
      dplyr::mutate(baby_to_nurse_rt = inf_nu_cap_by_num / number_of_nurse)
    
    nighttime_old <- devices %>%
      dplyr::select(in_facid, inf_nu_cap_by_num, hr_nu_lstn_rnexc_tot, country, month, date) %>%
      dplyr::mutate(day_or_night = "Nighttime") %>%
      dplyr::rename(number_of_nurse = hr_nu_lstn_rnexc_tot) %>%
      dplyr::mutate(baby_to_nurse_rt = inf_nu_cap_by_num / number_of_nurse)
    
    hr_old <- dplyr::bind_rows(daytime_old, nighttime_old)
    
    if (!is.null(install_date)) {
      hr_old <- hr_old %>% dplyr::filter(date >= install_date)
    }
  }
  
  # ---- 2. Process weekly context tracker data (new) ----
  inf_bdo <- inf_bdo %>%
    dplyr::select(in_facid, date, max_baby_in_ward) %>%
    dplyr::mutate(date = as.Date(date))
  
  hr_context <- weekly %>%
    dplyr::select(date, country, in_facid, tr_wk_td_rn_exc, tr_wk_lstn_rn_exc) %>%
    dplyr::filter(tr_wk_td_rn_exc >= 0, tr_wk_lstn_rn_exc >= 0) %>%
    dplyr::mutate(date = as.Date(date), month = zoo::as.yearmon(date)) %>%
    dplyr::left_join(inf_bdo, by = c("in_facid", "date")) %>%
    dplyr::rename(Daytime = tr_wk_td_rn_exc, Nighttime = tr_wk_lstn_rn_exc,
                  inf_nu_cap_by_num = max_baby_in_ward) %>%
    tidyr::pivot_longer(cols = c("Daytime", "Nighttime"),
                        names_to = "day_or_night",
                        values_to = "number_of_nurse") %>%
    dplyr::mutate(baby_to_nurse_rt = inf_nu_cap_by_num / number_of_nurse)
  
  if (!is.null(install_date)) {
    hr_context <- hr_context %>% dplyr::filter(date >= install_date)
  }
  
  # ---- 3. Combine old and new data ----
  hr_all <- dplyr::bind_rows(hr_old, hr_context) %>%
    dplyr::mutate(
      date = as.Date(date),
      month = zoo::as.yearmon(date)
    ) %>%
    dplyr::filter(date >= start_date, date <= end_date)
  
  # Filter out Ethiopia data before October 2025 (as in original)
  hr_all <- hr_all %>%
    dplyr::filter(!(country == "Ethiopia" & month <= zoo::as.yearmon("Oct 2025")))
  
  # Aggregate to monthly
  hr_monthly <- hr_all %>%
    dplyr::group_by(in_facid, month, day_or_night) %>%
    dplyr::summarise(
      inf_nu_cap_by_num = ceiling(mean(inf_nu_cap_by_num, na.rm = TRUE)),
      number_of_nurse = ceiling(mean(number_of_nurse, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      inf_nu_cap_by_num = ifelse(is.nan(inf_nu_cap_by_num), NA, inf_nu_cap_by_num),
      number_of_nurse = ifelse(is.nan(number_of_nurse), NA, number_of_nurse),
      baby_to_nurse_rt = inf_nu_cap_by_num / number_of_nurse,
      target = 4
    )
  
  # ---- 4. Nurse training data (from monthly_context) ----
  nurse_trained <- NULL
  if (!is.null(monthly_ctx)) {
    nurse_trained <- monthly_ctx %>%
      dplyr::select(month, in_facid, tr_hr_rost_rn_trn, tr_hr_rost_rn) %>%
      dplyr::mutate(month = zoo::as.yearmon(month)) %>%
      dplyr::group_by(in_facid, month) %>%
      dplyr::summarise(
        tr_hr_rost_rn_trn = ceiling(mean(tr_hr_rost_rn_trn, na.rm = TRUE)),
        tr_hr_rost_rn = ceiling(mean(tr_hr_rost_rn, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        fraction_trained = tr_hr_rost_rn_trn / tr_hr_rost_rn,
        fraction_label = ifelse(!is.na(fraction_trained), paste0(tr_hr_rost_rn_trn, "/", tr_hr_rost_rn), NA),
        country = dplyr::case_when(
          in_facid < 200 ~ "Malawi",
          in_facid > 200 & in_facid < 300 ~ "Kenya",
          in_facid > 300 & in_facid < 400 ~ "Tanzania",
          in_facid > 400 & in_facid < 500 ~ "Nigeria",
          in_facid > 500 & in_facid < 600 ~ "Ethiopia",
          TRUE ~ NA_character_
        )
      ) %>%
      dplyr::filter(month >= zoo::as.yearmon(start_date), month <= zoo::as.yearmon(end_date))
    
    if (!is.null(install_date)) {
      nurse_trained <- nurse_trained %>% dplyr::filter(month >= zoo::as.yearmon(install_date))
    }
  }
  
  # ---- 5. Write CSV outputs ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(hr_monthly, file.path(out_dir, "facility_b2n_data.csv"), row.names = FALSE)
    if (!is.null(nurse_trained))
      write.csv(nurse_trained, file.path(out_dir, "facility_nurse_trained.csv"), row.names = FALSE)
  }
  
  # ---- 6. Generate plot (if requested) ----
  plot_obj <- NULL
  if (return_plots && nrow(hr_monthly) > 0) {
    hr_for_plot <- hr_monthly %>%
      dplyr::mutate(
        ratio_plot = ifelse(is.infinite(baby_to_nurse_rt), NA, baby_to_nurse_rt),
        zero_nurses = is.infinite(baby_to_nurse_rt)
      )
    
    p <- ggplot2::ggplot(hr_for_plot, ggplot2::aes(x = month)) +
      ggplot2::geom_line(ggplot2::aes(y = ratio_plot, color = "Ratio"), linewidth = 0.8, na.rm = TRUE) +
      ggplot2::geom_point(ggplot2::aes(y = ratio_plot, color = "Ratio"), size = 1.5, na.rm = TRUE) +
      ggplot2::geom_point(data = dplyr::filter(hr_for_plot, zero_nurses),
                          ggplot2::aes(y = 0), shape = 1, size = 3, color = "red") +
      ggplot2::geom_hline(yintercept = 4, linetype = "dashed", color = "blue") +
      ggplot2::facet_wrap(~ day_or_night, ncol = 1) +
      ggplot2::labs(
        title = paste("Facility", unique(hr_monthly$in_facid), "Baby:Nurse Ratio"),
        y = "Baby:Nurse Ratio",
        x = "Month"
      ) +
      # Corrected scale: use format and n (not date_labels/date_breaks)
      zoo::scale_x_yearmon(name = "Month", format = "%b '%y", n = 6) +
      ggplot2::scale_y_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0, 0.05))) +
      ggplot2::theme_bw() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
        legend.position = "none"
      ) +
      # Annotate safely: convert yearmon to numeric for x position
      ggplot2::annotate("text",
                        x = as.numeric(min(hr_for_plot$month, na.rm = TRUE)) + 0.05,
                        y = 4.5,
                        label = "Target ≤ 4", size = 3, color = "blue")
    
    plot_obj <- p
  }
  
  # ---- 7. Return ----
  result <- list(
    facility_b2n_data = hr_monthly,
    facility_nurse_trained = nurse_trained
  )
  if (return_plots) result$plots <- plot_obj
  return(result)
}

# Example usage (as in the original script)
cat(' ', sep = '\n')
cat('\033[34m 1. Generating HR Ratio Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))
# Installation date for the facility (e.g., from a config file)
install_date <- "2019-10-25"

res <- process_facility_hr_ratio(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  install_date = as.Date(install_date),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m The HR Ratio Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n') 

# View data
head(res$facility_b2n_data)

# Draw plot
grid::grid.draw(res$plots)
