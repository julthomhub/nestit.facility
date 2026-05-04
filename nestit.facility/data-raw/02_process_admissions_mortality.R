#' Process Admissions and Mortality Data (Facility‑Level Only)
#'
#' This function takes processed NID data and creates facility‑level summaries
#' and visualizations. It also writes `DxData.csv` and `DxData_sec.csv` for use
#' in primary diagnosis processing.
#'
#' @param nid_data A data frame from `process_nid_data` containing required columns.
#' @param output_dir Optional path to write CSV files (creates `datawarehouse` subfolder).
#' @param start_date Optional start date for filtering plots (Date). Default = 12 months ago.
#' @param end_date Optional end date for filtering plots (Date). Default = Sys.Date().
#' @param facility_zones Optional data frame with columns `in_facid` and zone info.
#' @param return_plots Logical; if TRUE, return a list of facility plots.
#'
#' @return A list with components:
#'   \item{pre_post_data}{Pre‑/post‑installation admissions (primary diagnosis).}
#'   \item{post_installation_data}{Post‑installation admissions (primary diagnosis).}
#'   \item{pre_post_sec_data}{Pre‑/post‑installation admissions (secondary diagnosis).}
#'   \item{post_installation_sec_data}{Post‑installation admissions (secondary diagnosis).}
#'   \item{facility_admission_deaths}{Facility‑level admissions, deaths, mortality rate.}
#'   \item{facility_deaths_bwt}{Facility‑level admissions, deaths, rate by birth weight.}
#'   \item{plots}{Named list of ggplot objects (one per facility) if `return_plots = TRUE`.}
#'
#' @importFrom dplyr %>% filter select group_by mutate summarise distinct
#'   left_join rename bind_rows across
#' @importFrom tidyr replace_na
#' @importFrom lubridate as.yearmon year month day as.Date %m+%
#' @importFrom zoo as.yearmon
#' @importFrom ggplot2 ggplot aes geom_line geom_label scale_y_continuous
#'   scale_color_manual scale_x_discrete labs theme_bw theme element_text
#'   margin unit
#' @importFrom scales percent
#' @export
process_admissions_mortality <- function(nid_data,
                                         output_dir = NULL,
                                         start_date = NULL,
                                         end_date = NULL,
                                         facility_zones = NULL,
                                         return_plots = TRUE) {
  
  # ---- 1. Validate input ----
  required_cols <- c("in_facid", "installation_phase", "in_bloc",
                     "final_diagnosis_primary_cat1", "final_diagnosis_secondary_cat1",
                     "in_doa", "year_month_of_adm", "country", "bwcat_new",
                     "outcome", "outcome_label", "in_rec_typ", "install_date")
  missing <- setdiff(required_cols, names(nid_data))
  if (length(missing) > 0) {
    stop("nid_data missing required columns: ", paste(missing, collapse = ", "))
  }
  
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
  
  if (!inherits(nid_data$year_month_of_adm, "yearmon")) {
    nid_data$year_month_of_adm <- zoo::as.yearmon(nid_data$year_month_of_adm)
  }
  
  # ---- 2. Pre‑/post‑installation datasets (primary diagnosis) ----
  pre_post <- nid_data %>%
    dplyr::select(in_facid, installation_phase, in_bloc,
                  final_diagnosis_primary_cat1, in_doa,
                  year_month_of_adm, country, bwcat_new, outcome,
                  outcome_label, in_rec_typ, install_date)
  
  post_installation_only <- pre_post %>% dplyr::filter(in_rec_typ == 2)
  
  PostInstallationData <- post_installation_only %>%
    dplyr::select(-in_doa) %>%
    dplyr::group_by(in_facid, installation_phase, country, year_month_of_adm,
                    bwcat_new, outcome, final_diagnosis_primary_cat1, in_bloc) %>%
    dplyr::mutate(count = dplyr::n()) %>%
    dplyr::distinct()
  
  PrePostInstallation <- pre_post %>%
    dplyr::select(-in_doa) %>%
    dplyr::group_by(in_facid, installation_phase, country, year_month_of_adm,
                    bwcat_new, outcome, final_diagnosis_primary_cat1, in_bloc) %>%
    dplyr::mutate(count = dplyr::n()) %>%
    dplyr::distinct() %>%
    dplyr::mutate(install_date = as.Date(install_date, "%m/%d/%Y"))
  
  # ---- 3. Pre‑/post‑installation datasets (secondary diagnosis) ----
  pre_post_sec <- nid_data %>%
    dplyr::select(in_facid, installation_phase, in_bloc,
                  final_diagnosis_secondary_cat1, in_doa,
                  year_month_of_adm, country, outcome,
                  outcome_label, in_rec_typ, install_date)
  
  sec_post_installation_only <- pre_post_sec %>% dplyr::filter(in_rec_typ == 2)
  
  PostInstallationData_sec <- sec_post_installation_only %>%
    dplyr::select(-in_doa) %>%
    dplyr::group_by(in_facid, installation_phase, country, year_month_of_adm,
                    outcome, final_diagnosis_secondary_cat1, in_bloc) %>%
    dplyr::mutate(count = dplyr::n()) %>%
    dplyr::distinct()
  
  PrePostInstallation_sec <- pre_post_sec %>%
    dplyr::select(-in_doa) %>%
    dplyr::group_by(in_facid, installation_phase, country, year_month_of_adm,
                    outcome, final_diagnosis_secondary_cat1, in_bloc) %>%
    dplyr::mutate(count = dplyr::n()) %>%
    dplyr::distinct() %>%
    dplyr::mutate(install_date = as.Date(install_date, "%m/%d/%Y"))
  
  # ---- 4. Write pre‑/post‑installation CSVs if requested ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    
    write.csv(PrePostInstallation,
              file.path(out_dir, "Pre_Post_Installation_Data.csv"),
              row.names = FALSE)
    write.csv(PostInstallationData,
              file.path(out_dir, "Post_Installation_Data.csv"),
              row.names = FALSE)
    write.csv(PrePostInstallation_sec,
              file.path(out_dir, "Pre_Post_Installation_Data_sec.csv"),
              row.names = FALSE)
    write.csv(PostInstallationData_sec,
              file.path(out_dir, "Post_Installation_Data_sec.csv"),
              row.names = FALSE)
  }
  
  # ---- 5. Prepare primary diagnosis data for facility summaries ----
  data <- PostInstallationData %>%
    dplyr::mutate(
      year_month_of_adm = zoo::as.yearmon(year_month_of_adm),
      date = as.Date(year_month_of_adm)
    ) %>%
    dplyr::mutate(dplyr::across(dplyr::ends_with("label"),
                                ~ ifelse(. == "", NA_character_, .))) %>%
    dplyr::filter(!is.na(country),
                  in_facid != 137,
                  date > as.Date("2018-02-01"),
                  date <= Sys.Date())
  
  # ---- 6. Facility‑level admissions and deaths ----
  facility.admission.deaths <- data %>%
    dplyr::group_by(in_facid, installation_phase, country, date, .drop = FALSE) %>%
    dplyr::summarise(
      admissions = sum(count, na.rm = TRUE),
      deaths = sum(count[outcome_label == "Dead"], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(rate = round((deaths / admissions) * 100, 1)) %>%
    dplyr::filter(!is.na(in_facid), in_facid != 0) %>%
    tidyr::replace_na(list(admissions = 0, deaths = 0, rate = 0))
  
  # ---- 7. Facility‑level deaths by birth weight ----
  data_bwt <- PostInstallationData %>%
    dplyr::mutate(date = as.Date(zoo::as.yearmon(year_month_of_adm))) %>%
    dplyr::filter(!is.na(country), in_facid != 137,
                  date > as.Date("2018-02-01"), date <= Sys.Date())
  
  facility_monthly_bwt_all <- data_bwt %>%
    dplyr::group_by(in_facid, installation_phase, country, date) %>%
    dplyr::summarise(
      admissions = sum(count, na.rm = TRUE),
      deaths = sum(count[outcome_label == "Dead"], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(rate = round((deaths / admissions) * 100, 1),
                  bwcat_new = "All")
  
  facility_bwt_cat <- data_bwt %>%
    dplyr::group_by(in_facid, installation_phase, country, bwcat_new, date) %>%
    dplyr::summarise(
      admissions = sum(count, na.rm = TRUE),
      deaths = sum(count[outcome_label == "Dead"], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(rate = round((deaths / admissions) * 100, 1)) %>%
    dplyr::filter(!is.na(in_facid), in_facid != 0) %>%
    tidyr::replace_na(list(admissions = 0, deaths = 0, rate = 0))
  
  facility_deaths_bwt <- dplyr::bind_rows(facility_bwt_cat, facility_monthly_bwt_all) %>%
    dplyr::mutate(bwcat_new = as.factor(bwcat_new))
  
  if (!is.null(facility_zones)) {
    facility_deaths_bwt <- facility_deaths_bwt %>%
      dplyr::left_join(facility_zones, by = c("in_facid" = "in_facid"))
  }
  
  # ---- 8. Write facility‑level aggregated data and DxData.csv ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    
    write.csv(facility.admission.deaths,
              file.path(out_dir, "facility_admission_deaths.csv"),
              row.names = FALSE)
    write.csv(facility_deaths_bwt,
              file.path(out_dir, "facility_deaths_bwt.csv"),
              row.names = FALSE)
    
    # ---- Create DxData.csv with proper diagnosis label (including "Missing") ----
    data_for_dx <- data %>%
      dplyr::mutate(
        final_diagnosis_cat1_label = dplyr::case_when(
          is.na(final_diagnosis_primary_cat1) ~ "Missing",
          final_diagnosis_primary_cat1 < 0 ~ "Missing",
          final_diagnosis_primary_cat1 == 1 ~ "Congenital Malformations",
          final_diagnosis_primary_cat1 == 2 ~ "Prematurity",
          final_diagnosis_primary_cat1 == 3 ~ "Infection",
          final_diagnosis_primary_cat1 == 4 ~ "Intrapartum-related",
          final_diagnosis_primary_cat1 == 5 ~ "Jaundice",
          final_diagnosis_primary_cat1 == 6 ~ "Other",
          TRUE ~ "Missing"
        ),
        final_diagnosis_cat1_label = factor(final_diagnosis_cat1_label,
                                            levels = c("Missing", "Other", "Jaundice",
                                                       "Infection", "Intrapartum-related",
                                                       "Prematurity", "Congenital Malformations"))
      )
    write.csv(data_for_dx,
              file.path(out_dir, "DxData.csv"),
              row.names = FALSE)
    
    # ---- Create DxData_sec.csv for secondary diagnosis ----
    data_sec <- PostInstallationData_sec %>%
      dplyr::mutate(
        year_month_of_adm = zoo::as.yearmon(year_month_of_adm),
        date = as.Date(year_month_of_adm)
      ) %>%
      dplyr::mutate(dplyr::across(dplyr::ends_with("label"),
                                  ~ ifelse(. == "", NA_character_, .))) %>%
      dplyr::filter(!is.na(country),
                    in_facid != 137,
                    date > as.Date("2018-02-01"),
                    date <= Sys.Date()) %>%
      dplyr::mutate(
        final_sec_diagnosis_cat1_label = dplyr::case_when(
          is.na(final_diagnosis_secondary_cat1) ~ "Missing",
          final_diagnosis_secondary_cat1 < 0 ~ "Missing",
          final_diagnosis_secondary_cat1 == 1 ~ "Congenital Malformations",
          final_diagnosis_secondary_cat1 == 2 ~ "Prematurity",
          final_diagnosis_secondary_cat1 == 3 ~ "Infection",
          final_diagnosis_secondary_cat1 == 4 ~ "Intrapartum-related",
          final_diagnosis_secondary_cat1 == 5 ~ "Jaundice",
          final_diagnosis_secondary_cat1 == 6 ~ "Other",
          TRUE ~ "Missing"
        ),
        final_sec_diagnosis_cat1_label = factor(final_sec_diagnosis_cat1_label,
                                                levels = c("Missing", "Other", "Jaundice",
                                                           "Infection", "Intrapartum-related",
                                                           "Prematurity", "Congenital Malformations"))
      )
    write.csv(data_sec,
              file.path(out_dir, "DxData_sec.csv"),
              row.names = FALSE)
  }
  
  # ---- 9. Generate facility‑level plots (if requested) ----
  plots <- list()
  if (return_plots) {
    facility_plot_data <- facility.admission.deaths %>%
      dplyr::mutate(month = format(date, "%Y-%m")) %>%
      dplyr::filter(date >= start_date & date <= (end_date %m+% months(1)))
    
    for (fac in unique(facility_plot_data$in_facid)) {
      fac_df <- facility_plot_data %>% dplyr::filter(in_facid == fac)
      if (nrow(fac_df) == 0) next
      
      p <- ggplot2::ggplot(fac_df, ggplot2::aes(month, admissions, group = 1, col = "Admission")) +
        ggplot2::geom_line() +
        ggplot2::xlab("") +
        ggplot2::geom_label(ggplot2::aes(label = admissions),
                            show.legend = FALSE, size = 3.5, label.size = 0.00015) +
        ggplot2::geom_line(ggplot2::aes(month, deaths, col = "Deaths")) +
        ggplot2::geom_label(ggplot2::aes(month, deaths, label = paste0(rate, "%")),
                            show.legend = FALSE, size = 3.5, label.size = 0.00015, col = "red") +
        ggplot2::scale_y_continuous(name = "Admissions and Mortality") +
        ggplot2::labs(title = paste0("Facility ", fac, " Overview on Admissions and Mortality"),
                      y = "Admissions",
                      subtitle = paste("Trends from", format(start_date, "%b %Y"),
                                       "through", format(end_date %m+% months(1), "%b %Y"))) +
        ggplot2::theme_bw() +
        ggplot2::theme(
          axis.title = ggplot2::element_text(size = 11, face = "bold"),
          axis.text.x = ggplot2::element_text(angle = 90, vjust = 1, hjust = 1, size = 10),
          plot.title = ggplot2::element_text(size = 12, face = "bold"),
          plot.subtitle = ggplot2::element_text(size = 11, face = "italic"),
          panel.background = ggplot2::element_rect(fill = "white"),
          panel.grid.major.y = ggplot2::element_blank(),
          panel.grid.minor = ggplot2::element_blank(),
          legend.position = "top",
          legend.justification = c(0, 1),
          legend.text = ggplot2::element_text(size = 10),
          legend.margin = ggplot2::margin(t = -1, unit = "pt")
        ) +
        ggplot2::scale_color_manual(name = NULL, values = c("#4472c4", "#ff0000")) +
        ggplot2::scale_x_discrete(name = "Reporting Period",
                                  breaks = fac_df$month,
                                  labels = format(fac_df$date, "%b '%y"))
      
      plots[[paste0("facility_", fac)]] <- p
    }
  }
  
  # ---- 10. Return facility‑level results ----
  result <- list(
    pre_post_data = PrePostInstallation,
    post_installation_data = PostInstallationData,
    pre_post_sec_data = PrePostInstallation_sec,
    post_installation_sec_data = PostInstallationData_sec,
    facility_admission_deaths = facility.admission.deaths,
    facility_deaths_bwt = facility_deaths_bwt
  )
  if (return_plots) {
    result$plots <- plots
  }
  return(result)
}

# 1. Read raw NID data (e.g., a CSV file for a single facility)
overall_nid <- read.csv(paste0(getwd(),'/datawarehouse/facility_nid_data.csv'))

cat(' ', sep = '\n')
cat('\033[34m 3. Generating Admissions and Mortality Indicators..,\033[0m', sep = '\n')

source(paste0(getwd(),'/handler_helpers.R'))

result <- process_admissions_mortality(
  nid_data = overall_nid,
  output_dir = getwd(),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m Admissions and Mortality Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

# Access facility plots
result$plots[["facility_272"]]   # replace 123 with actual facility ID
#result$plots[["facility_102"]]   # replace 123 with actual facility ID