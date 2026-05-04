#' Process facility‑level overview data and tables
#'
#' This function reads the processed NID data and QI visit data, then creates
#' a cumulative overview table for a single facility (or multiple facilities
#' if the input data contains several). The installation date can be provided
#' directly or taken from the `install_date` column in the input data.
#'
#' @param overall_nid_data Optional data frame (output of `facility_nid_data.csv`).
#'   If `NULL`, the function will read the file from `data_path`.
#' @param data_path Path to the directory containing the CSV files:
#'   `facility_nid_data.csv`, `device_data.csv`, `qi_visit_dates.csv`.
#'   Ignored if `overall_nid_data` is provided.
#' @param output_dir Base directory for writing outputs. The CSV file is written
#'   to `{output_dir}/datawarehouse/`.
#' @param install_date Optional installation date for the facility. Can be a
#'   Date object, a character string in "YYYY-MM-DD" format, or a named vector
#'   mapping facility IDs to dates. If `NULL`, the function will try to use the
#'   `install_date` column from `overall_nid_data` (if present). If neither is
#'   available, the `install_date` column in the output will be `NA`.
#' @param return_tables Logical; if `TRUE`, return a list of grob table objects,
#'   one per facility.
#'
#' @return A list with components:
#'   \item{facility_overview_data}{Data frame with facility‑level cumulative overview.}
#'   \item{grobs}{List of grob objects, keyed by facility ID, if `return_tables = TRUE`.}
#'
#' @importFrom dplyr %>% filter mutate group_by summarise n_distinct
#'   full_join left_join rename relocate select distinct any_of
#' @importFrom data.table fread as.data.table
#' @importFrom lubridate as.Date
#' @importFrom zoo as.yearmon
#' @importFrom grid grid.draw
#' @importFrom gridExtra grid.arrange tableGrob
#' @export
process_facility_overview <- function(overall_nid_data = NULL,
                                      data_path = NULL,
                                      output_dir = NULL,
                                      install_date = NULL,
                                      return_tables = TRUE) {
  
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
  
  # ---- 2. Process NID data (post‑installation, exclude facility 137) ----
  OverviewTbls_Data <- overall_nid_data %>%
    dplyr::select(in_recid, in_facid, in_dis_stat, in_frm_dt, in_dis_dod, in_doa,
                  days_admission, in_bloc, in_rec_typ, country, outcome, outcome_label,
                  bwcat_new, year_month_of_adm, installation_phase, dplyr::any_of("install_date")) %>%
    dplyr::mutate(
      in_bloc = factor(in_bloc,
                       levels = c(1, 2, -1, -3),
                       labels = c("Inborn (born at this facility)",
                                  "Outborn (born outside this facility)",
                                  "Not recorded", "Not readable")),
      in_bloc = dplyr::recode(in_bloc,
                              "Not recorded" = NA_character_,
                              "Not readable" = NA_character_),
      date_month = zoo::as.yearmon(year_month_of_adm)
    ) %>%
    dplyr::filter(in_facid != 137, in_rec_typ == 2)
  
  # ---- 3. Installation date handling ----
  if (!is.null(install_date)) {
    if (is.character(install_date) || inherits(install_date, "Date")) {
      install_date <- as.Date(install_date)
      OverviewTbls_Data$install_date <- install_date
    } else if (is.list(install_date) || is.vector(install_date)) {
      install_date_vec <- as.Date(install_date)
      OverviewTbls_Data <- OverviewTbls_Data %>%
        dplyr::mutate(install_date = install_date_vec[as.character(in_facid)])
    }
  }
  if (!"install_date" %in% names(OverviewTbls_Data)) {
    OverviewTbls_Data$install_date <- NA
  }
  
  # ---- 4. QI visit data (old + new) ----
  old_qi_path <- file.path(data_path, "device_data.csv")
  new_qi_path <- file.path(data_path, "qi_visit_dates.csv")
  qi_data <- NULL
  
  if (file.exists(old_qi_path)) {
    old_qi <- data.table::fread(old_qi_path) %>%
      dplyr::select(in_facid, country, visit_date, qi_visit_occurred) %>%
      dplyr::filter(in_facid != 137)
    qi_data <- old_qi
  }
  if (file.exists(new_qi_path)) {
    new_qi <- data.table::fread(new_qi_path) %>%
      dplyr::select(in_facid, country, visit_date, qi_visit_occurred)
    qi_data <- if (is.null(qi_data)) new_qi else dplyr::bind_rows(qi_data, new_qi)
  }
  
  if (!is.null(qi_data)) {
    qi_data <- qi_data %>%
      dplyr::mutate(visit_date_month = zoo::as.yearmon(as.Date(visit_date, format = "%m/%d/%Y")))
    OverviewTbls_Data <- dplyr::full_join(OverviewTbls_Data, qi_data, by = c("in_facid", "country"))
  } else {
    warning("No QI data found – QI visits will be NA.")
    # Add missing columns to avoid errors later
    OverviewTbls_Data$visit_date <- NA
    OverviewTbls_Data$visit_date_month <- NA
  }
  
  # ---- 5. Add date columns as yearmon ----
  OverviewTbls_Data <- OverviewTbls_Data %>%
    dplyr::mutate(
      date_month_installed = zoo::as.yearmon(as.Date(install_date, format = "%Y-%m-%d"))
    )
  # Only create visit_date_month if it doesn't already exist
  if (!"visit_date_month" %in% names(OverviewTbls_Data)) {
    OverviewTbls_Data$visit_date_month <- NA
  }
  OverviewTbls_Data <- OverviewTbls_Data %>%
    dplyr::filter(!is.na(in_recid))
  
  # ---- 6. Facility‑level cumulative summary ----
  facility_overview <- OverviewTbls_Data %>%
    dplyr::group_by(country, in_facid) %>%
    dplyr::summarise(
      admissions = dplyr::n_distinct(in_recid, na.rm = TRUE),
      deaths = sum(outcome_label == "Dead", na.rm = TRUE),
      NMR = deaths / admissions,
      los = round(stats::median(days_admission, na.rm = TRUE), 0),
      inborn = round(100 * (sum(in_bloc == "Inborn (born at this facility)", na.rm = TRUE) / dplyr::n()), 0),
      QI_visits = dplyr::n_distinct(interaction(in_facid, visit_date), na.rm = TRUE),
      install_date = dplyr::first(install_date),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      NMR = sprintf("%.0f%%", NMR * 100),
      los = paste0(los, " days"),
      inborn = paste0(inborn, "%"),
      install_date = as.character(install_date)
    ) %>%
    dplyr::arrange(country, in_facid)
  
  # ---- 7. Write CSV ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(facility_overview,
              file = file.path(out_dir, "facility_overview_data.csv"),
              row.names = FALSE)
  }
  
  # ---- 8. Generate grob tables (if requested) ----
  grobs <- list()
  if (return_tables) {
    display_df <- facility_overview %>%
      dplyr::rename(
        Country = country,
        Facility = in_facid,
        Admissions = admissions,
        Deaths = deaths,
        "Neonatal Mortality Rate" = NMR,
        "Median Length of Stay" = los,
        "% inborn" = inborn,
        "QI Visits" = QI_visits,
        "Installation Date" = install_date
      )
    
    for (fac in display_df$Facility) {
      fac_df <- display_df %>% dplyr::filter(Facility == fac)
      title <- paste0("Facility ", fac, " Cumulative Overview since Installation")
      tbl_grob <- gridExtra::tableGrob(fac_df, theme = gridExtra::ttheme_minimal())
      title_grob <- grid::textGrob(title, gp = grid::gpar(fontsize = 12, fontface = "bold"))
      combined <- gridExtra::grid.arrange(title_grob, tbl_grob, heights = c(0.1, 0.9))
      grobs[[as.character(fac)]] <- combined
    }
  }
  
  # ---- 9. Return ----
  result <- list(facility_overview_data = facility_overview)
  if (return_tables) {
    result$grobs <- grobs
  }
  return(result)
}

# ------------------------------------------------------------------------------
# Example usage (as in the original script)
cat(' ', sep = '\n')
cat('\033[34m 3. Generating Facility Overview Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))

res <- process_facility_overview(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  install_date = "2019-10-25",   # or as.Date("2019-10-25")
  return_tables = TRUE
)

cat('  \033[34m Facility Overview Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

# Draw the table grob for facility 272
grid::grid.draw(res$grobs[["272"]])