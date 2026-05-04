# ------------------------------------------------------------------------------
# Read all CSV files from a datawarehouse folder into a named list.
# Optionally convert month/date columns to yearmon for known datasets.
# ------------------------------------------------------------------------------

#' Read all CSV files from a datawarehouse folder
#'
#' @param data_path Path to the folder containing the CSV files (e.g., "datawarehouse").
#' @param convert_months Logical; if TRUE, columns named "month" or "date" in
#'   specific datasets are converted to `zoo::as.yearmon`. Default TRUE.
#' @return A named list of data frames, where names are the CSV filenames
#'   (without extension).
#' @importFrom data.table fread
#' @importFrom zoo as.yearmon
#' @export
read_all_datawarehouse <- function(data_path, convert_months = TRUE) {
  if (!dir.exists(data_path)) {
    stop("Directory does not exist: ", data_path)
  }
  csv_files <- list.files(data_path, pattern = "\\.csv$", full.names = TRUE)
  if (length(csv_files) == 0) {
    warning("No CSV files found in ", data_path)
    return(list())
  }

  # Read all files into a list
  data_frames <- setNames(
    lapply(csv_files, function(file) {
      df <- data.table::fread(file, data.table = FALSE)
      df
    }),
    gsub("\\.csv$", "", basename(csv_files))
  )

  # Convert month/date columns to yearmon for specific datasets (as in original)
  if (convert_months) {
    # Datasets that contain a "month" column (as yearmon)
    month_datasets <- c(
      "HR_b2n_mc_data_day", "HR_b2n_mc_data_night", "hadli_power_country_data",
      "hadli_power_facility_data", "device_uti_program_data", "device_uti_multi_data",
      "device_uti_country_data", "device_uti_facility_data", "nurse_trained_data"
    )
    for (nm in month_datasets) {
      if (!is.null(data_frames[[nm]]) && "month" %in% names(data_frames[[nm]])) {
        data_frames[[nm]]$month <- zoo::as.yearmon(data_frames[[nm]]$month)
      }
    }
    # Datasets that contain a "date" column (as yearmon)
    date_datasets <- c(
      "fac_test_bld_program", "fac_test_bld_multi", "fac_test_bld_country", "fac_test_bld_df"
    )
    for (nm in date_datasets) {
      if (!is.null(data_frames[[nm]]) && "date" %in% names(data_frames[[nm]])) {
        data_frames[[nm]]$date <- zoo::as.yearmon(data_frames[[nm]]$date)
      }
    }
  }

  return(data_frames)
}

#' Read a single CSV file from the datawarehouse folder
#'
#' @param filename Name of the CSV file (e.g., "facility_overview_data.csv")
#' @param data_path Path to the folder containing the file.
#' @return A data frame, or NULL if file not found.
#' @export
read_datawarehouse_file <- function(filename, data_path) {
  path <- file.path(data_path, filename)
  if (!file.exists(path)) {
    warning("File not found: ", path)
    return(NULL)
  }
  data.table::fread(path, data.table = FALSE)
}


###Usage in the app server
# In app_server.R, after setup is complete:
all_data <- reactive({
  read_all_datawarehouse(rv$data_path, convert_months = TRUE)
})
