# R/run_preprocessing.R

#' Run full data preprocessing for a single facility
#'
#' This function reads raw NID and context tracker CSV files, runs all
#' facility‑level processing steps, and creates the `datawarehouse` folder
#' with all aggregated CSV files needed for the dashboard.
#'
#' @param raw_nid_path Path to the raw NID CSV file (single facility).
#' @param raw_context_path Path to the raw context tracker CSV file.
#' @param format Optional data format (`"ke"`, `"mw"`, `"ng"`, `"tz"`, `"et"`, `"standard"`).
#'   If `NULL`, the format is auto‑detected from the NID file name.
#' @param install_date Installation date (Date or character "YYYY-MM-DD").
#' @param output_dir Base directory where the `datawarehouse` subfolder will be created.
#'   Defaults to the current working directory.
#' @param return_plots Logical; if `TRUE`, the processing functions also return
#'   plot objects (not needed for preprocessing, default `FALSE`).
#'
#' @return Invisibly, the path to the `datawarehouse` folder.
#' @export
#'
#' @examples
#' \dontrun{
#' run_preprocessing(
#'   raw_nid_path = "kenya_240.csv",
#'   raw_context_path = "kenya_240_context.csv",
#'   install_date = "2019-10-25",
#'   output_dir = "."
#' )
#' }
run_preprocessing <- function(raw_nid_path,
                              raw_context_path,
                              format = NULL,
                              install_date,
                              output_dir = ".",
                              return_plots = FALSE) {

  # ---- 0. Auto‑detect format if not provided ----
  if (is.null(format)) {
    # Simple detection based on file name or content
    if (grepl("ke|kenya", tolower(raw_nid_path))) {
      format <- "ke"
    } else if (grepl("mw|malawi", tolower(raw_nid_path))) {
      format <- "mw"
    } else if (grepl("ng|nigeria", tolower(raw_nid_path))) {
      format <- "ng"
    } else if (grepl("tz|tanzania", tolower(raw_nid_path))) {
      format <- "tz"
    } else if (grepl("et|ethiopia", tolower(raw_nid_path))) {
      format <- "et"
    } else {
      format <- "standard"
    }
    message("Auto‑detected format: ", format)
  }

  # Convert install_date to Date if needed
  install_date <- as.Date(install_date)

  # ---- 1. Process NID data ----
  message("Step 1: Processing NID data...")
  nid_data <- process_nid_data(
    data = read.csv(raw_nid_path, stringsAsFactors = FALSE),
    format = format,
    install_date = install_date,
    output_dir = output_dir,
    exclude_low_admissions = FALSE
  )
  # nid_data is invisibly returned; the CSV files are written to datawarehouse

  # ---- 2. Process context tracker data ----
  message("Step 2: Processing context tracker data...")
  context_result <- process_context_data(
    data = read.csv(raw_context_path, stringsAsFactors = FALSE),
    format = format,
    install_date = install_date,
    output_dir = output_dir
  )
  # context_result is a list with weekly_context and monthly_context

  # Data path for subsequent steps
  data_path <- file.path(output_dir, "datawarehouse")

  # ---- 3. Process clinical indicators ----
  message("Step 3: Processing clinical indicators...")
  process_facility_clinical_indicators(
    overall_nid_data = nid_data,   # use the processed NID data frame
    data_path = data_path,
    output_dir = output_dir,
    start_date = install_date,
    end_date = Sys.Date(),
    return_plots = return_plots
  )

  # ---- 4. Process infrastructure (bed occupancy, power outages) ----
  message("Step 4: Processing infrastructure...")
  process_facility_infrastructure(
    nid_data = nid_data,
    monthly_context_data = context_result$monthly_context,
    weekly_context_data = context_result$weekly_context,
    data_path = data_path,
    output_dir = output_dir,
    install_date = install_date,
    start_date = install_date,
    end_date = Sys.Date(),
    return_plots = return_plots
  )

  # ---- 5. Process HR ratio (baby‑to‑nurse) ----
  message("Step 5: Processing human resources ratios...")
  process_facility_hr_ratio(
    weekly_context_data = context_result$weekly_context,
    monthly_context_data = context_result$monthly_context,
    data_path = data_path,
    output_dir = output_dir,
    install_date = install_date,
    start_date = install_date,
    end_date = Sys.Date(),
    return_plots = return_plots
  )

  # ---- 6. Process device ratios (CPAP/phototherapy, glucometer/pulse ox) ----
  message("Step 6: Processing device ratios...")
  process_facility_device_ratio(
    nid_data = nid_data,
    monthly_context_data = context_result$monthly_context,
    weekly_context_data = context_result$weekly_context,
    data_path = data_path,
    output_dir = output_dir,
    install_date = install_date,
    start_date = install_date,
    end_date = Sys.Date(),
    return_plots = return_plots
  )

  # ---- 7. Process birthweight tables (if you have a separate function) ----
  # This step might be integrated into clinical or overview, but we include it for completeness.
  if (exists("process_facility_birthweight_tables")) {
    message("Step 7: Processing birthweight tables...")
    process_facility_birthweight_tables(
      post_installation_data = read.csv(file.path(data_path, "Post_Installation_Data.csv")),
      output_dir = output_dir,
      return_grobs = FALSE
    )
  }

  # ---- 8. Process overview tables (cumulative summary per facility) ----
  message("Step 8: Processing overview tables...")
  result_overview <- process_facility_overview(
    overall_nid_data = nid_data,
    data_path = data_path,
    output_dir = output_dir,
    install_date = install_date,
    start_date = install_date,
    end_date = Sys.Date(),
    return_tables = FALSE   # we only need the CSV, not the grobs
  )
  # The CSV is written inside the function

  # ---- 9. (Optional) Process any other facility‑level outputs ----
  # e.g., if you have a function for medical devices (functionality, consumables)
  if (exists("process_facility_medical_devices")) {
    message("Step 9: Processing medical devices data...")
    process_facility_medical_devices(
      monthly_context_data = context_result$monthly_context,
      data_path = data_path,
      output_dir = output_dir,
      install_date = install_date,
      start_date = install_date,
      end_date = Sys.Date(),
      return_plots = FALSE
    )
  }

  message("Preprocessing completed successfully.")
  invisible(data_path)
}
