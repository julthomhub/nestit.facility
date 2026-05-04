# MODULE: utils.R - – Helper functions

# ------------------------------------------------------------------------------
# Helper: read a CSV from the datawarehouse folder
# ------------------------------------------------------------------------------
read_if_exists <- function(filename, data_path) {
  path <- file.path(data_path, filename)
  if (file.exists(path)) {
    return(data.table::fread(path, data.table = FALSE))
  } else {
    warning("File not found: ", path)
    return(NULL)
  }
}

# ------------------------------------------------------------------------------
# Create a standard date range picker (airDatepicker)
# ------------------------------------------------------------------------------
create_date_range <- function(id, label = "Select dates", default_start = NULL, default_end = NULL) {
  airDatepickerInput(
    inputId = id,
    label = label,
    range = TRUE,
    value = c(default_start, default_end),
    minView = "months",
    view = "months",
    dateFormat = "MMM yyyy",
    autoClose = TRUE,
    clearButton = TRUE
  )
}

# ------------------------------------------------------------------------------
# Info box icon (action button) and tooltip
# ------------------------------------------------------------------------------
create_info_icon <- function(id, tooltip) {
  tagList(
    actionButton(id, label = NULL, icon = icon("circle-info"),
                 style = "color: #0168ac; background-color: transparent; border: none; padding: 0; width: auto; cursor: pointer; font-size: 20px;"),
    bsTooltip(id, title = tooltip, placement = "top", trigger = "hover")
  )
}

# ------------------------------------------------------------------------------
# Download handler for CSV (data download)
# ------------------------------------------------------------------------------
download_csv <- function(data, filename_prefix) {
  downloadHandler(
    filename = function() paste0(filename_prefix, "_", Sys.Date(), ".csv"),
    content = function(file) write.csv(data, file, row.names = FALSE)
  )
}
