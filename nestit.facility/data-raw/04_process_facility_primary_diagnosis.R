#' Process facility‑level primary diagnosis data: tables and plots
#'
#' @param dx_data A data frame (the output of `DxData.csv`). If `NULL`, the
#'   function will read the file from `data_path`.
#' @param data_path Path to the directory containing `DxData.csv`. Ignored if
#'   `dx_data` is provided.
#' @param output_dir Base directory for writing outputs. CSV files are written
#'   to `{output_dir}/datawarehouse/`.
#' @param start_date Optional start date for filtering (Date). Default = 12 months ago.
#' @param end_date Optional end date for filtering (Date). Default = Sys.Date().
#' @param dx_color Named character vector mapping diagnosis labels to colors.
#'   If `NULL`, tries to use `Dx_color` from calling environment, else default.
#' @param return_plots Logical; if `TRUE`, return a list of ggplot objects,
#'   one per facility.
#'
#' @return A list with components:
#'   \item{facility_data}{Facility‑level data frame (primary diagnosis summary).}
#'   \item{plots}{List of ggplot objects, keyed by facility ID, if `return_plots = TRUE`.}
#'
#' @export
process_facility_primary_diagnosis <- function(dx_data = NULL,
                                               data_path = NULL,
                                               output_dir = NULL,
                                               start_date = NULL,
                                               end_date = NULL,
                                               dx_color = NULL,
                                               return_plots = TRUE) {
  
  # ---- 1. Load data ----
  if (is.null(dx_data)) {
    if (is.null(data_path)) {
      stop("Either 'dx_data' or 'data_path' must be provided.")
    }
    csv_path <- file.path(data_path, "DxData.csv")
    if (!file.exists(csv_path)) {
      stop("DxData.csv not found at ", csv_path)
    }
    dx_data <- read.csv(csv_path, stringsAsFactors = FALSE)
  }
  
  # Set default date range
  if (is.null(start_date)) start_date <- Sys.Date() - 365 else start_date <- as.Date(start_date)
  if (is.null(end_date)) end_date <- Sys.Date() else end_date <- as.Date(end_date)
  
  # ---- Colour handling ----
  if (is.null(dx_color)) {
    dx_color <- tryCatch(
      get("Dx_color", envir = parent.frame()),
      error = function(e) {
        warning("Object 'Dx_color' not found. Using default palette.")
        c("Congenital Malformations" = "#5b9bd5", "Prematurity" = "#cc99ff",
          "Intrapartum-related" = "lightblue", "Infection" = "#70ad45",
          "Jaundice" = "#ffc000", "Other" = "#ed7d31", "Missing" = "#a5a5a5")
      }
    )
  }
  
  # ---- 2. Prepare data ----
  # Ensure date column exists and is Date
  if (!"date" %in% names(dx_data)) {
    stop("DxData.csv must contain a 'date' column.")
  }
  dx_data$date <- as.Date(dx_data$date)
  
  DxData <- dx_data %>%
    dplyr::filter(date >= start_date & date <= end_date) %>%
    dplyr::mutate(
      month = zoo::as.yearmon(date),
      outcome_label = dplyr::case_when(
        outcome_label == "Dead" ~ "Died",
        outcome_label == "Alive" ~ "Survived",
        TRUE ~ outcome_label
      )
    )
  
  # Create or repair the diagnosis label column
  if ("final_diagnosis_cat1_label" %in% names(DxData)) {
    # If label column exists, ensure it uses the correct factor levels
    DxData <- DxData %>%
      dplyr::mutate(
        final_diagnosis_cat1_label = as.character(final_diagnosis_cat1_label),
        final_diagnosis_cat1_label = ifelse(is.na(final_diagnosis_cat1_label), "Missing",
                                            final_diagnosis_cat1_label),
        final_diagnosis_cat1_label = factor(final_diagnosis_cat1_label,
                                            levels = c("Missing", "Other", "Jaundice",
                                                       "Infection", "Intrapartum-related",
                                                       "Prematurity", "Congenital Malformations"))
      )
  } else if ("final_diagnosis_primary_cat1" %in% names(DxData)) {
    # Recreate label from numeric code (robust to NA)
    DxData <- DxData %>%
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
  } else {
    stop("DxData.csv must contain either 'final_diagnosis_cat1_label' or 'final_diagnosis_primary_cat1'.")
  }
  
  DxData <- DxData %>%
    dplyr::filter(outcome_label %in% c("Survived", "Died"))
  
  # ---- 3. Facility level data ----
  facility_data <- DxData %>%
    dplyr::group_by(month, country, in_facid, outcome_label) %>%
    dplyr::mutate(diag_n = sum(count, na.rm = TRUE)) %>%
    dplyr::group_by(month, country, in_facid, outcome_label, final_diagnosis_cat1_label) %>%
    dplyr::summarise(
      count = sum(count, na.rm = TRUE),
      diag_n = mean(diag_n),
      percent = count / diag_n,
      .groups = "drop"
    )
  
  # ---- 4. Write CSV ----
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(facility_data,
              file = file.path(out_dir, "facility_primary_diagnosis_data.csv"),
              row.names = FALSE)
  }
  
  # ---- 5. Generate facility plots ----
  plots <- list()
  if (return_plots) {
    for (fac in unique(facility_data$in_facid)) {
      fac_df <- facility_data %>% dplyr::filter(in_facid == fac)
      if (nrow(fac_df) == 0) next
      
      p <- ggplot2::ggplot(fac_df, ggplot2::aes(x = month, y = percent, fill = final_diagnosis_cat1_label)) +
        ggplot2::geom_bar(stat = "identity", position = "fill", color = "white") +
        ggplot2::theme_bw() +
        ggplot2::labs(title = paste("Facility", fac, "Primary Diagnoses and Causes of Death"),
                      subtitle = paste("Data from", format(start_date, "%b %Y"),
                                       "to", format(end_date, "%b %Y"))) +
        ggplot2::scale_fill_manual(name = "Primary Dx at\nDischarge or Death", values = dx_color) +
        zoo::scale_x_yearmon(name = "Month",
                             labels = format(unique(fac_df$month), "%b\n'%y"),
                             breaks = unique(fac_df$month)) +
        ggplot2::scale_y_continuous(name = "Percentage", labels = scales::percent_format(accuracy = 1)) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(size = 7),
          axis.title = ggplot2::element_text(size = 10, face = "bold"),
          plot.title = ggplot2::element_text(size = 12, face = "bold"),
          plot.subtitle = ggplot2::element_text(size = 9, face = "italic"),
          plot.margin = ggplot2::unit(c(1, 1, 1, 1), "cm"),
          panel.background = ggplot2::element_rect(fill = "white"),
          panel.grid.major.y = ggplot2::element_blank(),
          panel.grid.minor = ggplot2::element_blank(),
          legend.position = "right",
          legend.justification = c(0, 1),
          legend.text = ggplot2::element_text(size = 7),
          legend.title = ggplot2::element_text(size = 9, face = "bold"),
          legend.margin = ggplot2::margin(t = -1, unit = "pt")
        ) +
        ggplot2::geom_text(
          ggplot2::aes(label = ifelse(percent > 0.03, scales::percent(percent, 1), "")),
          position = ggplot2::position_stack(vjust = 0.5),
          color = "black", hjust = 0.5, size = 3
        ) +
        ggplot2::facet_wrap(~outcome_label)
      
      plots[[as.character(fac)]] <- p
    }
  }
  
  # ---- 6. Return ----
  result <- list(facility_data = facility_data)
  if (return_plots) result$plots <- plots
  return(result)
}

# ------------------------------------------------------------------------------
# Example usage (as in the original script)
cat(' ', sep = '\n')
cat('\033[34m 3. Generating Primary Diagnoses Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))

res <- process_facility_primary_diagnosis(
  data_path = paste0(getwd(), "/datawarehouse"),
  output_dir = getwd(),
  start_date = starting_reporting_period_date,
  end_date = ending_reporting_period_date %m+% months(1),
  return_plots = TRUE
)

cat('  \033[34m Primary Diagnoses Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

# Access facility data
print(res$facility_data)

# Display plot for facility 272
grid::grid.draw(res$plots[["272"]])
#grid::grid.draw(res$plots[["102"]])