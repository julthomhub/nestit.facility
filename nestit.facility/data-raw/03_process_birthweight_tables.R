#' Process facility‑level birthweight admission, mortality, and inborn tables
#'
#' @param post_installation_data A data frame (the output of `Post_Installation_Data.csv`).
#'   If `NULL`, the function will read the file from `data_path`.
#' @param data_path Path to the directory containing `Post_Installation_Data.csv`.
#'   Ignored if `post_installation_data` is provided.
#' @param output_dir Optional base directory. If provided, CSV files are written
#'   to `{output_dir}/datawarehouse/`.
#' @param return_grobs Logical; if `TRUE`, return a list of grid grob objects
#'   for each facility.
#'
#' @return A list with components:
#'   \item{post_birthwt_data}{The processed birthweight data frame (intermediate).}
#'   \item{facility_table}{Facility‑level table (data.table).}
#'   \item{grobs}{List of grob objects, one per facility, if `return_grobs = TRUE`.}
#'
#' @importFrom dplyr %>% filter group_by summarise mutate select distinct
#'   across na_if bind_rows arrange
#' @importFrom data.table data.table as.data.table
#' @importFrom grid textGrob gpar
#' @importFrom gridExtra grid.arrange tableGrob ttheme_minimal
#' @export

process_facility_birthweight_tables <- function(post_installation_data = NULL,
                                                data_path = NULL,
                                                output_dir = NULL,
                                                return_grobs = TRUE) {
  
  # ---- 1. Load data ----
  if (is.null(post_installation_data)) {
    if (is.null(data_path)) {
      stop("Either 'post_installation_data' or 'data_path' must be provided.")
    }
    csv_path <- file.path(data_path, "Post_Installation_Data.csv")
    if (!file.exists(csv_path)) {
      stop("Post_Installation_Data.csv not found at ", csv_path)
    }
    post_installation_data <- read.csv(csv_path, stringsAsFactors = FALSE)
  }
  
  # ---- 2. Prepare birthweight data ----
  bw_levels <- c('<1000','1000-1499','1500-1999','2000-2499',
                 '2500-4000','4001+','Not recorded')
  post_installation_data$bwcat_new <- factor(post_installation_data$bwcat_new,
                                             levels = bw_levels)
  
  Post_BirthWt_Data <- post_installation_data %>%
    dplyr::mutate(
      in_bloc = factor(in_bloc,
                       levels = c(1, 2, -1, -3),
                       labels = c("Inborn (born at this facility)",
                                  "Outborn (born outside this facility)",
                                  "Not recorded", "Not readable")),
      in_bloc = dplyr::na_if(in_bloc, "Not recorded"),
      in_bloc = dplyr::na_if(in_bloc, "Not readable")
    ) %>%
    dplyr::select(in_facid, installation_phase, country, bwcat_new,
                  year_month_of_adm, count, outcome_label, in_bloc)
  
  # Write intermediate CSV if output_dir provided (using standard datawarehouse subfolder)
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(Post_BirthWt_Data,
              file = file.path(out_dir, "Post_BirthWt_Data.csv"),
              row.names = FALSE)
  }
  
  # ---- 3. Helper to compute a birthweight table for a subset ----
  compute_bwt_table <- function(data, group_cols) {
    data %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(group_cols)), .drop = FALSE) %>%
      dplyr::summarise(
        Admissions = sum(count, na.rm = TRUE),
        Deaths = sum(count[outcome_label == "Dead"], na.rm = TRUE),
        Mortality = paste0(round((Deaths / Admissions) * 100), "%"),
        Inborn = {
          tbl <- table(in_bloc)
          pct <- round(100 * prop.table(tbl))
          ifelse(is.na(pct["Inborn (born at this facility)"]), "-",
                 paste0(pct["Inborn (born at this facility)"], "%"))
        },
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        Mortality = ifelse(Mortality == "NaN%", "-", Mortality),
        Inborn = ifelse(Inborn == "NA%", "-", Inborn)
      )
  }
  
  # ---- 4. Facility level table ----
  fac_table <- compute_bwt_table(Post_BirthWt_Data,
                                 group_cols = c("country", "in_facid", "bwcat_new"))
  
  # Add total row per facility
  total_fac <- Post_BirthWt_Data %>%
    dplyr::group_by(country, in_facid, .drop = FALSE) %>%
    dplyr::summarise(
      Admissions = sum(count, na.rm = TRUE),
      Deaths = sum(count[outcome_label == "Dead"], na.rm = TRUE),
      Mortality = paste0(round((Deaths / Admissions) * 100), "%"),
      Inborn = {
        tbl <- table(in_bloc)
        pct <- round(100 * prop.table(tbl))
        ifelse(is.na(pct["Inborn (born at this facility)"]), "-",
               paste0(pct["Inborn (born at this facility)"], "%"))
      },
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      bwcat_new = "Total",
      Mortality = ifelse(Mortality == "NaN%", "-", Mortality),
      Inborn = ifelse(Inborn == "NA%", "-", Inborn)
    )
  
  fac_table <- dplyr::bind_rows(fac_table, total_fac) %>%
    dplyr::arrange(country, in_facid, bwcat_new) %>%
    data.table::as.data.table()
  colnames(fac_table) <- c("Country", "Facility", "Birthweight (g)",
                           "Admissions (n)", "Deaths",
                           "Mortality Rate (%)", "Inborn (%)")
  
  # Write final facility table to CSV (if output_dir provided)
  if (!is.null(output_dir)) {
    out_dir <- file.path(output_dir, "datawarehouse")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    write.csv(fac_table,
              file = file.path(out_dir, "facility_birthweight_table.csv"),
              row.names = FALSE)
  }
  
  # ---- 5. Grob generation (if requested) ----
  grobs <- list()
  if (return_grobs) {
    facilities <- unique(fac_table$Facility)
    for (fac in facilities) {
      fac_sub <- fac_table %>% dplyr::filter(Facility == fac)
      title <- paste0("Facility ", fac,
                      " Cumulative Admissions & Mortality since Installation by Birthweight")
      grobs[[as.character(fac)]] <- create_table_with_title(fac_sub, title)
    }
  }
  
  # ---- 6. Return results ----
  result <- list(
    post_birthwt_data = Post_BirthWt_Data,
    facility_table = fac_table
  )
  if (return_grobs) {
    result$grobs <- grobs
  }
  return(result)
}

# Helper function (if not already defined elsewhere)
create_table_with_title <- function(table_data, title_text) {
  tbl_grob <- gridExtra::tableGrob(table_data, theme = gridExtra::ttheme_minimal())
  title_grob <- grid::textGrob(title_text, gp = grid::gpar(fontsize = 12, fontface = "bold"))
  gridExtra::grid.arrange(title_grob, tbl_grob, heights = c(0.1, 0.9))
}

#----------------------------------------------------------------------------------------------------------------------------------------------------------------

# 1. Read raw Post_Installation_Data.csv 
data_path <- read.csv(paste0(getwd(),'/datawarehouse/Post_Installation_Data.csv'))


cat(' ', sep = '\n')
cat('\033[34m 3. Generating Birthweight Indicators..,\033[0m', sep = '\n')
source(paste0(getwd(),'/handler_helpers.R'))

res <- process_facility_birthweight_tables(
  data_path = paste0(getwd(), '/datawarehouse'),  # directory path only
  output_dir = getwd(),
  return_grobs = TRUE
)

cat('  \033[34m Birthweight Indicators successfully generated..,\033[0m', sep = '\n')
cat(' ', sep = '\n')

# Access facility table (works as you wrote)
print(res$facility_table)

# Access grob for facility 272 directly
grid::grid.draw(res$grobs[["272"]])
#grid::grid.draw(res$grobs[["102"]])

# Alternative if you prefer $ syntax (works only if the ID is a valid name)
grid::grid.draw(res$grobs$`272`)
