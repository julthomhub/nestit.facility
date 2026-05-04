#' Launch the NEST‑IT Facility Dashboard
#'
#' @param ... Additional arguments passed to `shiny::runApp()` (e.g., `port`, `host`).
#' @export
#'
#' @examples
#' \dontrun{
#' nestit.facility::run_app()
#' }
run_app <- function(...) {
  # Ensure required packages are loaded (optional if imports are in DESCRIPTION)
  # Create the Shiny app object and run it
  app <- shiny::shinyApp(ui = app_ui, server = app_server)
  shiny::runApp(app, ...)
}
