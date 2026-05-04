app_ui <- function(request) {
  tagList(
    shinyjs::useShinyjs(),
    uiOutput("main_ui")
  )
}
