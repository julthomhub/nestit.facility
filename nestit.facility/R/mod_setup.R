# MODULE 2 : mod_setup.R – First‑time setup (preprocessing)

#' Setup UI – upload raw data and run preprocessing
mod_setup_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("NEST‑IT Facility Dashboard – First‑time Setup"),
    hr(),
    fluidRow(
      column(6,
             fileInput(ns("nid_file"), "Facility NID data (CSV)", accept = ".csv"),
             selectInput(ns("format"), "Data format",
                         choices = c("Kenya" = "ke", "Malawi" = "mw", "Nigeria" = "ng",
                                     "Tanzania" = "tz", "Ethiopia" = "et", "Standard" = "standard")),
             dateInput(ns("install_date"), "Installation date", value = Sys.Date() - 365)
      ),
      column(6,
             fileInput(ns("context_file"), "Facility Context Tracker (CSV)", accept = ".csv")
      )
    ),
    actionButton(ns("process"), "Process Data", class = "btn-primary btn-lg"),
    br(), br(),
    htmlOutput(ns("status"))
  )
}

#' Setup server – run preprocessing and signal completion
mod_setup_server <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$status <- renderUI({ rv$status_msg })

    observeEvent(input$process, {
      req(input$nid_file, input$context_file, input$install_date)

      rv$status_msg <- tags$div(style = "color: blue;", "Preprocessing started... This may take a few minutes.")
      showModal(modalDialog("Processing data – please wait...", footer = NULL, easyClose = FALSE))

      tryCatch({
        # Run full preprocessing (defined in R/run_preprocessing.R)
        data_path <- run_full_preprocessing(
          nid_file = input$nid_file$datapath,
          format = input$format,
          context_file = input$context_file$datapath,
          install_date = input$install_date,
          output_dir = getwd()
        )
        removeModal()
        rv$status_msg <- tags$div(style = "color: green;", "Processing completed successfully! Loading dashboard...")
        rv$setup_complete <- TRUE
        rv$data_path <- data_path
        rv$install_date <- input$install_date
      }, error = function(e) {
        removeModal()
        rv$status_msg <- tags$div(style = "color: red;", paste("Error:", e$message))
        rv$setup_complete <- FALSE
      })
    })
  })
}
