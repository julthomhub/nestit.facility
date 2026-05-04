# MODULE 3 : mod_overview.R – Facility overview table

mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(style = "display: flex; align-items: center; gap: 10px;",
        create_date_range(ns("date_range"), "Select dates", Sys.Date()-365, Sys.Date()),
        create_info_icon(ns("info"), "Information about the overview table"),
        downloadButton(ns("download"), "Download CSV")
    ),
    DTOutput(ns("table"))
  )
}

mod_overview_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    overview_data <- reactive({
      req(all_data()$facility_overview, facility_id())
      df <- all_data()$facility_overview %>%
        filter(Facility == facility_id(),
               `Installation Date` >= input$date_range[1] & `Installation Date` <= input$date_range[2])
      df
    })
    output$table <- renderDT({
      datatable(overview_data(), options = list(scrollX = TRUE, pageLength = 5), rownames = FALSE)
    })
    output$download <- download_handler(overview_data, "facility_overview")
  })
}
