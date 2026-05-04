# MODULE 8 : mod_data_quality.R – Data Quality


mod_data_quality_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Data Entry Delays",
             create_date_range(ns("delay_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("delay_plot")),
             downloadButton(ns("download_delay"), "Download data")
    ),
    tabPanel("Data Completeness",
             create_date_range(ns("comp_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("comp_plot")),
             downloadButton(ns("download_comp"), "Download data")
    ),
    tabPanel("Data Validity",
             create_date_range(ns("valid_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("valid_plot")),
             downloadButton(ns("download_valid"), "Download data")
    )
  )
}

mod_data_quality_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    delay_data <- reactive({
      all_data()$facility_data_entry_delays %>%
        filter(in_facid == facility_id(),
               month >= input$delay_date[1], month <= input$delay_date[2])
    })
    output$delay_plot <- renderPlotly({
      p <- ggplot(delay_data(), aes(x = month, y = percent, fill = disch_redcap_diff_cat)) +
        geom_bar(stat = "identity", position = "fill") +
        labs(y = "Proportion") + theme_bw()
      ggplotly(p)
    })
    # Similarly completeness and validity
  })
}
