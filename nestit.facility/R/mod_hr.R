# MODULE 8 : mod_hr.R – Human Resources


mod_hr_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Baby:Nurse Ratio",
             create_date_range(ns("hr_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("hr_plot")),
             downloadButton(ns("download_hr"), "Download data")
    ),
    tabPanel("Nurse Training",
             create_date_range(ns("training_date"), "Date range", Sys.Date()-365, Sys.Date()),
             DTOutput(ns("training_tbl")),
             downloadButton(ns("download_training"), "Download data")
    )
  )
}

mod_hr_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    hr_data <- reactive({
      all_data()$facility_b2n_data %>%
        filter(in_facid == facility_id(),
               month >= input$hr_date[1], month <= input$hr_date[2])
    })
    output$hr_plot <- renderPlotly({
      p <- ggplot(hr_data(), aes(x = month, y = baby_to_nurse_rt, color = day_or_night)) +
        geom_line() + geom_point() + geom_hline(yintercept = 4, linetype = "dashed") +
        labs(y = "Baby:Nurse ratio") + theme_bw()
      ggplotly(p)
    })
    training_data <- reactive({
      all_data()$facility_nurse_trained %>%
        filter(in_facid == facility_id(),
               month >= input$training_date[1], month <= input$training_date[2])
    })
    output$training_tbl <- renderDT({
      datatable(training_data(), options = list(scrollX = TRUE), rownames = FALSE)
    })
  })
}
