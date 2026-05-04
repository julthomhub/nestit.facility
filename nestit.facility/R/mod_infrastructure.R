# MODULE 7 : mod_infrastructure.R – Infrastructure
# The structure for one indicator (CPAP) and note that other indicators follow the same pattern. Create sub‑tab panels for each

mod_infrastructure_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Bed occupancy",
             create_date_range(ns("bed_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("bed_plot")),
             downloadButton(ns("download_bed"), "Download data")
    ),
    tabPanel("Electrical power (non‑Hadli)",
             create_date_range(ns("power_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("power_plot")),
             downloadButton(ns("download_power"), "Download data")
    ),
    tabPanel("Hadli power outages",
             create_date_range(ns("hadli_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("hadli_plot")),
             downloadButton(ns("download_hadli"), "Download data")
    )
  )
}

mod_infrastructure_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    bed_data <- reactive({
      all_data()$facility_bed_occupancy %>%
        filter(in_facid == facility_id(),
               date >= input$bed_date[1], date <= input$bed_date[2])
    })
    output$bed_plot <- renderPlotly({
      p <- ggplot(bed_data(), aes(x = date)) +
        geom_line(aes(y = max_baby_in_ward, color = "Babies in ward")) +
        geom_line(aes(y = inf_nu_cap, color = "Maximum capacity")) +
        theme_bw()
      ggplotly(p)
    })
    # ... power and hadli plots similarly
  })
}
