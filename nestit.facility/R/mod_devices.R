# MODULE 6 : mod_devices.R – Devices & Supplies
# The structure for one indicator (CPAP) and note that other indicators follow the same pattern. Create sub‑tab panels for each

mod_devices_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Device functionality",
             create_date_range(ns("dev_func_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("dev_func_plot")),
             downloadButton(ns("download_dev_func"), "Download data")
    ),
    tabPanel("Consumables",
             create_date_range(ns("consum_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("consum_plot")),
             downloadButton(ns("download_consum"), "Download data")
    ),
    tabPanel("PPM",
             create_date_range(ns("ppm_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("ppm_plot")),
             downloadButton(ns("download_ppm"), "Download data")
    ),
    tabPanel("Device Ratios",
             tabsetPanel(
               tabPanel("Continuously Used Devices",
                        create_date_range(ns("dev_ratio_cont_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("dev_ratio_cont_plot")),
                        downloadButton(ns("download_cont"), "Download data")
               ),
               tabPanel("Intermittently Used Devices",
                        create_date_range(ns("dev_ratio_int_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("dev_ratio_int_plot")),
                        downloadButton(ns("download_int"), "Download data")
               )
             )
    ),
    tabPanel("Device Utilization (Hadli)",
             create_date_range(ns("dev_uti_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("dev_uti_plot")),
             downloadButton(ns("download_uti"), "Download data")
    )
  )
}

mod_devices_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    # Example: device functionality
    dev_func <- reactive({
      all_data()$facility_device_functionality %>%
        filter(in_facid == facility_id(),
               month >= input$dev_func_date[1], month <= input$dev_func_date[2])
    })
    output$dev_func_plot <- renderPlotly({
      p <- ggplot(dev_func(), aes(x = month, y = count, fill = status)) +
        geom_bar(stat = "identity", position = "stack") +
        facet_wrap(~device) + theme_bw()
      ggplotly(p)
    })
    # ... other plots similarly
  })
}
