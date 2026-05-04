# MODULE 5 : mod_clinical.R – Clinical interventions (CPAP, KMC, hypothermia, jaundice, infection, vitals)
# The structure for one indicator (CPAP) and note that other indicators follow the same pattern. Create sub‑tab panels for each

mod_clinical_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Coverage Goals",
             create_date_range(ns("cov_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("coverage_goal_plot")),
             downloadButton(ns("download_cov"), "Download data")
    ),
    tabPanel("CPAP",
             tabsetPanel(
               tabPanel("Run Charts",
                        create_date_range(ns("cpap_run_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_run_chart"))
               ),
               tabPanel("Compare with Country",
                        create_date_range(ns("cpap_cmp_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_compare_plot"))
               ),
               tabPanel("Time to CPAP (Birth)",
                        create_date_range(ns("cpap_birth_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_birth_time"))
               ),
               tabPanel("Time to CPAP (Admission)",
                        create_date_range(ns("cpap_adm_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_adm_time"))
               ),
               tabPanel("CPAPs Done & Mortality",
                        create_date_range(ns("cpap_done_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_done_plot"))
               ),
               tabPanel("CPAP Types",
                        create_date_range(ns("cpap_type_date"), "Date range", Sys.Date()-365, Sys.Date()),
                        plotlyOutput(ns("cpap_type_plot"))
               )
             )
    ),
    # Similar tabs for KMC, Hypothermia, Jaundice & Phototherapy, Infection, Vitals Monitoring
  )
}

mod_clinical_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    # Coverage goal plot
    cov_data <- reactive({
      all_data()$facility_coverage_goal %>%
        filter(in_facid == facility_id(),
               date >= input$cov_date[1], date <= input$cov_date[2])
    })
    output$coverage_goal_plot <- renderPlotly({
      p <- ggplot(cov_data(), aes(x = date, y = value, color = indicator.label)) +
        geom_line() + geom_point() + facet_wrap(~indicator.label, ncol = 2) +
        labs(y = "Coverage") + theme_bw()
      ggplotly(p)
    })
    # CPAP run chart (using remain_indicators data)
    cpap_run <- reactive({
      all_data()$facility_remain_indicators %>%
        filter(in_facid == facility_id(),
               indicator.label %in% c("CPAP for eligible babies", "CPAP 1000-1499g (prophylactic)", "CPAP 1500-1999g with symptoms"),
               date >= input$cpap_run_date[1], date <= input$cpap_run_date[2])
    })
    output$cpap_run_chart <- renderPlotly({
      p <- ggplot(cpap_run(), aes(x = date, y = percent, color = indicator.label)) +
        geom_line() + geom_point() + theme_bw()
      ggplotly(p)
    })
    # Compare with country: use facility_clinical_long which has median_value (country median)
    cpap_cmp <- reactive({
      all_data()$facility_clinical_long %>%
        filter(in_facid == facility_id(),
               pathway %in% c("cpap_combo", "cpap_proph", "cpap_treat"),
               date >= input$cpap_cmp_date[1], date <= input$cpap_cmp_date[2])
    })
    output$cpap_compare_plot <- renderPlotly({
      p <- ggplot(cpap_cmp(), aes(x = date)) +
        geom_line(aes(y = percent, color = "Facility")) +
        geom_line(aes(y = median_value, color = "Country median")) +
        facet_wrap(~indicator.label) + theme_bw()
      ggplotly(p)
    })
    # Time to CPAP from birth
    btc_data <- reactive({
      all_data()$facility_birth_to_cpap %>%
        filter(in_facid == facility_id(),
               month >= input$cpap_birth_date[1], month <= input$cpap_birth_date[2])
    })
    output$cpap_birth_time <- renderPlotly({
      p <- ggplot(btc_data(), aes(x = month, y = prop, fill = birth_to_cpap_cat)) +
        geom_bar(stat = "identity", position = "stack") +
        labs(y = "Proportion") + theme_bw()
      ggplotly(p)
    })
    # ... other CPAP plots similarly
  })
}
