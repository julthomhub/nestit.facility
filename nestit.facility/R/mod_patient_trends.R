# MODULE 4 : mod_patient_trends.R – Patient trends & outcomes
# This module includes several sub‑tabs (admissions/mortality, NMR by birthweight, birthweight table, inborn %, length of stay, primary diagnosis) etc

mod_patient_trends_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Admissions & Mortality",
             create_date_range(ns("adm_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("adm_mort_plot")),
             downloadButton(ns("download_adm"), "Download data")
    ),
    tabPanel("NMR by Birthweight",
             create_date_range(ns("nmr_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("nmr_plot")),
             downloadButton(ns("download_nmr"), "Download data")
    ),
    tabPanel("Birthweight Table",
             create_date_range(ns("bwt_date"), "Date range", Sys.Date()-365, Sys.Date()),
             DTOutput(ns("bwt_table")),
             downloadButton(ns("download_bwt"), "Download data")
    ),
    tabPanel("Inborn %",
             create_date_range(ns("inborn_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("inborn_plot")),
             downloadButton(ns("download_inborn"), "Download data")
    ),
    tabPanel("Length of Stay",
             create_date_range(ns("los_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("los_plot")),
             downloadButton(ns("download_los"), "Download data")
    ),
    tabPanel("Primary Diagnoses",
             create_date_range(ns("dx_date"), "Date range", Sys.Date()-365, Sys.Date()),
             plotlyOutput(ns("dx_plot")),
             downloadButton(ns("download_dx"), "Download data")
    )
  )
}

mod_patient_trends_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    # Admissions & mortality
    adm_data <- reactive({
      all_data()$facility_admission_deaths %>%
        filter(in_facid == facility_id(),
               date >= input$adm_date[1], date <= input$adm_date[2])
    })
    output$adm_mort_plot <- renderPlotly({
      p <- ggplot(adm_data(), aes(x = date)) +
        geom_line(aes(y = admissions, color = "Admissions")) +
        geom_line(aes(y = deaths, color = "Deaths")) +
        scale_color_manual(values = c("Admissions" = "#4472c4", "Deaths" = "red")) +
        labs(y = "Count") + theme_bw()
      ggplotly(p, tooltip = "text")
    })
    output$download_adm <- download_handler(adm_data, "admissions_mortality")

    # NMR by birthweight
    nmr_data <- reactive({
      all_data()$facility_deaths_bwt %>%
        filter(in_facid == facility_id(),
               date >= input$nmr_date[1], date <= input$nmr_date[2])
    })
    output$nmr_plot <- renderPlotly({
      p <- ggplot(nmr_data(), aes(x = date, y = rate/100, color = bwcat_new)) +
        geom_line() + scale_y_continuous(labels = percent_format()) +
        labs(y = "Mortality rate") + theme_bw()
      ggplotly(p)
    })
    output$download_nmr <- download_handler(nmr_data, "nmr_by_birthweight")

    # Birthweight table (aggregated)
    bwt_table_data <- reactive({
      all_data()$facility_birthweight_table %>%
        filter(Facility == facility_id(),
               `Installation Date` >= input$bwt_date[1] & `Installation Date` <= input$bwt_date[2])
    })
    output$bwt_table <- renderDT({
      datatable(bwt_table_data(), options = list(scrollX = TRUE), rownames = FALSE)
    })
    output$download_bwt <- download_handler(bwt_table_data, "birthweight_table")

    # Inborn %
    inborn_data <- reactive({
      all_data()$facility_inborn_by_month %>%
        filter(in_facid == facility_id(),
               date_month >= input$inborn_date[1], date_month <= input$inborn_date[2])
    })
    output$inborn_plot <- renderPlotly({
      p <- ggplot(inborn_data(), aes(x = date_month, y = inborn/100)) +
        geom_line() + scale_y_continuous(labels = percent_format()) +
        labs(y = "% inborn") + theme_bw()
      ggplotly(p)
    })
    output$download_inborn <- download_handler(inborn_data, "inborn_percent")

    # Length of stay
    los_data <- reactive({
      all_data()$facility_los_by_month %>%
        filter(in_facid == facility_id(),
               date_month >= input$los_date[1], date_month <= input$los_date[2])
    })
    output$los_plot <- renderPlotly({
      p <- ggplot(los_data(), aes(x = date_month, y = los, color = bwcat_new)) +
        geom_line() + labs(y = "Median length of stay (days)") + theme_bw()
      ggplotly(p)
    })
    output$download_los <- download_handler(los_data, "length_of_stay")

    # Primary diagnosis
    dx_data <- reactive({
      all_data()$facility_primary_diagnosis %>%
        filter(in_facid == facility_id(),
               month >= input$dx_date[1], month <= input$dx_date[2])
    })
    output$dx_plot <- renderPlotly({
      p <- ggplot(dx_data(), aes(x = month, y = percent, fill = final_diagnosis_cat1_label)) +
        geom_bar(stat = "identity", position = "fill") +
        facet_wrap(~outcome_label) + labs(y = "Proportion") + theme_bw()
      ggplotly(p)
    })
    output$download_dx <- download_handler(dx_data, "primary_diagnosis")
  })
}
