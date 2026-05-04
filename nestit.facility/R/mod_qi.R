# MODULE 8 : mod_qi.R – QI Activities & Trainings


mod_qi_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("QI Activities",
             DTOutput(ns("qi_activities_tbl")),
             downloadButton(ns("download_qi_activities"), "Download data")
    ),
    tabPanel("QI Trainings",
             DTOutput(ns("qi_training_tbl")),
             downloadButton(ns("download_qi_training"), "Download data")
    )
  )
}

mod_qi_server <- function(id, all_data, facility_id) {
  moduleServer(id, function(input, output, session) {
    qi_activities <- reactive({
      all_data()$facility_qi_activities %>%
        filter(Facility == facility_id())
    })
    output$qi_activities_tbl <- renderDT({
      datatable(qi_activities(), options = list(scrollX = TRUE), rownames = FALSE)
    })
    qi_training <- reactive({
      all_data()$facility_qi_training %>%
        filter(`Facility ID` == facility_id())
    })
    output$qi_training_tbl <- renderDT({
      datatable(qi_training(), options = list(scrollX = TRUE), rownames = FALSE)
    })
  })
}
