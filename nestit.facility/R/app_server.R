# R/app_server.R
# app_server.R that uses the new read_all_datawarehouse() function from utils_read_data.R.
# It loads all CSV files once after setup, stores them in a reactive list, extracts the facility ID, and
# then calls all modules.

app_server <- function(input, output, session) {
  rv <- reactiveValues(setup_complete = FALSE, data_path = NULL, install_date = NULL, facility_id = NULL)

  # Setup module (first‑time preprocessing)
  mod_setup_server("setup", rv)

  # Once setup is complete, load all data and start dashboard
  observeEvent(rv$setup_complete, {
    if (rv$setup_complete) {
      # Load all pre‑computed CSV files once
      all_data <- reactive({
        req(rv$data_path)
        read_all_datawarehouse(rv$data_path, convert_months = TRUE)
      })

      # Determine facility ID from the data (assume only one facility)
      facility_id <- reactive({
        # Try to get from facility_overview_data.csv first
        if (!is.null(all_data()$facility_overview_data) && nrow(all_data()$facility_overview_data) > 0) {
          unique(all_data()$facility_overview_data$Facility)[1]
        } else if (!is.null(all_data()$facility_admission_deaths) && nrow(all_data()$facility_admission_deaths) > 0) {
          unique(all_data()$facility_admission_deaths$in_facid)[1]
        } else if (!is.null(all_data()$facility_nid_data) && nrow(all_data()$facility_nid_data) > 0) {
          unique(all_data()$facility_nid_data$in_facid)[1]
        } else {
          NULL
        }
      })

      # Dashboard UI
      output$main_ui <- renderUI({
        dashboardPage(
          dashboardHeader(title = "NEST‑IT Facility Dashboard"),
          dashboardSidebar(
            sidebarMenu(
              menuItem("Overview", tabName = "overview"),
              menuItem("Patient Trends & Outcomes", tabName = "patient"),
              menuItem("Clinical Interventions", tabName = "clinical"),
              menuItem("Devices & Supplies", tabName = "devices"),
              menuItem("Infrastructure", tabName = "infra"),
              menuItem("Human Resources", tabName = "hr"),
              menuItem("Data Quality", tabName = "dqa"),
              menuItem("QI", tabName = "qi")
            )
          ),
          dashboardBody(
            tabItems(
              tabItem(tabName = "overview", mod_overview_ui("overview")),
              tabItem(tabName = "patient", mod_patient_trends_ui("patient")),
              tabItem(tabName = "clinical", mod_clinical_ui("clinical")),
              tabItem(tabName = "devices", mod_devices_ui("devices")),
              tabItem(tabName = "infra", mod_infrastructure_ui("infra")),
              tabItem(tabName = "hr", mod_hr_ui("hr")),
              tabItem(tabName = "dqa", mod_data_quality_ui("dqa")),
              tabItem(tabName = "qi", mod_qi_ui("qi"))
            )
          ),
          skin = "blue"
        )
      })

      # Call all modules
      mod_overview_server("overview", all_data, facility_id)
      mod_patient_trends_server("patient", all_data, facility_id)
      mod_clinical_server("clinical", all_data, facility_id)
      mod_devices_server("devices", all_data, facility_id)
      mod_infrastructure_server("infra", all_data, facility_id)
      mod_hr_server("hr", all_data, facility_id)
      mod_data_quality_server("dqa", all_data, facility_id)
      mod_qi_server("qi", all_data, facility_id)

    } else {
      # Show setup UI (only if setup not yet done)
      output$main_ui <- renderUI({ mod_setup_ui("setup") })
    }
  })
}
