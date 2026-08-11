# Kenya Health Facility Assessment App - Shiny Application
# Author: Cavin Otieno

library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(tidyr)
library(DT)

# Source helper functions
source("R/data_loader.R")
source("R/chart_helpers.R")
source("R/theme.R")
source("R/census_module.R")
source("R/census_server.R")
source("R/qoc_module.R")
source("R/qoc_server.R")
source("R/health_services_module.R")
source("R/health_services_server.R")
source("R/infrastructure_module.R")
source("R/infrastructure_server.R")
source("R/basic_amenities_module.R")
source("R/basic_amenities_server.R")
source("R/infection_prevention_module.R")
source("R/infection_prevention_server.R")

# Load data and configuration
source("global.R")

# Define UI using bslib navbar page
ui <- bslib::page_navbar(
  title = div(
    "Kenya Health Facility Assessment"
  ),
  theme = app_theme,
  collapsible = TRUE,

  # Census Tab
  bslib::nav_panel(
    title = "Kenya Health Facility Census",
    censusTabUI("census")
  ),

  # Health Services Tab
  bslib::nav_panel(
    title = "Health Services Offered",
    healthServicesTabUI("health_services")
  ),

  # Health Facility Infrastructure Tab
  bslib::nav_panel(
    title = "Health Facility Infrastructure",
    infrastructureTabUI("infrastructure")
  ),

  # Basic Amenities Tab
  bslib::nav_panel(
    title = "Basic Amenities",
    basicAmenitiesTabUI("basic_amenities")
  ),

  # Infection Prevention Tab
  bslib::nav_panel(
    title = "Infection Prevention",
    infectionPreventionTabUI("infection_prevention")
  ),

  # QoC Tab
  bslib::nav_panel(
    title = "Kenya Quality of Care Assessment",
    qocTabUI("qoc")
  ),

  # Footer
  footer = div(
    class = "container",
    style = "padding: 20px; background-color: #f8f9fa; margin-top: 20px;",
    tags$hr(),
    div(
      class = "row",
      div(
        class = "col-md-6",
        strong("Kenya Health Facility Assessment")
      ),
      div(
        class = "col-md-6 text-right",
        a(href = "mailto:cavin.otieno012@gmail.com", "Contact: cavin.otieno012@gmail.com")
      )
    ),
    div(
      class = "row",
      style = "margin-top: 10px; color: #6c757d; font-size: 12px;",
      div(class = "col-md-12 text-center",
          "Version 1.0.0 | Developed by Cavin Otieno"
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  # Census module server
  censusTabServer("census", census_data, county_list, facility_types)

  # Health Services module server
  healthServicesTabServer("health_services", health_services_data, county_list, facility_levels)

  # Infrastructure module server
  infrastructureTabServer("infrastructure", infra_data, county_list, facility_levels)

  # Basic Amenities module server
  basicAmenitiesTabServer("basic_amenities", amenities_data, county_list)

  # Infection Prevention module server
  infectionPreventionTabServer("infection_prevention", ipc_data, county_list)

  # QoC module server
  qocTabServer("qoc", qoc_data, county_list, quality_indicators)

  # Log session info
  log_message("INFO", paste("Session started:", session$token))
}

# Run the application
shinyApp(ui = ui, server = server)
