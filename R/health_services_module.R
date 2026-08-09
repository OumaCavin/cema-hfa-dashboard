# Health Services Module UI
# Author: Cavin Otieno

healthServicesTabUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Service dropdown menu
    div(
      class = "container-fluid",
      style = "background-color: #f8f9fa; padding: 15px; margin-bottom: 20px;",
      div(
        class = "row",
        div(
          class = "col-md-12",
          selectInput(
            ns("selected_service"),
            "Select Health Service Category:",
            choices = c(
              "Primary Health Care Services" = "primary_health",
              "Inpatient Services" = "inpatient",
              "Specialized Services" = "specialized",
              "Laboratory Services" = "laboratory",
              "Mortuary Services" = "mortuary",
              "Pharmacy Services" = "pharmacy",
              "Radiology Services" = "radiology",
              "Critical Care (ICU, HDU) Services" = "critical_care",
              "Renal (Dialysis) Services" = "renal",
              "Ear, Nose and Throat Services" = "ent",
              "Eye Services" = "eye",
              "Theatre Services" = "theatre",
              "Rehabilitation Services" = "rehabilitation"
            ),
            selected = "primary_health",
            width = "400px"
          )
        )
      )
    ),

    # Service-specific sub-categories
    uiOutput(ns("service_categories")),

    # Main content area
    div(
      class = "container-fluid",

      # Filters row
      div(
        class = "row",
        style = "margin-bottom: 20px;",

        # Select owner checkboxes
        div(
          class = "col-md-3",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Select Owner")
            ),
            div(
              class = "panel-body",
              checkboxGroupInput(
                ns("owner_filter"),
                "",
                choices = c(
                  "Government/Public Entity" = "Government",
                  "Private" = "Private",
                  "Faith Based" = "Faith Based",
                  "Non-Governmental Organization" = "NGO"
                ),
                selected = "Government"
              )
            )
          )
        ),

        # Facility level dropdown
        div(
          class = "col-md-3",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Facility Level")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("level_filter"),
                "",
                choices = c("All Levels", "Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
                selected = "All Levels",
                width = "100%"
              )
            )
          )
        ),

        # County dropdown
        div(
          class = "col-md-3",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("County")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("county_filter"),
                "",
                choices = c("All Counties", "Mombasa", "Nairobi", "Kisumu", "Nakuru", "Kakamega", "Mandera", "Kajiado", "Lamu"),
                selected = "All Counties",
                width = "100%"
              )
            )
          )
        ),

        # View type buttons
        div(
          class = "col-md-3",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("View Type")
            ),
            div(
              class = "panel-body",
              radioButtons(
                ns("view_type"),
                "",
                choices = c(
                  "National & County" = "national",
                  "Geographic Location" = "geo",
                  "Gaps in Healthcare" = "gaps"
                ),
                selected = "national",
                inline = FALSE
              )
            )
          )
        )
      ),

      # National and County Level Content
      conditionalPanel(
        condition = "input.view_type == 'national'",
        ns = ns,

        # Main metrics cards
        div(
          class = "row",
          style = "margin-bottom: 20px;",

          # Facilities offering service
          div(
            class = "col-md-6",
            div(
              class = "stat-card",
              style = "background-color: #E3F2FD; padding: 20px; text-align: center; min-height: 150px;",
              h3(
                textOutput(ns("pct_offering")),
                style = "color: #1565C0; margin-top: 10px;"
              ),
              h6(
                "of facilities reported offering this service",
                style = "color: #1565C0;"
              ),
              br(),
              tags$a(
                href = "#",
                "View facilities offering this service",
                style = "color: #1565C0; text-decoration: underline;"
              )
            )
          ),

          # Facilities with adequate readiness
          div(
            class = "col-md-6",
            div(
              class = "stat-card",
              style = "background-color: #FFEBEE; padding: 20px; text-align: center; min-height: 150px;",
              h3(
                textOutput(ns("pct_ready")),
                style = "color: #C62828; margin-top: 10px;"
              ),
              h6(
                "of facilities offering this service have adequate infrastructure, personnel and equipment",
                style = "color: #C62828;"
              )
            )
          )
        ),

        # Key insight text
        div(
          class = "row",
          style = "margin-bottom: 20px;",
          div(
            class = "col-md-12",
            div(
              class = "alert alert-info",
              style = "background-color: #E3F2FD; border-color: #1976D2; color: #0D47A1;",
              tags$strong("Key Insight: "),
              textOutput(ns("key_insight"))
            )
          )
        ),

        # Charts row
        div(
          class = "row",
          style = "margin-bottom: 20px;",

          # Service types bar chart
          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Service Types Offered")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("service_types_chart"), height = "350px")
              )
            )
          ),

          # County readiness chart
          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("County Level: Service Readiness")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("county_readiness_chart"), height = "350px")
              )
            )
          )
        ),

        # County breakdown table
        div(
          class = "row",
          div(
            class = "col-md-12",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("County-Level Service Readiness Details")
              ),
              div(
                class = "panel-body",
                DT::dataTableOutput(ns("county_table"))
              )
            )
          )
        )
      ),

      # Geographic Location Content
      conditionalPanel(
        condition = "input.view_type == 'geo'",
        ns = ns,

        div(
          class = "row",
          style = "margin-bottom: 20px;",
          div(
            class = "col-md-12",
            div(
              class = "alert alert-info",
              style = "background-color: #E8F5E9; border-color: #388E3C; color: #1B5E20;",
              "The map shows the geographic distribution of health facilities offering this service as well as the service density."
            )
          )
        ),

        # Map display options
        div(
          class = "row",
          style = "margin-bottom: 10px;",
          div(
            class = "col-md-3",
            radioButtons(
              ns("map_display"),
              "Display:",
              choices = c(
                "Facilities" = "facilities",
                "Number of beds" = "beds",
                "Service capacity" = "capacity"
              ),
              selected = "facilities"
            )
          )
        ),

        # Leaflet map
        div(
          class = "row",
          div(
            class = "col-md-12",
            div(
              class = "panel panel-default",
              div(
                class = "panel-body",
                style = "padding: 0;",
                leafletOutput(ns("services_map"), height = "500px")
              )
            )
          )
        ),

        # Density legend
        div(
          class = "row",
          style = "margin-top: 10px;",
          div(
            class = "col-md-12",
            div(
              style = "display: flex; align-items: center; justify-content: center;",
              div(
                style = "display: inline-flex; align-items: center;",
                span("Service Density: "),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #FEE8C8; margin-left: 10px;"),
                span("0"),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #FDBB84;"),
                span("25"),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #E34A33;"),
                span("50"),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #B30000;"),
                span("100+")
              )
            )
          )
        )
      ),

      # Gaps in Healthcare Content
      conditionalPanel(
        condition = "input.view_type == 'gaps'",
        ns = ns,

        div(
          class = "row",
          style = "margin-bottom: 20px;",
          div(
            class = "col-md-12",
            div(
              class = "alert alert-warning",
              style = "background-color: #FFF3E0; border-color: #F57C00; color: #E65100;",
              tags$strong("Gap Analysis: "),
              "Identifying infrastructure, personnel, and equipment gaps in health facilities."
            )
          )
        ),

        # Gap metrics
        div(
          class = "row",
          style = "margin-bottom: 20px;",

          div(
            class = "col-md-4",
            div(
              class = "stat-card",
              style = "background-color: #FFF3E0; padding: 20px; text-align: center;",
              h3(textOutput(ns("gap_infrastructure")), style = "color: #E65100;"),
              h6("Facilities with Infrastructure Gaps", style = "color: #E65100;")
            )
          ),

          div(
            class = "col-md-4",
            div(
              class = "stat-card",
              style = "background-color: #FCE4EC; padding: 20px; text-align: center;",
              h3(textOutput(ns("gap_personnel")), style = "color: #AD1457;"),
              h6("Facilities with Personnel Gaps", style = "color: #AD1457;")
            )
          ),

          div(
            class = "col-md-4",
            div(
              class = "stat-card",
              style = "background-color: #E8EAF6; padding: 20px; text-align: center;",
              h3(textOutput(ns("gap_equipment")), style = "color: #3949AB;"),
              h6("Facilities with Equipment Gaps", style = "color: #3949AB;")
            )
          )
        ),

        # Gap analysis charts
        div(
          class = "row",
          style = "margin-bottom: 20px;",

          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Top Infrastructure Gaps by County")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("infra_gaps_chart"), height = "300px")
              )
            )
          ),

          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Top Personnel Gaps by County")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("personnel_gaps_chart"), height = "300px")
              )
            )
          )
        ),

        # Detailed gaps table
        div(
          class = "row",
          div(
            class = "col-md-12",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Detailed Gap Analysis by Facility")
              ),
              div(
                class = "panel-body",
                DT::dataTableOutput(ns("gaps_table"))
              )
            )
          )
        )
      )
    )
  )
}
