# Health Facility Infrastructure Module UI
# Author: Cavin Otieno

infrastructureTabUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Service category dropdown
    div(
      class = "container-fluid",
      style = "background-color: #f8f9fa; padding: 15px; margin-bottom: 20px;",
      div(
        class = "row",
        div(
          class = "col-md-12",
          selectInput(
            ns("selected_infra_category"),
            "Select Infrastructure Category:",
            choices = c(
              "Buildings and Structures" = "buildings",
              "Utilities" = "utilities",
              "Power Supply" = "power",
              "Water Supply" = "water",
              "Communication" = "communication",
              "Waste Management" = "waste",
              "Medical Equipment" = "equipment",
              "Transport" = "transport"
            ),
            selected = "buildings",
            width = "400px"
          )
        )
      )
    ),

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
                  "Gaps Analysis" = "gaps"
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

          # Infrastructure availability
          div(
            class = "col-md-6",
            div(
              class = "stat-card",
              style = "background-color: #E3F2FD; padding: 20px; text-align: center; min-height: 150px;",
              h3(
                textOutput(ns("pct_available")),
                style = "color: #1565C0; margin-top: 10px;"
              ),
              h6(
                "of facilities have this infrastructure available",
                style = "color: #1565C0;"
              )
            )
          ),

          # Infrastructure adequacy
          div(
            class = "col-md-6",
            div(
              class = "stat-card",
              style = "background-color: #FFEBEE; padding: 20px; text-align: center; min-height: 150px;",
              h3(
                textOutput(ns("pct_adequate")),
                style = "color: #C62828; margin-top: 10px;"
              ),
              h6(
                "of facilities have adequate infrastructure",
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

          # Infrastructure availability by item
          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Infrastructure Item Availability")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("infra_items_chart"), height = "400px")
              )
            )
          ),

          # County comparison charts
          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("County Level: Infrastructure Comparison")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("county_comparison_chart"), height = "400px")
              )
            )
          )
        ),

        # Detailed county table
        div(
          class = "row",
          div(
            class = "col-md-12",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("County-Level Infrastructure Details")
              ),
              div(
                class = "panel-body",
                DT::dataTableOutput(ns("county_infra_table"))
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
              class = "alert alert-success",
              style = "background-color: #E8F5E9; border-color: #388E3C; color: #1B5E20;",
              "The map shows the geographic distribution of health facilities by infrastructure readiness level."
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
                "Infrastructure Readiness" = "readiness",
                "Availability Status" = "availability",
                "Adequacy Level" = "adequacy"
              ),
              selected = "readiness"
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
                leafletOutput(ns("infra_map"), height = "500px")
              )
            )
          )
        ),

        # Legend
        div(
          class = "row",
          style = "margin-top: 10px;",
          div(
            class = "col-md-12",
            div(
              style = "display: flex; align-items: center; justify-content: center;",
              div(
                style = "display: inline-flex; align-items: center;",
                span("Readiness Level: "),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #B71C1C; margin-left: 10px;"),
                span("Low (0-40%)"),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #F57C00;"),
                span("Medium (41-70%)"),
                span(style = "display: inline-block; width: 30px; height: 20px; background-color: #388E3C;"),
                span("High (71-100%)")
              )
            )
          )
        )
      ),

      # Gaps Analysis Content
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
              "Identifying infrastructure gaps across health facilities by category and county."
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
              h3(textOutput(ns("gap_count")), style = "color: #E65100;"),
              h6("Facilities with Infrastructure Gaps", style = "color: #E65100;")
            )
          ),

          div(
            class = "col-md-4",
            div(
              class = "stat-card",
              style = "background-color: #FCE4EC; padding: 20px; text-align: center;",
              h3(textOutput(ns("critical_gap_count")), style = "color: #AD1457;"),
              h6("Critical Gap Facilities", style = "color: #AD1457;")
            )
          ),

          div(
            class = "col-md-4",
            div(
              class = "stat-card",
              style = "background-color: #E8EAF6; padding: 20px; text-align: center;",
              h3(textOutput(ns("avg_gap_score")), style = "color: #3949AB;"),
              h6("Average Gap Score", style = "color: #3949AB;")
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
                strong("Top Infrastructure Gaps by Item")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("gap_items_chart"), height = "300px")
              )
            )
          ),

          div(
            class = "col-md-6",
            div(
              class = "panel panel-default",
              div(
                class = "panel-heading",
                strong("Top Counties with Infrastructure Gaps")
              ),
              div(
                class = "panel-body",
                plotlyOutput(ns("gap_counties_chart"), height = "300px")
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
                strong("Detailed Infrastructure Gap Analysis by Facility")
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
