# Infection Prevention Module UI
# Author: Cavin Otieno

infectionPreventionTabUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Sub-tabs header
    div(
      class = "container-fluid",
      style = "background-color: #f8f9fa; padding: 15px; margin-bottom: 10px;",
      div(
        class = "row",
        div(
          class = "col-md-12",
          strong("Infection Prevention and Control"),
          tags$hr()
        )
      )
    ),

    # Main content
    div(
      class = "container-fluid",

      # Filters row
      div(
        class = "row",
        style = "margin-bottom: 20px;",

        # Select Group dropdown
        div(
          class = "col-md-4",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Select Category")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("category_filter"),
                "",
                choices = c(
                  "Hand Hygiene" = "hand_hygiene",
                  "Waste Management" = "waste_management",
                  "Environmental Cleaning" = "environmental_cleaning",
                  "Personal Protective Equipment" = "ppe",
                  "Sterilization" = "sterilization",
                  "Injection Safety" = "injection_safety"
                ),
                selected = "hand_hygiene",
                width = "100%"
              )
            )
          )
        ),

        # Select Indicator dropdown
        div(
          class = "col-md-8",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Select Indicator")
            ),
            div(
              class = "panel-body",
              selectInput(
                ns("indicator_filter"),
                "",
                choices = c(
                  "Water and soap available" = "water_soap",
                  "Alcohol-based hand rub" = "alcohol_rub",
                  "Hand hygiene posters displayed" = "hand_hygiene_posters",
                  "Waste segregation in place" = "waste_segregation",
                  "Sharps containers available" = "sharps_containers",
                  "Safe final disposal of sharps" = "sharps_disposal",
                  "Cleaning equipment available" = "cleaning_equipment",
                  "Disinfectants available" = "disinfectants",
                  "PPE always available" = "ppe_available",
                  "Masks and gloves used" = "masks_gloves",
                  "Autoclave available" = "autoclave",
                  "Sterile equipment storage" = "sterile_storage",
                  "Safety boxes for needles" = "safety_boxes",
                  "Recapping prevention policy" = "recapping_policy"
                ),
                selected = "water_soap",
                width = "100%"
              )
            )
          )
        )
      ),

      # National overview chart
      div(
        class = "row",
        style = "margin-bottom: 30px;",
        div(
          class = "col-md-12",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Nationwide Infection Prevention Indicators")
            ),
            div(
              class = "panel-body",
              plotlyOutput(ns("national_chart"), height = "500px")
            )
          )
        )
      ),

      # County comparison charts
      div(
        class = "row",
        style = "margin-bottom: 30px;",

        # County chart
        div(
          class = "col-md-8",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("County-Level Infection Prevention Performance")
            ),
            div(
              class = "panel-body",
              plotlyOutput(ns("county_chart"), height = "500px")
            )
          )
        ),

        # Summary stats
        div(
          class = "col-md-4",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Summary Statistics")
            ),
            div(
              class = "panel-body",
              div(
                style = "text-align: center;",
                h4(textOutput(ns("avg_national")), style = "color: #2E86AB;"),
                h6("National Average", style = "color: #666;"),
                tags$hr(),
                h4(textOutput(ns("best_county")), style = "color: #28A745;"),
                h6("Best Performing County", style = "color: #666;"),
                tags$hr(),
                h4(textOutput(ns("worst_county")), style = "color: #C73E1D;"),
                h6("Needs Improvement", style = "color: #666;")
              )
            )
          )
        )
      ),

      # Data table
      div(
        class = "row",
        style = "margin-top: 20px;",
        div(
          class = "col-md-12",
          div(
            class = "panel panel-default",
            div(
              class = "panel-heading",
              strong("Detailed County Data")
            ),
            div(
              class = "panel-body",
              DT::dataTableOutput(ns("county_table"))
            )
          )
        )
      )
    )
  )
}
