# Kenya Health Facility Census Module - UI
# Author: Cavin Otieno

censusTabUI <- function(id) {
  ns <- NS(id)

  tagList(
    # Main header
    div(
      class = "container",
      style = "margin-bottom: 20px;",
      h1("Kenya Health Facility Census", style = "color: #2E86AB; font-weight: bold;"),
      p("Comprehensive analysis of health facilities across Kenya's 47 counties."),
      tags$hr()
    ),

    # Main tabs for census sections
    tabsetPanel(
      id = ns("census_main_tabs"),
      type = "tabs",

      # ===== SUMMARY TAB =====
      tabPanel(
        title = "Summary",
        value = "summary",
        icon = icon("home"),

        div(
          class = "container",
          style = "margin-top: 20px;",

          # Sub-tabs under Summary
          tabsetPanel(
            id = ns("summary_subtabs"),
            type = "tabs",

            # Location of Health Facilities
            tabPanel(
              title = "Location of health facilities",
              value = "location",

              div(
                class = "container",
                style = "margin-top: 15px;",

                # KPI Summary Cards - Exactly matching reference
                div(
                  class = "row",
                  div(class = "col-md-2 col-sm-6",
                      div(class = "stat-card", style = "background-color: #E3F2FD; text-align: center; min-height: 120px;",
                          icon("hospital", class = "fa-2x", style = "color: #2E86AB;"),
                          h4("12,375", style = "color: #2E86AB; margin-top: 10px; margin-bottom: 5px;"),
                          h6("Total number of Health Facilities", style = "color: #2E86AB; font-size: 11px;"))),
                  div(class = "col-md-2 col-sm-6",
                      div(class = "stat-card", style = "background-color: #FFF3E0; text-align: center; min-height: 120px;",
                          icon("building", class = "fa-2x", style = "color: #E65100;"),
                          h4("5,779 (47%)", style = "color: #E65100; margin-top: 10px; margin-bottom: 5px;"),
                          h6("Facility Owned by government", style = "color: #E65100; font-size: 11px;"))),
                  div(class = "col-md-2 col-sm-6",
                      div(class = "stat-card", style = "background-color: #E0F2F1; text-align: center; min-height: 120px;",
                          icon("briefcase-medical", class = "fa-2x", style = "color: #00897B;"),
                          h4("5,654 (46%)", style = "color: #00897B; margin-top: 10px; margin-bottom: 5px;"),
                          h6("Facility Owned by private sector", style = "color: #00897B; font-size: 11px;"))),
                  div(class = "col-md-2 col-sm-6",
                      div(class = "stat-card", style = "background-color: #F3E5F5; text-align: center; min-height: 120px;",
                          icon("church", class = "fa-2x", style = "color: #7B1FA2;"),
                          h4("788 (6%)", style = "color: #7B1FA2; margin-top: 10px; margin-bottom: 5px;"),
                          h6("Facility Owned by faith based organizations", style = "color: #7B1FA2; font-size: 11px;"))),
                  div(class = "col-md-2 col-sm-6",
                      div(class = "stat-card", style = "background-color: #FFEBEE; text-align: center; min-height: 120px;",
                          icon("hands-helping", class = "fa-2x", style = "color: #C73E1D;"),
                          h4("154 (1%)", style = "color: #C73E1D; margin-top: 10px; margin-bottom: 5px;"),
                          h6("Facility Owned by non-government organizations", style = "color: #C73E1D; font-size: 11px;")))
                ),

                # Map explanation text
                p("The map shows the location of health facilities as well as the density of the health facility.",
                  style = "font-style: italic; color: #666; margin: 20px 0 10px 0;"),

                # Interactive Filters - Exactly matching reference
                div(
                  class = "row",
                  style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
                  div(class = "col-md-3",
                      radioButtons(ns("facility_view"), "Facilities",
                                  choices = c("Facilities location" = "location",
                                              "Number of facilities per county" = "per_county",
                                              "Number of facilities per 10,000 people" = "per_population"),
                                  selected = "location")),
                  div(class = "col-md-3",
                      checkboxGroupButtons(ns("select_owner"), "Select Owner",
                                           choices = c("Government/Public Entity" = "Government",
                                                       "Private" = "Private",
                                                       "Faith Based" = "FBO",
                                                       "Non-Governmental Organization" = "NGO"),
                                           selected = "Government",
                                           direction = "vertical")),
                  div(class = "col-md-3",
                      selectInput(ns("facility_level"), "Select Facility Level",
                                 choices = c("All Levels" = "All",
                                             "Level 2" = "Level 2",
                                             "Level 3" = "Level 3",
                                             "Level 4" = "Level 4",
                                             "Level 5" = "Level 5",
                                             "Level 6" = "Level 6"),
                                 selected = "All")),
                  div(class = "col-md-3",
                      selectInput(ns("select_county"), "Select County",
                                 choices = c("All Counties" = "All",
                                             "Mombasa" = "Mombasa",
                                             "Mombasa West" = "Mombasa West",
                                             "Mvita" = "Mvita",
                                             "Likoni" = "Likoni",
                                             "Changamwe" = "Changamwe",
                                             "Kisauni" = "Kisauni",
                                             "Nyali" = "Nyali",
                                             "Nairobi", "Kisumu", "Nakuru", "Kakamega",
                                             "Bungoma", "Uasin Gishu", "Meru", "Kiambu", "Machakos",
                                             "Baringo", "Homa Bay", "Kitui", "Lamu", "Isiolo"),
                                 selected = "Mombasa"))
                ),

                # Maps Section - Three maps exactly matching reference
                div(
                  class = "row",
                  style = "margin-top: 20px;",
                  div(class = "col-md-4",
                      div(class = "panel panel-default",
                          div(class = "panel-heading", "All Health Facilities in Kenya"),
                          div(class = "panel-body",
                              leafletOutput(ns("kenya_overview_map"), height = "350px")))),
                  div(class = "col-md-4",
                      div(class = "panel panel-default",
                          div(class = "panel-heading", "Government/Public Entity"),
                          div(class = "panel-body",
                              leafletOutput(ns("ownership_map"), height = "350px"),
                              div(style = "text-align: center; font-size: 11px;",
                                  "Owner [blue dot] Government/Public Entity")))),
                  div(class = "col-md-4",
                      div(class = "panel panel-default",
                          div(class = "panel-heading", textOutput(ns("county_map_title"))),
                          div(class = "panel-body",
                              leafletOutput(ns("county_map"), height = "350px"))))
                ),

                # County Distribution Charts - With subtitles
                div(
                  class = "row",
                  style = "margin-top: 20px;",
                  div(class = "col-md-6",
                      div(class = "panel panel-default",
                          div(class = "panel-heading",
                              h5("Total Number of Health Facilities Across Counties", style = "margin: 0;"),
                              h6("All Levels", style = "margin: 0; color: #666; font-weight: normal;")),
                          div(class = "panel-body",
                              plotlyOutput(ns("total_facilities_chart"), height = "350px")))),
                  div(class = "col-md-6",
                      div(class = "panel panel-default",
                          div(class = "panel-heading",
                              h5("Number of Health Facilities Across Counties by Facility Ownership and Level", style = "margin: 0;"),
                              h6("All Levels", style = "margin: 0; color: #666; font-weight: normal;")),
                          div(class = "panel-body",
                              plotlyOutput(ns("ownership_county_chart"), height = "350px"))))
                ),

                # Legend - With density scales
                div(
                  class = "row",
                  style = "margin-top: 20px; padding: 15px; background-color: #f8f9fa; border-radius: 10px;",
                  div(class = "col-md-6",
                      h6("Density (All Levels)", style = "font-weight: bold;"),
                      div(style = "display: inline-block; width: 200px; height: 15px; background: linear-gradient(to right, #E8F5E9, #2E7D32); border-radius: 3px;"),
                      div(style = "margin-top: 5px; font-size: 11px;", "0", span(style = "float: right;", "1000+")),
                      div(style = "margin-top: 15px;",
                          div(style = "display: inline-block; width: 12px; height: 12px; background: #333; border-radius: 50%; margin-right: 5px;"),
                          "Facilities location")),
                  div(class = "col-md-6",
                      h6("Density (All Levels)", style = "font-weight: bold;"),
                      div(style = "display: inline-block; width: 200px; height: 15px; background: linear-gradient(to right, #E8F5E9, #2E7D32); border-radius: 3px;"),
                      div(style = "margin-top: 5px; font-size: 11px;", "0", span(style = "float: right;", "200+"))))
                )
              )
            ),

            # Regulatory Bodies
            tabPanel(
              title = "Regulatory bodies",
              value = "regulatory",
              div(
                class = "container",
                style = "margin-top: 15px;",
                h4("Health Facility Regulatory Bodies", style = "color: #2E86AB;"),
                div(class = "row",
                    div(class = "col-md-6",
                        plotlyOutput(ns("regulatory_chart"), height = "350px")),
                    div(class = "col-md-6",
                        div(class = "panel panel-default",
                            div(class = "panel-heading", "Registration Status"),
                            div(class = "panel-body",
                                plotlyOutput(ns("registration_chart"), height = "300px")))))
              )
            ),

            # Facility Categories
            tabPanel(
              title = "Facility categories",
              value = "categories",
              div(
                class = "container",
                style = "margin-top: 15px;",
                h4("Health Facility Categories", style = "color: #A23B72;"),
                div(class = "row",
                    div(class = "col-md-6",
                        plotlyOutput(ns("category_pie_chart"), height = "350px")),
                    div(class = "col-md-6",
                        plotlyOutput(ns("category_bar_chart"), height = "350px"))))
            ),

            # Assessment Completion Rate
            tabPanel(
              title = "Summary of Assessment Completion Rate",
              value = "completion_summary",
              div(
                class = "container",
                style = "margin-top: 15px;",
                h4("Assessment Completion Summary", style = "color: #28A745;"),
                div(class = "row",
                    div(class = "col-md-12",
                        plotlyOutput(ns("completion_summary_chart"), height = "400px"))))
            ),

            # Detailed Completion Rate
            tabPanel(
              title = "Detailed Completion Rate",
              value = "completion_detail",
              div(
                class = "container",
                style = "margin-top: 15px;",
                h4("Detailed Assessment Completion by County", style = "color: #F18F01;"),
                div(class = "row",
                    div(class = "col-md-12",
                        DT::dataTableOutput(ns("completion_detail_table"))))
              )
            )
          )
        )
      ),

      # ===== HEALTH SERVICES OFFERED TAB =====
      tabPanel(
        title = "Health Services Offered",
        value = "services",
        icon = icon("stethoscope"),

        div(
          class = "container",
          style = "margin-top: 20px;",
          h4("Health Services Offered by Facilities", style = "color: #2E86AB;"),

          div(
            class = "row",
            style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
            div(class = "col-md-4",
                selectInput(ns("services_county"), "County",
                           choices = c("All Counties" = "All", county_list),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("services_ownership"), "Ownership",
                           choices = c("All" = "All", "Government", "Private", "FBO", "NGO"),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("services_level"), "Facility Level",
                           choices = c("All Levels" = "All", "Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
                           selected = "All"))
          ),

          tabsetPanel(
            id = ns("services_subtabs"),
            type = "pills",
            tabPanel(title = "Primary Health Care",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("phc_chart"), height = "300px"))),
            tabPanel(title = "Inpatient Services",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("inpatient_chart"), height = "300px"))),
            tabPanel(title = "Specialized Services",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("specialized_chart"), height = "300px"))),
            tabPanel(title = "Laboratory Services",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("lab_chart"), height = "300px"))),
            tabPanel(title = "Pharmacy",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("pharmacy_chart"), height = "300px"))),
            tabPanel(title = "Radiology",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("radiology_chart"), height = "300px"))),
            tabPanel(title = "Mortuary",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("mortuary_chart"), height = "300px"))),
            tabPanel(title = "Critical Care (ICU, HDU)",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("critical_care_chart"), height = "300px"))),
            tabPanel(title = "Renal (Dialysis)",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("renal_chart"), height = "300px"))),
            tabPanel(title = "Theatre",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("theatre_chart"), height = "300px")))
          )
        )
      ),

      # ===== INFRASTRUCTURE TAB =====
      tabPanel(
        title = "Health Facility Infrastructure",
        value = "infrastructure",
        icon = icon("building"),

        div(
          class = "container",
          style = "margin-top: 20px;",
          h4("Health Facility Infrastructure Assessment", style = "color: #A23B72;"),

          div(
            class = "row",
            style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
            div(class = "col-md-4",
                selectInput(ns("infra_county"), "County",
                           choices = c("All Counties" = "All", county_list),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("infra_level"), "Facility Level",
                           choices = c("All Levels" = "All", "Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
                           selected = "All"))
          ),

          tabsetPanel(
            id = ns("infra_subtabs"),
            type = "tabs",
            tabPanel(title = "Building Structure",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("building_chart"), height = "300px"))),
            tabPanel(title = "Water & Sanitation",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("water_chart"), height = "300px"))),
            tabPanel(title = "Power Supply",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("power_chart"), height = "300px"))),
            tabPanel(title = "Communication",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("communication_chart"), height = "300px"))),
            tabPanel(title = "Waste Management",
                div(class = "container", style = "margin-top: 15px;",
                    plotlyOutput(ns("waste_chart"), height = "300px")))
          )
        )
      ),

      # ===== LEVEL OF CARE TAB =====
      tabPanel(
        title = "Level of Care",
        value = "level_of_care",
        icon = icon("layer-group"),

        div(
          class = "container",
          style = "margin-top: 20px;",
          h4("Facility Level of Care Distribution", style = "color: #28A745;"),

          div(
            class = "row",
            style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
            div(class = "col-md-6",
                selectInput(ns("loc_county"), "County",
                           choices = c("All Counties" = "All", county_list),
                           selected = "All")),
            div(class = "col-md-6",
                selectInput(ns("loc_ownership"), "Ownership",
                           choices = c("All" = "All", "Government", "Private", "FBO", "NGO"),
                           selected = "All"))
          ),

          div(class = "row",
              div(class = "col-md-6",
                  plotlyOutput(ns("level_pie_chart"), height = "350px")),
              div(class = "col-md-6",
                  plotlyOutput(ns("level_bar_chart"), height = "350px")))
        )
      ),

      # ===== HUMAN RESOURCE TAB =====
      tabPanel(
        title = "Human Resource",
        value = "hr",
        icon = icon("users"),

        div(
          class = "container",
          style = "margin-top: 20px;",
          h4("Health Workforce Distribution", style = "color: #F18F01;"),

          div(
            class = "row",
            style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
            div(class = "col-md-4",
                selectInput(ns("hr_county"), "County",
                           choices = c("All Counties" = "All", county_list),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("hr_profession"), "Professional Category",
                           choices = c("All" = "All", "Medical Officers", "Nurses", "Clinical Officers",
                                       "Laboratory Staff", "Pharmacy Staff", "Administrative Staff"),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("hr_level"), "Facility Level",
                           choices = c("All Levels" = "All", "Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
                           selected = "All"))
          ),

          div(class = "row",
              div(class = "col-md-4",
                  div(class = "stat-card", style = "background-color: #E3F2FD; text-align: center;",
                      h3(textOutput(ns("total_staff")), style = "color: #1565C0;"),
                      h6("Total Staff", style = "color: #1565C0;"))),
              div(class = "col-md-4",
                  div(class = "stat-card", style = "background-color: #E8F5E9; text-align: center;",
                      h3(textOutput(ns("avg_staff_per_facility")), style = "color: #2E7D32;"),
                      h6("Avg Staff/Facility", style = "color: #2E7D32;"))),
              div(class = "col-md-4",
                  div(class = "stat-card", style = "background-color: #FFF3E0; text-align: center;",
                      h3(textOutput(ns("vacancy_rate")), style = "color: #E65100;"),
                      h6("Vacancy Rate", style = "color: #E65100;")))),

          div(class = "row",
              div(class = "col-md-12",
                  plotlyOutput(ns("hr_distribution_chart"), height = "400px")))
        )
      ),

      # ===== EQUIPMENT TAB =====
      tabPanel(
        title = "Equipment",
        value = "equipment",
        icon = icon("wrench"),

        div(
          class = "container",
          style = "margin-top: 20px;",
          h4("Medical Equipment Availability", style = "color: #C73E1D;"),

          div(
            class = "row",
            style = "background-color: #F8F9FA; padding: 15px; border-radius: 10px; margin-bottom: 20px;",
            div(class = "col-md-4",
                selectInput(ns("equip_county"), "County",
                           choices = c("All Counties" = "All", county_list),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("equip_category"), "Equipment Category",
                           choices = c("All" = "All", "Diagnostic", "Therapeutic", "Life Support",
                                       "Laboratory", "Imaging", "Surgical"),
                           selected = "All")),
            div(class = "col-md-4",
                selectInput(ns("equip_level"), "Facility Level",
                           choices = c("All Levels" = "All", "Level 2", "Level 3", "Level 4", "Level 5", "Level 6"),
                           selected = "All"))
          ),

          div(class = "row",
              div(class = "col-md-12",
                  plotlyOutput(ns("equipment_availability_chart"), height = "400px")))
        )
      )
    )
  )
}
