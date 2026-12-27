# =====================================================================
#  Production Planning - Group 18
#  Every file in R/ is loaded automatically by Shiny.
# =====================================================================
library(shiny)

home_ui <- function() {
  card <- function(title, text)
    column(4, div(class = "ux-card", h4(title), p(text)))
  tagList(
    div(class = "ux-hero",
        h2("Production Planning & Control"),
        p("One app for the course EMU 341: forecasting, aggregate planning, facility layout,",
          "facility location and inventory planning. Pick a module from the menu at the top.",
          "Every module starts with example data, shows the result as a table and a plot,",
          "and explains in plain words what the result means.")),
    fluidRow(
      card("Forecasting", "Moving averages, exponential smoothing, Holt, Winters, seasonal methods and automatic ARIMA (AR / MA / ARMA / ARIMA)."),
      card("Aggregate Planning", "Chase, level and mixed plans, linear programming (editable table), transportation method, method comparison and disaggregation."),
      card("Facility Layout", "From-to chart, Hungarian assignment method and CRAFT-style pairwise exchange.")
    ),
    fluidRow(
      card("Facility Location", "Weighted factor rating, break-even analysis, load-distance, centre of gravity and single new facility (median rule, Weiszfeld)."),
      card("Inventory Planning", "ABC analysis, EOQ and reorder point, EPQ, quantity discounts and the newsvendor model, with downloadable policy tables."),
      column(4, div(class = "ux-card", h4("How to use"),
                    p("1. Choose a module. 2. Keep the example or enter / upload your own data.",
                      "3. Read the result and the green box \"What this means\". 4. Change an input and watch the result update.")))
    )
  )
}

ui <- navbarPage(
  title = "Production Planning - Group 18",
  header = ux_css(),
  collapsible = TRUE,
  tabPanel("Home", home_ui()),
  forecasting_ui("forecasting"),   # navbarMenu: Forecasting > Data, ..., ARIMA (automatic)
  tabPanel("Aggregate Planning", aggregate_planning_ui("aggplan")),
  tabPanel("Facility Layout",    facility_layout_ui("layout")),
  tabPanel("Facility Location",  facility_location_ui("location")),
  tabPanel("Inventory Planning", inventory_planning_ui("inventory"))
)

server <- function(input, output, session) {
  forecasting_server("forecasting")
  aggregate_planning_server("aggplan")
  facility_layout_server("layout")
  facility_location_server("location")
  inventory_planning_server("inventory")
}

shinyApp(ui, server)
