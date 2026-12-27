library(shiny)

ui <- navbarPage("Production Planning - Group 18",
                 tabPanel("Learning Curve", learning_ui("learning")),
                 forecasting_ui("forecasting"),   # navbarMenu: Forecasting > Data, Stationary, Trend, Seasonal, Box-Jenkins
                 tabPanel("Aggregate Planning", aggregate_planning_ui("aggplan")),
                 tabPanel("Facility Layout",    facility_layout_ui("layout")),
                 tabPanel("Facility Location",  facility_location_ui("location")),
                 tabPanel("Inventory Planning", inventory_planning_ui("inventory")))

 
server <- function(input, output, session) {
  learning_server("learning")
  forecasting_server("forecasting")
  aggregate_planning_server("aggplan")
  facility_layout_server("layout")
  facility_location_server("location")
  inventory_planning_server("inventory")}

shinyApp(ui, server)
