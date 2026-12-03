library(shiny)
library(bslib)
library(tidyverse)
library(plotly)

# ---- load the data (runs once when the app starts) ----

sankey_app_data <- readRDS("sankey_data.rds")

list2env(sankey_app_data, envir = environment())

source("sankey_functions.R", local = TRUE)

# ---- Define available input choices ----

year_choices <- sort(unique(annual_tier1_long$TUYEAR))

category_choices <- setNames(
  tier1_labels$activity,
  tier1_labels$activity_label
)

# ---- User interface ----

ui <- page_sidebar(
  title = "American Time Use Explorer",

  # ---- Sidebar: input widgets ----
  sidebar = sidebar(
    selectInput(
      inputId = "year",
      label = "Year",
      choices = year_choices,
      selected = 2025
    ),
    selectInput(
      inputId = "category",
      label = "Activity category",
      choices = category_choices,
      selected = "code_02"
    )
  ),

  # ---- Main panel ----
  card(
    card_header("Hierarchical Time Allocation"),
    plotlyOutput("sankey", height = "1200px")
  )
)

# ---- Server ----

server <- function(input, output) {
  # ---- Reactive hierarchy preparation ----

  selected_data <- reactive({
    select_sankey_hierarchy(
      year = as.integer(input$year),
      root_activity = input$category
    ) |>
      prepare_sankey_data() |>
      style_sankey_data()
  })

  # ---- Sankey visualization ----

  output$sankey <- renderPlotly({
    plot_sankey_hierarchy(
      sankey_data = selected_data(),
      year = as.integer(input$year)
    )
  })
}

shinyApp(ui = ui, server = server)
