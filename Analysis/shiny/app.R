# nolint start: object_usage_linter.
library(shiny)
library(bslib)
library(tidyverse)
library(plotly)

# ---- load the data (runs once when the app starts) ----

sankey_app_data <- readRDS("sankey_data.rds")

list2env(sankey_app_data, envir = environment())

source("sankey_functions.R", local = TRUE)

# ---- Define available input choices ----

year_choices <- sort(
  unique(annual_tier1_long$TUYEAR),
  decreasing = TRUE
)

category_choices <- tier1_labels |>
  arrange(activity_label) |>
  with(setNames(activity, activity_label))

# ---- User interface ----

ui <- page_sidebar(
  title = "American Time Use Explorer",
  fillable = TRUE,

  theme = bs_theme(
    version = 5,
    primary = "#4E79A7"
  ),

  # ---- Sidebar: input widgets ----
  # ---- Sidebar: input widgets ----
  sidebar = sidebar(
    h5("Explore activities"),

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
    ),

    selectInput(
      inputId = "branch",
      label = "Branch focus",
      choices = c("Full hierarchy" = "all"),
      selected = "all"
    ),

    hr(),

    accordion(
      accordion_panel(
        "Display settings",

        sliderInput(
          inputId = "label_threshold",
          label = "Minimum detailed activity share (%)",
          min = 0,
          max = 5,
          value = 1.5,
          step = 0.25
        ),

        helpText(
          "Adjust which detailed activity labels appear.
         All positive-duration activity flows remain visible."
        )
      ),
      open = FALSE
    ),

    hr(),

    h5("About the data"),

    helpText(
      "Weighted estimates from the American Time Use Survey,
     2003–2025, excluding 2020."
    ),

    helpText(
      "Participation represents the estimated percentage of
     people reporting an activity on their diary day."
    ),

    helpText(
      "Conditional duration includes only those who reported
     the selected activity."
    ),

    helpText(
      "Estimates for 2025 reflect interrupted data collection."
    ),

    tags$a(
      "Bureau of Labor Statistics — ATUS",
      href = "https://www.bls.gov/tus/",
      target = "_blank"
    )
  ),

  # ---- Summary value boxes ----

  layout_column_wrap(
    width = "180px",
    fill = FALSE,

    value_box(
      title = "Mean daily duration",
      value = textOutput("mean_duration", inline = TRUE),
      theme = "text-primary"
    ),

    value_box(
      title = "Share of day",
      value = textOutput("day_share", inline = TRUE),
      theme = "text-primary"
    ),

    value_box(
      title = "Participation rate",
      value = textOutput("participation", inline = TRUE),
      theme = "text-primary"
    ),

    value_box(
      title = "Duration among participants",
      value = textOutput("conditional_duration", inline = TRUE),
      theme = "text-primary"
    )
  ),
  # ---- Main panel ----
  card(
    full_screen = TRUE,

    card_header(
      textOutput("selected_title", inline = TRUE)
    ),

    card_body(
      plotlyOutput("sankey", height = "100%")
    ),

    card_footer(
      tags$small(
        "Flow widths represent weighted mean minutes per day.
       Connections indicate activity classification,
       not chronological transitions."
      )
    )
  )
)

# ---- Server ----

server <- function(input, output, session) {
  # ---- Dependent branch selection ----

  available_branches <- reactive({
    tier2_labels |>
      filter(parent_activity == input$category) |>
      arrange(activity_label)
  })

  observeEvent(input$category, {
    branches <- available_branches()

    branch_choices <- c(
      "Full hierarchy" = "all",
      setNames(branches$activity, branches$activity_label)
    )

    updateSelectInput(
      session,
      inputId = "branch",
      choices = branch_choices,
      selected = "all"
    )
  })

  # ---- Reactive hierarchy preparation ----

  selected_data <- reactive({
    req(input$year, input$category, input$branch, input$label_threshold)

    root_activity <- if (input$branch %in% available_branches()$activity) {
      input$branch
    } else {
      input$category
    }

    select_sankey_hierarchy(
      year = as.integer(input$year),
      root_activity = root_activity
    ) |>
      prepare_sankey_data() |>
      style_sankey_data(
        label_share = input$label_threshold / 100
      )
  })
  # ---- Selected activity summary statistics ----

  selected_stats <- reactive({
    root <- selected_data()$root
    root_code <- root$activity

    summary_data <- if (root$tier == "Tier 1") {
      annual_tier1_part_long
    } else {
      annual_tier2_long
    }

    summary_data |>
      filter(
        TUYEAR == as.integer(input$year),
        activity == root_code
      ) |>
      mutate(
        day_share_percent = mean_minutes / 1440 * 100
      )
  })

  # ---- Summary statistic outputs ----

  output$mean_duration <- renderText({
    sprintf("%.1f min", selected_stats()$mean_minutes)
  })

  output$day_share <- renderText({
    sprintf("%.2f%%", selected_stats()$day_share_percent)
  })

  output$participation <- renderText({
    sprintf("%.1f%%", selected_stats()$participation_percent)
  })

  output$conditional_duration <- renderText({
    duration <- selected_stats()$conditional_minutes

    if (is.na(duration)) {
      "N/A"
    } else {
      sprintf("%.1f min", duration)
    }
  })

  output$selected_title <- renderText({
    paste0(
      selected_data()$root$activity_label,
      " (",
      input$year,
      ")"
    )
  })
  # ---- Sankey visualization ----

  output$sankey <- renderPlotly({
    data <- selected_data()

    validate(
      need(
        data$has_flow,
        "No activity duration was recorded for this selection."
      )
    )

    plot_sankey_hierarchy(
      sankey_data = data,
      year = as.integer(input$year),
      height = NULL,
      compact = TRUE
    ) |>
      config(displaylogo = FALSE)
  })
}

shinyApp(ui = ui, server = server)

# nolint end
