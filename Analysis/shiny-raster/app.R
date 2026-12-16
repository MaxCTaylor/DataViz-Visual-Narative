# nolint start: object_usage_linter.
library(shiny)
library(bslib)
library(tidyverse)

data <- readRDS("raster_data.rds")

list2env(data, envir = environment())

ui <- page_sidebar(
  title = "A Day in American Life",
  theme = bs_theme(version = 5, primary = "#4E79A7"),

  sidebar = sidebar(
    selectInput(
      "year",
      "Year",
      choices = sort(unique(respondents$TUYEAR)),
      selected = 2025
    ),

    sliderInput(
      "n",
      "Number of diaries",
      min = 25,
      max = 250,
      value = 100,
      step = 25
    ),

    selectInput(
      "day",
      "Day type",
      choices = c("All", "Weekday", "Weekend")
    ),

    selectInput(
      "employment",
      "Employment status",
      choices = c(
        "All",
        "Employed",
        "Unemployed",
        "Not in labor force"
      )
    ),

    selectInput(
      "sort",
      "Sort by time spent in...",
      choices = c("Random", names(tier1_colors))
    ),

    actionButton("resample", "Resample diaries"),

    hr(),

    helpText(
      "Each row represents one respondent's 24-hour diary,
      beginning at 4 AM. Colors indicate primary activities."
    ),

    helpText(
      "Diaries are sampled without survey weighting."
    )
  ),

  card(
    full_screen = TRUE,
    card_header("Daily activity patterns"),
    plotOutput("raster", height = "600px"),
    card_footer("Source: BLS American Time Use Survey")
  )
)

server <- function(input, output, session) {
  filtered_respondents <- reactive({
    df <- respondents |>
      filter(TUYEAR == as.integer(input$year))

    if (input$day != "All") {
      df <- df |> filter(day_type == input$day)
    }

    if (input$employment != "All") {
      df <- df |> filter(employment == input$employment)
    }

    df
  })

  sampled_ids <- reactive({
    input$resample

    df <- filtered_respondents()

    df |>
      slice_sample(n = min(input$n, nrow(df))) |>
      pull(TUCASEID)
  })
  selected_episodes <- reactive({
    ids <- sampled_ids()

    df <- episodes |>
      filter(TUCASEID %in% ids)

    if (input$sort != "Random") {
      ids <- df |>
        group_by(TUCASEID) |>
        summarise(
          duration = sum((end - start)[activity_label == input$sort]),
          .groups = "drop"
        ) |>
        arrange(desc(duration)) |>
        pull(TUCASEID)
    }

    df |> mutate(row = match(TUCASEID, ids))
  })

  output$raster <- renderPlot({
    df <- selected_episodes()

    validate(
      need(nrow(df) > 0, "No diaries match these filters.")
    )

    ggplot(
      df,
      aes(
        xmin = start,
        xmax = end,
        ymin = row - 0.5,
        ymax = row + 0.5,
        fill = activity_label
      )
    ) +
      geom_rect() +
      scale_fill_manual(values = tier1_colors) +
      scale_x_continuous(
        breaks = seq(0, 1440, 240),
        labels = c("4 AM", "8 AM", "Noon", "4 PM", "8 PM", "Midnight", "4 AM"),
        expand = c(0, 0)
      ) +
      scale_y_reverse(expand = c(0, 0)) +
      labs(
        title = paste(n_distinct(df$TUCASEID), "diaries from", input$year),
        x = "Time of day",
        y = "Individual diaries",
        fill = "Activity"
      ) +
      theme_minimal() +
      theme(
        panel.grid = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "bottom",
        legend.text = element_text(size = 9)
      ) +
      guides(fill = guide_legend(ncol = 3))
  })
}

shinyApp(ui = ui, server = server)

# nolint end
