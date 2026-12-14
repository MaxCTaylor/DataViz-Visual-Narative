# nolint start: object_usage_linter.

# Summary function originally in analysis_atus, expanded for analysis_demographics as well
summarise_annual_activities <- function(
  data,
  activity_columns,
  group_variables = character()
) {
  results <- data |>
    group_by(TUYEAR, across(all_of(group_variables))) |>
    summarise(
      n_respondents = n(),
      total_weight = sum(TUFNWGTP),
      across(
        all_of(activity_columns),
        list(
          mean_minutes = ~ weighted.mean(.x, TUFNWGTP),
          participation_rate = ~ weighted.mean(.x > 0, TUFNWGTP),
          conditional_minutes = ~ if (any(.x > 0)) {
            weighted.mean(.x[.x > 0], TUFNWGTP[.x > 0])
          } else {
            NA_real_
          },
          n_participants = ~ sum(.x > 0)
        ),
        .names = "{.col}__{.fn}"
      ),
      .groups = "drop"
    ) |>
    pivot_longer(
      cols = -all_of(c(
        "TUYEAR",
        group_variables,
        "n_respondents",
        "total_weight"
      )),
      names_to = c("activity", ".value"),
      names_sep = "__"
    ) |>
    mutate(
      mean_hours = mean_minutes / 60,
      participation_percent = participation_rate * 100,
      conditional_hours = conditional_minutes / 60,
      period = if_else(
        TUYEAR < 2020,
        "Pre-2020",
        "Post-2020"
      )
    )
  if (length(group_variables) == 0) {
    results <- results |>
      select(-n_respondents, -total_weight)
  }

  results
}

# Activity Aggregation adapted from analysis_atus
aggregate_activity_tier <- function(data, activity_groups) {
  result <- data |>
    select(
      # Using Analysis\Data\Raw\atuscpscodebk0325.pdf,
      # Analysis\Data\Raw\atusintcodebk0325.pdf,
      # Analysis\Data\Raw\atusintcodebk0325.interview.pdf
      TUCASEID, # Respondent ID
      TUYEAR, # Year
      TUFNWGTP, # ATUS Final Weight
      TEAGE, # Age
      TESEX, # Sex
      PEEDUCA, # Highest Education
      TELFS, # Labor Force Status
      TESCHENR, # School Enrolment
      TUDIARYDAY # Day of the week, 1 = sunday
    )

  for (code in names(activity_groups)) {
    column_name <- paste0("code_", code)
    result[[column_name]] <- rowSums(
      data |>
        select(all_of(activity_groups[[code]]))
    )
  }

  result
}

# Historical Changes, adapted from analysis_detailed + demographics

calculate_endpoint_changes <- function(
  data,
  id_columns = c(
    "activity",
    "activity_label",
    "parent_activity",
    "parent_label",
    "classification_notes"
  ),
  metrics = c("mean_minutes", "n_participants"),
  start_year = 2003,
  end_year = 2025
) {
  results <- data |>
    filter(TUYEAR %in% c(start_year, end_year)) |>
    select(all_of(c(id_columns, "TUYEAR", metrics))) |>
    pivot_wider(
      names_from = TUYEAR,
      values_from = all_of(metrics),
      names_glue = "{.value}_{TUYEAR}"
    ) |>
    mutate(
      absolute_change = .data[[paste0("mean_minutes_", end_year)]] -
        .data[[paste0("mean_minutes_", start_year)]],
      change_magnitude = abs(absolute_change)
    )

  if ("participation_percent" %in% metrics) {
    results <- results |>
      mutate(
        participation_change = .data[[paste0(
          "participation_percent_",
          end_year
        )]] -
          .data[[paste0("participation_percent_", start_year)]]
      )
  }

  if ("conditional_minutes" %in% metrics) {
    results <- results |>
      mutate(
        conditional_change = .data[[paste0("conditional_minutes_", end_year)]] -
          .data[[paste0("conditional_minutes_", start_year)]]
      )
  }

  results |>
    arrange(desc(change_magnitude))
}

# nolint end
