# nolint start: object_usage_linter.
# function originally in analysis_atus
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

# nolint end
