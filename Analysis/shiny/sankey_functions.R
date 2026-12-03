# nolint start: object_usage_linter.
select_sankey_hierarchy <- function(year, root_activity) {
  if (root_activity %in% tier1_labels$activity) {
    selected_tier1 <- annual_tier1_long |>
      filter(
        TUYEAR == year,
        activity == root_activity
      )
    selected_tier2 <- annual_tier2_long |>
      filter(
        TUYEAR == year,
        parent_activity == root_activity
      )
    selected_tier3 <- annual_tier3_long |>
      filter(
        TUYEAR == year,
        tier1_activity == root_activity
      )

    hierarchy <- bind_rows(
      "Tier 1" = selected_tier1,
      "Tier 2" = selected_tier2,
      "Tier 3" = selected_tier3,
      .id = "tier"
    )
  } else if (root_activity %in% tier2_labels$activity) {
    selected_tier2 <- annual_tier2_long |>
      filter(
        TUYEAR == year,
        activity == root_activity
      )
    selected_tier3 <- annual_tier3_long |>
      filter(
        TUYEAR == year,
        parent_activity == root_activity
      )
    hierarchy <- bind_rows(
      "Tier 2" = selected_tier2,
      "Tier 3" = selected_tier3,
      .id = "tier"
    )
  } else {
    stop("Root activity must be a Tier 1 or Tier 2 activity code.")
  }

  hierarchy |>
    select(
      tier,
      activity,
      activity_label,
      parent_activity,
      mean_minutes
    )
}

prepare_sankey_data <- function(hierarchy) {
  if (nrow(hierarchy) == 0) {
    stop("No activity data available for the selected hierarchy.")
  }
  stopifnot(
    !anyNA(hierarchy$activity),
    !anyDuplicated(hierarchy$activity),
    !anyNA(hierarchy$activity_label),
    all(is.finite(hierarchy$mean_minutes)),
    all(hierarchy$mean_minutes >= 0)
  )

  # Identify the root based on the selected hierarchy
  root <- hierarchy |>
    filter(!parent_activity %in% hierarchy$activity)
  stopifnot(nrow(root) == 1)

  # Construct nodes
  nodes <- hierarchy |>
    select(tier, activity, activity_label, mean_minutes) |>
    mutate(node_id = row_number() - 1)

  # Construct links only between included activities
  links <- hierarchy |>
    filter(parent_activity %in% hierarchy$activity) |>
    transmute(
      source_activity = parent_activity,
      target_activity = activity,
      value = mean_minutes,
      source = match(source_activity, nodes$activity) - 1,
      target = match(target_activity, nodes$activity) - 1
    )
  # Validate conservation of weighted activity durations
  flow_check <- nodes |>
    left_join(
      links |>
        group_by(source) |>
        summarise(outgoing = sum(value), .groups = "drop"),
      by = c("node_id" = "source")
    ) |>
    left_join(
      links |>
        group_by(target) |>
        summarise(incoming = sum(value), .groups = "drop"),
      by = c("node_id" = "target")
    ) |>
    mutate(
      across(c(incoming, outgoing), ~ coalesce(.x, 0)),
      is_root = activity == root$activity,
      is_leaf = !node_id %in% links$source
    )

  stopifnot(
    !anyNA(links$source),
    !anyNA(links$target),
    nrow(links) == nrow(nodes) - 1,
    all(
      abs(
        flow_check$incoming -
          if_else(flow_check$is_root, 0, flow_check$mean_minutes)
      ) <
        1e-8
    ),
    all(
      abs(
        flow_check$outgoing -
          if_else(flow_check$is_leaf, 0, flow_check$mean_minutes)
      ) <
        1e-8
    )
  )

  list(
    nodes = nodes,
    links = links,
    root = root,
    flow_check = flow_check,
    has_flow = root$mean_minutes > 0
  )
}

style_sankey_data <- function(
  sankey_data,
  label_share = 0.015,
  label_width = 25
) {
  # Calculate adaptive label threshold
  label_threshold <- sankey_data$root$mean_minutes * label_share

  # Assign node colors and display labels
  sankey_data$nodes <- sankey_data$nodes |>
    mutate(
      color = if_else(
        tier == "Tier 1",
        unname(tier1_colors[activity_label]),
        unname(tier2_colors[substr(activity, 1, 9)])
      ),
      display_label = if_else(
        tier != "Tier 3" |
          (mean_minutes >= label_threshold & mean_minutes > 0),
        str_wrap(activity_label, width = label_width),
        ""
      ),
      display_label = str_replace_all(display_label, "\n", "<br>")
    )

  stopifnot(!anyNA(sankey_data$nodes$color))

  # Assign link colors based on target nodes
  link_rgb <- grDevices::col2rgb(
    sankey_data$nodes$color[sankey_data$links$target + 1]
  )

  sankey_data$links <- sankey_data$links |>
    mutate(
      color = sprintf(
        "rgba(%d,%d,%d,0.35)",
        link_rgb[1, ],
        link_rgb[2, ],
        link_rgb[3, ]
      )
    )

  sankey_data
}

plot_sankey_hierarchy <- function(
  sankey_data,
  year,
  height = 1200,
  compact = FALSE
) {
  if (!sankey_data$has_flow) {
    stop("The selected activity has no recorded duration.")
  }

  nodes <- sankey_data$nodes
  links <- sankey_data$links
  root_label <- sankey_data$root$activity_label

  # Determine the most crowded activity tier
  max_tier_nodes <- nodes |>
    filter(mean_minutes > 0) |>
    count(tier) |>
    pull(n) |>
    max()

  # Adapt spacing to hierarchy complexity
  node_pad <- max(2, min(16, floor(160 / max_tier_nodes)))

  # Adapted from cell 106:
  plot_ly(
    type = "sankey",
    orientation = "h",
    arrangement = "snap",
    height = height,
    valueformat = ".2f",
    valuesuffix = " min/day",

    node = list(
      label = nodes$display_label,
      # So can still reference activity label in hover even when not displayed:
      customdata = nodes$activity_label,
      color = nodes$color,
      pad = node_pad, # Vertical spacing between nodes
      thickness = if (compact) 22 else 35, # Horizontal thickness of nodes
      line = list(
        color = "rgba(0,0,0,0.25)",
        width = 0.5
      ),
      hovertemplate = paste0(
        "<b>%{customdata}</b>",
        "<br>Weighted mean: %{value:.2f} min/day",
        "<extra></extra>"
      )
    ),

    link = list(
      source = links$source,
      target = links$target,
      value = links$value,
      color = links$color,
      hovertemplate = paste0(
        "%{source.customdata}",
        "<br>➡",
        "<br>%{target.customdata}",
        "<br>Weighted mean: %{value:.2f} min/day",
        "<extra></extra>"
      )
    )
  ) |>
    layout(
      title = if (!compact) {
        list(
          text = paste0(
            "Hierarchical Time Allocation: ",
            root_label,
            " (",
            year,
            ")"
          ),
          x = 0.5
        )
      } else {
        NULL
      },

      font = list(
        size = if (compact && max_tier_nodes > 35) 10 else 11
      ),

      margin = if (compact) {
        list(t = 15, b = 15, l = 30, r = 30)
      } else {
        list(t = 100, b = 50, l = 30, r = 30)
      }
    )
}

# nolint end
