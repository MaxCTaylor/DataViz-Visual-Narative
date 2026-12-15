# nolint start: object_usage_linter.
# Shared Visualization Theming

# Static Graphic Resolution
options(repr.plot.res = 240)

# Brand Colors
atus_colors <- c(
  ocean = "#1D373A",
  amber = "#E27B0C",
  violet = "#48439B",
  teal = "#3E938B",
  paper = "#FAFAF8",
  charcoal = "#253438",
  muted = "#59636C",
  grid = "#DCE1E0"
)

# Analytical Palettes
# https://nschiett.github.io/fishualize/
#(I saw something about fisualize on Instagram and liked it)

age_palette <- setNames(
  fishualize::fish(
    n = 7,
    option = "Bodianus_rufus",
    begin = 0.25 # Avoid bright yellow
  ),
  c("15-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+")
)

# Signed historical change
lampris <- fishualize::fish(
  n = 5,
  option = "Lampris_guttatus"
)

change_palette <- c(
  negative = lampris[5],
  neutral = atus_colors[["paper"]],
  positive = lampris[1]
)

# Participation and conditional duration
antennarius <- fishualize::fish(
  n = 5,
  option = "Antennarius_commerson"
)

decomposition_palette <- setNames(
  antennarius[c(1, 4)],
  c("Participation", "Conditional duration")
)

# Employment comparisons
employment_palette <- c(
  "Overall population" = "#64748B",
  "Employed: Weekday" = atus_colors[["teal"]],
  "Employed: Weekend" = atus_colors[["violet"]]
)

year_palette <- fishualize::fish(
  n = 5,
  option = "Acanthurus_olivaceus"
)

# Sex comparison
sex_palette <- c(
  "Male" = atus_colors[["teal"]],
  "Female" = atus_colors[["violet"]]
)

# Education attainment
education_palette <- fishualize::fish(
  n = 5,
  option = "Callanthias_australis"
)

education_lightness <- grDevices::convertColor(
  t(col2rgb(education_palette)) / 255,
  from = "sRGB",
  to = "Lab"
)[, 1]

education_palette <- setNames(
  education_palette[
    order(education_lightness, decreasing = TRUE)
  ],
  c(
    "Less than high school",
    "High school",
    "Some college/associate",
    "Bachelor's",
    "Graduate degree"
  )
)

# Sequential Plotly color scales: create a gradient for each activity color
sequential_colorscale <- function(color, n = 7) {
  colors <- grDevices::colorRampPalette(
    c(atus_colors[["paper"]], color)
  )(n)
  base::Map(
    function(position, color) {
      list(position, color)
    },
    seq(0, 1, length.out = n),
    colors
  )
}

# From ChatGPT, col2RGB converts hex to RGB,
# convertColor() converts RGB to CIELAB,
# which first dimension = perceptual lightness
lightness <- grDevices::convertColor(
  t(col2rgb(year_palette)) / 255,
  from = "sRGB",
  to = "Lab"
)[, 1]

year_palette <- year_palette[
  order(lightness, decreasing = TRUE)
]

# Shared ggplot Theme
theme_atus <- function(
  base_size = 12,
  base_family = "sans",
  grid = "both"
) {
  grid <- match.arg(
    grid,
    c("both", "x", "y", "none")
  )

  theme_minimal(
    base_size = base_size,
    base_family = base_family
  ) +
    theme(
      text = element_text(
        color = atus_colors["charcoal"]
      ),

      # Titles and captions
      plot.title = element_text(
        color = atus_colors["ocean"],
        face = "bold",
        size = rel(1.4),
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        color = atus_colors["muted"],
        size = rel(1),
        margin = margin(b = 12)
      ),
      plot.caption = element_text(
        color = atus_colors["muted"],
        size = rel(0.85),
        hjust = 0,
        margin = margin(t = 10)
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",

      # Axes
      axis.title = element_text(
        face = "bold",
        size = rel(0.95)
      ),
      axis.text = element_text(
        color = atus_colors["charcoal"],
        size = rel(0.9)
      ),

      # Gridlines
      panel.grid.minor = element_blank(),
      panel.grid.major.x = if (grid %in% c("both", "x")) {
        element_line(
          color = atus_colors["grid"],
          linewidth = 0.35
        )
      } else {
        element_blank()
      },
      panel.grid.major.y = if (grid %in% c("both", "y")) {
        element_line(
          color = atus_colors["grid"],
          linewidth = 0.35
        )
      } else {
        element_blank()
      },

      # Legends
      legend.title = element_text(face = "bold"),
      legend.text = element_text(size = rel(0.9)),

      # Facets
      strip.text = element_text(
        face = "bold",
        color = atus_colors["ocean"]
      ),

      # Backgrounds and spacing
      plot.background = element_rect(
        fill = atus_colors["paper"],
        color = NA
      ),
      panel.background = element_rect(
        fill = atus_colors["paper"],
        color = NA
      ),
      legend.background = element_blank(),
      legend.key = element_blank(),
      plot.margin = margin(12, 16, 12, 12)
    )
}

# Shared Plotly Theme
style_plotly <- function(p, base_size = 13) {
  p |>
    plotly::layout(
      font = list(
        family = "Arial, sans-serif",
        size = base_size,
        color = atus_colors[["charcoal"]]
      ),
      paper_bgcolor = atus_colors[["paper"]],
      plot_bgcolor = atus_colors[["paper"]],
      title = list(
        font = list(
          size = base_size * 1.4,
          color = atus_colors[["ocean"]]
        )
      ),
      autosize = TRUE
    ) |>
    plotly::config(
      displaylogo = FALSE,
      responsive = TRUE
    )
}

# Adaptive text color based on WCAG relative luminance (ChatGPT advized)
contrast_text_color <- function(colors) {
  rgb <- t(col2rgb(colors)) / 255

  rgb_linear <- ifelse(
    rgb <= 0.04045,
    rgb / 12.92,
    ((rgb + 0.055) / 1.055)^2.4
  )
  luminance <- rgb_linear %*% c(0.2126, 0.7152, 0.0722)

  ifelse(luminance > 0.179, "black", "white")
}

# nolint end
