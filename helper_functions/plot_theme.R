# Colours and theme shared by every chart

chart_ink <- "#26324a"
chart_muted <- "#5b6880"
chart_grid <- "#e7eaef"

# Fixed order: a regimen keeps its colour in every chart and table
regimen_palette <- c("#257de0", "#f47230", "#00b894", "#f2a600",
                     "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")

regimen_colors <- function(regimens) {
  colors <- if (length(regimens) <= length(regimen_palette)) {
    regimen_palette[seq_along(regimens)]
  } else {
    c(regimen_palette, rep(chart_muted, length(regimens) - length(regimen_palette)))
  }
  setNames(colors, regimens)
}

sex_colors <- c("Male" = "#257de0", "Female" = "#f47230")

# Light to dark blue for ordered groups such as weight bands or doses
ordered_blues <- function(n) {
  if (n == 1) return("#6aabf1")
  colorRampPalette(c("#cce3fd", "#6aabf1", "#1757ac"))(n)
}

theme_miltsim <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(colour = chart_ink),
      axis.text = element_text(colour = chart_muted),
      axis.title = element_text(colour = chart_muted, size = rel(0.92)),
      axis.line.x = element_line(colour = "#b9c4d4"),
      panel.grid.major = element_line(colour = chart_grid, linewidth = 0.4),
      panel.grid.minor = element_blank(),
      panel.spacing = unit(1.5, "lines"),
      strip.text = element_text(colour = chart_ink, face = "bold", hjust = 0, size = rel(0.95)),
      plot.title = element_text(face = "bold", size = rel(1.05)),
      plot.subtitle = element_text(colour = chart_muted),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(size = rel(0.9)),
      legend.text = element_text(margin = margin(l = 5, r = 12)),
      plot.margin = margin(6, 10, 6, 6)
    )
}
