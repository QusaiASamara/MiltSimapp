# Tables and charts of the simulation results. `data_frames` is the named list of
# simulated regimens; the values are taken as they come from the simulation.

attainment_data <- function(regimen) {
  regimen[[grep("^AUC_TOEC90_", names(regimen))[1]]]
}

# Overall percentage of individuals within each limit, one row per regimen
attainment_summary <- function(data_frames, mode) {
  
  within_limit <- function(df, count_column) {
    violations <- sum(df[, grep(count_column, names(df))])
    round(100 - violations / sum(df[, grep("^COUNT_BIN", names(df))]) * 100, 2)
  }
  
  rows <- lapply(names(data_frames), function(name) {
    df <- attainment_data(data_frames[[name]])
    
    row <- data.frame(
      regimen = name,
      tec90 = within_limit(df, "^COUNT_LOWER"),
      auc = within_limit(df, "^COUNT_UPPER")
    )
    
    if (mode == "treatment_shortening") {
      # Individuals that reach the EC90 no later than day 9.175
      t_ec90 <- data_frames[[name]]$sumplot$T_EC90
      row$onset <- round(100 - sum(t_ec90 > 9.175) / length(t_ec90) * 100, 2)
    }
    row
  })
  
  do.call(rbind, rows)
}

# Percentage within each limit per weight bin, in long format and in order of
# weight. create_bin() pools the individuals below 6 kg, from 60 to 69 kg (no
# label) and from 70 kg (labelled "> 60"), and its labels do not sort by weight.
attainment_by_weight <- function(data_frames) {
  rows <- lapply(names(data_frames), function(name) {
    df <- as.data.frame(attainment_data(data_frames[[name]]))
    data.frame(
      regimen = name,
      weight = df$BIN,
      weight_group = case_when(
        df$BIN < 6 ~ "<6",
        df$BIN >= 70 ~ "70+",
        df$BIN >= 60 ~ "60-69",
        TRUE ~ as.character(df$BIN)
      ),
      dose = df[[grep("^DOSE_", names(df))[1]]],
      tec90 = df[[grep("^PER_LOWER_", names(df))[1]]],
      auc = df[[grep("^PER_UPPER_", names(df))[1]]]
    ) %>%
      arrange(weight)
  })
  do.call(rbind, rows)
}

plotly_base <- function(p) {
  p %>%
    plotly::layout(
      font = list(family = "system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif",
                  size = 13, color = chart_ink),
      hoverlabel = list(bgcolor = "white", bordercolor = "#b9c4d4",
                        font = list(color = chart_ink)),
      paper_bgcolor = "white", plot_bgcolor = "white"
    ) %>%
    plotly::config(displaylogo = FALSE,
           modeBarButtonsToRemove = c("select2d", "lasso2d", "autoScale2d"))
}

plot_attainment <- function(data_frames) {
  data <- attainment_by_weight(data_frames)
  regimens <- names(data_frames)
  colors <- regimen_colors(regimens)
  lowest <- min(c(data$tec90, data$auc), na.rm = TRUE)
  y_range <- c(max(0, floor(lowest / 10) * 10 - 5), 104)
  
  one_panel <- function(metric, showlegend) {
    p <- plot_ly()
    for (name in regimens) {
      df <- data[data$regimen == name, ]
      p <- add_trace(
        p, x = df$weight, y = df[[metric]], type = "scatter", mode = "lines+markers",
        name = name, legendgroup = name, showlegend = showlegend,
        line = list(color = colors[[name]], width = 2),
        marker = list(color = colors[[name]], size = 7),
        text = paste0("at ", df$weight_group, " kg<br>Dose ", df$dose, " mg"),
        hovertemplate = "%{y:.1f}% %{text}"
      )
    }
    plotly::layout(p,
           xaxis = list(title = "Weight (kg)", gridcolor = chart_grid, zeroline = FALSE),
           yaxis = list(title = "Individuals within target (%)", range = y_range,
                        gridcolor = chart_grid, zeroline = FALSE))
  }
  
  panel_title <- function(text, x) {
    list(text = paste0("<b>", text, "</b>"), x = x, y = 1.0, xref = "paper", yref = "paper",
         xanchor = "left", yanchor = "bottom", showarrow = FALSE, font = list(size = 14))
  }
  
  plotly::subplot(one_panel("tec90", TRUE), one_panel("auc", FALSE),
          shareY = TRUE, titleX = TRUE, margin = 0.025) %>%
    plotly::layout(
      annotations = list(panel_title("T>EC90 above the lower target", 0),
                         panel_title("AUC below the upper target", 0.525)),
      legend = list(orientation = "h", x = 0, y = -0.2),
      margin = list(t = 40)
    ) %>%
    plotly_base()
}

plot_pk_profile <- function(data, treatment_duration, color) {
  fill <- toRGB(color, alpha = 0.2)
  y_max <- max(c(data$p95, 10.6), na.rm = TRUE)
  
  plot_ly(data, x = ~TIME) %>%
    add_ribbons(ymin = ~p5, ymax = ~p95, name = "5th to 95th percentile",
                line = list(color = "transparent"), fillcolor = fill,
                hoverinfo = "skip") %>%
    add_lines(y = ~median, name = "Median", line = list(color = color, width = 2.5),
              customdata = ~paste0(round(p5, 1), " to ", round(p95, 1)),
              hovertemplate = paste0("Day %{x:.1f}<br>Median %{y:.1f} \u00b5g/mL<br>",
                                     "5th to 95th percentile %{customdata}<extra></extra>")) %>%
    plotly::layout(
      xaxis = list(title = "Time (days)", gridcolor = chart_grid, zeroline = FALSE),
      yaxis = list(title = "Plasma concentration (\u00b5g/mL)", gridcolor = chart_grid,
                   zeroline = FALSE, range = c(0, y_max * 1.1)),
      shapes = list(
        list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 10.6, y1 = 10.6,
             line = list(color = chart_ink, width = 1.2, dash = "dash")),
        list(type = "line", yref = "paper", y0 = 0, y1 = 1,
             x0 = treatment_duration, x1 = treatment_duration,
             line = list(color = chart_muted, width = 1.2, dash = "dot"))
      ),
      annotations = list(
        list(text = "EC90 10.6 \u00b5g/mL", xref = "paper", x = 1, y = 10.6, xanchor = "right",
             yanchor = "bottom", showarrow = FALSE),
        list(text = paste0("End of treatment, day ", round(treatment_duration, 1)),
             x = treatment_duration, yref = "paper", y = 1, xanchor = "left",
             yanchor = "top", xshift = 5, showarrow = FALSE)
      ),
      legend = list(orientation = "h", x = 0, y = -0.18)
    ) %>%
    plotly_base()
}

# Relapse hazard ratio by weight, against the range of the reference regimen
plot_hazard <- function(data, ref_data) {
  data <- data %>%
    rename_with(~ "DOSE", .cols = starts_with("DOSE")) %>%
    mutate(Dose = factor(DOSE, levels = sort(unique(DOSE))),
           WEIGHT = factor(BIN, levels = sort(unique(BIN))))
  bounds <- calc_bounds(ref_data, "hazard")
  
  ggplot(data, aes(x = WEIGHT, y = hazard, fill = Dose)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = bounds[1], ymax = bounds[2],
             fill = "#eef1f5") +
    geom_boxplot(colour = chart_ink, linewidth = 0.4, outlier.shape = NA) +
    scale_fill_manual(values = ordered_blues(nlevels(data$Dose)), name = "Dose (mg)") +
    guides(fill = guide_legend(nrow = 1)) +
    labs(x = "Weight (kg)", y = "Relapse hazard ratio") +
    theme_miltsim()
}
