# Exposure of the selected regimen by weight, one panel per metric. The grey area
# is the range of the reference regimen (Tukey whiskers) and the dashed line is
# the target. `limits` holds one target per metric.
target_attainment_sumplots <- function(ref_data, binned_df, limits,
                                       metrics = c("AUC", "TEC90")) {
  
  metric_titles <- c(AUC = "AUC until end of treatment",
                     TEC90 = "Time above EC90",
                     T_EC90 = "Time to reach EC90")
  metric_units <- c(AUC = "mg\u00b7day/L", TEC90 = "days", T_EC90 = "days")
  
  data <- as.data.frame(binned_df)
  data$WT_BAND <- data[[grep("^WT_BAND", names(data), value = TRUE)[1]]]
  data$WT_BAND <- gsub("\\b0(\\d)", "\\1", data$WT_BAND)   # "06 to 09 kg" as "6 to 9 kg"
  data$WEIGHT <- factor(data$BIN, levels = sort(unique(data$BIN)))
  
  # Order the bands by weight rather than alphabetically
  band_order <- tapply(data$BIN, data$WT_BAND, min)
  data$WT_BAND <- factor(data$WT_BAND, levels = names(sort(band_order)))
  counts <- distinct(data, WEIGHT, COUNT_BIN_bin)
  
  create_main_plot <- function(metric) {
    bounds <- calc_bounds(ref_data, metric)
    values <- data[[metric]]
    pct_in_bounds <- 100 * sum(values >= bounds[1] & values <= bounds[2], na.rm = TRUE) /
      sum(!is.na(values))
    y_range <- range(values, na.rm = TRUE)
    
    ggplot(data, aes(x = WEIGHT, y = .data[[metric]], fill = WT_BAND)) +
      annotate("rect", xmin = -Inf, xmax = Inf, ymin = bounds[1], ymax = bounds[2],
               fill = "#eef1f5") +
      geom_boxplot(colour = chart_ink, linewidth = 0.4, outlier.shape = NA) +
      geom_hline(yintercept = limits[[metric]], linetype = "dashed",
                 colour = "#c2410c", linewidth = 0.8) +
      geom_text(data = counts, inherit.aes = FALSE,
                aes(x = WEIGHT, y = y_range[2] + diff(y_range) * 0.12, label = COUNT_BIN_bin),
                size = 3.3, colour = chart_muted) +
      scale_fill_manual(values = ordered_blues(nlevels(data$WT_BAND)), name = "Weight band") +
      guides(fill = guide_legend(nrow = 1)) +
      labs(
        x = "Weight (kg)",
        y = metric_units[[metric]],
        title = metric_titles[[metric]],
        subtitle = sprintf("%.1f%% of individuals within the reference range", pct_in_bounds)
      ) +
      theme_miltsim() +
      theme(legend.position = if (metric == metrics[1]) "top" else "none")
  }
  
  plot_grid(plotlist = lapply(metrics, create_main_plot), ncol = 1, align = "v",
            rel_heights = c(1.15, rep(1, length(metrics) - 1)))
}
