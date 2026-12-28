# Charts of the virtual population. `data` holds one row per individual and
# measurement (GENDER, METRIC, VAL, AGE).
label_sex <- function(data) {
  mutate(data, Sex = if_else(GENDER == "Boys", "Male", "Female"),
         Sex = factor(Sex, levels = c("Male", "Female")))
}

plot_covariate_distribution <- function(data) {
  ggplot(label_sex(data), aes(x = VAL, fill = Sex, colour = Sex)) +
    geom_density(alpha = 0.18, linewidth = 0.9) +
    facet_wrap(~METRIC, scales = "free", nrow = 1) +
    scale_fill_manual(values = sex_colors, name = NULL) +
    scale_colour_manual(values = sex_colors, name = NULL) +
    labs(x = NULL, y = "Density") +
    theme_miltsim()
}

plot_growth <- function(data) {
  ggplot(label_sex(data), aes(x = AGE, y = VAL, colour = Sex)) +
    geom_point(alpha = 0.12, size = 1.4) +
    geom_smooth(aes(fill = Sex), method = "gam", formula = y ~ s(x, bs = "cs"),
                se = TRUE, level = 0.95, alpha = 0.2, linewidth = 1) +
    facet_wrap(~METRIC, scales = "free", nrow = 1) +
    scale_fill_manual(values = sex_colors, name = NULL) +
    scale_colour_manual(values = sex_colors, name = NULL) +
    labs(x = "Age (years)", y = NULL) +
    theme_miltsim()
}
