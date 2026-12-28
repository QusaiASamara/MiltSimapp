# Files offered for download on the Results page. Everything is taken from the
# last run: `info` is results_info() and `data_frames` the simulated regimens.

export_files <- c(
  "target_attainment" = "Target attainment, overall",
  "target_attainment_by_weight" = "Target attainment by weight",
  "pk_statistics" = "PK statistics",
  "doses_by_weight_band" = "Doses by weight band",
  "individual_exposure" = "Exposure per individual",
  "concentration_profiles" = "Concentrations over time",
  "population" = "Virtual population"
)

# IDs of customised weight bands continue after the population for every further
# candidate dose. This gives back the ID of the individual in the population.
population_id <- function(id, candidate, info) {
  highest_id <- max(info$population$ID[info$population$WT < info$max_weight])
  id - (candidate - 1) * highest_id
}

is_customised <- function(regimen) !is.null(regimen$custom_doses)

sex_label <- function(sex) ifelse(sex == 0, "Male", "Female")

export_target_attainment <- function(data_frames, info) {
  summary <- attainment_summary(data_frames, info$mode)
  out <- data.frame(
    regimen = summary$regimen,
    reference = seq_len(nrow(summary)) == 1,
    strategy = vapply(summary$regimen, function(name) {
      strategy_labels[[info$regimens[[name]]$strategy]]
    }, character(1)),
    t_above_ec90_target_days = info$tec90_limit,
    t_above_ec90_within_target_pct = summary$tec90,
    auc_target_mg_day_L = info$auc_limit,
    auc_within_target_pct = summary$auc
  )
  if (!is.null(summary$onset)) out$ec90_reached_by_day_9.175_pct <- summary$onset
  out
}

export_target_attainment_by_weight <- function(data_frames, info) {
  data <- attainment_by_weight(data_frames)
  data.frame(
    regimen = data$regimen,
    weight_kg = data$weight_group,
    dose_mg = data$dose,
    t_above_ec90_within_target_pct = data$tec90,
    auc_within_target_pct = data$auc
  )
}

export_pk_statistics <- function(data_frames, info) {
  # "median (low - high)" as three numbers
  split_value <- function(value) {
    numbers <- str_match(value, "^(\\S+) \\((\\S+) - (\\S+)\\)$")[, 2:4, drop = FALSE]
    matrix(suppressWarnings(as.numeric(numbers)), ncol = 3)
  }
  
  rows <- lapply(names(data_frames), function(name) {
    regimen <- data_frames[[name]]
    wide <- pk_summary(regimen$pk_model_output, regimen$treatment_duration, "perc_95")
    iqr <- pk_summary(regimen$pk_model_output, regimen$treatment_duration, "IQR")
    
    do.call(rbind, lapply(2:ncol(wide), function(column) {
      percentiles <- split_value(wide[[column]])
      quartiles <- split_value(iqr[[column]])
      data.frame(
        regimen = name,
        parameter = wide[[1]],
        group = sub(" \\(.*", "", names(wide)[column]),
        n = as.numeric(str_extract(names(wide)[column], "\\d+")),
        median = percentiles[, 1],
        p5 = percentiles[, 2],
        p25 = quartiles[, 2],
        p75 = quartiles[, 3],
        p95 = percentiles[, 3]
      )
    }))
  })
  do.call(rbind, rows)
}

export_doses_by_weight_band <- function(data_frames, info) {
  rows <- lapply(names(data_frames), function(name) {
    doses <- data_frames[[name]]$DOSE_summary
    if (is.null(doses)) return(NULL)
    doses <- as.data.frame(doses)
    data.frame(regimen = name, weight_band = as.character(doses[[1]]), dose_mg = doses[[2]])
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) {
    rows <- data.frame(regimen = character(), weight_band = character(), dose_mg = numeric())
  }
  rows
}

export_individual_exposure <- function(data_frames, info) {
  rows <- lapply(names(data_frames), function(name) {
    data <- as.data.frame(data_frames[[name]]$sumplot)
    optional <- function(column, scale = 1) {
      if (column %in% names(data)) data[[column]] / scale else NA_real_
    }
    
    out <- data.frame(
      regimen = name,
      id = data$ID,
      age_years = data$AGE,
      sex = sex_label(data$SEX),
      weight_kg = data$WT,
      height_cm = data$HT,
      ffm_kg = data$FFM,
      candidate_dose = NA,
      selected_dose = NA,
      dose_mg = data$AMT,
      auc_eot_mg_day_L = data$AUC,
      t_above_ec90_days = data$TEC90,
      time_to_ec90_days = optional("T_EC90"),
      cmax_mg_L = optional("Cmax"),
      tmax_days = optional("Tmax", 24),
      relapse_hazard_ratio = optional("hazard"),
      auc_within_target = data$AUC <= info$auc_limit,
      t_above_ec90_within_target = data$TEC90 >= info$tec90_limit
    )
    
    if (is_customised(info$regimens[[name]])) {
      # The dose that the target attainment uses, per weight
      selected <- as.data.frame(attainment_data(data_frames[[name]]))
      chosen <- selected$FLAG_Allometric_WB_custom[match(data$BINNED_WT, selected$BINNED_WT)]
      out$id <- population_id(data$ID, data$FLAG, info)
      out$candidate_dose <- data$FLAG
      out$selected_dose <- data$FLAG == chosen
    }
    out
  })
  do.call(rbind, rows)
}

export_concentration_profiles <- function(data_frames, info) {
  rows <- lapply(names(data_frames), function(name) {
    data <- as.data.frame(data_frames[[name]]$pk_model_output)
    # Leave out the dose records, which repeat an observation time
    if ("a.u.g" %in% names(data)) data <- data[data$a.u.g == 1, ]
    customised <- is_customised(info$regimens[[name]])
    
    data.frame(
      regimen = name,
      id = if (customised) population_id(data$ID, data$FLAG, info) else data$ID,
      candidate_dose = if (customised) data$FLAG else NA,
      time_days = data$TIME / 24,
      concentration_mg_L = data$CONC_CENT
    )
  })
  data.table::rbindlist(rows)
}

export_population <- function(data_frames, info) {
  population <- as.data.frame(info$population)
  data.frame(
    id = population$ID,
    age_years = population$AGE,
    sex = sex_label(population$SEX),
    weight_kg = population$WT,
    height_cm = population$HT,
    ffm_kg = population$FFM,
    simulated = floor(population$WT) < info$max_weight
  )
}

write_export <- function(name, data_frames, info, file) {
  data <- get(paste0("export_", name), mode = "function")(data_frames, info)
  data.table::fwrite(data, file, na = "")
}

# Settings of the run and a description of every file
export_readme <- function(info, skipped = character()) {
  settings <- info$settings
  regimen_lines <- vapply(seq_along(info$regimens), function(i) {
    regimen <- info$regimens[[i]]
    loading <- regimen$loading_dose
    paste0(
      "- ", regimen$name, if (i == 1) " (reference)", ": ",
      strategy_labels[[regimen$strategy]], ", ",
      if (!is.null(loading)) {
        paste0("loading ", describe_schedule(loading$frequency, loading$interval), ", then ")
      },
      describe_schedule(regimen$maintenance_dose$frequency, regimen$maintenance_dose$interval),
      if (isTRUE(regimen$include_adherence)) paste0(". ", describe_adherence(regimen))
    )
  }, character(1))
  on_off <- function(x) if (isTRUE(x)) "on" else "off"
  
  c(
    "MiltSim results",
    paste("Simulated:", format(info$time, "%Y-%m-%d %H:%M")),
    "",
    "SETTINGS",
    paste("Population:", settings$population),
    settings$population_limits,
    paste("Individuals simulated:", info$n, "below", info$max_weight, "kg"),
    paste("Model:", settings$model),
    if (!is.null(settings$iiv)) {
      paste0("Variability: IIV ", on_off(settings$iiv), ", RUV ", on_off(settings$ruv))
    },
    paste("Simulated until day", settings$end, "in steps of", settings$delta, "hours"),
    paste("Analysis type:", mode_labels[[info$mode]]),
    paste0("Upper target: AUC until end of treatment ", info$auc_limit, " mg*day/L"),
    paste0("Lower target: time above EC90 (10.6 mg/L) ", info$tec90_limit, " days"),
    paste("Targets:", if (info$custom_limit) "include custom limits" else "from FFM dosing on the reference schedule"),
    "",
    "REGIMENS",
    regimen_lines,
    "",
    "FILES",
    "target_attainment.csv: share of individuals within each target, per regimen.",
    "target_attainment_by_weight.csv: the same per weight in kg. Individuals below 6 kg, from 60 to 69 kg and from 70 kg are pooled.",
    "pk_statistics.csv: median and percentiles of the exposure parameters. Children are under 12 years, adults 12 years and older.",
    "doses_by_weight_band.csv: dose per weight band, for regimens based on weight bands. For a flexible schedule this is the highest daily dose.",
    "individual_exposure.csv: exposure of every simulated individual, one row per regimen.",
    "concentration_profiles.csv: simulated concentration at every time step.",
    "population.csv: the virtual population. simulated is FALSE for individuals above the weight limit.",
    "",
    "NOTES",
    "The id column links the individuals in all files.",
    "Customised weight bands test several candidate doses in every individual. candidate_dose is the number of the candidate, and selected_dose is TRUE for the dose that the target attainment uses. pk_statistics.csv combines all candidate doses.",
    if (length(skipped) > 0) paste("Not available for this run:", paste0(skipped, ".csv", collapse = ", "))
  )
}

# All files in one ZIP. `progress` is called with the name of each file.
write_export_zip <- function(data_frames, info, file, progress = function(label) NULL) {
  folder <- tempfile("miltsim_export_")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  
  skipped <- character()
  for (name in names(export_files)) {
    progress(export_files[[name]])
    path <- file.path(folder, paste0(name, ".csv"))
    tryCatch(
      write_export(name, data_frames, info, path),
      error = function(e) {
        message("Export of ", name, " failed: ", conditionMessage(e))
        skipped <<- c(skipped, name)
        unlink(path)
      }
    )
  }
  writeLines(enc2utf8(export_readme(info, skipped)), file.path(folder, "README.txt"), useBytes = TRUE)
  zip::zip(file, files = list.files(folder), root = folder)
}
