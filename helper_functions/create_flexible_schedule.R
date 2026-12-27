# Simulate a user-defined schedule: one dose per treatment day per weight band.
#
# custom_schedule is what collect_flexible_schedule() returns in the regimen
# module: $days, $bands (label/lower/upper) and $doses, a days x bands matrix of
# daily doses in mg. Subjects whose weight falls outside every band are dropped.
create_flexible_schedule <- function(data, model, custom_schedule, weight, seed,
                                     TSWITCH_val, upper, lower, end, delta, mode,
                                     adherence = FALSE, dose_strength = NA) {
  
  if (is.null(custom_schedule) || is.null(custom_schedule$doses)) {
    stop("No flexible schedule found. Please define the schedule in the regimen.")
  }
  
  bands <- custom_schedule$bands
  doses <- custom_schedule$doses
  treatment_duration <- custom_schedule$days
  
  # One row per subject and treatment day, with the dose for that day and band
  schedule <- do.call(rbind, lapply(seq_len(nrow(bands)), function(i) {
    data.frame(
      BAND = bands$label[i],
      BAND_MIN = bands$lower[i],
      BAND_MAX = bands$upper[i],
      DAY = seq_len(treatment_duration),
      DOSE = as.numeric(doses[, i])
    )
  }))
  
  Flex_data <- data %>%
    mutate(BIN = floor(WT),
           FLOORED_WT = floor(WT)) %>%
    filter(BIN < weight) %>%
    # Assign each subject to the band that contains its weight
    mutate(BAND = bands$label[findInterval_bands(WT, bands)]) %>%
    filter(!is.na(BAND)) %>%
    left_join(schedule, by = "BAND", relationship = "many-to-many") %>%
    mutate(
      TIME = (DAY - 1) * 24,
      EVID = 1,
      CMT = 1,
      II = 0,
      ADDL = 0,
      AMT = DOSE,
      PILLS = adherence_pills(AMT, adherence, dose_strength),
      ADH = adherence_probability(PILLS, adherence)
    ) %>%
    dplyr::select(ID, TIME, EVID, CMT, II, ADDL, AMT, PILLS, ADH,
                  AGE, SEX, HT, WT, FFM) %>%
    arrange(ID, TIME)
  
  if (nrow(Flex_data) == 0) {
    stop("No subjects fall within the weight bands of this schedule.")
  }
  
  flexible_schedule_model <- simulate_regimen(
    model, Flex_data, seed = seed, end = end * 24, delta = delta,
    tswitch = (treatment_duration + TSWITCH_val) * 24
  )
  
  # The dose reported per subject is the highest daily dose of the schedule,
  # because the summary tables hold one dose per weight band
  Flexible_schedule_model <- flexible_schedule_model %>%
    group_by(ID) %>%
    mutate(AMT = max(AMT))
  
  Flexible_schedule <- create_bin(Flexible_schedule_model, Time = treatment_duration,
                                  weight, mode)
  
  AUC_TOEC90_Flexible_schedule <- AUC_TOEC90_summary(Flexible_schedule, upper, lower)
  
  DOSE_summary <- AUC_TOEC90_Flexible_schedule %>%
    group_by(across(c(starts_with("WT_BAND"), starts_with("DOSE")))) %>%
    mutate(COUNT_BIN_dose = sum(COUNT_BIN)) %>%
    distinct(across(c(starts_with("WT_BAND"), starts_with("DOSE"))), COUNT_BIN_dose,
             .keep_all = TRUE) %>%
    group_by(across(c(starts_with("WT_BAND")))) %>%
    filter(COUNT_BIN_dose == max(COUNT_BIN_dose)) %>%
    dplyr::select(starts_with("WT_BAND"), starts_with("DOSE"))
  
  return(list(AUC_TOEC90_Flexible_schedule = AUC_TOEC90_Flexible_schedule,
              pk_model_output = flexible_schedule_model,
              sumplot = Flexible_schedule,
              DOSE_summary = DOSE_summary,
              treatment_duration = treatment_duration,
              sens_df = Flex_data))
}

# Index of the band holding each weight, NA when no band does. Each band
# includes its lower limit and excludes its upper limit.
findInterval_bands <- function(wt, bands) {
  index <- vapply(wt, function(w) {
    hit <- which(w >= bands$lower & w < bands$upper)
    if (length(hit) == 0) NA_integer_ else as.integer(hit[1])
  }, integer(1))
  index
}
