# Run a dosing dataset through a PK model.
#
# Missed doses are drawn here rather than inside the model code, so that
# adherence applies to every model and is reproducible for a given seed. A dose
# that is missed is kept in the dataset with AMT = 0, so nothing is absorbed and
# it does not count towards the cumulative dose.
#
# data   one row per dose record, with II/ADDL and, optionally, ADH = the
#        probability that each scheduled dose is taken.
# The output has the same rows as a run without missed doses, and AMT still
# holds the prescribed dose.
simulate_regimen <- function(model, data, seed, end, delta, tswitch = NULL) {
  
  dose_data <- as.data.frame(data)
  
  drop_missed_doses <- "ADH" %in% names(dose_data) && any(dose_data$ADH < 1)
  
  if (drop_missed_doses) {
    dose_data <- draw_missed_doses(dose_data, seed)
  }
  
  if (!is.null(tswitch)) {
    model <- param(model, TSWITCH = tswitch)
  }
  
  # Reset the seed so that every regimen draws the same random effects
  set.seed(seed)
  
  sim <- model %>%
    data_set(dose_data) %>%
    carry_out(a.u.g, EVID, PRESCRIBED, ADDL_DOSE) %>%
    obsaug() %>%
    mrgsim(delta = delta, end = end, maxsteps = 100000) %>%
    as.data.frame()
  
  if (drop_missed_doses) {
    # Keep the dose records the regimen started with, so that the output
    # matches a run that used II/ADDL, and show the prescribed dose
    sim <- sim[sim$EVID == 0 | sim$ADDL_DOSE == 0, ]
    sim$AMT <- ifelse(sim$EVID == 1, sim$PRESCRIBED, sim$AMT)
    rownames(sim) <- NULL
  }
  
  sim[, !names(sim) %in% c("EVID", "PRESCRIBED", "ADDL_DOSE")]
}

# Expand II/ADDL into one record per dose and set AMT to 0 for missed doses
draw_missed_doses <- function(data, seed) {
  
  data$II[is.na(data$II)] <- 0
  data$ADDL[is.na(data$ADDL)] <- 0
  
  n_doses <- data$ADDL + 1
  dose_number <- sequence(n_doses) - 1
  
  doses <- data[rep(seq_len(nrow(data)), n_doses), ]
  doses$TIME <- doses$TIME + dose_number * doses$II
  doses$II <- 0
  doses$ADDL <- 0
  doses$ADDL_DOSE <- as.numeric(dose_number > 0)
  doses$PRESCRIBED <- doses$AMT
  doses <- doses[order(doses$ID, doses$TIME), ]
  rownames(doses) <- NULL
  
  set.seed(seed)
  dose_taken <- runif(nrow(doses)) < doses$ADH
  doses$AMT <- ifelse(dose_taken, doses$AMT, 0)
  
  doses
}
