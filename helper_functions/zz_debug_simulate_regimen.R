# ---------------------------------------------------------------------------
# Debug helper: catch the run that kills the solver
#
# Drop this file into helper_functions/ and restart the app. global.R sources
# every .R in that folder in alphabetical order, so this file loads last and
# replaces simulate_regimen() for the session. Delete it when we are done;
# nothing else in the repository is touched.
#
# When a simulation fails, it writes failing_run.rds into the app folder with
# everything needed to reproduce it, then retries the same run with a much
# larger step allowance so you are not blocked. The console tells you which
# of the two happened.
# ---------------------------------------------------------------------------

simulate_regimen <- function(model, data, seed, end, delta, tswitch = NULL) {

  dose_data <- as.data.frame(data)

  drop_missed_doses <- "ADH" %in% names(dose_data) && any(dose_data$ADH < 1)

  if (drop_missed_doses) {
    dose_data <- draw_missed_doses(dose_data, seed)
  }

  if (!is.null(tswitch)) {
    model <- param(model, TSWITCH = tswitch)
  }

  run_once <- function(maxsteps = NULL) {
    set.seed(seed)
    pipeline <- model %>%
      data_set(dose_data) %>%
      carry_out(a.u.g, EVID, PRESCRIBED, ADDL_DOSE) %>%
      obsaug()
    if (is.null(maxsteps)) {
      as.data.frame(mrgsim(pipeline, delta = delta, end = end))
    } else {
      as.data.frame(mrgsim(pipeline, delta = delta, end = end, maxsteps = maxsteps))
    }
  }

  sim <- tryCatch(run_once(), error = function(e) {

    saveRDS(list(
      dose_data = dose_data,
      seed = seed, end = end, delta = delta, tswitch = tswitch,
      model_file = tryCatch(as.character(model@model), error = function(...) NA),
      parameters = as.list(param(model)),
      omega = as.matrix(omat(model)),
      sigma = as.matrix(smat(model)),
      maxsteps = model@maxsteps, rtol = model@rtol, atol = model@atol,
      error = conditionMessage(e),
      mrgsolve = as.character(utils::packageVersion("mrgsolve")),
      r_version = as.character(getRversion()),
      when = Sys.time()
    ), "failing_run.rds")

    message("The run failed; its inputs were written to failing_run.rds. ",
            "Retrying with a larger step allowance.")

    retry <- tryCatch(run_once(maxsteps = 1e6), error = function(e2) {
      message("It failed again even with maxsteps = 1e6, so this is not just a slow run.")
      stop(e2)
    })
    message("The retry succeeded, so the solver only needed more steps.")
    retry
  })

  if (drop_missed_doses) {
    sim <- sim[sim$EVID == 0 | sim$ADDL_DOSE == 0, ]
    sim$AMT <- ifelse(sim$EVID == 1, sim$PRESCRIBED, sim$AMT)
    rownames(sim) <- NULL
  }

  sim[, !names(sim) %in% c("EVID", "PRESCRIBED", "ADDL_DOSE")]
}
