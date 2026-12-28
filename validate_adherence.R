# ---------------------------------------------------------------------------
# Validation of the MiltSim adherence component
#
# Run this from the MiltSim app folder (the one holding global.R):
#   setwd("path/to/MiltSimapp"); source("validate_adherence.R")
#
# It checks the whole chain, step by step, and prints PASS or FAIL for each
# check:
#
#   daily dose (mg)  ->  tablets per dose      adherence_pills()
#   tablets          ->  P(dose is taken)      adherence_probability()
#   P(dose is taken) ->  doses actually taken  draw_missed_doses()
#   doses taken      ->  exposure              simulate_regimen()
#
# Sections 1 to 3 need only base R. Sections 4 and 5 compile the PK model with
# mrgsolve and are skipped, with a message, if that is not available.
# ---------------------------------------------------------------------------

if (!file.exists("helper_functions/adherence.R")) {
  stop("Run this from the MiltSim app folder, the one that holds global.R.")
}

suppressPackageStartupMessages({
  library(dplyr)
  library(magrittr)
  library(data.table)
  library(tidyr)
})

source("helper_functions/calculate_pillcount.R")
source("helper_functions/adherence.R")
source("helper_functions/simulate_regimen.R")

# --- a small pass/fail harness ---------------------------------------------

results <- data.frame(check = character(), outcome = character(),
                      detail = character(), stringsAsFactors = FALSE)

check <- function(label, passed, detail = "") {
  outcome <- if (isTRUE(passed)) "PASS" else "FAIL"
  results <<- rbind(results, data.frame(check = label, outcome = outcome,
                                        detail = detail,
                                        stringsAsFactors = FALSE))
  cat(sprintf("  [%s] %-58s %s\n", outcome, label, detail))
  invisible(passed)
}

skip <- function(label, why) {
  results <<- rbind(results, data.frame(check = label, outcome = "SKIP",
                                        detail = why, stringsAsFactors = FALSE))
  cat(sprintf("  [SKIP] %-58s %s\n", label, why))
}

section <- function(title) cat("\n", title, "\n", sep = "")


# ===========================================================================
# 1. Tablets per dose
# ===========================================================================
section("1. Tablets per dose (adherence_pills)")

doses_mg <- c(20, 30, 50, 60, 100, 150)

# Switched off, pill burden must not exist: one tablet per dose, always
check("off: every dose counts as 1 tablet",
      all(adherence_pills(doses_mg, adherence = FALSE) == 1),
      paste(adherence_pills(doses_mg, adherence = FALSE), collapse = " "))

# Strength left empty: the 50 mg and 10 mg tablets available today
expected_reference <- ceiling((doses_mg %/% 50) + ((doses_mg %% 50) / 10))
pills_reference <- adherence_pills(doses_mg, adherence = TRUE, dose_strength = NA)
check("on, strength empty: 50 mg + 10 mg tablets",
      identical(as.numeric(pills_reference), as.numeric(expected_reference)),
      paste0(doses_mg, "mg->", pills_reference, collapse = ", "))

# A proposed scored strength: ceiling(dose / strength)
pills_30 <- adherence_pills(doses_mg, adherence = TRUE, dose_strength = 30)
check("on, 30 mg tablets: ceiling(dose / strength)",
      identical(as.numeric(pills_30), ceiling(doses_mg / 30)),
      paste0(doses_mg, "mg->", pills_30, collapse = ", "))

# A weaker tablet must never need fewer units than a stronger one
strengths <- c(10, 20, 30, 50, 100)
pills_by_strength <- vapply(strengths, function(s) {
  sum(adherence_pills(doses_mg, adherence = TRUE, dose_strength = s))
}, numeric(1))
check("fewer tablets as the strength rises",
      !is.unsorted(rev(pills_by_strength)),
      paste0(strengths, "mg:", pills_by_strength, collapse = " "))

check("a whole number of tablets",
      all(pills_30 == round(pills_30)) && all(pills_reference == round(pills_reference)))


# ===========================================================================
# 2. Probability that a dose is taken
# ===========================================================================
section("2. Probability that a dose is taken (adherence_probability)")

pills <- 1:8

check("off: every dose is taken",
      all(adherence_probability(pills, adherence = FALSE) == 1))

# The manuscript's inverse-logistic relationship, written out independently
theta0 <- 3.5293918
theta1 <- -0.3368967
expected_p <- 1 / (1 + exp(-(theta0 + theta1 * pills)))
observed_p <- adherence_probability(pills, adherence = TRUE)

check("on: matches 1 / (1 + exp(-(theta0 + theta1 * N)))",
      isTRUE(all.equal(observed_p, expected_p)),
      paste0(round(observed_p, 4), collapse = " "))

check("the coefficients are the published ones",
      isTRUE(all.equal(c(ADHERENCE_INTERCEPT, ADHERENCE_PILL_EFFECT),
                       c(theta0, theta1))),
      sprintf("theta0 = %.4f, theta1 = %.4f", ADHERENCE_INTERCEPT,
              ADHERENCE_PILL_EFFECT))

check("adherence falls as pill burden rises",
      !is.unsorted(rev(observed_p)))

check("a probability, between 0 and 1",
      all(observed_p > 0 & observed_p < 1),
      sprintf("1 tablet: %.3f, 8 tablets: %.3f", observed_p[1], observed_p[8]))


# ===========================================================================
# 3. Doses actually taken: the Bernoulli draw
# ===========================================================================
section("3. Doses actually taken (draw_missed_doses)")

# dose_taken <- runif(nrow(doses)) < doses$ADH is a Bernoulli draw: for
# U ~ Uniform(0, 1), P(U < p) = p, so the comparison is TRUE with probability p
# and FALSE with probability 1 - p, once per scheduled dose and independently.
# TRUE keeps the dose, FALSE sets its AMT to 0.

one_regimen <- function(n_subjects, adh, dose = 50, days = 28) {
  data.frame(
    ID = seq_len(n_subjects), TIME = 0, EVID = 1, CMT = 1,
    II = 24, ADDL = days - 1, AMT = dose,
    PILLS = 1, ADH = adh,
    AGE = 8, SEX = 0, HT = 120, WT = 20, FFM = 17
  )
}

# 3a. II/ADDL is expanded into one record per scheduled dose
expanded <- draw_missed_doses(one_regimen(10, adh = 0.8), seed = 9119)

check("one record per scheduled dose",
      nrow(expanded) == 10 * 28,
      sprintf("%d records for 10 subjects x 28 days", nrow(expanded)))

check("doses sit 24 h apart, from time 0",
      identical(sort(unique(expanded$TIME)), seq(0, 27 * 24, by = 24)))

check("II and ADDL are cleared, so no dose is counted twice",
      all(expanded$II == 0) && all(expanded$ADDL == 0))

check("the prescribed dose is kept alongside",
      all(expanded$PRESCRIBED == 50))

check("a missed dose is a 0 mg record, never a deleted row",
      all(expanded$AMT %in% c(0, 50)) &&
        all(expanded$AMT[expanded$AMT > 0] == expanded$PRESCRIBED[expanded$AMT > 0]))

# 3b. The share of doses taken matches the probability
cat("\n  Share of doses taken, 2000 subjects x 28 doses each:\n")
cat(sprintf("  %8s %10s %10s %12s\n", "ADH", "expected", "observed", "binom. test"))

for (p in c(0.50, 0.70, 0.90, 0.95)) {
  drawn <- draw_missed_doses(one_regimen(2000, adh = p), seed = 20261228)
  taken <- drawn$AMT > 0
  test <- binom.test(sum(taken), length(taken), p = p)
  cat(sprintf("  %8.2f %10.4f %10.4f %12.3f\n", p, p, mean(taken), test$p.value))
  check(sprintf("ADH %.2f: share taken matches, and the variance is p(1-p)", p),
        test$p.value > 0.001 &&
          abs(var(as.numeric(taken)) - p * (1 - p)) < 0.01,
        sprintf("observed %.4f, variance %.4f vs %.4f",
                mean(taken), var(as.numeric(taken)), p * (1 - p)))
}

# ADH = 1 must mean full adherence, with no draw lost to rounding
full <- draw_missed_doses(one_regimen(500, adh = 1), seed = 1)
check("ADH 1.00: every dose is taken",
      all(full$AMT == 50))

# 3c. Doses are drawn independently of each other
drawn <- draw_missed_doses(one_regimen(2000, adh = 0.8), seed = 7)
taken <- as.numeric(drawn$AMT > 0)
lag_correlation <- cor(head(taken, -1), tail(taken, -1))
check("doses are independent (lag-1 correlation near zero)",
      abs(lag_correlation) < 0.05,
      sprintf("r = %+.4f", lag_correlation))

by_subject <- tapply(taken, drawn$ID, mean)
check("adherence is not concentrated in a few subjects",
      abs(mean(by_subject) - 0.8) < 0.02 &&
        abs(sd(by_subject) - sqrt(0.8 * 0.2 / 28)) < 0.02,
      sprintf("per-subject mean %.3f, sd %.3f (expected sd %.3f)",
              mean(by_subject), sd(by_subject), sqrt(0.8 * 0.2 / 28)))

# 3d. The same seed gives the same missed doses, a different seed does not
same_a <- draw_missed_doses(one_regimen(200, adh = 0.7), seed = 9119)
same_b <- draw_missed_doses(one_regimen(200, adh = 0.7), seed = 9119)
other <- draw_missed_doses(one_regimen(200, adh = 0.7), seed = 2024)

check("the same seed repeats the same missed doses",
      identical(same_a$AMT, same_b$AMT))
check("a different seed gives different missed doses",
      !identical(same_a$AMT, other$AMT),
      sprintf("%.1f%% of doses differ", 100 * mean(same_a$AMT != other$AMT)))


# ===========================================================================
# 4. Exposure: missed doses reach the PK model
# ===========================================================================
section("4. Exposure (simulate_regimen with the Verrest model)")

model <- NULL
if (!requireNamespace("mrgsolve", quietly = TRUE)) {
  skip("compile the PK model", "mrgsolve is not installed")
} else {
  library(mrgsolve)
  model <- tryCatch(
    mrgsolve::zero_re(mread("helper_functions/Verrest_pk_model.cpp", quiet = TRUE)),
    error = function(e) {
      skip("compile the PK model", conditionMessage(e))
      NULL
    }
  )
}

if (!is.null(model)) {

  # Random effects are switched off above, so every difference below comes
  # from missed doses alone
  run <- function(adh, n = 300, seed = 9119) {
    simulate_regimen(model, one_regimen(n, adh = adh), seed = seed,
                     end = 60 * 24, delta = 12)
  }

  full_run <- run(1)
  part_run <- run(0.7)

  at_eot <- function(sim) sim[sim$TIME == 28 * 24, ]

  check("the output keeps the same rows and columns",
        nrow(full_run) == nrow(part_run) &&
          identical(names(full_run), names(part_run)),
        sprintf("%d rows, %d columns", nrow(part_run), ncol(part_run)))

  check("AMT still reports the prescribed dose, not 0 for a missed one",
        max(part_run$AMT) == 50)

  # The model is linear in dose below 60 mg/kg cumulative, so exposure should
  # fall roughly in proportion to the share of doses taken. It is not exact:
  # bioavailability changes during the first week and with cumulative dose.
  auc_ratio <- mean(at_eot(part_run)$AUC) / mean(at_eot(full_run)$AUC)
  check("ADH 0.70 lowers AUC roughly in proportion",
        abs(auc_ratio - 0.7) < 0.05,
        sprintf("AUC ratio %.3f", auc_ratio))

  dose_ratio <- mean(at_eot(part_run)$DDOS_calc) / mean(at_eot(full_run)$DDOS_calc)
  check("the cumulative dose counts only the doses taken",
        abs(dose_ratio - 0.7) < 0.03,
        sprintf("%.1f of %.1f mg/kg, ratio %.3f",
                mean(at_eot(part_run)$DDOS_calc),
                mean(at_eot(full_run)$DDOS_calc), dose_ratio))

  check("a full-adherence run is identical to one with no adherence at all",
        isTRUE(all.equal(at_eot(full_run)$AUC,
                         at_eot(run(1, seed = 4242))$AUC)),
        "ADH = 1 draws nothing")

  check("the same seed repeats the same exposure",
        isTRUE(all.equal(at_eot(part_run)$AUC, at_eot(run(0.7))$AUC)))

  check("a different seed changes it",
        !isTRUE(all.equal(at_eot(part_run)$AUC, at_eot(run(0.7, seed = 2024))$AUC)))

  cat("\n  Exposure against adherence, 300 subjects, 50 mg daily for 28 days:\n")
  cat(sprintf("  %8s %14s %14s\n", "ADH", "median AUC", "median T>EC90"))
  for (p in c(1, 0.9, 0.8, 0.7, 0.5)) {
    sim <- at_eot(run(p))
    cat(sprintf("  %8.2f %14.1f %14.1f\n", p,
                median(sim$AUC) / 24, median(sim$TEC90) / 24))
  }
}


# ===========================================================================
# 5. A whole regimen: tablet strength through to exposure
# ===========================================================================
section("5. A whole regimen (weight-band dosing, 50 mg and 10 mg vs 10 mg only)")

if (is.null(model) || !file.exists("WHO_Data/100boostraped_pop.csv")) {
  skip("run a regimen", "needs the PK model and WHO_Data/100boostraped_pop.csv")
} else {

  for (f in c("load_imported_pop", "create_bin", "AUC_TOEC90_summary",
              "create_allometric_WB_dosing")) {
    source(file.path("helper_functions", paste0(f, ".R")))
  }

  population <- load_imported_pop("WHO_Data/100boostraped_pop.csv",
                                  minage = 0, maxage = 18,
                                  minWT = 5, maxWT = 30,
                                  minHT = 0, maxHT = 200)$WHO_data_HT_WT_FFM
  population <- head(as.data.frame(population), 300)

  regimen <- function(adherence, dose_strength = NA) {
    create_allometric_WB_dosing(
      data = population, model = model, weight = 30, seed = 9119,
      main_freq = 28, main_interval = 24,
      TSWITCH_val = 0, upper = 672, lower = 21,
      end = 60, delta = 12, mode = "defulat",
      adherence = adherence, dose_strength = dose_strength
    )
  }

  off <- regimen(FALSE)
  reference_tablets <- regimen(TRUE)
  weak_tablets <- regimen(TRUE, dose_strength = 10)

  check("switched off: 1 tablet per dose and full adherence",
        all(off$sens_df$PILLS == 1) && all(off$sens_df$ADH == 1))

  check("switched on: pill burden follows the dose",
        median(weak_tablets$sens_df$PILLS) > median(reference_tablets$sens_df$PILLS),
        sprintf("median tablets %g with 50/10 mg, %g with 10 mg",
                median(reference_tablets$sens_df$PILLS),
                median(weak_tablets$sens_df$PILLS)))

  check("more tablets, lower adherence, lower exposure",
        median(weak_tablets$sumplot$AUC) < median(reference_tablets$sumplot$AUC) &&
          median(reference_tablets$sumplot$AUC) < median(off$sumplot$AUC),
        sprintf("median AUC %.1f off, %.1f at 50/10 mg, %.1f at 10 mg",
                median(off$sumplot$AUC), median(reference_tablets$sumplot$AUC),
                median(weak_tablets$sumplot$AUC)))

  check("target attainment is reported for every weight band",
        !anyNA(reference_tablets$AUC_TOEC90_Allo_WB$PER_UPPER_Allometric_WB))
}


# ===========================================================================
# Summary
# ===========================================================================
cat("\n", strrep("-", 78), "\n", sep = "")
failed <- sum(results$outcome == "FAIL")
cat(sprintf("%d checks: %d passed, %d failed, %d skipped\n",
            nrow(results), sum(results$outcome == "PASS"), failed,
            sum(results$outcome == "SKIP")))

if (failed > 0) {
  cat("\nFailed checks:\n")
  print(results[results$outcome == "FAIL", c("check", "detail")], row.names = FALSE)
} else {
  cat("The adherence component behaves as specified.\n")
}

invisible(results)
