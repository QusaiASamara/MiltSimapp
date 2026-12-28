# Adherence from pill burden.
#
# The probability that a scheduled dose is taken falls as the number of tablets
# per dose rises (logistic relationship, Nachega et al. 2014, as used in the
# manuscript). simulate_regimen() turns that probability into missed doses.
#
# With the adherence component switched off, every dose counts as one tablet
# and is always taken, so pill burden has no effect on exposure.

ADHERENCE_INTERCEPT <- 3.5293918   # baseline adherence
ADHERENCE_PILL_EFFECT <- -0.3368967  # pill burden effect

# Tablets per dose. dose_strength is the proposed tablet strength in mg; when it
# is empty, calculate_pillcount() uses the available 50 mg and 10 mg tablets.
adherence_pills <- function(amt, adherence = FALSE, dose_strength = NA) {
  
  if (!isTRUE(adherence)) {
    return(rep(1, length(amt)))
  }
  
  ceiling(calculate_pillcount(amt, dose_strength))
}

# Probability that each scheduled dose is taken
adherence_probability <- function(pills, adherence = FALSE) {
  
  if (!isTRUE(adherence)) {
    return(rep(1, length(pills)))
  }
  
  logit_adh <- ADHERENCE_INTERCEPT + ADHERENCE_PILL_EFFECT * pills
  exp(logit_adh) / (1 + exp(logit_adh))
}
