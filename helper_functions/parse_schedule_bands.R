# Parse weight bands typed as "6-10, 10-15" into lower/upper limits.
# Each band includes its lower limit and excludes its upper limit.
parse_schedule_bands <- function(text) {
  
  bands <- trimws(strsplit(as.character(text), ",", fixed = TRUE)[[1]])
  bands <- bands[nzchar(bands)]
  
  if (length(bands) == 0) {
    stop("Enter at least one weight band.")
  }
  if (!all(grepl("^\\s*[0-9]+\\.?[0-9]*\\s*-\\s*[0-9]+\\.?[0-9]*\\s*$", bands))) {
    stop("Use the format lower-upper, e.g. 6-10, 10-15, 15-20.")
  }
  
  limits <- do.call(rbind, lapply(bands, function(band) {
    values <- as.numeric(trimws(strsplit(band, "-", fixed = TRUE)[[1]]))
    data.frame(label = band, lower = values[1], upper = values[2])
  }))
  
  if (anyDuplicated(limits$label)) {
    stop("Weight bands must be unique.")
  }
  if (!all(is.finite(limits$lower)) || !all(is.finite(limits$upper)) ||
      !all(limits$lower >= 0) || !all(limits$upper > limits$lower)) {
    stop("Every weight band must have valid, increasing limits.")
  }
  if (nrow(limits) > 1 && !all(limits$lower[-1] >= limits$upper[-nrow(limits)])) {
    stop("Weight bands must not overlap. Check their order and limits.")
  }
  
  limits
}

