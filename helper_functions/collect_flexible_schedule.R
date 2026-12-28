collect_flexible_schedule <- function() {
  
  n_days <- as.integer(input$schedule_days)
  
  bands <- strsplit(
    input$schedule_weight_bands,
    ",",
    fixed = TRUE
  )[[1]] |>
    trimws()
  
  bands <- bands[nzchar(bands)]
  
  parsed_bands <- lapply(seq_along(bands), function(i) {
    
    if (!grepl(
      "^\\s*[0-9]+\\.?[0-9]*\\s*-\\s*[0-9]+\\.?[0-9]*\\s*$",
      bands[i]
    )) {
      stop(paste("Invalid weight band:", bands[i]))
    }
    
    limits <- as.numeric(
      strsplit(bands[i], "-", fixed = TRUE)[[1]] |>
        trimws()
    )
    
    if (length(limits) != 2 ||
        any(!is.finite(limits)) ||
        limits[1] < 0 ||
        limits[2] <= limits[1]) {
      stop(paste("Invalid weight band:", bands[i]))
    }
    
    data.frame(
      band_id = i,
      band_label = bands[i],
      lower = limits[1],
      upper = limits[2]
    )
  })
  
  band_limits <- dplyr::bind_rows(parsed_bands) |>
    dplyr::arrange(lower)
  
  if (anyDuplicated(band_limits$band_label)) {
    stop("Weight bands must be unique.")
  }
  
  if (nrow(band_limits) > 1 &&
      any(band_limits$lower[-1] <
          band_limits$upper[-nrow(band_limits)])) {
    stop("Weight bands must not overlap.")
  }
  
  schedule <- dplyr::bind_rows(
    lapply(seq_along(bands), function(i) {
      
      doses <- vapply(seq_len(n_days), function(day) {
        
        value <- input[[paste0(
          "schedule_dose_", i, "_", day
        )]]
        
        if (is.null(value) ||
            length(value) != 1 ||
            !is.finite(value) ||
            value < 0) {
          stop(
            paste(
              "Invalid dose for band",
              bands[i],
              "on day",
              day
            )
          )
        }
        
        as.numeric(value)
        
      }, numeric(1))
      
      data.frame(
        band_id = i,
        day = seq_len(n_days),
        dose = doses
      )
      
    })
  )
  
  dplyr::left_join(
    schedule,
    band_limits,
    by = "band_id"
  ) |>
    dplyr::select(
      band_id,
      band_label,
      lower,
      upper,
      day,
      dose
    ) |>
    dplyr::arrange(day, lower)
  
}