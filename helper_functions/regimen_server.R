regimen_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    regimens <- reactiveVal(list())
    weight_bands_load <- reactiveVal(list())
    dosing_strategy <- reactiveVal(NULL)
    use_loading_dose <- reactiveVal(FALSE)
    
    loading_dose_fixed <- reactiveVal(NULL)
    loading_freq <- reactiveVal(NULL)
    loading_interval <- reactiveVal(NULL)
    maint_freq <- reactiveVal(NULL)
    maint_interval <- reactiveVal(NULL)
    validation_message <- reactiveVal("")  # Initialize with empty string
    
    # Custom doses reactive values
    custom_doses <- reactiveVal(list())
    
    observeEvent(input$add_regimen, {
      validation_message("")
      weight_bands_load(list())
      is_custom <- function(value, equal = "==") {
        sprintf("input['%s'] %s '%s'", ns("dosing_strategy"), equal, value)
      }
      strategy_help <- function(value, text) {
        conditionalPanel(condition = is_custom(value), helpText(text))
      }
      
      showModal(modalDialog(
        title = if (length(regimens()) == 0) "Add the reference regimen" else "Add a regimen to compare",
        size = "l",
        easyClose = FALSE,
        
        textInput(ns("regimen_name"), "Name", "", width = "100%",
                  placeholder = "For example, FFM 28 days"),
        div(
          class = "two-cols",
          selectInput(ns("dosing_strategy"), "Dosing strategy", width = "100%", selectize = FALSE,
                      choices = c("Allometric, fat-free mass (FFM)" = "Allometric_FFM",
                                  "Allometric, standard weight bands" = "Allometric_WB",
                                  "Conventional, mg/kg" = "Conventional",
                                  "Customised weight bands" = "costum_allometric_WB",
                                  "Flexible day-by-day schedule" = "Custom_schedule")),
          selectInput(ns("optimization_mode"), "Analysis type", width = "100%", selectize = FALSE,
                      choices = c("Regular comparison" = "regular",
                                  "Treatment shortening" = "treatment_shortening"),
                      selected = if (length(regimens()) > 0) regimens()[[1]]$optimization_mode else "regular")
        ),
        strategy_help("Allometric_FFM", "Dose from sex, weight and height through fat-free mass. This is the recommended reference."),
        strategy_help("Allometric_WB", "One daily dose per weight band, from Mazariegos Herrera et al. 2026."),
        strategy_help("Conventional", "2.5 mg/kg per day below 30 kg, 100 mg from 30 kg and 150 mg from 45 kg."),
        strategy_help("costum_allometric_WB", "Enter candidate doses for each weight band. MiltSim picks the dose with the fewest target violations."),
        strategy_help("Custom_schedule", "Enter the dose for every treatment day and weight band."),
        
        conditionalPanel(
          condition = is_custom("costum_allometric_WB"),
          class = "form-section",
          h3("Weight bands and candidate doses"),
          div(
            class = "two-cols",
            numericInput(ns("num_flags"), "Candidate doses per band", value = 3, min = 1),
            textInput(ns("custom_weight_bands"), "Weight bands (kg)", width = "100%",
                      placeholder = "0-6, 6-10, 10-15")
          ),
          helpText("Leave the weight bands empty to use the standard ones. Doses are in mg."),
          uiOutput(ns("custom_dose_inputs"), class = "mt-3")
        ),
        
        conditionalPanel(
          condition = is_custom("Custom_schedule"),
          class = "form-section",
          h3("Schedule"),
          div(
            class = "two-cols",
            numericInput(ns("schedule_days"), "Treatment duration (days)",
                         value = 28, min = 1, max = 365, step = 1),
            textInput(ns("schedule_weight_bands"), "Weight bands (kg)", width = "100%",
                      value = "6-10, 10-15, 15-20", placeholder = "0-6, 6-10, 10-15")
          ),
          div(
            class = "d-flex justify-content-between align-items-center gap-3 mb-2",
            helpText("Doses are in mg. A band includes its lower limit and excludes its upper limit."),
            actionButton(ns("fill_schedule"), "Copy day 1 to all days", class = "btn-light btn-sm text-nowrap")
          ),
          uiOutput(ns("flexible_schedule_ui"))
        ),
        
        conditionalPanel(
          condition = is_custom("Custom_schedule", "!="),
          div(
            class = "form-section",
            h3("Treatment schedule"),
            div(
              class = "two-cols",
              numericInput(ns("maint_freq"), "Number of doses", value = 28, min = 1),
              numericInput(ns("maint_interval"), "Hours between doses", value = 24, min = 1)
            ),
            bslib::input_switch(ns("include_loading"), "Start with a loading dose", value = FALSE)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("include_loading")),
            helpText("The loading doses are given first, followed by the treatment schedule above."),
            div(
              class = "two-cols mt-2",
              numericInput(ns("load_freq"), "Number of loading doses", value = NA, min = 1),
              numericInput(ns("load_interval"), "Hours between loading doses", value = 24, min = 1)
            ),
            uiOutput(ns("loading_dose_ui")),
            uiOutput(ns("weight_bands_ui")),
            actionButton(ns("add_weight_band"), "Set the loading dose by weight band", class = "btn-light btn-sm")
          )
        ),
        
        div(
          class = "form-section",
          h3("Adherence"),
          bslib::input_switch(ns("include_adherence"), "Let pill burden cause missed doses", value = FALSE),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("include_adherence")),
            numericInput(ns("custom_dose_strength"), "Proposed tablet strength (mg)", value = NULL, min = 1),
            helpText("The more tablets a dose needs, the more likely it is to be missed. Leave the strength empty to count tablets with the 50 mg and 10 mg strengths available today.")
          )
        ),
        
        div(class = "form-error", role = "alert",
            textOutput(ns("validation_message"), inline = TRUE)),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("save_regimen"), "Save regimen", class = "btn-primary")
        )
      ))
    })
    
    # Copy the doses of the first day to the rest of the schedule
    observeEvent(input$fill_schedule, {
      bands <- tryCatch(parse_schedule_bands(input$schedule_weight_bands), error = function(e) NULL)
      n_days <- as.integer(input$schedule_days)
      shiny::req(bands, is.finite(n_days), n_days >= 1, n_days <= 365)
      
      for (i in seq_len(nrow(bands))) {
        first_dose <- input[[paste0("schedule_dose_", i, "_1")]]
        for (day in seq_len(n_days)[-1]) {
          updateNumericInput(session, paste0("schedule_dose_", i, "_", day), value = first_dose)
        }
      }
    })
    
    
    output$loading_dose_ui <- renderUI({
      if (length(weight_bands_load()) == 0) {
        numericInput(ns("loading_dose"), "Loading dose for all weights (mg)", value = NA, min = 0)
      } else {
        NULL  # Hide the input when weight bands exist
      }
    })
    
    # Render weight bands dynamically
    output$weight_bands_ui <- renderUI({
      shiny::req(input$include_loading)
      
      tagList(
        lapply(seq_along(weight_bands_load()), function(i) {  
          band <- weight_bands_load()[[i]] 
          fluidRow(
            class = "align-items-end",
            column(3, numericInput(ns(paste0("band_min_", i)), "From (kg)", value = band$min, min = 0)),
            column(3, numericInput(ns(paste0("band_max_", i)), "Up to (kg)", value = band$max, min = 0)),
            column(3, numericInput(ns(paste0("band_dose_", i)), "Dose (mg)", value = band$dose, min = 0)),
            column(3, tags$button(
              type = "button", class = "btn btn-quiet is-delete mb-3", "Remove",
              onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})",
                                ns("remove_band"), i)
            ))
          )
        })
      )
    })
    
    # The loading dose bands with the values typed so far
    typed_weight_bands <- function() {
      lapply(seq_along(weight_bands_load()), function(i) {
        typed <- function(field) {
          value <- input[[paste0("band_", field, "_", i)]]
          if (is.null(value)) NA else value
        }
        list(min = typed("min"), max = typed("max"), dose = typed("dose"))
      })
    }
    
    # Add a new weight band, keeping the values already typed
    observeEvent(input$add_weight_band, {
      weight_bands_load(c(typed_weight_bands(), list(list(min = NA, max = NA, dose = NA))))
    })
    
    # Remove a weight band
    observeEvent(input$remove_band, {
      weight_bands_load(typed_weight_bands()[-input$remove_band])
    })
    
    
    observeEvent(c(input$num_flags, input$custom_weight_bands, input$dosing_strategy), {
      if(input$dosing_strategy == "costum_allometric_WB") {
      shiny::req(input$num_flags)
      
      # Get weight bands
      weight_bands_input <- if (!is.null(input$custom_weight_bands) && input$custom_weight_bands != "") {
        strsplit(input$custom_weight_bands, ",")[[1]] %>% 
          trimws() %>% 
          sapply(function(band) {
            if (!grepl("kg", band)) paste0(band, " kg") else band
          })
      } else {
        c("0-6 kg", "6-10 kg", "10-15 kg", "15-20 kg", "20-25 kg", 
          "25-30 kg", "30-45 kg", "45-100 kg")
      }
      
      # Default values for each weight band
      default_values <- list(
        c(20, 30, 40),  # 0-6 kg
        c(20, 30, 40),  # 6-10 kg
        c(40, 50, 60),  # 10-15 kg
        c(50, 60, 70),  # 15-20 kg
        c(60, 70, 80),  # 20-25 kg
        c(70, 80, 100), # 25-30 kg
        c(80, 100, 150),# 30-45 kg
        c(90, 100, 150) # 45-100 kg
      )
      
      # Initialize doses list
      doses <- vector("list", length(weight_bands_input))
      
      # Collect doses for each weight band
      for(i in seq_along(weight_bands_input)) {
        band <- weight_bands_input[i]
        current_doses <- numeric(input$num_flags)
        
        for(j in 1:input$num_flags) {
          input_id <- paste0("dose_", gsub("[^a-zA-Z0-9]", "_", band), "_", j)
          if (!is.null(input[[input_id]])) {
            current_doses[j] <- as.numeric(input[[input_id]])
          } else {
            # Use default value if available
            if (i <= length(default_values) && j <= length(default_values[[i]])) {
              current_doses[j] <- default_values[[i]][j]
            }
          }
        }
        
        doses[[i]] <- current_doses
      }
      
      # Update custom_doses reactive
      if (length(doses) > 0) {
        custom_doses(list(
          num_flags = input$num_flags,
          weight_bands = weight_bands_input,
          doses = doses
        ))
      }
      }
    })
    
    output$custom_dose_inputs <- renderUI({
      shiny::req(input$dosing_strategy == "costum_allometric_WB")
      validate(
        need(input$num_flags >= 1, "At least one dose per Weight Band should be assigned.")
      )
      
      # Get the current values if they exist
      current_doses <- if (!is.null(custom_doses())) {
        custom_doses()$doses
      } else {
        NULL
      }
      
      weight_bands_input <- if (!is.null(input$custom_weight_bands) && input$custom_weight_bands != "") {
        strsplit(input$custom_weight_bands, ",")[[1]] %>% 
          trimws() %>% 
          sapply(function(band) {
            if (!grepl("kg", band)) paste0(band, " kg") else band
          })
      } else {
        c("0-6 kg", "6-10 kg", "10-15 kg", "15-20 kg", "20-25 kg", 
          "25-30 kg", "30-45 kg", "45-100 kg")
      }
      
      default_values <- list(
        c(20, 30, 40),  # 0-6 kg
        c(20, 30, 40),  # 6-10 kg
        c(40, 50, 60),  # 10-15 kg
        c(50, 60, 70),  # 15-20 kg
        c(60, 70, 80),  # 20-25 kg
        c(70, 80, 100), # 25-30 kg
        c(80, 100, 150),# 30-45 kg
        c(90, 100, 150) # 45-100 kg
      )
      
      header <- tags$thead(tags$tr(
        tags$th("Weight band"),
        lapply(seq_len(input$num_flags), function(j) tags$th(paste("Candidate", j)))
      ))
      
      body <- tags$tbody(lapply(seq_along(weight_bands_input), function(i) {
        band <- weight_bands_input[i]
        current_band_values <- if (i <= length(current_doses)) current_doses[[i]] else NULL
        
        tags$tr(
          tags$th(band),
          lapply(seq_len(input$num_flags), function(j) {
            value <- if (j <= length(current_band_values)) {
              current_band_values[j]
            } else if (i <= length(default_values) && j <= length(default_values[[i]])) {
              default_values[[i]][j]
            } else {
              NA
            }
            tags$td(numericInput(
              ns(paste0("dose_", gsub("[^a-zA-Z0-9]", "_", band), "_", j)),
              NULL, value = value, min = 0, width = "100%"
            ))
          })
        )
      }))
      
      div(class = "dose-grid", tags$table(class = "table", header, body))
    })
    
    output$flexible_schedule_ui <- renderUI({
      
      req(input$dosing_strategy == "Custom_schedule")
      req(input$schedule_days, input$schedule_weight_bands)
      
      n_days <- as.integer(input$schedule_days)
      
      validate(
        need(
          is.finite(n_days) && n_days >= 1 && n_days <= 365,
          "Treatment duration must be between 1 and 365 days."
        )
      )
      
      # Parse the user-defined weight bands
      bands <- strsplit(
        input$schedule_weight_bands,
        ",",
        fixed = TRUE
      )[[1]]
      
      bands <- trimws(bands)
      bands <- bands[nzchar(bands)]
      
      validate(
        need(length(bands) > 0, "Enter at least one weight band.")
      )
      
      # Require labels such as 6-10 or 10-15
      valid_format <- grepl(
        "^\\s*[0-9]+\\.?[0-9]*\\s*-\\s*[0-9]+\\.?[0-9]*\\s*$",
        bands
      )
      
      validate(
        need(
          all(valid_format),
          "Use the format lower-upper, e.g. 6-10, 10-15, 15-20."
        )
      )
      
      limits <- do.call(
        rbind,
        lapply(bands, function(band) {
          
          values <- as.numeric(
            strsplit(band, "-", fixed = TRUE)[[1]] |>
              trimws()
          )
          
          data.frame(
            label = band,
            lower = values[1],
            upper = values[2]
          )
        })
      )
      
      validate(
        need(
          all(is.finite(limits$lower)) &&
            all(is.finite(limits$upper)) &&
            all(limits$lower >= 0) &&
            all(limits$upper > limits$lower),
          "Every weight band must have valid, increasing limits."
        ),
        need(
          !anyDuplicated(limits$label),
          "Weight bands must be unique."
        ),
        need(
          nrow(limits) == 1 ||
            all(limits$lower[-1] >=
                  limits$upper[-nrow(limits)]),
          "Weight bands must not overlap. Check their order and limits."
        )
      )
      
      header <- tags$thead(tags$tr(
        tags$th("Treatment day"),
        lapply(bands, function(band) tags$th(paste(band, "kg")))
      ))
      
      # Build one row per treatment day
      body <- tags$tbody(
        lapply(seq_len(n_days), function(day) {
          
          tags$tr(
            
            tags$th(paste("Day", day)),
            
            lapply(seq_along(bands), function(i) {
              
              input_id <- paste0(
                "schedule_dose_", i, "_", day
              )
              
              # Preserve values when the UI is re-rendered
              current_value <- isolate(input[[input_id]])
              
              if (is.null(current_value)) {
                current_value <- 0
              }
              
              tags$td(
                numericInput(
                  inputId = ns(input_id),
                  label = NULL,
                  value = current_value,
                  min = 0,
                  step = 1,
                  width = "100%"
                )
              )
              
            })
          )
        })
      )
      
      div(class = "dose-grid", tags$table(class = "table", header, body))
    })
    
    output$validation_message <- renderText({
      validation_message()
    })
    # Read the dose typed for every treatment day and weight band
    collect_flexible_schedule <- function() {
      
      n_days <- as.integer(input$schedule_days)
      
      if (!isTRUE(is.finite(n_days)) || n_days < 1 || n_days > 365) {
        stop("Treatment duration must be between 1 and 365 days.")
      }
      
      bands <- parse_schedule_bands(input$schedule_weight_bands)
      
      doses <- vapply(seq_len(nrow(bands)), function(i) {
        vapply(seq_len(n_days), function(day) {
          value <- input[[paste0("schedule_dose_", i, "_", day)]]
          if (is.null(value) || is.na(value)) NA_real_ else as.numeric(value)
        }, numeric(1))
      }, numeric(n_days))
      
      doses <- matrix(doses, nrow = n_days, ncol = nrow(bands))
      
      if (anyNA(doses)) {
        stop("Every treatment day needs a dose in every weight band. Use 0 for a day off.")
      }
      if (any(doses < 0)) {
        stop("Doses cannot be negative.")
      }
      if (all(doses == 0)) {
        stop("At least one day must have a dose above 0.")
      }
      
      list(days = n_days, bands = bands, doses = doses)
    }
    
    # Save regimen with proper custom dose handling
    observeEvent(input$save_regimen, {
      
      # Reset validation message
      validation_message("")
      
      regimen_name <- trimws(input$regimen_name)
      is_flexible <- input$dosing_strategy == "Custom_schedule"
      include_loading <- isTRUE(input$include_loading) && !is_flexible
      
      # Perform validation
      if (regimen_name == "") {
        validation_message("Enter a name for the regimen.")
        return()
      }
      if (regimen_name %in% names(regimens())) {
        validation_message("Another regimen already has this name. Choose a different one.")
        return()
      }
      if (input$dosing_strategy == "") {
        validation_message("Please select a dosing strategy.")
        return()
      }
      if (!is_flexible && !isTRUE(input$maint_freq > 0)) {
        validation_message("Enter the number of doses.")
        return()
      }
      if (!is_flexible && !isTRUE(input$maint_interval > 0)) {
        validation_message("Enter the hours between doses.")
        return()
      }
      
      if (include_loading) {
        if (!isTRUE(input$load_freq > 0)) {
          validation_message("Enter the number of loading doses.")
          return()
        }
        if (!isTRUE(input$load_interval > 0)) {
          validation_message("Enter the hours between loading doses.")
          return()
        }
        if (length(weight_bands_load()) == 0 && !isTRUE(input$loading_dose > 0)) {
          validation_message("Enter the loading dose.")
          return()
        }
        bands_complete <- vapply(typed_weight_bands(), function(band) {
          !anyNA(band) && band$max > band$min && band$dose >= 0
        }, logical(1))
        if (!all(bands_complete)) {
          validation_message("Complete every loading dose weight band: from, up to and dose.")
          return()
        }
      }
      
      if (input$dosing_strategy == "costum_allometric_WB") {
        weight_bands_input <- if (!is.null(input$custom_weight_bands) && input$custom_weight_bands != "") {
          strsplit(input$custom_weight_bands, ",")[[1]] %>% 
            trimws() %>% 
            sapply(function(band) {
              if (!grepl("kg", band)) paste0(band, " kg") else band
            })
        } else {
          c("0-6 kg", "6-10 kg", "10-15 kg", "15-20 kg", "20-25 kg", 
            "25-30 kg", "30-45 kg", "45-100 kg")
        }
        
        # Collect the actual current input values, not relying on the custom_doses() reactive
        collected_doses <- vector("list", length(weight_bands_input))
        
        for(i in seq_along(weight_bands_input)) {
          band <- weight_bands_input[i]
          current_doses <- numeric(input$num_flags)
          
          for(j in 1:input$num_flags) {
            input_id <- paste0("dose_", gsub("[^a-zA-Z0-9]", "_", band), "_", j)
            if (!is.null(input[[input_id]])) {
              current_doses[j] <- as.numeric(input[[input_id]])
            }
          }
          
          collected_doses[[i]] <- current_doses
        }
        custom_doses(list(
          num_flags = input$num_flags,
          weight_bands = weight_bands_input,
          doses = collected_doses
        ))
      }
      
      flexible_schedule <- NULL
      
      if (input$dosing_strategy == "Custom_schedule") {
        
        flexible_schedule <- tryCatch(
          collect_flexible_schedule(),
          error = function(e) {
            validation_message(conditionMessage(e))
            NULL
          }
        )
        
        if (is.null(flexible_schedule)) {
          return()
        }
      }
      
      regimen_id <- paste0("regimen_", format(Sys.time(), "%Y%m%d%H%M%S"), "_", sample(1000:9999, 1))
      
      
      new_regimen <- list(
        id = regimen_id,
        name = regimen_name,
        optimization_mode = input$optimization_mode,
        include_adherence = isTRUE(input$include_adherence),
        custom_dose_strength = input$custom_dose_strength,
        strategy = input$dosing_strategy,
        loading_dose = if (include_loading) {
          list(
            frequency = input$load_freq,
            interval = input$load_interval,
            fixed_dose = if (length(weight_bands_load()) == 0) input$loading_dose else 0,
            weight_bands = if (length(weight_bands_load()) > 0) {
              typed_weight_bands()
            } else NULL         
          )
        } else NULL,
        # A flexible schedule holds one dose record per day
        maintenance_dose = list(
          frequency = if (is_flexible) flexible_schedule$days else input$maint_freq,
          interval = if (is_flexible) 24 else input$maint_interval
        ),
        custom_schedule = flexible_schedule
      )
      
      # Add custom doses if using custom allometric WB strategy
      if (input$dosing_strategy == "costum_allometric_WB" && !is.null(custom_doses())) {
        current_custom_doses <- custom_doses()
        new_regimen$custom_doses <- list(
          num_flags = input$num_flags,
          weight_bands = current_custom_doses$weight_bands,
          doses = current_custom_doses$doses
        )
      }
      
      regimens(c(regimens(), setNames(list(new_regimen), new_regimen$name)))
      removeModal()
      
    })
    
    
    
    # A starting point: the recommended reference and the conventional dose
    observeEvent(input$load_example, {
      example <- function(name, strategy) {
        list(
          id = paste0("example_", strategy),
          name = name,
          optimization_mode = "regular",
          include_adherence = FALSE,
          custom_dose_strength = NULL,
          strategy = strategy,
          loading_dose = NULL,
          maintenance_dose = list(frequency = 28, interval = 24)
        )
      }
      regimens(list(
        "FFM 28 days" = example("FFM 28 days", "Allometric_FFM"),
        "Conventional 28 days" = example("Conventional 28 days", "Conventional")
      ))
    })
    
    output$saved_regimens <- renderUI({
      add_button <- function(label, class) {
        actionButton(ns("add_regimen"), label, icon = icon("plus"), class = class)
      }
      
      if (length(regimens()) == 0) {
        return(empty_state(
          "Start with your reference regimen",
          "The first regimen is the reference that the others are compared with. You can also start from the standard 28-day comparison of allometric and conventional dosing.",
          add_button("Add regimen", "btn-primary"),
          actionButton(ns("load_example"), "Use the 28-day example", class = "btn-light")
        ))
      }
      
      action_button <- function(label, action, id, class = "btn-quiet", title = NULL) {
        tags$button(
          type = "button", class = paste("btn", class), title = title,
          onclick = sprintf("Shiny.setInputValue('%s', {action: '%s', id: '%s'}, {priority: 'event'})",
                            ns("regimen_action"), action, id),
          label
        )
      }
      
      rows <- lapply(seq_along(regimens()), function(i) {
        regimen <- regimens()[[i]]
        loading <- regimen$loading_dose
        details <- c(
          strategy_labels[[regimen$strategy]],
          if (regimen$strategy == "Custom_schedule") {
            paste0(regimen$custom_schedule$days, " days, ",
                   nrow(regimen$custom_schedule$bands), " weight bands")
          } else {
            describe_schedule(regimen$maintenance_dose$frequency, regimen$maintenance_dose$interval)
          }
        )
        extra <- c(
          if (!is.null(loading)) {
            paste("Loading:", describe_schedule(loading$frequency, loading$interval))
          },
          if (!is.null(regimen$custom_doses)) {
            paste0(length(regimen$custom_doses$weight_bands), " weight bands with ",
                   regimen$custom_doses$num_flags, " candidate doses each")
          },
          if (regimen$optimization_mode != "regular") mode_labels[[regimen$optimization_mode]],
          if (isTRUE(regimen$include_adherence)) describe_adherence(regimen)
        )
        
        div(
          class = "regimen-row",
          div(
            span(class = "regimen-name", regimen$name),
            if (i == 1) span(class = "tag tag-reference", "Reference") else span(class = "tag tag-comparator", "Comparator"),
            div(class = "regimen-meta", paste(details, collapse = ". ")),
            if (length(extra) > 0) div(class = "regimen-meta", paste(extra, collapse = ". "))
          ),
          div(
            class = "regimen-actions",
            if (i > 1) action_button("Set as reference", "reference", regimen$id),
            action_button("Delete", "delete", regimen$id, "btn-quiet is-delete",
                          paste("Delete", regimen$name))
          )
        )
      })
      
      panel(
        "Dosing regimens",
        description = "All regimens are compared with the reference.",
        actions = add_button("Add regimen", "btn-light"),
        rows
      )
    })
    
    # The reference is the first regimen in the list
    observeEvent(input$regimen_action, {
      current_regimens <- regimens()
      ids <- vapply(current_regimens, function(r) r$id, character(1))
      selected <- ids == input$regimen_action$id
      
      if (input$regimen_action$action == "delete") {
        regimens(current_regimens[!selected])
      } else if (input$regimen_action$action == "reference") {
        regimens(c(current_regimens[selected], current_regimens[!selected]))
      }
    })
    
    return(list(
      regimens = regimens,
      get_latest_regimen = reactive({
        shiny::req(length(regimens()) > 0)  # Ensure at least one regimen exists
        regimens()[[length(regimens())]]  # Get the most recently added regimen
      })
    ))
  })
  
}

