server <- function(input, output, session) {
  

  #################################
  ####    virtual population   ####
  #################################
  

  # Page navigation
  go_to <- function(page) bslib::nav_select("main_tabs", page, session = session)
  observeEvent(input$to_regimens, go_to("regimens"))
  observeEvent(input$to_setup, go_to("regimens"))
  observeEvent(input$empty_to_setup, go_to("regimens"))
  
  # What has been set up so far
  population_ready <- reactiveVal(FALSE)
  population_version <- reactiveVal(0)
  results_info <- reactiveVal(NULL)
  
  output$population_ready <- reactive(population_ready())
  output$results_ready <- reactive(!is.null(results_info()))
  outputOptions(output, "population_ready", suspendWhenHidden = FALSE)
  outputOptions(output, "results_ready", suspendWhenHidden = FALSE)
  
  
  data <- eventReactive(input$go_button, {
    if (input$population_type == "predefined") {
      shiny::req(input$population)
      
      # Determine seed value
      seed_value <- if (input$use_seed && isTRUE(input$seed_value > 0)) {
        as.integer(input$seed_value)
      } else {
        as.integer(sample.int(1e6, 1))
      }
      
      common_params <- list(input$min_age, input$max_age, input$min_WT, input$max_WT, input$min_HT, input$max_HT)
      names(common_params) <- c("minage", "maxage", "minWT", "maxWT", "minHT", "maxHT")
      
      data_list <- switch(input$population,
                          "Pediatric Eastern African Virtual VL Population" = load_East_Africa_pop(
                            subj_num = input$subj_num, seed = seed_value, age_unit = input$age_unit,
                            minage = common_params$minage, maxage = common_params$maxage,
                            minWT = common_params$minWT, maxWT = common_params$maxWT,
                            minHT = common_params$minHT, maxHT = common_params$maxHT
                          ),
                          "WHO Virtual Population" = load_WHO_pop(
                            subj_num = input$subj_num, seed = seed_value, age_unit = input$age_unit,
                            minage = common_params$minage, maxage = common_params$maxage,
                            minWT = common_params$minWT, maxWT = common_params$maxWT,
                            minHT = common_params$minHT, maxHT = common_params$maxHT
                          ),
                          "Eastern African Virtual VL Population" = load_imported_pop(
                            data = "WHO_Data/100boostraped_pop.csv",
                            minage = common_params$minage, maxage = common_params$maxage,
                            minWT = common_params$minWT, maxWT = common_params$maxWT,
                            minHT = common_params$minHT, maxHT = common_params$maxHT
                          ),
                          "Female Eastern African Virtual VL Population" = load_imported_pop(
                            data = "WHO_Data/joint_female.csv",
                            minage = common_params$minage, maxage = common_params$maxage,
                            minWT = common_params$minWT, maxWT = common_params$maxWT,
                            minHT = common_params$minHT, maxHT = common_params$maxHT
                          )
      )
      
      
    } else if (input$population_type == "import") {
      shiny::req(input$upload_csv)
      
      # Read the uploaded file
      file_path <- input$upload_csv$datapath
      
      missing_columns <- setdiff(c("ID", "AGE", "SEX", "WT", "HT"), names(fread(file_path, nrows = 0)))
      if (length(missing_columns) > 0) {
        stop("The file has no column named ", paste(missing_columns, collapse = ", "),
             ". Use the template to see the format.")
      }
      
      # Load the imported population data
      data_list <- load_imported_pop(file_path,input$min_age_imp,input$max_age_imp,
                                     input$min_WT_imp,input$max_WT_imp,input$min_HT_imp,
                                     input$max_HT_imp)
      
      return(data_list)
    }
  })
  
  # Load the population as soon as the button is pressed, and say what went wrong
  # if that fails
  observeEvent(input$go_button, {
    if (input$population_type == "import" && is.null(input$upload_csv)) {
      showNotification("Choose a CSV file first.", type = "warning")
      return()
    }
    if (input$population_type == "predefined" && input$use_seed && !isTRUE(input$seed_value > 0)) {
      showNotification("Enter a seed, or switch off the option to generate the same population every time.",
                       type = "warning")
      return()
    }
    
    loaded <- tryCatch({
      individuals <- data()$WHO_data_HT_WT_FFM
      if (nrow(individuals) == 0) {
        stop("No individuals fall within the age, weight and height limits.")
      }
      TRUE
    }, error = function(e) {
      showNotification(paste("The population could not be loaded.", conditionMessage(e)),
                       type = "error", duration = 10)
      FALSE
    })
    
    if (loaded) {
      is_import <- input$population_type == "import"
      limit <- function(name) input[[paste0(name, if (is_import) "_imp" else "")]]
      generated <- !is_import && input$population %in%
        c("Pediatric Eastern African Virtual VL Population", "WHO Virtual Population")
      population_name(if (is_import) {
        paste("Imported file", input$upload_csv$name)
      } else if (generated) {
        paste0(input$population, ", ", input$subj_num, " individuals per sex and age in ", input$age_unit,
               ", seed ", if (input$use_seed) input$seed_value else "chosen at random")
      } else {
        input$population
      })
      population_limits(sprintf(
        "Limited to age %s to %s years, weight %s to %s kg and height %s to %s cm.",
        limit("min_age"), limit("max_age"), limit("min_WT"), limit("max_WT"),
        limit("min_HT"), limit("max_HT")
      ))
      adults_left_out(!is_import && isTRUE(limit("max_age") <= 18) &&
                        input$population %in% c("Eastern African Virtual VL Population",
                                                "Female Eastern African Virtual VL Population"))
      population_version(population_version() + 1)
    }
    population_ready(loaded)
  })
  
  population_limits <- reactiveVal("")
  population_name <- reactiveVal("")
  adults_left_out <- reactiveVal(FALSE)
  
  output$population_summary <- renderUI({
    shiny::req(population_ready())
    individuals <- data()$WHO_data_HT_WT_FFM
    
    median_range <- function(x, digits) {
      list(
        value = round(median(x, na.rm = TRUE), digits),
        note = paste("Range", round(min(x, na.rm = TRUE), digits), "to", round(max(x, na.rm = TRUE), digits))
      )
    }
    age <- median_range(individuals$AGE, 1)
    weight <- median_range(individuals$WT, 1)
    n_female <- sum(individuals$SEX == 1)
    
    tagList(
      div(
        class = "kpi-row",
        kpi("Individuals", format(nrow(individuals), big.mark = ",")),
        kpi("Female", paste0(round(100 * n_female / nrow(individuals)), "%"),
            note = paste(format(n_female, big.mark = ","), "female,",
                         format(nrow(individuals) - n_female, big.mark = ","), "male")),
        kpi("Median age", age$value, "years", age$note),
        kpi("Median weight", weight$value, "kg", weight$note)
      ),
      p(class = "filter-line", population_limits()),
      if (adults_left_out()) {
        div(class = "ms-note is-warning", icon("triangle-exclamation"),
            "This population includes adults, but the age limit leaves out everyone above 18. ",
            "Raise it under Age, weight and height limits to include them.")
      }
    )
  })
  
  output$download_template <- downloadHandler(
    filename = function() { "population_template.csv" },
    content = function(file) {
      file.copy("Virtual_population_template.csv", file)
    }
  )
  
  output$virtual_pop <- renderPlot({
    shiny::req(population_ready())
    plot_covariate_distribution(data()$WHO_data_HT_WT_FFM_long)
  }, res = 96)
  
  output$age_metric_plot <- renderPlot({
    shiny::req(population_ready())
    plot_growth(data()$WHO_data_HT_WT_FFM_long)
  }, res = 96)
  
  output$demographics_map <- renderLeaflet({
    # Generate demographic map
    create_demographic_map()
  })
  
  
  #################################
  ####    Model building       ####
  #################################
  
  session$onSessionEnded(function() {
    # Use a tryCatch and direct file system operations
    if (!is.null(session$userData$temp_model_dir) && 
        dir.exists(session$userData$temp_model_dir)) {
      tryCatch({
        unlink(session$userData$temp_model_dir, recursive = TRUE, force = TRUE)
      }, error = function(e) {
        # Optional: log the error if needed
        message("Error during session cleanup: ", e$message)
      })
    }
  })
  
  
  observeEvent(input$show_upload_instructions, {
    showModal(modalDialog(
      title = "Model File Upload Instructions",
      includeMarkdown("helper_functions/file_upload_instructions.Rmd"),
      footer = actionButton("open_model_upload", "Back to the model", class = "btn-primary"),
      size = "l"
    ))
  })
  
  
  rv <- reactiveValues(
    current_model = NULL,
    saved_model_code = NULL,
    saved_model = NULL,
    model_name = NULL,
    uploaded_model_name = NULL,
    model_compile_error = NULL,
    temp_model_dir = NULL,
    uploaded_files = NULL
  )
  
  output$current_model_display <- renderUI({
    if (is.null(rv$saved_model_code)) {
      return(p(class = "help-block mb-2", "Upload an mrgsolve or NONMEM model to use it here."))
    }
    div(
      class = "d-flex justify-content-between align-items-center mb-2",
      span(class = "fw-semibold", rv$uploaded_model_name),
      actionButton("remove_current_model", "Remove", class = "btn-quiet is-delete")
    )
  })
  
  observeEvent(input$open_model_upload, {
    showModal(model_UI())
  })
  
  output$pk_model_stat <- render_gt({
    model_parameter_verrest()
  })
  
  observeEvent(input$show_model_parameters, {
    showModal(modalDialog(
      title = "Model parameters",
      gt_output("pk_model_stat"),
      size = "l", easyClose = TRUE, footer = modalButton("Close")
    ))
  })
  
  observeEvent(input$remove_current_model, {
    # Comprehensive model reset with detailed logging
    tryCatch({
      # Reset all model-related reactive values
      rv$saved_model <- NULL
      rv$model_name <- NULL
      rv$uploaded_model_name <- NULL
      rv$saved_model_code <- NULL
      rv$current_model <- NULL
      rv$model_compile_error <- NULL
      rv$uploaded_files <- NULL
      
      # Clean up any lingering temporary directories
      if (!is.null(rv$temp_model_dir) && dir.exists(rv$temp_model_dir)) {
        unlink(rv$temp_model_dir, recursive = TRUE)
        rv$temp_model_dir <- NULL
      }
      
      # Reset UI elements
      updateSelectInput(session, "model", selected = "L. Verrest (2023)")
      
      # Enhanced notification
      showNotification(
        "Model and associated files have been completely removed", 
        type = "message", 
        duration = 3
      )
    }, error = function(e) {
      showNotification(
        paste("Error removing model:", e$message), 
        type = "error", 
        duration = 5
      )
    })
  })
  
  observeEvent(input$viewModel, {
    shiny::req(input$pk_model_file)
    shiny::req(input$file_type == "mrgsolve")
    
    if (input$file_type != "mrgsolve") {
      showNotification(
        "Error: Selected file type does not match the uploaded file. Please choose 'NONMEM' for NONMEM files.",
        type = "error",
        duration = 5
      )
      updateSelectInput(session, "file_type", selected = "nonmem")
      return()
    }
    
    tryCatch({
      model_path <- input$pk_model_file$datapath
      
      file_ext <- tools::file_ext(input$pk_model_file$name)
      allowed_extensions <- "cpp"
      
      if (!(tolower(file_ext) %in% allowed_extensions)) {
        showNotification(
          paste("Invalid file type. Please upload a .cpp file for mrgsolve models."),
          type = "error",
          duration = 5
        )
        return()
      }
      
      model_code <- readLines(model_path, warn = FALSE)
      model_code <- paste(model_code, collapse = "\n")
      
      updateAceEditor(session, "modelCodeEditor", value = model_code)
      
      showNotification(
        "Model file successfully loaded",
        type = "message",
        duration = 3
      )
    }, error = function(e) {
      showNotification(
        paste("Error reading model file:", e$message),
        type = "error",
        duration = 5
      )
    })
  })
  
  
  observeEvent(input$convertModel, {
    shiny::req(input$pk_model_file)
    shiny::req(input$file_type == "nonmem")
    
    # Create a temporary directory for this model
    temp_model_dir <- create_temp_model_dir()
    
    # Copy all uploaded files to the temporary directory
    file.copy(
      from = input$pk_model_file$datapath, 
      to = file.path(temp_model_dir, input$pk_model_file$name)
    )
    
    tryCatch({
      # Use the robust conversion function
      converted_file <- convert_nonmem_model(input$pk_model_file, temp_model_dir)
      
      # Read the generated mrgsolve code
      mrgsolve_code <- readLines(converted_file, warn = FALSE)
      
      # Update the code editor with the translated mrgsolve code
      updateAceEditor(session, "modelCodeEditor", 
                      value = paste(mrgsolve_code, collapse = "\n"),
                      mode = "c_cpp")
      
      # Store the temporary directory and files
      rv$temp_model_dir <- temp_model_dir
      rv$uploaded_files <- input$pk_model_file
      
      # Show success notification
      showNotification(
        "NONMEM model successfully translated to mrgsolve!", 
        type = "message", 
        duration = 3
      )
    }, error = function(e) {
      # Enhanced error handling
      showNotification(
        paste("Translation failed:", conditionMessage(e)), 
        type = "error", 
        duration = 6
      )
      
      # Clean up the temporary directory
      unlink(temp_model_dir, recursive = TRUE)
    })
  })
  
  output$downloadModel <- downloadHandler(
    filename = function() {
      paste0("model_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".cpp")
    },
    content = function(file) {
      writeLines(input$modelCodeEditor, file)
    }
  )
  
  observeEvent(input$saveModel, {
    shiny::req(input$modelCodeEditor)
    
    tryCatch({
      # Create a temporary file to save the model
      temp_model_file <- tempfile(fileext = ".cpp")
      writeLines(input$modelCodeEditor, temp_model_file)
      
      
      # Save the model details
      rv$saved_model_code <- temp_model_file
      rv$uploaded_model_name <- paste("Saved", format(Sys.time(), "%Y-%m-%d %H:%M"))
      
      # Update UI
      updateSelectInput(session, "model", selected = "Upload Own Model")
      
      # Show success notification
      showNotification("Model saved successfully", 
                       type = "message", 
                       duration = 3)
      
      # Remove the modal
      removeModal()
    }, error = function(e) {
      showNotification(
        paste("Saving error:", conditionMessage(e)), 
        type = "error", 
        duration = 6
      )
    })
  })
  
  model <- eventReactive(
    eventExpr = {
      if (input$model %in% c("L. Verrest (2023)", "Chu, W.-Y. (2024)")) {
        list(input$model, input$IIV, input$RUV, input$go_button)
      } else if (input$model == "Upload Own Model") {
        list(input$model, rv$saved_model_code, input$go_button)
      }
    },
    valueExpr = {
      # Clear previous error
      rv$model_compile_error <- NULL
      
      tryCatch({
        # Validate input
        if (is.null(input$model) || input$model == "") {
          stop("No model selected. Please select a model.")
        }
        
        # Process based on model type
        if (input$model == "L. Verrest (2023)") {
          
          mod_MF_pk <- load_predefined_model(
            model_name = "L. Verrest (2023)",
            model_path = "helper_functions/Verrest_pk_model.cpp",
            include_iiv = input$IIV,
            include_ruv = input$RUV
          )
          
          rv$model_name <- "L. Verrest (2023)"
          rv$saved_model <- mod_MF_pk
          
        } else if (input$model == "Chu, W.-Y. (2024)") {
          
          mod_MF_pk <- load_predefined_model(
            model_name = "Chu, W.-Y. (2024)",
            model_path = "helper_functions/wendysmodel_VL.cpp",
            include_iiv = input$IIV,
            include_ruv = input$RUV
          )
          
          rv$model_name <- "Chu, W.-Y. (2024)"
          rv$saved_model <- mod_MF_pk
          
        } else if (input$model == "Upload Own Model") {
          
          # Validate uploaded model
          if (is.null(rv$saved_model_code) || rv$saved_model_code == "") {
            stop("No model uploaded. Please upload a model first.")
          }
          
          # Check if file exists
          if (!file.exists(rv$saved_model_code)) {
            stop("Uploaded model file not found. Please re-upload the model.")
          }
          
          own_model <- mread(rv$saved_model_code)
          rv$model_name <- "Uploaded Custom Model"
          rv$saved_model <- own_model
          loadso(own_model)
          
        } else {
          stop(paste("Unknown model type:", input$model))
        }
        
        # Return the model
        return(rv$saved_model)
        
      }, error = function(e) {
        # Store compilation error
        error_msg <- conditionMessage(e)
        rv$model_compile_error <- error_msg
        
        # Show error notification
        showNotification(
          paste("Model error:", error_msg), 
          type = "error", 
          duration = 8
        )
        
        # Log error for debugging
        cat("Model compilation error:", error_msg, "\n")
        
        return(NULL)
      })
    }
  )
  
  
  ################################
  ####    dosing strategy     ####
  ################################
  regimen_data <- regimen_server("regimen")
  
  
  # Check the setup before a run, then simulate and open the results
  run_request <- reactiveVal(0)
  
  setup_signature <- reactive({
    list(
      population = population_version(),
      model = list(input$model, input$IIV, input$RUV, rv$saved_model_code),
      settings = list(input$weight, input$custom_limit,
                      if (isTRUE(input$custom_limit)) list(input$upp_limit, input$lower_limit),
                      input$End_sim, input$delta_sim),
      regimens = unname(regimen_data$regimens())
    )
  })
  
  observeEvent(input$run_model, {
    regimens <- regimen_data$regimens()
    
    problem <- if (!population_ready()) {
      "Load a population first."
    } else if (length(regimens) == 0) {
      "Add at least one regimen first."
    } else if (!isTRUE(input$weight > 0)) {
      "Enter the highest weight to include in the analysis settings."
    } else if (!isTRUE(input$End_sim > 0) || !isTRUE(input$delta_sim > 0)) {
      "Enter the simulation time and time step in the analysis settings."
    } else if (min(data()$WHO_data_HT_WT_FFM$WT) >= input$weight) {
      paste0("Nobody in this population weighs less than ", input$weight,
             " kg. Raise the weight limit in the analysis settings.")
    } else {
      durations <- vapply(regimens, function(r) {
        course <- function(dose) if (is.null(dose)) 0 else dose$frequency * dose$interval / 24
        course(r$maintenance_dose) + course(r$loading_dose)
      }, numeric(1))
      if (max(durations) > input$End_sim) {
        paste0("The longest regimen lasts ", max(durations), " days, but the simulation stops at day ",
               input$End_sim, ". Raise it under Simulation time.")
      }
    }
    
    if (!is.null(problem)) {
      showNotification(problem, type = "warning", duration = 8)
      return()
    }
    
    if (is.null(model())) return()
    
    run_request(run_request() + 1)
    finished <- tryCatch(
      !is.null(combined_regimens()),
      error = function(e) {
        showNotification(paste("The simulation stopped.", conditionMessage(e)),
                         type = "error", duration = 12)
        FALSE
      }
    )
    
    if (!finished) {
      results_info(NULL)
      return()
    }
    
    results_info(list(
      mode = regimens[[1]]$optimization_mode,
      regimens = regimens,
      signature = setup_signature(),
      auc_limit = upper_ci_obs_AUC,
      tec90_limit = lower_ci_obs_TOEC90,
      custom_limit = isTRUE(input$custom_limit) && !(is.na(input$upp_limit) && is.na(input$lower_limit)),
      max_weight = input$weight,
      n = sum(floor(data()$WHO_data_HT_WT_FFM$WT) < input$weight),
      # Kept for the downloads, which describe this run even if the setup changes
      population = data()$WHO_data_HT_WT_FFM,
      time = Sys.time(),
      settings = list(
        population = population_name(),
        population_limits = population_limits(),
        model = if (input$model == "Upload Own Model") rv$uploaded_model_name else input$model,
        iiv = if (input$model != "Upload Own Model") input$IIV,
        ruv = if (input$model != "Upload Own Model") input$RUV,
        end = input$End_sim,
        delta = input$delta_sim
      )
    ))
    go_to("results")
  })
  
  combined_regimens <- eventReactive(run_request(), {
    shiny::req(run_request() > 0)
    withProgress(message = "Running the simulation", value = 0.1, detail = "Exposure limits", {
    # Get all saved regimens
    all_regimens <- regimen_data$regimens()
    
    regimen_list <- list()
    
    
    first_regimen <- all_regimens[[1]]  
    
    # Extract maintenance dose frequency and interval
    mainta_freq <- first_regimen$maintenance_dose$frequency
    mainta_interval <- first_regimen$maintenance_dose$interval
    include_adherence <- isTRUE(first_regimen$include_adherence)
    
    
    ref_data <- create_allom_dataset(
      data = data()$WHO_data_HT_WT_FFM,
      model = model(),
      weight = input$weight,
      seed = 9119,
      use_loading_dose = FALSE,
      fixed_load_dose = NULL,
      load_freq = NULL,
      load_interval = NULL,
      main_freq = mainta_freq,
      main_interval = mainta_interval,
      weight_bands = NULL, 
      type = "ref",
      TSWITCH_val = 0,
      upper = NULL,
      lower = NULL,
      end = input$End_sim,
      delta = input$delta_sim,
      mode = "defulat",
      adherence = include_adherence,
      # The reference run counts tablets with the strengths available today
      dose_strength = NA)
    
    
    
    
    upper_ci_obs_AUC_ref <- ref_data$upper_ci_obs_AUC
    lower_ci_obs_TOEC90_ref <- ref_data$lower_ci_obs_TOEC90
    # ref_sumplot <- ref_data$sumplot
    
    assign ("upper_ci_obs_AUC", if (!is.na(input$upp_limit) && input$custom_limit) {
      input$upp_limit
    } else {
      upper_ci_obs_AUC_ref  # Use stored reactive value if available
    }, envir = .GlobalEnv)
    
    assign("lower_ci_obs_TOEC90", if (!is.na(input$lower_limit) && input$custom_limit) {
      input$lower_limit
    } else {
      lower_ci_obs_TOEC90_ref  # Use stored reactive value if available
    }, envir = .GlobalEnv)
    # 
    # assign("upper_ci_obs_AUC", upper_ci_obs_AUC, envir = .GlobalEnv)
    # assign("lower_ci_obs_TOEC90", lower_ci_obs_TOEC90, envir = .GlobalEnv)
    # assign("ref_data", ref_sumplot, envir = .GlobalEnv)
    
    
    # Iterate over each saved regimen
    for (regimen_name in names(all_regimens)) {
      incProgress(0.85 / length(all_regimens), detail = regimen_name)
      
      current_regimen <- all_regimens[[regimen_name]]
      regimen_label <- current_regimen$name  # Ensure this is the correct field
      
      all_regimens <- regimen_data$regimens()
      


      # Extract values for current regimen
      dosing_strategy <- current_regimen$strategy
      use_loading_dose <- !is.null(current_regimen$loading_dose)
      loading_dose_fixed <- current_regimen$loading_dose$fixed_dose
      loading_freq <- ifelse(use_loading_dose, current_regimen$loading_dose$frequency, 0)
      loading_interval <- ifelse(use_loading_dose, current_regimen$loading_dose$interval, 0)
      maint_freq <- current_regimen$maintenance_dose$frequency
      maint_interval <- current_regimen$maintenance_dose$interval
      weight_bands <- current_regimen$loading_dose$weight_bands
      custom_doses <- current_regimen$custom_doses
      include_adherence <- isTRUE(current_regimen$include_adherence)
      custom_strength <- current_regimen$custom_dose_strength
      
      
      # Generate regimen based on dosing strategy
      generated_regimen <- switch(dosing_strategy,
                                  "Allometric_FFM" = create_allom_dataset(
                                    data = data()$WHO_data_HT_WT_FFM,
                                    model = model(),
                                    weight = input$weight,
                                    seed = 9119,
                                    use_loading_dose = use_loading_dose,
                                    fixed_load_dose = loading_dose_fixed,
                                    load_freq = loading_freq,
                                    load_interval = loading_interval,
                                    main_freq = maint_freq,
                                    main_interval = maint_interval,
                                    weight_bands = weight_bands,
                                    type = "calc",
                                    TSWITCH_val = 0,
                                    upper = upper_ci_obs_AUC,
                                    lower = lower_ci_obs_TOEC90,
                                    end = input$End_sim,
                                    delta = input$delta_sim,
                                    mode = "defulat",
                                    adherence = include_adherence,
                                    dose_strength = custom_strength),
                                  "Conventional" = create_lin_dataset(
                                    data = data()$WHO_data_HT_WT_FFM,
                                    model = model(),
                                    weight = input$weight,
                                    seed = 9119,
                                    use_loading_dose = use_loading_dose,
                                    fixed_load_dose = loading_dose_fixed,
                                    load_freq = loading_freq,
                                    load_interval = loading_interval,
                                    main_freq = maint_freq,
                                    main_interval = maint_interval,
                                    weight_bands = weight_bands,
                                    TSWITCH_val = 0,
                                    upper = upper_ci_obs_AUC,
                                    lower = lower_ci_obs_TOEC90,
                                    end = input$End_sim,
                                    delta = input$delta_sim,
                                    mode = "defulat",
                                    adherence = include_adherence,
                                    dose_strength = custom_strength),
                                  "Allometric_WB" = create_allometric_WB_dosing(
                                    data = data()$WHO_data_HT_WT_FFM,
                                    model = model(),
                                    weight = input$weight,
                                    seed = 9119,
                                    use_loading_dose = use_loading_dose,
                                    fixed_load_dose = loading_dose_fixed,
                                    load_freq = loading_freq,
                                    load_interval = loading_interval,
                                    main_freq = maint_freq,
                                    main_interval = maint_interval,
                                    weight_bands = weight_bands,
                                    TSWITCH_val = 0,
                                    upper = upper_ci_obs_AUC,
                                    lower = lower_ci_obs_TOEC90,
                                    end = input$End_sim,
                                    delta = input$delta_sim,
                                    mode = "defulat", 
                                    adherence = include_adherence,
                                    dose_strength = custom_strength),
                                  "costum_allometric_WB" = create_costum_allometric_WB_dosing(
                                    data = data()$WHO_data_HT_WT_FFM,
                                    model = model(),
                                    custom_doses = custom_doses,
                                    weight = input$weight,
                                    seed = 9119,
                                    use_loading_dose = use_loading_dose,
                                    fixed_load_dose = loading_dose_fixed,
                                    load_freq = loading_freq,
                                    load_interval = loading_interval,
                                    main_freq = maint_freq,
                                    main_interval = maint_interval,
                                    weight_bands_load = weight_bands,
                                    TSWITCH_val = 0,
                                    upper_limit = upper_ci_obs_AUC,
                                    lower_limit = lower_ci_obs_TOEC90,
                                    end = input$End_sim,
                                    delta = input$delta_sim,
                                    mode = "defulat",
                                    adherence = include_adherence,
                                    dose_strength = custom_strength),
                                  "Custom_schedule" = create_flexible_schedule(
                                    data = data()$WHO_data_HT_WT_FFM,
                                    model = model(),
                                    custom_schedule = current_regimen$custom_schedule,
                                    weight = input$weight,
                                    seed = 9119,
                                    TSWITCH_val = 0,
                                    upper = upper_ci_obs_AUC,
                                    lower = lower_ci_obs_TOEC90,
                                    end = input$End_sim,
                                    delta = input$delta_sim,
                                    mode = "defulat",
                                    adherence = include_adherence,
                                    dose_strength = custom_strength
                                  ))
      
      # Add the generated regimen to the list with its name
      # regimen_list[["Reference"]] <- ref_data
      regimen_list[[regimen_label]] <- generated_regimen
    }
    regimen_list
    })
  })
  
  # Keep the regimens that were being inspected when the comparison is run again
  observeEvent(results_info(), {
    regimens <- names(results_info()$regimens)
    keep <- function(current, default) if (isTRUE(current %in% regimens)) current else default
    
    updateSelectInput(session, "select_sum_plot", choices = regimens,
                      selected = keep(input$select_sum_plot, regimens[min(2, length(regimens))]))
    updateSelectInput(session, "select_sum_plot_ref", choices = regimens, selected = regimens[1])
  })
  
  # Downloads of the last run
  export_name <- function(name, extension) {
    paste0("MiltSim_", name, "_", format(results_info()$time, "%Y%m%d_%H%M"), ".", extension)
  }
  
  output$download_all <- downloadHandler(
    filename = function() export_name("results", "zip"),
    content = function(file) {
      withProgress(message = "Preparing the files", {
        write_export_zip(combined_regimens(), results_info(), file, progress = function(label) {
          incProgress(1 / (length(export_files) + 1), detail = label)
        })
      })
    },
    contentType = "application/zip"
  )
  outputOptions(output, "download_all", suspendWhenHidden = FALSE)
  
  lapply(names(export_files), function(name) {
    id <- paste0("download_", name)
    output[[id]] <- downloadHandler(
      filename = function() export_name(name, "csv"),
      content = function(file) write_export(name, combined_regimens(), results_info(), file),
      contentType = "text/csv"
    )
    outputOptions(output, id, suspendWhenHidden = FALSE)
  })
  
  # The regimen shown in the detail tabs
  selected_regimen <- reactive({
    shiny::req(results_info(), input$select_sum_plot)
    regimen <- combined_regimens()[[input$select_sum_plot]]
    shiny::req(regimen)
    regimen
  })
  
  reference_regimen <- reactive({
    shiny::req(results_info(), input$select_sum_plot_ref)
    regimen <- combined_regimens()[[input$select_sum_plot_ref]]
    shiny::req(regimen)
    regimen
  })
  
  # Strip under the navigation bar
  output$setup_strip <- renderUI({
    n_regimens <- length(regimen_data$regimens())
    model_label <- switch(input$model,
                          "L. Verrest (2023)" = "Verrest et al. 2023",
                          "Chu, W.-Y. (2024)" = "Chu et al. 2024",
                          if (is.null(rv$saved_model_code)) "None uploaded" else "My own model")
    results <- if (is.null(results_info())) {
      list("Not run yet", "todo")
    } else if (!identical(results_info()$signature, setup_signature())) {
      list("Settings changed, run again", "stale")
    } else {
      list("Up to date", "done")
    }
    
    div(
      class = "setup-strip",
      div(
        class = "setup-strip-inner",
        if (population_ready()) {
          setup_item("Population", paste(format(nrow(data()$WHO_data_HT_WT_FFM), big.mark = ","), "individuals"))
        } else {
          setup_item("Population", "Not loaded", "todo")
        },
        setup_item("Model", model_label, if (model_label == "None uploaded") "todo" else "done"),
        if (n_regimens > 0) {
          setup_item("Regimens", paste0(n_regimens, ", reference ", regimen_data$regimens()[[1]]$name))
        } else {
          setup_item("Regimens", "None added", "todo")
        },
        setup_item("Results", results[[1]], results[[2]])
      )
    )
  })
  
  output$stale_note <- renderUI({
    shiny::req(results_info())
    if (identical(results_info()$signature, setup_signature())) return(NULL)
    div(class = "ms-note is-warning", icon("triangle-exclamation"),
        "You changed the setup after this run. These results show the earlier settings until you run the simulation again.")
  })
  
  output$result_figures <- renderUI({
    info <- shiny::req(results_info())
    source <- if (info$custom_limit) {
      "Includes custom limits"
    } else if (isTRUE(info$regimens[[1]]$include_adherence)) {
      "From FFM dosing on the reference schedule, with missed doses"
    } else {
      "From FFM dosing on the reference schedule"
    }
    div(
      class = "kpi-row",
      kpi("Upper target, AUC", info$auc_limit, "mg\u00b7day/L", source),
      kpi("Lower target, T>EC90", info$tec90_limit, "days", source),
      kpi("Individuals simulated", format(info$n, big.mark = ","), note = paste("Below", info$max_weight, "kg")),
      kpi("Analysis type", tags$small(mode_labels[[info$mode]]))
    )
  })
  
  output$candidate_dose_note <- renderUI({
    info <- shiny::req(results_info())
    regimen <- info$regimens[[shiny::req(input$select_sum_plot)]]
    if (!isTRUE(regimen$custom_doses$num_flags > 1)) return(NULL)
    div(class = "ms-note", icon("circle-info"),
        "This regimen tests several candidate doses per weight band. The charts and statistics here combine all of them, ",
        "while the target attainment and the dose table use the selected dose.")
  })
  
  #####################################
  ####    target attainment plot   ####
  #####################################
  
  
  output$target_attainment_plot <- renderPlotly({
    shiny::req(results_info())
    plot_attainment(combined_regimens())
  })
  
  
  output$proposed_doses <- renderUI({
    doses <- selected_regimen()$DOSE_summary
    
    if (is.null(doses)) {
      return(p(class = "mb-0", "This strategy sets the dose for each individual, so there is no single dose per weight band. ",
               "Regimens based on weight bands show their doses here."))
    }
    
    doses <- as.data.frame(doses)
    bands <- as.character(doses[[1]])
    bands[is.na(bands)] <- "Outside the weight bands"
    # Order by the first number in the label, with "< 6 kg" first
    band_start <- ifelse(startsWith(bands, "<"), -1, suppressWarnings(as.numeric(str_extract(bands, "[0-9.]+"))))
    rows <- order(band_start)
    flexible <- results_info()$regimens[[input$select_sum_plot]]$strategy == "Custom_schedule"
    
    div(
      class = "ms-table-wrap",
      tags$table(
        class = "ms-table", style = "max-width: 420px;",
        tags$thead(tags$tr(
          tags$th("Weight band"),
          tags$th(if (flexible) "Highest daily dose (mg)" else "Dose (mg)")
        )),
        tags$tbody(lapply(rows, function(i) {
          tags$tr(tags$td(sub("^0", "", gsub(" 0", " ", bands[i]))), tags$td(class = "num", doses[[2]][i]))
        }))
      )
    )
  })
  
  
  #####################################
  ####        pk profile plot      ####
  #####################################
  
  filter_labels <- c("WT" = "Weight (kg)", "AGE" = "Age (years)",
                     "CL" = "Clearance", "V" = "Volume of distribution")
  
  # Reactive values to store filter settings
  filter_settings <- reactiveValues(
    filter_type = NULL,
    min_val = NULL,
    max_val = NULL
  )
  
  observeEvent(input$customize_filter, {
    available <- filter_labels[names(filter_labels) %in% names(selected_regimen()$pk_model_output)]
    showModal(modalDialog(
      title = "Filter individuals",
      p("Show the concentration profile for part of the population."),
      selectInput("filter_type", "Filter by", choices = setNames(names(available), available),
                  selected = filter_settings$filter_type, width = "100%"),
      div(
        class = "two-cols",
        numericInput("min_val", "Above", value = if (is.null(filter_settings$min_val)) NA else filter_settings$min_val, min = 0),
        numericInput("max_val", "Below", value = if (is.null(filter_settings$max_val)) NA else filter_settings$max_val, min = 0)
      ),
      easyClose = TRUE,
      footer = tagList(
        if (!is.null(filter_settings$filter_type)) {
          actionButton("clear_filter", "Clear filter", class = "btn-light me-auto")
        },
        modalButton("Cancel"),
        actionButton("apply_filter", "Apply filter", class = "btn-primary")
      )
    ))
  })
  
  observeEvent(input$clear_filter, {
    filter_settings$filter_type <- NULL
    filter_settings$min_val <- NULL
    filter_settings$max_val <- NULL
    removeModal()
  })
  
  observeEvent(input$apply_filter, {
    if (!isTRUE(input$min_val >= 0) || !isTRUE(input$max_val > input$min_val)) {
      showNotification("Enter two values, with the second one higher than the first.", type = "error")
      return()
    }
    
    filter_settings$filter_type <- input$filter_type
    filter_settings$min_val <- input$min_val
    filter_settings$max_val <- input$max_val
    removeModal()
  })
  
  output$filter_label <- renderUI({
    shiny::req(filter_settings$filter_type)
    span(class = "tag tag-comparator me-2",
         paste0(filter_labels[[filter_settings$filter_type]], ": ",
                filter_settings$min_val, " to ", filter_settings$max_val))
  })
  
  output$pk_profiles_plot <- renderPlotly({
    regimen <- selected_regimen()
    pk_profile_data <- regimen$pk_model_output
    
    # Apply filter if filter_type is set
    if (!is.null(filter_settings$filter_type)) {
      filter_column <- filter_settings$filter_type
      shiny::validate(shiny::need(filter_column %in% names(pk_profile_data),
                                  "This model does not report the filtered value. Clear the filter to see the profile."))
      pk_profile_data <- pk_profile_data[
        pk_profile_data[[filter_column]] > filter_settings$min_val &
          pk_profile_data[[filter_column]] < filter_settings$max_val, ]
      shiny::validate(shiny::need(nrow(pk_profile_data) > 0,
                                  "No individuals match the filter. Widen or clear it."))
    }
    
    pk_profile_data <- pk_profile_data %>%
      group_by(TIME) %>%
      summarise(
        median = median(CONC_CENT, na.rm = TRUE),
        p5 = quantile(CONC_CENT, 0.05, na.rm = TRUE),
        p95 = quantile(CONC_CENT, 0.95, na.rm = TRUE)) %>%
      mutate(TIME = TIME / 24)
    
    colors <- regimen_colors(names(combined_regimens()))
    plot_pk_profile(pk_profile_data, regimen$treatment_duration, colors[[input$select_sum_plot]])
  })
  
    output$pk_stat <- render_gt({
      regimen <- selected_regimen()
      range_type <- shiny::req(input$Range_type)
      
      pk_statistic <- pk_summary(regimen$pk_model_output, regimen$treatment_duration, range_type)
      
      pk_statistic <- pk_statistic %>% as.data.frame()
      
      
      column_names <- colnames(pk_statistic)
      
      range_label <- switch(
        range_type,
        "IQR" = "interquartile range",
        "perc_95" = "5th–95th percentile"
      )
      
      extracted_numbers <- str_extract(column_names, "\\d+")
      
      # Convert the extracted numbers to numeric
      extracted_numbers <- as.numeric(extracted_numbers)
      
      pk_statistic <- pk_statistic %>%
        rename_with(~ paste0("Children (", extracted_numbers [2] , ")"), .cols = starts_with("Children")) %>%
        rename_with(~ paste0("Adults (", extracted_numbers [3], ")"), .cols = starts_with("Adults")) %>%
        rename_with(~ paste0("Total (", extracted_numbers [4], ")"), .cols = starts_with("Total"))
      
      pk_statistic <- pk_statistic %>%
        gt() %>%
        # Add a title and subtitle
        tab_header(
          title = md(paste0(
            "**Miltefosine Exposure, Median (",
            range_label,
            ")**")),
          subtitle = md(paste0(
            "Summary of exposure parameters for the **",
            input$select_sum_plot,
            "** dosing regimen"
          ))
        ) %>%
        # Add a footnote explaining abbreviations
        tab_footnote(
          footnote = md(paste0(
            "Data are presented as median (selected range). Abbreviations: **AUC0_D14**, ",
            "area under the concentration-time curve from day 0 to day 14; ",
            "**AUC0_EOT**, area under the concentration-time curve until the end of treatment; ",
            "**Cmax**, maximum observed concentration; **T>EC90**, ",
            "time above the EC90 value (10.6 mg/L); ",
            "**TEC90**, time point at which the concentration first reaches the EC90 value; ",
            "**Tmax**, time to reach maximum concentration."
          )),
          locations = cells_title(groups = "subtitle")
        ) %>%
        tab_footnote(
          footnote = "Children: under 12 years; adults: 12 years and older.",
          locations = cells_column_labels(columns = starts_with("Children"))
        ) %>%
        tab_footnote(
          footnote = "Children: under 12 years; adults: 12 years and older.",
          locations = cells_column_labels(columns = starts_with("Adults"))
        ) %>%
        # Apply custom styling for a professional look
        tab_options(
          table.font.size = px(14),
          table.font.color = chart_ink,
          heading.align = "left",
          heading.title.font.size = px(15),
          heading.subtitle.font.size = px(13),
          column_labels.font.weight = "600",
          table.border.top.style = "none",
          table.border.bottom.style = "none",
          data_row.padding = px(8)
        ) %>%
        # Add alignment and format
        cols_align(align = "center", columns = -1) %>%
        cols_align(align = "left", columns = 1) %>%
        fmt_markdown(columns = everything())
      
      return(pk_statistic)
    })
    
  ###########################
  ###   Summary Table     ###
  ###########################
  
  output$combined_output <- renderUI({
    info <- shiny::req(results_info())
    data_frames <- combined_regimens()
    summary <- attainment_summary(data_frames, info$mode)
    colors <- regimen_colors(names(data_frames))
    shortening <- info$mode == "treatment_shortening"
    
    div(
      class = "ms-table-wrap",
      tags$table(
        class = "ms-table",
        tags$thead(tags$tr(
          tags$th("Regimen"),
          tags$th(paste0("T>EC90 at least ", info$tec90_limit, " days")),
          tags$th(paste0("AUC no higher than ", info$auc_limit, " mg\u00b7day/L")),
          if (shortening) tags$th("EC90 reached by day 9.2")
        )),
        tags$tbody(lapply(seq_len(nrow(summary)), function(i) {
          name <- summary$regimen[i]
          tags$tr(
            tags$td(
              span(class = "swatch", style = paste0("background: ", colors[[name]])),
              span(class = "regimen-name", name),
              if (i == 1) span(class = "tag tag-reference", "Reference"),
              div(class = "regimen-meta", strategy_labels[[info$regimens[[name]]$strategy]])
            ),
            tags$td(pct_bar(summary$tec90[i], colors[[name]])),
            tags$td(pct_bar(summary$auc[i], colors[[name]])),
            if (shortening) tags$td(pct_bar(summary$onset[i], colors[[name]]))
          )
        }))
      )
    )
  })
  
  
  exposure_metrics <- reactive({
    if (results_info()$mode == "treatment_shortening") c("AUC", "TEC90", "T_EC90") else c("AUC", "TEC90")
  })
  
  output$sum_plot_ui <- renderUI({
    shiny::req(results_info())
    plotOutput("sum_plot", height = paste0(320 * length(exposure_metrics()), "px"))
  })
  
  output$sum_plot <- renderPlot({
    target_attainment_sumplots(
      ref_data = reference_regimen()$sumplot,
      binned_df = selected_regimen()$sumplot,
      limits = c(AUC = results_info()$auc_limit, TEC90 = results_info()$tec90_limit, T_EC90 = 9.175),
      metrics = exposure_metrics()
    )
  }, res = 96)
  
  output$attainment_caption <- renderUI({
    shiny::req(results_info(), input$select_sum_plot, input$select_sum_plot_ref)
    p(class = "caption",
      "Boxes show ", tags$b(input$select_sum_plot), " without outliers. The grey area is the range of ",
      tags$b(input$select_sum_plot_ref), " (Tukey whiskers) and the dashed line is the target. ",
      "Numbers above the boxes are individuals per weight.")
  })
  
  ###########################
  ###   Pharmacodynamics  ###
  ###########################
  output$hazard_sumplot <- renderPlot({
    plot_hazard(selected_regimen()$sumplot, reference_regimen()$sumplot)
  }, res = 96)
  
  output$hazard_caption <- renderUI({
    shiny::req(results_info(), input$select_sum_plot, input$select_sum_plot_ref)
    p(class = "caption",
      "Boxes show ", tags$b(input$select_sum_plot), " without outliers. The grey area is the range of ",
      tags$b(input$select_sum_plot_ref), " (Tukey whiskers).")
  })
  
  
  ##############################
  ###  Sensitivity Analysis  ###
  ##############################
  
  
  model_sens <- eventReactive(input$model_sens, {
    shiny::req(input$model_sens)
    input$model_sens
    if (input$model_sens == "L. Verrest (2023)") {
      mod_MF_pk <- mread("helper_functions/Verrest_pk_model.cpp")
      loadso(mod_MF_pk)  
    } else if (input$model_sens == "Upload Own Model") {
      shiny::req(input$pk_model_file_sens)
      model_path <- input$pk_model_file_sens$datapath
      own_model <- mread(model_path)
      loadso(own_model)
    } else {
      NA
    }
  })
  
  regimen_data_sens <- regimen_server_sens("regimen_sens")
  
  combined_regimens_sens <- eventReactive(input$run_sens, {
    shiny::req(input$weight_sens)
    # Get the single saved regimen
    current_regimen <- regimen_data_sens$get_regimen()
    
    validate(
      need(!is.null(input$weight_sens), "Please enter a weight value."))
    
    if (is.null(current_regimen)) {
      showNotification("No regimen found. Please add a regimen before running the model.", type = "warning")
      return(NULL)
    }
    regimen_list <- list()
    
    
    # Extract maintenance dose frequency and interval from the single regimen
    mainta_freq <- current_regimen$maintenance_dose$frequency
    mainta_interval <- current_regimen$maintenance_dose$interval
    
    
    ref_data_sens <- create_allom_dataset(
      data = data()$WHO_data_HT_WT_FFM,
      model = model_sens(),
      weight = input$weight_sens,
      seed = 9119,
      use_loading_dose = FALSE,
      fixed_load_dose = NULL,
      load_freq = NULL,
      load_interval = NULL,
      main_freq = mainta_freq,
      main_interval = mainta_interval,
      weight_bands = NULL, 
      type = "ref", 
      TSWITCH_val = 0,
      upper = NULL,
      lower = NULL,
      end = 200,
      delta = 12,
      mode = "defult")
    
    
    upper_ci_obs_AUC_ref <- ref_data_sens$upper_ci_obs_AUC
    lower_ci_obs_TOEC90_ref <- ref_data_sens$lower_ci_obs_TOEC90
    
    assign("upper_ci_obs_AUC_sens", if (!is.na(input$upp_limit_sens) && input$custom_limit_sens) {
      input$upp_limit_sens
    } else {
      upper_ci_obs_AUC_ref  # Use stored reactive value if available
    }, envir = .GlobalEnv)
    
    assign("lower_ci_obs_TOEC90_sens", if (!is.na(input$lower_limit_sens) && input$custom_limit_sens) {
      input$lower_limit_sens
    } else {
      lower_ci_obs_TOEC90_ref  # Use stored reactive value if available
    }, envir = .GlobalEnv)
    
    
    
    # Process the single regimen
    regimen_label <- current_regimen$name
    
    # Extract values for current regimen
    dosing_strategy <- current_regimen$strategy
    use_loading_dose <- !is.null(current_regimen$loading_dose)
    loading_dose_fixed <- if(use_loading_dose) current_regimen$loading_dose$fixed_dose else NULL
    loading_freq <- if(use_loading_dose) current_regimen$loading_dose$frequency else 0
    loading_interval <- if(use_loading_dose) current_regimen$loading_dose$interval else 0
    maint_freq <- current_regimen$maintenance_dose$frequency
    maint_interval <- current_regimen$maintenance_dose$interval
    weight_bands <- if(use_loading_dose) current_regimen$loading_dose$weight_bands else NULL
    custom_doses <- current_regimen$custom_doses
    
    
    # Generate regimen based on dosing strategy
    generated_regimen <- create_costum_allometric_WB_dosing(
                                  data = data()$WHO_data_HT_WT_FFM,
                                  model = model_sens(),
                                  custom_doses = custom_doses,
                                  weight = input$weight_sens,
                                  seed = 9119,
                                  use_loading_dose = use_loading_dose,
                                  fixed_load_dose = loading_dose_fixed,
                                  load_freq = loading_freq,
                                  load_interval = loading_interval,
                                  main_freq = maint_freq,
                                  main_interval = maint_interval,
                                  weight_bands_load = weight_bands,
                                  TSWITCH_val = 0,
                                  upper_limit = upper_ci_obs_AUC_sens,
                                  lower_limit = lower_ci_obs_TOEC90_sens,
                                  end = 200,
                                  delta = 12,
                                  mode = "defulat")
    

    return(generated_regimen)
  })
  
  
  sens_model <- eventReactive(input$run_sens, {
    shiny::req(combined_regimens_sens())
    shiny::req(input$param_to_analyze)
    shiny::req(input$sensitivity_step)
    
    sens_data <- run_sensitivity_analysis(model_sens(), combined_regimens_sens()$sens_df,
                                          input$param_to_analyze, input$sensitivity_step)
    return(sens_data)
  })
  
  sensitivity_data <- eventReactive(input$run_sens, {
    shiny::req(sens_model())
    
    current_regimen <- regimen_data_sens$get_regimen()
    
    model_data1 <- sens_model()[[paste0(input$param_to_analyze, "_", input$sensitivity_step)]] 
    model_data2 <- sens_model()[[paste0(input$param_to_analyze, "_", "0")]]
    model_data3 <- sens_model()[[paste0(input$param_to_analyze, "_", "-", input$sensitivity_step)]]
    
    if(!is.null(current_regimen$loading_dose)) {
      model_data1 <- model_data1 %>% group_by(ID) %>%
        filter(TIME > 0) %>%
        mutate( AMT = max(AMT))
    } else {
      model_data1 <- model_data1 %>% group_by(ID) %>%
        mutate( AMT = max(AMT))
    }
    
    if(!is.null(current_regimen$loading_dose)) {
      model_data2 <- model_data2 %>% group_by(ID) %>%
        filter(TIME > 0) %>%
        mutate( AMT = max(AMT))
    } else {
      model_data2 <- model_data2 %>% group_by(ID) %>%
        mutate( AMT = max(AMT))
    }
    
    if(!is.null(current_regimen$loading_dose)) {
      model_data3 <- model_data3 %>% group_by(ID) %>%
        filter(TIME > 0) %>%
        mutate( AMT = max(AMT))
    } else {
      model_data3 <- model_data3 %>% group_by(ID) %>%
        mutate( AMT = max(AMT))
    }
    
    
    Allometric_WB_custom_h <- create_bin(model_data1,Time = combined_regimens_sens()$treatment_duration,
                                         input$weight_sens)
    Allometric_WB_custom_n <- create_bin(model_data2, Time = combined_regimens_sens()$treatment_duration,
                                         input$weight_sens)
    Allometric_WB_custom_l <- create_bin(model_data3, Time = combined_regimens_sens()$treatment_duration,
                                         input$weight_sens)
    
    AUC_TOEC90_summary_1 <- AUC_TOEC90_sens(Allometric_WB_custom_h, current_regimen$custom_doses,
                                            upper_ci_obs_AUC_sens, lower_ci_obs_TOEC90_sens)
    AUC_TOEC90_summary_2 <- AUC_TOEC90_sens(Allometric_WB_custom_n, current_regimen$custom_doses,
                                            upper_ci_obs_AUC_sens, lower_ci_obs_TOEC90_sens)
    AUC_TOEC90_summary_3 <- AUC_TOEC90_sens(Allometric_WB_custom_l, current_regimen$custom_doses,
                                            upper_ci_obs_AUC_sens, lower_ci_obs_TOEC90_sens)
    
    DOSE_sum_1 <- AUC_TOEC90_summary_1$DOSE_summary
    DOSE_sum_2 <- AUC_TOEC90_summary_2$DOSE_summary
    DOSE_sum_3 <- AUC_TOEC90_summary_3$DOSE_summary
    
    AUC_TOEC90_summary_1 <- AUC_TOEC90_summary_1$basic_summary
    AUC_TOEC90_summary_2 <- AUC_TOEC90_summary_2$basic_summary
    AUC_TOEC90_summary_3 <- AUC_TOEC90_summary_3$basic_summary 
    
    merged_df <- AUC_TOEC90_summary_1 %>%
      full_join(AUC_TOEC90_summary_2, by = c("BINNED_WT", "BIN", "WT_BAND_Allometric_WB_custom")) %>%
      full_join(AUC_TOEC90_summary_3, by = c("BINNED_WT", "BIN", "WT_BAND_Allometric_WB_custom"))
    
    
    merged_df_dose <- DOSE_sum_1 %>%
      full_join(DOSE_sum_2, by = "WT_BAND_Allometric_WB_custom") %>%
      full_join(DOSE_sum_3, by = "WT_BAND_Allometric_WB_custom")
   
    return(list(merged_df = merged_df, merged_df_dose = merged_df_dose, model_data1 = model_data1, 
                model_data2 = model_data2, model_data3 = model_data3))
  })
  
  output$target_attainment_plot_sens <- renderPlotly({
    shiny::req(input$run_sens)
    target_attainment <- sensitivity_data()$merged_df
    target_attainment %<>%
      gather(TYPE, VALUE, starts_with("PER_UPPER_"), starts_with("PER_LOWER_"), 
             factor_key = FALSE) %>%
      mutate(
        TYPE_LIMIT = if_else(
          startsWith(TYPE, "PER_UPPER_"), 
          "% of patients under upper limit of AUC", 
          "% of patients over lower limit of T>EC90"
        ),
        LIMIT = if_else(
          startsWith(TYPE, "PER_UPPER_"),
          paste0("limit = ", round(upper_ci_obs_AUC_sens), " ug*day/mL"),
          paste0("limit = ", round(lower_ci_obs_TOEC90_sens), " days")
        ),
        TYPE = case_when(
          stringr::str_detect(TYPE, "Allometric_WB_custom_h$") ~ paste0(input$sensitivity_step, "%"),
          stringr::str_detect(TYPE, "Allometric_WB_custom_n$") ~ "no change",
          stringr::str_detect(TYPE, "Allometric_WB_custom_l$") ~ paste0("-", input$sensitivity_step, "%"),
          TRUE ~ "Other"
        ),
        DOSE = case_when(
          stringr::str_detect(TYPE, paste0(input$sensitivity_step, "%")) ~ paste0("Dose: ", DOSE_Allometric_WB_custom_h),
          stringr::str_detect(TYPE, "no change") ~ paste0("Dose: ", DOSE_Allometric_WB_custom_n),
          stringr::str_detect(TYPE, paste0("-", input$sensitivity_step, "%")) ~ paste0("Dose: ", DOSE_Allometric_WB_custom_l),
          TRUE ~ "other"
        )
      )
    
    plot <- ggplot(target_attainment, aes(x = BIN, y = VALUE, color = TYPE)) + 
      geom_line(na.rm = TRUE) + 
      geom_point(aes(text = paste0(DOSE," mg"))) +
      facet_wrap(~TYPE_LIMIT) +
      theme_bw() +  
      labs(x = "Weight in kg", y = "% of patients within limits") +
      ggtitle("Target achievement of simulated patients' profiles") + 
      theme(legend.position = "bottom", strip.text = element_text(size = 12)) +
      scale_color_discrete(name = "")
    
    ggplotly(plot)
  }) 
  
  output$summary_sens <- renderDT({
    shiny::req(input$run_sens)
    target_attainment <- sensitivity_data()$merged_df_dose
    
    target_attainment %>%
      select(WT_BAND_Allometric_WB_custom, DOSE_Allometric_WB_custom_l, DOSE_Allometric_WB_custom_n, 
             DOSE_Allometric_WB_custom_h) %>%
      datatable(rownames = FALSE,
                colnames = c("Weight Band", 
                             paste0("- ", input$sensitivity_step, "%"),
                             "Default",
                             paste0("+ ",input$sensitivity_step, "%")),
                options = list(
                  pageLength = 6,
                  autoWidth = TRUE,
                  dom = 't'
                ))
  })
  
  
  output$pk_profiles_plot_sens <- renderPlotly({
    shiny::req(input$run_sens)
    shiny::req(sensitivity_data())
    
    model_data1 <- sensitivity_data()$model_data1
    model_data2 <- sensitivity_data()$model_data2
    model_data3 <- sensitivity_data()$model_data3
    
    # Summarize and mutate each dataset
    pk_plot_pos <- model_data1 %>%
      group_by(TIME) %>%
      summarise(
        median = median(CONC_CENT, na.rm = TRUE),
        p5 = quantile(CONC_CENT, 0.05, na.rm = TRUE),
        p95 = quantile(CONC_CENT, 0.95, na.rm = TRUE)
      ) %>%
      mutate(TIME = TIME / 24, TYPE = paste0("+", input$sensitivity_step, "%"))
    
    pk_plot_nochange <- model_data2 %>%
      group_by(TIME) %>%
      summarise(
        median = median(CONC_CENT, na.rm = TRUE),
        p5 = quantile(CONC_CENT, 0.05, na.rm = TRUE),
        p95 = quantile(CONC_CENT, 0.95, na.rm = TRUE)
      ) %>%
      mutate(TIME = TIME / 24, TYPE = "Default")
    
    pk_plot_neg <- model_data3 %>%
      group_by(TIME) %>%
      summarise(
        median = median(CONC_CENT, na.rm = TRUE),
        p5 = quantile(CONC_CENT, 0.05, na.rm = TRUE),
        p95 = quantile(CONC_CENT, 0.95, na.rm = TRUE)
      ) %>%
      mutate(TIME = TIME / 24, TYPE = paste0("-", input$sensitivity_step, "%"))
    
    # Combine the datasets
    combined_data <- bind_rows(pk_plot_pos, pk_plot_nochange, pk_plot_neg)
    
    plot <- plot_pk_profiles(combined_data, FALSE,combined_regimens_sens()$treatment_duration,F)
    ggplotly(plot)
    
  })
  
  
  output$pk_stat_sens <- render_gt({
    shiny::req(input$run_sens)
    shiny::req(sensitivity_data())
    sensitivity_data <- sensitivity_data()
    
    
    model_data1 <- pk_summary_sens(sensitivity_data()$model_data1, combined_regimens_sens()$treatment_duration) %>%
      rename("value_pos" = Value)
    model_data2 <- pk_summary_sens(sensitivity_data()$model_data2, combined_regimens_sens()$treatment_duration) %>%
      rename("value_nochange" = Value)
    model_data3 <- pk_summary_sens(sensitivity_data()$model_data3, combined_regimens_sens()$treatment_duration) %>%
      rename("value_neg" = Value)
    
    pk_stat <- list(model_data1,model_data2,model_data3)
    comb_data <- Reduce(function(x, y) merge(x, y,by = c("Metric")), pk_stat)
    
    gt_table <- gt(comb_data) %>%
      tab_header(
        title = " Miltefosine Exposure and Target Attainment",
        subtitle = "Summary of exposure parameters for the sensitivity analysis"
      ) %>%
      cols_label(
        Metric = "",
        value_pos = paste0("+", input$sensitivity_step, " %"),
        value_nochange = "Default",
        value_neg = paste0("-", input$sensitivity_step, " %")
      ) %>%
      tab_footnote(
        footnote = md(paste0(
          "Data are presented as median (selected range). Abbreviations: **AUC0_D14**, ",
          "area under the concentration-time curve from day 0 to day 14; ",
          "**AUC0_EOT**, area under the concentration-time curve until the end of treatment; ",
          "**Cmax**, maximum observed concentration; **T>EC90**, ",
          "time above the EC90 value (10.6 mg/L); ",
          "**TEC90**, time point at which the concentration first reaches the EC90 value; ",
          "**Tmax**, time to reach maximum concentration. +/- ", input$sensitivity_step,
          " denotes sensitivity analysis adjustments")),
        locations = cells_title(groups = "subtitle")
      ) %>%
      tab_options(
        table.font.size = "small",          # Set a smaller font size
        heading.align = "center",          # Center-align the title and subtitle
        column_labels.font.size = "medium",# Set medium size for column labels
        table.border.top.color = "black",  # Add a top border for the table
        table.border.bottom.color = "black",
        data_row.padding = px(5),          # Add padding between rows
        row.striping.include_table_body = TRUE, # Add row striping for readability
      ) %>%
      # Add alignment and format
      cols_align(
        align = "center", 
        columns = everything()
      ) %>%
      fmt_markdown(columns = everything())
    
    return(gt_table)
    
  })
  
  
  
  ################################
  ###  Contraception Analysis  ###
  ################################
  # 
  # model_rep <- eventReactive(input$model_rep, {
  #   shiny::req(input$model_rep)
  #   input$model_rep
  #   if (input$model_rep == "L. Verrest (2023)") {
  #     mod_MF_pk <- mread("helper_functions/Verrest_pk_model.cpp")
  #     loadso(mod_MF_pk)  
  #   } else if (input$model_rep == "Upload Own Model") {
  #     shiny::req(input$pk_model_file_rep)
  #     model_path <- input$pk_model_file_rep$datapath
  #     own_model <- mread(model_path)
  #     loadso(own_model)
  #   } else {
  #     NA
  #   }
  # })
  # 
  # regimen_data_rep <- regimen_server_rep("regimen_rep")
  # 
  # combined_regimens_rep <- eventReactive(input$run_rep, {
  #   # Get the single saved regimen
  #   current_regimen <- regimen_data_rep$regimens()[[1]]
  #   
  #   if (is.null(current_regimen)) {
  #     showNotification("No regimen found. Please add a regimen before running the model.", type = "warning")
  #     return(NULL)
  #   }
  #   regimen_list <- list()
  #   
  #   
  #   # Extract maintenance dose frequency and interval from the single regimen
  #   mainta_freq <- current_regimen$maintenance_dose$frequency
  #   mainta_interval <- current_regimen$maintenance_dose$interval
  #   
  # 
  #   # Process the single regimen
  #   regimen_label <- current_regimen$name
  #   
  #   # Extract values for current regimen
  #   dosing_strategy <- current_regimen$strategy
  #   use_loading_dose <- !is.null(current_regimen$loading_dose)
  #   loading_dose_fixed <- if(use_loading_dose) current_regimen$loading_dose$fixed_dose else NULL
  #   loading_freq <- if(use_loading_dose) current_regimen$loading_dose$frequency else 0
  #   loading_interval <- if(use_loading_dose) current_regimen$loading_dose$interval else 0
  #   maint_freq <- current_regimen$maintenance_dose$frequency
  #   maint_interval <- current_regimen$maintenance_dose$interval
  #   weight_bands <- if(use_loading_dose) current_regimen$loading_dose$weight_bands else NULL
  #   custom_doses <- current_regimen$custom_doses
  #   
  #   
  #   # Generate regimen based on dosing strategy
  #   generated_regimen <- switch(dosing_strategy,
  #                               "Allometric_FFM" = create_allom_dataset(
  #                                 data = data()$WHO_data_HT_WT_FFM,
  #                                 model = model_rep(),
  #                                 weight = 200,
  #                                 seed = 9119,
  #                                 use_loading_dose = use_loading_dose,
  #                                 fixed_load_dose = loading_dose_fixed,
  #                                 load_freq = loading_freq,
  #                                 load_interval = loading_interval,
  #                                 main_freq = maint_freq,
  #                                 main_interval = maint_interval,
  #                                 weight_bands = weight_bands,
  #                                 type = "calc",
  #                                 TSWITCH_val = input$TSWITCH,
  #                                 upper = input$AUC_target,
  #                                 lower = 17,
  #                                 end = 200*24,
  #                                 delta = 24,
  #                                 mode = "rep"),
  #                               "Conventional" = create_lin_dataset(
  #                                 data = data()$WHO_data_HT_WT_FFM,
  #                                 model = model_rep(),
  #                                 weight = 200,
  #                                 seed = 9119,
  #                                 use_loading_dose = use_loading_dose,
  #                                 fixed_load_dose = loading_dose_fixed,
  #                                 load_freq = loading_freq,
  #                                 load_interval = loading_interval,
  #                                 main_freq = maint_freq,
  #                                 main_interval = maint_interval,
  #                                 weight_bands = weight_bands,
  #                                 TSWITCH_val = input$TSWITCH,
  #                                 upper = input$AUC_target,
  #                                 lower = 0,
  #                                 end = 200,
  #                                 delta = 24,
  #                                 mode = "rep"),
  #                               "Allometric_WB" = create_allometric_WB_dosing(
  #                                 data = data()$WHO_data_HT_WT_FFM,
  #                                 model = model_rep(),
  #                                 weight = 200,
  #                                 seed = 9119,
  #                                 use_loading_dose = use_loading_dose,
  #                                 fixed_load_dose = loading_dose_fixed,
  #                                 load_freq = loading_freq,
  #                                 load_interval = loading_interval,
  #                                 main_freq = maint_freq,
  #                                 main_interval = maint_interval,
  #                                 weight_bands = weight_bands,
  #                                 TSWITCH_val = input$TSWITCH,
  #                                 upper = input$AUC_target,
  #                                 lower = 0,
  #                                 end = 200,
  #                                 delta = 24,
  #                                 mode = "rep"),
  #                               "costum_allometric_WB" = create_costum_allometric_WB_dosing(
  #                                 data = data()$WHO_data_HT_WT_FFM,
  #                                 model = model_rep(),
  #                                 custom_doses = custom_doses,
  #                                 weight = 200,
  #                                 seed = 9119,
  #                                 use_loading_dose = use_loading_dose,
  #                                 fixed_load_dose = loading_dose_fixed,
  #                                 load_freq = loading_freq,
  #                                 load_interval = loading_interval,
  #                                 main_freq = maint_freq,
  #                                 main_interval = maint_interval,
  #                                 weight_bands_load = weight_bands,
  #                                 TSWITCH_val = input$TSWITCH,
  #                                 upper_limit = input$AUC_target,
  #                                 lower_limit = 0,
  #                                 end = 200,
  #                                 delta = 24,
  #                                 mode = "rep"
  #                               ))
  #   
  #   return(generated_regimen)
  # })
  # 
  # 
  # output$target_attainment_plot_rep <- renderPlotly({
  #   shiny::req(input$run_rep)
  #   data_frames <- combined_regimens_rep()
  #   
  #   # Extract AUC_TOEC90 datasets from each list element
  #   AUC_TOEC90_dataset <- data_frames[grep("^AUC_TOEC90_", names(data_frames))][[1]]%>%
  #     rename_with(~ "PER_UPPER", starts_with("PER_UPPER")) %>%
  #     rename_with(~ "FLAG", starts_with("FLAG")) %>%
  #     rename_with(~ "DOSE", starts_with("DOSE"))
  #   
  #   # Create the ggplot
  #   p <- ggplot(AUC_TOEC90_dataset, aes(x = BINNED_WT, y = PER_UPPER, group = FLAG)) + 
  #     geom_line(linewidth = 0.8, na.rm = TRUE) + 
  #     geom_point(aes(color = as.factor(DOSE)), size = 3) +
  #     scale_color_discrete(name = "Dose (mg)") +
  #     scale_x_discrete(breaks = c("<30", "40", "50", "60", "65+")) +
  #     labs(
  #       x = "Weight (kg)", 
  #       y = "% of patients within limits",
  #       title = "Target achievement of simulated patients' profiles"
  #     ) + 
  #     theme_bw() +
  #     theme(
  #       legend.position = "bottom",
  #       strip.text = element_text(size = 12),
  #       plot.title = element_text(face = "bold", size = 14),
  #       axis.title = element_text(face = "bold"),
  #       panel.grid.minor = element_blank()
  #     )
  #   
  #   # Display the ggplot
  #   print(p)
  # })
}
