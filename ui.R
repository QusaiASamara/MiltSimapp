covariate_ranges <- function(suffix, max_age, max_weight, max_height) {
  id <- function(name) paste0(name, suffix)
  tagList(
    div(
      class = "two-cols",
      numericInput(id("min_age"), "Age from (years)", value = 0, min = 0),
      numericInput(id("max_age"), "to", value = max_age, min = 0),
      numericInput(id("min_WT"), "Weight from (kg)", value = 0, min = 0),
      numericInput(id("max_WT"), "to", value = max_weight, min = 0),
      numericInput(id("min_HT"), "Height from (cm)", value = 0, min = 0),
      numericInput(id("max_HT"), "to", value = max_height, min = 0)
    )
  )
}

generated_population <- paste(
  "input.population == 'Pediatric Eastern African Virtual VL Population' ||",
  "input.population == 'WHO Virtual Population'"
)

# ---------------------------------------------------------------------------
# 1. Population
# ---------------------------------------------------------------------------
population_page <- div(
  class = "ms-page",
  page_head(
    "Virtual population",
    "Choose who to simulate. Every regimen is tested in this same group of individuals.",
    conditionalPanel(
      "output.population_ready",
      actionButton("to_regimens", "Continue to model and regimens", class = "btn-primary")
    )
  ),
  div(
    class = "page-cols",
    div(
      class = "panel",
      radioGroupButtons(
        "population_type", "Source",
        choices = c("Predefined" = "predefined", "Import a file" = "import"),
        justified = TRUE, status = "light"
      ),
      
      conditionalPanel(
        condition = "input.population_type == 'predefined'",
        selectizeInput(
          "population", "Population",
          choices = c("Eastern African children with VL" = "Pediatric Eastern African Virtual VL Population",
                      "WHO growth standards, children" = "WHO Virtual Population",
                      "Eastern African VL, all ages" = "Eastern African Virtual VL Population",
                      "Eastern African VL, female" = "Female Eastern African Virtual VL Population")
        ),
        conditionalPanel(
          condition = generated_population,
          numericInput("subj_num", "Individuals per age and sex", value = 10, min = 1, step = 1),
          radioGroupButtons("age_unit", "Age steps", choices = c("Years" = "years", "Months" = "months"),
                            justified = TRUE, status = "light"),
          bslib::input_switch("use_seed", "Generate the same population every time", value = FALSE),
          conditionalPanel(
            condition = "input.use_seed == true",
            numericInput("seed_value", "Seed", value = 9119, min = 1, step = 1)
          )
        ),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel("Age, weight and height limits", value = "ranges",
                                 covariate_ranges("", 18, 150, 200))
        )
      ),
      
      conditionalPanel(
        condition = "input.population_type == 'import'",
        p("Fill in the template with one row per individual (ID, AGE, SEX, WT, HT), where SEX is 0 for male and 1 for female."),
        downloadButton("download_template", "Download the template", class = "btn-light w-100 mb-3"),
        fileInput("upload_csv", "Your population (CSV)", accept = ".csv",
                  buttonLabel = "Browse", placeholder = "No file selected"),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel("Age, weight and height limits", value = "ranges_imp",
                                 covariate_ranges("_imp", 100, 200, 250))
        )
      ),
      
      bslib::input_task_button("go_button", "Load population", label_busy = "Loading",
                               type = "primary", class = "w-100")
    ),
    
    div(
      conditionalPanel(
        "!output.population_ready",
        empty_state(
          "No population loaded yet",
          "Choose a population on the left and select Load population. Its size, age, weight and height appear here."
        )
      ),
      conditionalPanel(
        "output.population_ready",
        uiOutput("population_summary"),
        bslib::navset_underline(
          id = "pop_sim_res",
          bslib::nav_panel(
            "Characteristics", value = "simulation",
            panel("Distribution of weight, height and fat-free mass",
                  loading(plotOutput("virtual_pop", height = "300px"))),
            panel("Growth with age", description = "Points are individuals. Lines are smoothed means with their 95% confidence interval.",
                  loading(plotOutput("age_metric_plot", height = "320px")))
          ),
          bslib::nav_panel(
            "Source data map", value = "Demographics",
            panel("Where the patient data came from",
                  description = "Demographics by country behind the Eastern African populations.",
                  loading(leafletOutput("demographics_map", height = "560px")))
          )
        )
      )
    )
  )
)

# ---------------------------------------------------------------------------
# 2. Model and regimens
# ---------------------------------------------------------------------------
regimens_page <- div(
  class = "ms-page",
  page_head(
    "Model and dosing regimens",
    "Add the regimens you want to compare, check the model and targets, then run the simulation.",
    bslib::input_task_button("run_model", "Run simulation", icon = icon("play"),
                             label_busy = "Simulating", type = "primary", class = "btn-lg")
  ),
  div(
    class = "setup-cols",
    regimen_modal_ui("regimen"),
    
    div(
      panel(
        "Pharmacokinetic model",
        selectizeInput(
          "model", "Model",
          choices = c("Verrest et al. 2023, VL" = "L. Verrest (2023)",
                      "Chu et al. 2024, VL and PKDL" = "Chu, W.-Y. (2024)",
                      "My own model" = "Upload Own Model"),
          selected = "L. Verrest (2023)"
        ),
        conditionalPanel(
          condition = "input.model == 'L. Verrest (2023)'",
          actionButton("show_model_parameters", "View model parameters", class = "btn-quiet ps-0")
        ),
        conditionalPanel(
          condition = "input.model == 'Upload Own Model'",
          uiOutput("current_model_display"),
          actionButton("open_model_upload", "Upload or edit the model", class = "btn-light w-100")
        ),
        conditionalPanel(
          condition = "input.model != 'Upload Own Model'",
          class = "mt-2",
          bslib::input_switch("IIV", "Variability between individuals (IIV)", value = TRUE),
          bslib::input_switch("RUV", "Residual variability (RUV)", value = TRUE)
        )
      ),
      panel(
        "Analysis settings",
        numericInput("weight", "Include individuals below (kg)", value = 30, min = 1),
        bslib::input_switch("custom_limit", "Use custom exposure limits", value = FALSE),
        conditionalPanel(
          condition = "input.custom_limit == false",
          helpText("Limits come from allometric fat-free-mass dosing on the reference regimen's schedule: the 95th percentile of AUC and the 5th percentile of T>EC90.")
        ),
        conditionalPanel(
          condition = "input.custom_limit == true",
          numericInput("upp_limit", "Highest acceptable AUC (\u00b5g\u00b7day/mL)", value = NA),
          numericInput("lower_limit", "Shortest acceptable T>EC90 (days)", value = NA),
          helpText("Leave a field empty to keep the limit from the reference.")
        ),
        bslib::accordion(
          open = FALSE, class = "mt-3 mb-0",
          bslib::accordion_panel(
            "Simulation time", value = "time",
            numericInput("End_sim", "Simulate until day", value = 60, min = 1),
            numericInput("delta_sim", "Time step (hours)", value = 12, min = 0.001)
          )
        )
      )
    )
  )
)

# ---------------------------------------------------------------------------
# 3. Results
# ---------------------------------------------------------------------------
download_menu <- function() {
  item <- function(id, ...) {
    tags$li(downloadLink(id, tagList(...), class = "dropdown-item"))
  }
  items <- lapply(names(export_files), function(name) {
    item(paste0("download_", name), export_files[[name]])
  })
  
  div(
    class = "dropdown",
    tags$button(
      class = "btn btn-primary dropdown-toggle", type = "button",
      `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
      icon("download"), "Download"
    ),
    tags$ul(
      class = "dropdown-menu dropdown-menu-end download-menu",
      item("download_all", tags$b("Everything (ZIP)"),
           span(class = "download-note", "All files below, with the settings of this run")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(h6(class = "dropdown-header", "Results (CSV)")),
      items[1:4],
      tags$li(h6(class = "dropdown-header", "Datasets (CSV)")),
      items[5:7]
    )
  )
}

results_page <- div(
  class = "ms-page",
  page_head(
    "Results",
    "How well each regimen keeps individuals within the exposure targets.",
    div(
      class = "d-flex gap-2",
      actionButton("to_setup", "Change regimens", class = "btn-light"),
      conditionalPanel("output.results_ready", download_menu())
    )
  ),
  conditionalPanel(
    "!output.results_ready",
    empty_state(
      "No results yet",
      "Load a population, add at least one regimen and run the simulation. The comparison appears here.",
      actionButton("empty_to_setup", "Go to model and regimens", class = "btn-primary")
    )
  ),
  conditionalPanel(
    "output.results_ready",
    uiOutput("stale_note"),
    uiOutput("result_figures"),
    bslib::navset_underline(
      id = "tab_selected",
      header = conditionalPanel(
        "input.tab_selected != 'attainment'",
        div(
          class = "result-controls",
          selectInput("select_sum_plot", "Regimen", choices = NULL),
          conditionalPanel(
            "input.tab_selected != 'profile'",
            selectInput("select_sum_plot_ref", "Compared with", choices = NULL)
          )
        ),
        uiOutput("candidate_dose_note")
      ),
      bslib::nav_panel(
        "Target attainment", value = "attainment",
        panel("Overall attainment", description = "Share of simulated individuals within each target. Higher is better.",
              loading(uiOutput("combined_output"))),
        panel("Attainment by weight", description = "Look for weights where a regimen falls short, even when its overall score is high.",
              loading(plotlyOutput("target_attainment_plot", height = "430px")))
      ),
      bslib::nav_panel(
        "Exposure by weight", value = "exposure",
        panel("Exposure by weight", loading(uiOutput("sum_plot_ui")), uiOutput("attainment_caption")),
        panel("Dose by weight band", loading(uiOutput("proposed_doses")))
      ),
      bslib::nav_panel(
        "PK profile", value = "profile",
        panel("Concentration over time",
              actions = div(
                uiOutput("filter_label", inline = TRUE),
                actionButton("customize_filter", "Filter individuals", class = "btn-light btn-sm")
              ),
              loading(plotlyOutput("pk_profiles_plot", height = "460px"))),
        panel("Exposure statistics",
              actions = radioGroupButtons(
                "Range_type", NULL,
                choices = c("5th to 95th percentile" = "perc_95", "Interquartile range" = "IQR"),
                size = "sm", status = "light"
              ),
              loading(gt_output("pk_stat")))
      ),
      bslib::nav_panel(
        "Relapse hazard", value = "pd",
        panel("Relapse hazard ratio at the end of treatment",
              loading(plotOutput("hazard_sumplot", height = "480px")),
              uiOutput("hazard_caption"))
      )
    )
  )
)

# ---------------------------------------------------------------------------
# User guide
# ---------------------------------------------------------------------------
guide_page <- div(
  class = "ms-page",
  div(
    class = "guide-cols",
    tags$nav(
      class = "guide-toc", `aria-label` = "User guide contents",
      tags$a(href = "#guide-population", "1. Population"),
      tags$a(href = "#guide-model", "2. Pharmacokinetic model"),
      tags$a(href = "#guide-regimens", "3. Regimens"),
      tags$a(href = "#guide-strategies", "4. Dosing strategies"),
      tags$a(href = "#guide-targets", "5. Exposure targets"),
      tags$a(href = "#guide-selection", "6. Dose selection"),
      tags$a(href = "#guide-dosage-form", "7. Dosage form and pill burden"),
      tags$a(href = "#guide-interpret", "8. Run and interpret"),
      tags$a(href = "#guide-references", "References")
    ),
    user_guide_ui()
  )
)

bslib::page_navbar(
  id = "main_tabs",
  window_title = "MiltSim",
  lang = "en",
  title = span(
    span(class = "brand-name", "MiltSim"),
    span(class = "brand-sub", "Miltefosine dose optimization")
  ),
  theme = bslib::bs_theme(
    version = 5,
    primary = "#1757ac",
    secondary = "#5b6880",
    success = "#006c10",
    danger = "#a62a2b",
    # System fonts, so that the app looks the same without internet access
    base_font = bslib::font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto",
                                       "Helvetica Neue", "Arial", "sans-serif")
  ),
  fillable = FALSE,
  header = tagList(
    useShinyjs(),
    tags$head(tags$link(rel = "stylesheet", href = "miltsim.css")),
    uiOutput("setup_strip")
  ),
  bslib::nav_panel(nav_step(1, "Population"), value = "population", population_page),
  bslib::nav_panel(nav_step(2, "Model and regimens"), value = "regimens", regimens_page),
  bslib::nav_panel(nav_step(3, "Results"), value = "results", results_page),
  bslib::nav_spacer(),
  bslib::nav_panel("User guide", value = "guide", guide_page)
)
