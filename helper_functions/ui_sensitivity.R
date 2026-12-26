# Sensitivity Analysis page.
#
# Not shown in the app while the sensitivity workflow is under development. To
# show it, add sensitivity_ui() to the page_navbar() call in ui.R.
sensitivity_ui <- function() {
  tabPanel(
    "Sensitivity Analysis",
    sidebarLayout(
      sidebarPanel(
        div(class = "card shadow-sm p-3 mb-3",
            selectizeInput("model_sens", "Select Model",
                        choices = c("L. Verrest (2023)","Chu, W.-Y. (2024)", "Upload Own Model"),
                        selected = "L. Verrest (2023)", width = "100%"),
            conditionalPanel(
              condition = "input.model_sens == 'Upload Own Model'",
              fileInput("pk_model_file_sens", "Upload OWN Model", accept = c(".cpp"),
                        placeholder = "Please upload a .cpp file")
            )
        ), 
        div(class = "card shadow-sm p-3 mb-3",
            h4("Build Dosing Regimen", class = "text-primary"),
            tags$head(tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0/css/all.min.css")),
            regimen_modal_ui_sens("regimen_sens"),
            hr(),
            numericInput(
              inputId = "weight_sens",
              label = "Maximum included weight (kg) in the analysis",
              value = 30
            ),
            hr(),
            materialSwitch("custom_limit_sens", "Use Custom limits", value = FALSE),
            conditionalPanel(
              condition = "input.custom_limit_sens == true",
              div(
                numericInput(
                  inputId = "upp_limit_sens",
                  label = "Upper limit of AUC (ug*day/mL)",
                  value = NA
                ),
                numericInput(
                  inputId = "lower_limit_sens",
                  label = "Lower limit of T>EC90 (days)",
                  value = NA
                )
              )
            )
        ),
        div(class = "card shadow-sm p-3 mb-3",
            h4("Sensitivity Analysis Settings", class = "text-primary mb-3"),
            selectizeInput("param_to_analyze", "Parameter to Analyze",
                        choices = c("CL" = "THETA1", "V" = "THETA2", "KA" = "THETA3", 
                                    "COV F (WEEK)" = "THETA7", "COV F (DDOS)" = "THETA8"),
                        options = list(
                          dropdownParent = "body",
                          openOnFocus = TRUE
                        )),
            numericInput("sensitivity_step", "Step Size (%)", value = 25, min = 1, max = 100, step = 1),
        ),
        actionButton("run_sens", "Run Sensitivity Analysis", 
                     class = "btn btn-success btn-lg w-100 mt-3")
      ),
      
      mainPanel(
        tabsetPanel(
          tabPanel(
            "Sensitivity Results",
            h4("Results", class = "text-primary mb-3"),
            
            # Target Attainment Plot
            div(class = "card shadow-sm mb-4",
                div(class = "card-header bg-primary text-white",
                    h4("Target Attainment", class = "m-0")),
                div(class = "card-body p-0",
                    withSpinner(plotlyOutput("target_attainment_plot_sens"), type = 7)
                )
            ),
            
            # Proposed Doses Table
            div(class = "card shadow-sm mb-4",
                div(class = "card-header bg-primary text-white",
                    h4("Proposed doses", class = "m-0")),
                div(class = "card-body",
                    withSpinner(DTOutput("summary_sens"), type = 7)
                )
            ),
            
            # PK Profile Visualization (moved from separate tab)
            div(class = "card shadow-sm mb-4",
                div(class = "card-header bg-primary text-white",
                    h4("PK Profile Visualization", class = "m-0")),
                div(class = "card-body p-0",
                    withSpinner(plotlyOutput("pk_profiles_plot_sens", height = "600px"), type = 7)
                )
            ),
            
            # PK Summary Table (moved from separate tab)
            div(class = "card shadow-sm",
                div(class = "card-header bg-primary text-white",
                    h4("Pharmacokinetic Summary", class = "m-0")),
                div(class = "card-body",
                    withSpinner(gt_output("pk_stat_sens"), type = 7)
                )
            )
          )
        )
      )
    )
  )
}

# Contraception Analysis page, not yet in use.
# tabPanel(
#   "Cotraception Analysis",
#   sidebarLayout(
#     sidebarPanel(
#       div(class = "card shadow-sm p-3 mb-3",
#           selectizeInput("model_rep", "Select Model",
#                          choices = c("L. Verrest (2023)", "Upload Own Model"),
#                          selected = "L. Verrest (2023)", width = "100%"),
#           conditionalPanel(
#             condition = "input.model_rep == 'Upload Own Model'",
#             fileInput("pk_model_file_rep", "Upload OWN Model", accept = c(".cpp"),
#                       placeholder = "Please upload a .cpp file")
#           )
#       ), 
#       div(class = "card shadow-sm p-3 mb-3",
#           h4("Build Dosing Regimen", class = "text-primary"),
#           tags$head(tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.0.0/css/all.min.css")),
#           regimen_modal_ui_rep("regimen_rep"),
#           hr(),
#             div(
#               numericInput(
#                 inputId = "TSWITCH",
#                 label = "Contracpetion period (days)",
#                 value = NA
#               ),
#               numericInput(
#                 inputId = "AUC_target",
#                 label = "Reproductive Safety Threshold (mg*day/L)",
#                 value = NA
#               )
#             )
#       ),
#       actionButton("run_rep", "Run Simulation", 
#                    class = "btn btn-success btn-lg w-100 mt-3")
#     ),
#     
#     mainPanel(
#       tabsetPanel(
#         tabPanel(
#           "Results",
#           h4("Results", class = "text-primary mb-3"),
#           
#           # Target Attainment Plot
#           div(class = "card shadow-sm mb-4",
#               div(class = "card-header bg-primary text-white",
#                   h4("Target Attainment", class = "m-0")),
#               div(class = "card-body p-0",
#                   withSpinner(plotlyOutput("target_attainment_plot_rep"), type = 7)
#               )
#           )
#         )
#       )
#     )
#   )
# )
