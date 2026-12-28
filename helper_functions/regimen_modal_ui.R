regimen_modal_ui <- function(id) {
  ns <- NS(id)
  
  # The list of saved regimens, with the buttons that open the dialog
  uiOutput(ns("saved_regimens"))
}
