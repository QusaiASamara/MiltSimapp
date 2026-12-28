model_UI <- function() {
  modalDialog(
    title = "Upload or edit a model",
    size = "xl",
    easyClose = FALSE,
    
    fluidRow(
      column(
        width = 4,
        selectInput(
          "file_type", "File format", width = "100%",
          choices = c(
            "mrgsolve (.cpp)" = "mrgsolve",
            "NONMEM (.ctl or .mod, with .ext)" = "nonmem"
          )
        ),
        fileInput(
          "pk_model_file", "Model files", width = "100%",
          multiple = TRUE,
          accept = c(".cpp", ".mod", ".ctl", ".lst", ".ext"),
          buttonLabel = "Browse",
          placeholder = "No file selected"
        ),
        conditionalPanel(
          condition = "input.file_type == 'nonmem'",
          actionButton("convertModel", "Convert to mrgsolve", class = "btn-light w-100")
        ),
        conditionalPanel(
          condition = "input.file_type == 'mrgsolve'",
          actionButton("viewModel", "Open in the editor", class = "btn-light w-100")
        ),
        helpText("The model code appears in the editor, where you can check and change it before you save."),
        div(
          class = "mt-3",
          actionButton("show_upload_instructions", "Instructions", class = "btn-quiet ps-0"),
          downloadButton("downloadModel", "Download code", class = "btn-quiet")
        )
      ),
      column(
        width = 8,
        tags$label(class = "control-label", `for` = "modelCodeEditor", "Model code"),
        aceEditor(
          outputId = "modelCodeEditor",
          value = "",
          mode = "c_cpp",
          theme = "tomorrow",
          height = "520px",
          fontSize = 14,
          autoScrollEditorIntoView = TRUE,
          highlightActiveLine = TRUE,
          showPrintMargin = FALSE
        )
      )
    ),
    
    footer = tagList(
      modalButton("Cancel"),
      actionButton("saveModel", "Save model", class = "btn-primary")
    )
  )
}
