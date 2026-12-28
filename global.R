check_and_install_packages <- function(required_packages) {
  # Check which packages are not installed
  is_installed <- sapply(required_packages, requireNamespace, quietly = TRUE)
  missing_pkgs <- required_packages[!is_installed]
  
  # Install missing packages if any
  if (length(missing_pkgs) > 0) {
    message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
    install.packages(missing_pkgs, dependencies = TRUE)
    
    # Verify installation success
    still_missing <- sapply(missing_pkgs, function(pkg) !requireNamespace(pkg, quietly = TRUE))
    if (any(still_missing)) {
      warning("Failed to install: ", paste(missing_pkgs[still_missing], collapse = ", "))
    }
  }
  
  # Load all packages - wrap in tryCatch to continue even if some fail
  for (pkg in required_packages) {
    tryCatch({
      library(pkg, character.only = TRUE)
    }, error = function(e) {
      warning("Could not load package: ", pkg)
    })
  }
}

# Define required packages
required_packages <- c(
  "shiny", "shinyjs", "shinyWidgets", "shinycssloaders", "shinyAce",
  "ggplot2", "dplyr", "stringr", "tidyr", "data.table", "mrgsolve", 
  "plotly", "DT", "gt", "kableExtra", "leaflet", "htmltools", "conflicted", "cowplot",
  "fontawesome", "devtools", "magrittr"
)

# Check, install if needed, and load packages
check_and_install_packages(required_packages)

# Used without being attached: plyr hides dplyr functions when it is, zip packs
# the downloads, and the interface needs a recent bslib
if (!requireNamespace("plyr", quietly = TRUE)) install.packages("plyr")
if (!requireNamespace("zip", quietly = TRUE)) install.packages("zip")
if (!requireNamespace("bslib", quietly = TRUE) || packageVersion("bslib") < "0.7.0") {
  message("Installing a recent version of bslib")
  install.packages("bslib")
}

# Install nonmem2mrgsolve from GitHub if not already installed
if (!requireNamespace("nonmem2mrgsolve", quietly = TRUE)) {
  message("Installing nonmem2mrgsolve from GitHub")
  devtools::install_github("Andy00000000000/nonmem2mrgsolve")
}

library(nonmem2mrgsolve)

# Load helper functions
folder_path <- "helper_functions/"
if (dir.exists(folder_path)) {
  files <- list.files(folder_path, pattern = "\\.R$", full.names = TRUE)
  lapply(files, source)
} else {
  warning("Directory 'helper_functions/' not found.")
}

# Resolve function conflicts
conflicted::conflicts_prefer(dplyr::select)
conflicted::conflicts_prefer(dplyr::filter)
conflicted::conflicts_prefer(shiny::req)
