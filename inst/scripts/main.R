#!/usr/bin/env Rscript

#' EpiNow2 seasonal virus forecasting simulator entry point
#'
#' This script orchestrates the complete forecasting pipeline including:
#' - EpiNow2 seasonal virus forecasting (COVID, Influenza, RSV)
#' - Figure generation for visualization
#' - Portal file creation for data export
#'
#' Provides a standard interface compatible with containerized execution frameworks.
#' Users can call run_simulation() directly with appropriate directory structure.
#'
#' @author ResilientSeasonal Team

# Load required libraries
library(jsonlite)

# Source all required functions
# Simple approach: check if files exist in current dir, otherwise use inst/scripts
if (file.exists("forecast.R") && file.exists("figures.R") && file.exists("portal.R")) {
  script_dir <- "."
} else {
  script_dir <- "inst/scripts"
}

source(file.path(script_dir, "forecast.R"))
source(file.path(script_dir, "figures.R"))
source(file.path(script_dir, "portal.R"))

#' Standard interface for EpiNow2 forecasting simulator
#'
#' @param work_dir Output directory for simulation results
#' @param config_files Vector of configuration file paths (optional)
#' @param checkpoint Path to checkpoint file for resuming (optional)
#' @param params Runtime parameters as R list/object (optional)
run_simulation <- function(work_dir, config_files = NULL, checkpoint = NULL, params = NULL) {
  cat("=== ResilientSeasonal EpiNow2 Forecasting Pipeline ===\n")
  cat("Work directory:", work_dir, "\n")
  cat("Config files:", paste(config_files %||% "none", collapse = ", "), "\n")

  # Use provided parameters or defaults
  if (!is.null(params)) {
    params_data <- params
    cat("Using provided runtime parameters\n")
  } else {
    params_data <- list(
      generate_figures = TRUE,
      generate_portal_files = TRUE
    )
    cat("Using default runtime parameters\n")
  }

  cat("Parameters:\n")
  cat(jsonlite::toJSON(params_data, pretty = TRUE), "\n")

  # Determine base directory for input files
  base_dir <- if (!is.null(config_files) && length(config_files) > 0) {
    dirname(config_files[1])
  } else {
    work_dir
  }

  cat("Base directory:", base_dir, "\n")

  # Phase 1: Generate forecasts
  cat("\n=== Phase 1: Generating Forecasts ===\n")
  tryCatch({
    generate_all_forecasts(base_dir, work_dir)
    cat("✓ Forecasting completed successfully\n")
  }, error = function(e) {
    cat("✗ Forecasting failed:", e$message, "\n")
    stop("Forecasting phase failed")
  })

  # Phase 2: Generate figures (if enabled)
  if (isTRUE(params_data$generate_figures %||% TRUE)) {
    cat("\n=== Phase 2: Generating Figures ===\n")
    tryCatch({
      generate_all_figures(base_dir, work_dir)
      cat("✓ Figure generation completed successfully\n")
    }, error = function(e) {
      cat("✗ Figure generation failed:", e$message, "\n")
      # Don't stop execution - figures are optional
    })
  } else {
    cat("\n=== Phase 2: Skipping Figure Generation (disabled) ===\n")
  }

  # Phase 3: Generate portal files (if enabled)
  if (isTRUE(params_data$generate_portal_files %||% TRUE)) {
    cat("\n=== Phase 3: Generating Portal Files ===\n")
    tryCatch({
      generate_all_portal_files(base_dir, work_dir)
      cat("✓ Portal file generation completed successfully\n")
    }, error = function(e) {
      cat("✗ Portal file generation failed:", e$message, "\n")
      # Don't stop execution - portal files are optional
    })
  } else {
    cat("\n=== Phase 3: Skipping Portal File Generation (disabled) ===\n")
  }

  # Phase 4: Create results summary
  cat("\n=== Phase 4: Creating Results Summary ===\n")
  tryCatch({
    create_results_summary(work_dir)
    cat("✓ Results summary created successfully\n")
  }, error = function(e) {
    cat("✗ Results summary creation failed:", e$message, "\n")
    # Don't stop execution - summary is optional
  })

  cat("\n=== Pipeline Execution Complete ===\n")
}


#' Create a JSON results summary for ResilientSims
#'
#' Creates results.json file that ResilientSims expects for processing outputs.
#' This file tells ResilientSims what files were generated and provides metadata.
#'
#' @param work_dir Output directory containing simulation results
create_results_summary <- function(work_dir) {
  # Scan output directories for generated files
  results_files <- list.files(file.path(work_dir, "Results"), pattern = "\\.rds$", full.names = FALSE)
  figure_files <- list.files(file.path(work_dir, "Figures"), pattern = "\\.(png|pdf)$", full.names = FALSE)
  portal_files <- list.files(file.path(work_dir, "ForAirTable"), pattern = "\\.(csv|json)$", full.names = FALSE)

  # Create summary in format expected by ResilientSims
  results <- list(
    summary = list(
      pipeline = "ResilientSeasonal EpiNow2 Forecasting",
      timestamp = Sys.time(),
      total_files = length(results_files) + length(figure_files) + length(portal_files),
      outputs = list(
        results = list(count = length(results_files), files = results_files),
        figures = list(count = length(figure_files), files = figure_files),
        portal = list(count = length(portal_files), files = portal_files)
      )
    ),
    plots = list(),  # EpiNow2 generates static files, no Plotly plots
    history = list() # EpiNow2 doesn't provide checkpoints currently
  )

  # Write results.json file for ResilientSims processing
  results_json <- file.path(work_dir, "results.json")
  jsonlite::write_json(results, results_json, pretty = TRUE, auto_unbox = TRUE)

  cat("Results summary written to:", results_json, "\n")
  cat("Total outputs:", results$summary$total_files, "files\n")
}

# Note: This script provides run_simulation() function for containerized execution
# Compatible with standard simulator execution frameworks
