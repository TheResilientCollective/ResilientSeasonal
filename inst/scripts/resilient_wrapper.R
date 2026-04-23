#!/usr/bin/env Rscript

#' ResilientSims Integration Wrapper for EpiNow2 Forecasting Simulator
#'
#' This wrapper script provides the integration layer between ResilientSims
#' Docker execution framework and the ResilientSeasonal EpiNow2 simulator.
#' It handles environment variable parsing, file preparation, and result
#' formatting according to ResilientSims expectations.
#'
#' This script is designed to be called by the Docker entrypoint with the
#' execution_command: "Rscript resilient_wrapper.R"
#'
#' @author ResilientSeasonal Team

# Load required libraries
library(jsonlite)

# Source the core forecasting functionality (this should be in the same directory when deployed)
# Use a more robust approach that works in Docker containers
if (file.exists("seasonal_forecast.R")) {
  source("seasonal_forecast.R")
} else if (file.exists("inst/scripts/seasonal_forecast.R")) {
  source("inst/scripts/seasonal_forecast.R")
} else {
  # Try to get script directory from command line arguments
  script_path <- commandArgs(trailingOnly = FALSE)
  script_file <- grep("--file=", script_path, value = TRUE)
  if (length(script_file) > 0) {
    script_dir <- dirname(sub("--file=", "", script_file))
    if (file.exists(file.path(script_dir, "seasonal_forecast.R"))) {
      source(file.path(script_dir, "seasonal_forecast.R"))
    } else {
      stop("Cannot find seasonal_forecast.R script in script directory: ", script_dir, " from working directory: ", getwd())
    }
  } else {
    stop("Cannot find seasonal_forecast.R script from working directory: ", getwd(),
         ". Please ensure it's in the current directory or same directory as this script.")
  }
}

#' Main wrapper function that bridges ResilientSims and ResilientSeasonal
#'
main_wrapper <- function() {
  cat("=== ResilientSims Integration Wrapper ===\n")

  # Get paths from Docker environment variables
  input_dir <- Sys.getenv("SIMULATOR_INPUT_DIR", "/simulator/configs")
  output_dir <- Sys.getenv("SIMULATOR_OUTPUT_DIR", "/simulator/output")
  runtime_params_file <- Sys.getenv("SIMULATOR_RUNTIME_PARAMS_FILE", "")

  cat("Docker environment configuration:\n")
  cat("  Input directory:", input_dir, "\n")
  cat("  Output directory:", output_dir, "\n")
  cat("  Runtime params file:", runtime_params_file, "\n")

  # Validate required directories exist
  if (!dir.exists(input_dir)) {
    cat("Error: Input directory does not exist:", input_dir, "\n")
    quit(status = 1)
  }

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # Parse runtime parameters from JSON file and convert to skip flags
  skip_figures <- FALSE
  skip_portal <- FALSE
  viruses <- SUPPORTED_VIRUSES
  include_cases <- TRUE
  include_hospitalizations <- TRUE

  if (nzchar(runtime_params_file) && file.exists(runtime_params_file)) {
    tryCatch({
      params <- jsonlite::fromJSON(runtime_params_file)
      cat("Successfully loaded runtime parameters from:", runtime_params_file, "\n")

      # Convert JSON parameters to skip flags (invert the logic)
      if (!is.null(params$generate_figures)) {
        skip_figures <- !params$generate_figures
      }
      if (!is.null(params$generate_portal_files)) {
        skip_portal <- !params$generate_portal_files
      }

      # New filters: virus subset and per-data-type toggles
      if (!is.null(params$viruses)) {
        viruses <- as.character(params$viruses)
      }
      if (!is.null(params$cases)) {
        include_cases <- isTRUE(params$cases)
      }
      if (!is.null(params$hospitalizations)) {
        include_hospitalizations <- isTRUE(params$hospitalizations)
      }

      cat("Runtime params resolved:\n")
      cat("  skip_figures =", skip_figures, ", skip_portal =", skip_portal, "\n")
      cat("  viruses =", paste(viruses, collapse = ","), "\n")
      cat("  include_cases =", include_cases,
          ", include_hospitalizations =", include_hospitalizations, "\n")
    }, error = function(e) {
      cat("Warning: Failed to load runtime parameters:", e$message, "\n")
      cat("Continuing with default parameters (generate all)\n")
    })
  } else {
    cat("No runtime parameters file provided, using defaults (generate all)\n")
  }

  # Execute the core simulation using the clean interface
  cat("\n=== Executing ResilientSeasonal Core Simulation ===\n")
  tryCatch({
    run_seasonal_forecast(
      input_dir = input_dir,
      output_dir = output_dir,
      skip_figures = skip_figures,
      skip_portal = skip_portal,
      viruses = viruses,
      include_cases = include_cases,
      include_hospitalizations = include_hospitalizations
    )

    # Create results summary for ResilientSims
    cat("\n=== Creating ResilientSims Results Summary ===\n")
    create_results_summary(output_dir)
    cat("✓ Results summary created successfully\n")

    cat("\n=== Wrapper Execution Complete ===\n")
  }, error = function(e) {
    cat("Simulation execution failed:", e$message, "\n")
    quit(status = 1)
  })
}

#' Create a JSON results summary for ResilientSims
#'
#' Creates results.json file that ResilientSims expects for processing outputs.
#' This file tells ResilientSims what files were generated and provides metadata.
#'
#' @param output_dir Output directory containing simulation results
create_results_summary <- function(output_dir) {
  # Scan output directories for generated files
  results_files <- list.files(file.path(output_dir, "Results"), pattern = "\\.rds$", full.names = FALSE)
  figure_files <- list.files(file.path(output_dir, "Figures"), pattern = "\\.(png|pdf)$", full.names = FALSE)
  portal_files <- list.files(file.path(output_dir, "ForAirTable"), pattern = "\\.(csv|json)$", full.names = FALSE)

  # Build comprehensive output_files list with relative paths from /simulator/output/
  output_files <- c()

  # Add Results directory files
  if (length(results_files) > 0) {
    output_files <- c(output_files, paste0("Results/", results_files))
  }

  # Add Figures directory files
  if (length(figure_files) > 0) {
    output_files <- c(output_files, paste0("Figures/", figure_files))
  }

  # Add ForAirTable directory files
  if (length(portal_files) > 0) {
    output_files <- c(output_files, paste0("ForAirTable/", portal_files))
  }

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
    history = list(), # EpiNow2 doesn't provide checkpoints currently
    output_manifest = output_files  # Complete list of output file paths relative to /simulator/output/
  )

  # Write results.json file for ResilientSims processing
  results_json <- file.path(output_dir, "results.json")
  jsonlite::write_json(results, results_json, pretty = TRUE, auto_unbox = TRUE)

  cat("Results summary written to:", results_json, "\n")
  cat("Total outputs:", results$summary$total_files, "files\n")
  cat("Output files:", length(output_files), "file paths added to results.json\n")
}

# Execute the wrapper function
main_wrapper()
