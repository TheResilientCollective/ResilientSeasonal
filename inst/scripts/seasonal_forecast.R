#!/usr/bin/env Rscript

#' EpiNow2 Seasonal Virus Forecasting - Core Simulation Logic
#'
#' This script provides the core forecasting functionality for seasonal respiratory
#' viruses (COVID-19, Influenza, RSV) using EpiNow2. It orchestrates the complete
#' pipeline including forecasting, figure generation, and portal file creation.
#'
#' This module is designed to be sourced by other scripts (command-line interface
#' or integration wrappers) and provides a clean, reusable interface for the
#' EpiNow2 forecasting pipeline.
#'
#' @author ResilientSeasonal Team

# No additional libraries needed for core simulation

# Source all required functions
# Simple approach: check if files exist in current dir, otherwise use inst/scripts
if (file.exists("forecast.R") && file.exists("figures.R") && file.exists("portal.R")) {
  script_dir <- "."
} else {
  script_dir <- "inst/scripts"
}

source(file.path(script_dir, "file_utils.R"))
source(file.path(script_dir, "forecast.R"))
source(file.path(script_dir, "figures.R"))
source(file.path(script_dir, "portal.R"))

#' Supported virus names
SUPPORTED_VIRUSES <- c("COVID", "Influenza", "RSV")

#' Core interface for EpiNow2 seasonal forecasting pipeline
#'
#' Executes the complete forecasting workflow including EpiNow2 estimation,
#' visualization generation, and portal file creation. Uses a standardized
#' directory structure with clear input/output separation.
#'
#' @param input_dir Directory containing input data files and configuration
#' @param output_dir Directory for simulation results
#' @param skip_forecast Skip the main simulation (default: FALSE)
#' @param skip_figures Skip visualization plot generation (default: FALSE)
#' @param skip_portal Skip portal file generation for export (default: FALSE)
#' @param viruses Character vector of viruses to process; subset of
#'   SUPPORTED_VIRUSES (default: all)
#' @param include_cases Process case data (default: TRUE)
#' @param include_hospitalizations Process hospitalization data (default: TRUE)
#'
#' @details
#' Expected input structure:
#' - input_dir/ReportDelays/ - Report delay parameter files
#' - input_dir/CurrentData/ - Current surveillance data
#'
#' Generated output structure:
#' - output_dir/Results/ - EpiNow2 forecast results (.rds files)
#' - output_dir/Figures/ - Visualization plots (unless skipped)
#' - output_dir/ForAirTable/ - Portal CSV files (unless skipped)
#'
#' A preflight pass runs before any forecasting: for every requested virus it
#' loads the input file (fails loudly if missing or ambiguous) and validates
#' that the columns required by the requested data types are present and
#' populated.
#'
#' @examples
#' \dontrun{
#' # Generate everything (default)
#' run_seasonal_forecast("./data", "./results")
#'
#' # Skip figures only
#' run_seasonal_forecast("./data", "./results", skip_figures = TRUE)
#'
#' # Only COVID case data
#' run_seasonal_forecast("./data", "./results",
#'                       viruses = "COVID",
#'                       include_hospitalizations = FALSE)
#' }
run_seasonal_forecast <- function(input_dir,
                                  output_dir,
                                  skip_forecast = FALSE,
                                  skip_figures = FALSE,
                                  skip_portal = FALSE,
                                  viruses = SUPPORTED_VIRUSES,
                                  include_cases = TRUE,
                                  include_hospitalizations = TRUE) {
  # Validate parameters up front, before touching the filesystem
  if (length(viruses) == 0) {
    stop("`viruses` must contain at least one virus name")
  }
  unknown <- setdiff(viruses, SUPPORTED_VIRUSES)
  if (length(unknown) > 0) {
    stop("Unknown virus name(s): ", paste(unknown, collapse = ", "),
         ". Supported: ", paste(SUPPORTED_VIRUSES, collapse = ", "))
  }
  if (!include_cases && !include_hospitalizations) {
    stop("At least one of `include_cases` or `include_hospitalizations` must be TRUE")
  }

  cat("=== ResilientSeasonal EpiNow2 Forecasting Pipeline ===\n")
  cat("Input directory:", input_dir, "\n")
  cat("Output directory:", output_dir, "\n")
  cat("Viruses:", paste(viruses, collapse = ", "), "\n")
  cat("Include cases:", include_cases, "\n")
  cat("Include hospitalizations:", include_hospitalizations, "\n")
  cat("Skip forecast:", skip_forecast, "\n")
  cat("Skip figures:", skip_figures, "\n")
  cat("Skip portal files:", skip_portal, "\n")

  # Create comprehensive paths structure
  paths <- list(
    # Input directories (under input_dir)
    report_delays_dir = file.path(input_dir, "ReportDelays"),
    current_data_dir = file.path(input_dir, "CurrentData"),

    # Output directories (under output_dir)
    results_dir = file.path(output_dir, "Results"),
    figures_dir = file.path(output_dir, "Figures"),
    portal_dir = file.path(output_dir, "ForAirTable")
  )

  cat("\n=== Directory Structure ===\n")
  cat("Input paths:\n")
  cat("  Report delays:", paths$report_delays_dir, "\n")
  cat("  Current data:", paths$current_data_dir, "\n")
  cat("Output paths:\n")
  cat("  Results:", paths$results_dir, "\n")
  cat("  Figures:", paths$figures_dir, "\n")
  cat("  Portal files:", paths$portal_dir, "\n")

  # Preflight: fail fast on missing files or missing columns for the requested
  # (virus x data-type) combinations, before any expensive work starts.
  cat("\n=== Preflight: Validating Input Data ===\n")
  for (virus in viruses) {
    virus_data <- load_input_data(paths, virus)
    validate_virus_data(virus_data, virus,
                        include_cases = include_cases,
                        include_hospitalizations = include_hospitalizations)
  }

  dir.create(paths$results_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(paths$figures_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(paths$portal_dir, recursive = TRUE, showWarnings = FALSE)

  # Phase 1: Generate forecasts
  if (skip_forecast) {
    cat("\n=== Phase 1: Skipping Forecast Generation ===\n")
  } else {
    cat("\n=== Phase 1: Generating Forecasts ===\n")
    tryCatch({
      generate_all_forecasts(paths, viruses, include_cases, include_hospitalizations)
      cat("✓ Forecasting completed successfully\n")
    }, error = function(e) {
      cat("✗ Forecasting failed:", e$message, "\n")
      stop("Forecasting phase failed")
    })
  }

  # Phase 2: Generate figures (unless skipped)
  if (skip_figures) {
    cat("\n=== Phase 2: Skipping Figure Generation ===\n")
  } else {
    cat("\n=== Phase 2: Generating Figures ===\n")
    tryCatch({
      generate_all_figures(paths, viruses, include_cases, include_hospitalizations)
      cat("✓ Figure generation completed successfully\n")
    }, error = function(e) {
      cat("✗ Figure generation failed:", e$message, "\n")
      # Don't stop execution - figures are optional
    })
  }

  # Phase 3: Generate portal files (unless skipped)
  if (skip_portal) {
    cat("\n=== Phase 3: Skipping Portal File Generation ===\n")
  } else {
    cat("\n=== Phase 3: Generating Portal Files ===\n")
    tryCatch({
      generate_all_portal_files(paths, viruses, include_cases, include_hospitalizations)
      cat("✓ Portal file generation completed successfully\n")
    }, error = function(e) {
      cat("✗ Portal file generation failed:", e$message, "\n")
      # Don't stop execution - portal files are optional
    })
  }

  cat("\n=== Pipeline Execution Complete ===\n")
}
