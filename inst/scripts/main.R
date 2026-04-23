#!/usr/bin/env Rscript

#' EpiNow2 Seasonal Virus Forecasting - Command Line Interface
#'
#' This script provides a command-line interface for the ResilientSeasonal
#' EpiNow2 forecasting pipeline. It handles argument parsing and calls the
#' core forecasting functionality.
#'
#' This is the entry point that ResilientSeasonal package users would use
#' to run forecasts directly from the command line or RStudio.
#'
#' @author ResilientSeasonal Team

# Source the core forecasting functionality
if (file.exists("seasonal_forecast.R")) {
  source("seasonal_forecast.R")
} else if (file.exists("inst/scripts/seasonal_forecast.R")) {
  source("inst/scripts/seasonal_forecast.R")
} else {
  stop("Cannot find seasonal_forecast.R script from working directory: ", getwd(),
       ". Please ensure it's in the same directory.")
}

#' Command-line interface for the EpiNow2 forecasting simulator
#'
#' Parses command-line arguments and executes the simulation.
#' Usage: Rscript main.R --input_dir path/to/input --output_dir path/to/output
#'        [--skip_forecast] [--skip_figures] [--skip_portal]
#'
main <- function() {
  # Parse command line arguments
  args <- commandArgs(trailingOnly = TRUE)

  if (length(args) == 0) {
    cat("Usage: Rscript main.R --input_dir <path> --output_dir <path>\n")
    cat("       [--skip_forecast] [--skip_figures] [--skip_portal]\n")
    cat("       [--virus <names>] [--skip_cases] [--skip_hospitalizations]\n")
    cat("\n")
    cat("Required arguments:\n")
    cat("  --input_dir   Directory containing input data files and configuration\n")
    cat("  --output_dir  Directory for simulation results\n")
    cat("\n")
    cat("Optional flags:\n")
    cat("  --skip_forecast          Skip simulation run\n")
    cat("  --skip_figures           Skip visualization plot generation\n")
    cat("  --skip_portal            Skip portal file generation for export\n")
    cat("  --virus <names>          Comma-separated subset of COVID,Influenza,RSV\n")
    cat("                           (default: all three)\n")
    cat("  --skip_cases             Exclude case data processing\n")
    cat("  --skip_hospitalizations  Exclude hospitalization data processing\n")
    cat("\n")
    cat("Examples:\n")
    cat("  Rscript main.R --input_dir ./data --output_dir ./results\n")
    cat("  Rscript main.R --input_dir ./data --output_dir ./results --skip_figures\n")
    cat("  Rscript main.R --input_dir ./data --output_dir ./results --virus COVID --skip_hospitalizations\n")
    quit(status = 1)
  }

  # Initialize variables with defaults
  input_dir <- NULL
  output_dir <- NULL
  skip_forecast <- FALSE
  skip_figures <- FALSE
  skip_portal <- FALSE
  viruses <- SUPPORTED_VIRUSES
  include_cases <- TRUE
  include_hospitalizations <- TRUE

  # Parse arguments
  i <- 1
  while (i <= length(args)) {
    if (args[i] == "--input_dir" && i < length(args)) {
      input_dir <- args[i + 1]
      i <- i + 2
    } else if (args[i] == "--output_dir" && i < length(args)) {
      output_dir <- args[i + 1]
      i <- i + 2
    } else if (args[i] == "--skip_forecast") {
      skip_forecast <- TRUE
      i <- i + 1
    } else if (args[i] == "--skip_figures") {
      skip_figures <- TRUE
      i <- i + 1
    } else if (args[i] == "--skip_portal") {
      skip_portal <- TRUE
      i <- i + 1
    } else if (args[i] == "--virus" && i < length(args)) {
      viruses <- trimws(strsplit(args[i + 1], ",", fixed = TRUE)[[1]])
      i <- i + 2
    } else if (args[i] == "--skip_cases") {
      include_cases <- FALSE
      i <- i + 1
    } else if (args[i] == "--skip_hospitalizations") {
      include_hospitalizations <- FALSE
      i <- i + 1
    } else {
      cat("Unknown argument:", args[i], "\n")
      quit(status = 1)
    }
  }

  # Validate required arguments
  if (is.null(input_dir) || is.null(output_dir)) {
    cat("Error: Both --input_dir and --output_dir are required\n")
    quit(status = 1)
  }

  # Validate directories exist
  if (!dir.exists(input_dir)) {
    cat("Error: Input directory does not exist:", input_dir, "\n")
    quit(status = 1)
  }

  # Create output directory if it doesn't exist
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Execute the simulation with parsed parameters
  tryCatch({
    run_seasonal_forecast(input_dir, output_dir,
                          skip_forecast = skip_forecast,
                          skip_figures = skip_figures,
                          skip_portal = skip_portal,
                          viruses = viruses,
                          include_cases = include_cases,
                          include_hospitalizations = include_hospitalizations)
  }, error = function(e) {
    cat("Simulation failed:", e$message, "\n")
    quit(status = 1)
  })
}

# Execute main function when run from command line
main()
