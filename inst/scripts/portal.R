#' EpiNow2 Portal Data Generation
#'
#' This script provides functions for processing EpiNow2 forecasting results
#' into standardized CSV files for external portal consumption (e.g., AirTable).
#' It combines historical observation data with forecast estimates to create
#' comprehensive datasets for data visualization and analysis platforms.
#'
#' Key features:
#' - Standardized CSV output format for external portals
#' - Combined historical + forecast data in single files
#' - Separate processing for cases and hospitalizations
#' - Consistent terminology and data structure across viruses
#' - Confidence interval export (20%, 50%, 90% levels)
#' - Automatic date range handling and forecast extension
#'
#' Output files (per virus):
#' - {Virus}_case_Rt.csv: R_t estimates from case data with confidence intervals
#' - {Virus}_case_reports.csv: Case data with historical observations and forecasts
#' - {Virus}_hosp_Rt.csv: Hospitalization R_t estimates
#' - {Virus}_hosp_reports.csv: Hospital admissions with forecasts
#'
#' @author ResilientSeasonal Development Team

# Load required libraries
library(ggplot2)
library(lubridate)
library(readxl)
library(gridExtra)
library(data.table)

#' Load EpiNow2 results
#'
#' Loads EpiNow2 forecasting results (RDS file) for a specific virus. Maps virus
#' names to appropriate file patterns and validates file existence.
#'
#' @param paths Directory paths for input and output
#' @param virus_name Character string: "COVID", "Influenza", or "RSV"
#' @param output_date Character string for date suffix in results filename (format: "MonDD-YYYY")
#' @param is_hosp Boolean indicating if this is hospital admissions vs cases
#'
#' @return EpiNow2 results object with estimates and forecasts
#'
#' @details
#'
#' Expected RDS filename format: epinow-{virus_name}-{output_date}.rds
#'
#' @examples
#' \dontrun{
#' forecast_results <- load_forecast_results(
#'   paths = list(results_dir = "./Results"),
#'   virus_name = "COVID",
#'   output_date = "Apr26-2025",
#'   is_hosp = FALSE
#' )
#' }
load_forecast_results <- function(paths, virus_name, output_date, is_hosp) {
  hosp_str <- ifelse(is_hosp, "-hosp-", "-")
  fname <- paste0("epinow-", virus_name, hosp_str, output_date, ".rds")
  results_file <- file.path(paths$results_dir, fname)
  if (!file.exists(results_file)) {
    stop("Results file not found: ", results_file)
  }

  readRDS(results_file)
}

#' Process cases data for portal export
#'
#' Processes EpiNow2 case forecasting results into standardized CSV files
#' for external portal consumption. Creates both R_t estimates and comprehensive
#' reports combining historical observations with forecast data.
#'
#' @param virus_name Character string: virus name for file naming and disease column
#' @param virus_data Data frame with raw virus surveillance data (includes historical cases)
#' @param virus_results EpiNow2 results object containing estimates and observations
#' @param portal_dir Directory path for output CSV files
#'
#' @return NULL (creates CSV files as side effects)
#'
#' @details
#' Creates two output files:
#' - {virus_name}_case_Rt.csv: R_t estimates with confidence intervals
#' - {virus_name}_case_reports.csv: Combined historical + forecast case data
#'
#' Processing steps:
#' 1. Extracts R_t and reported_cases estimates from EpiNow2 results
#' 2. Merges observed data with estimates by matching dates
#' 3. Standardizes terminology ("partial data" → "partial-data estimate")
#' 4. Creates comprehensive report extending beyond historical data
#' 5. Exports CSV files with Disease column and confidence intervals
#'
#' @examples
#' \dontrun{
#' process_cases_data(
#'   virus_name = "COVID",
#'   virus_data = covid_raw_data,
#'   virus_results = covid_epinow2_results,
#'   portal_dir = "./ForAirTable/"
#' )
#' }
process_cases_data <- function(virus_name, virus_data, virus_results, portal_dir) {

  cat("Processing cases data for", virus_name, "...\n")

  # Extract estimates
  estim <- virus_results$estimates$summarised
  est_Rt <- estim[estim$variable == "R", ]
  est_report <- estim[estim$variable == "reported_cases", ]
  obs_cases <- virus_results$estimates$observations

  # Add observations to estimates
  est_report$Observations <- NA
  for (ii in seq_along(obs_cases$date)) {
    aux0 <- which(est_report$date == obs_cases$date[ii])
    est_report$Observations[aux0] <- obs_cases$confirm[ii]
  }

  # Standardize terminology
  est_Rt <- standardize_partial_data_labels(est_Rt)

  # Prepare report data with disease column
  est_report1 <- cbind(Disease = virus_name, est_report[, c(1, 14, 4, 5, 8:13)])
  est_report1 <- standardize_partial_data_labels(est_report1)

  # Create comprehensive report combining historical and forecast data
  temp_report <- create_comprehensive_report(virus_name, virus_data, est_report1)

  # Round-trip the caller's date column convention back to the output.
  temp_report <- denormalize_date_column(temp_report, "epiweek_end",
                                         input_date_col(virus_data))

  # Write output files
  rt_file <- file.path(portal_dir, paste0(virus_name, "_case_Rt.csv"))
  reports_file <- file.path(portal_dir, paste0(virus_name, "_case_reports.csv"))

  write.csv(cbind(Disease = virus_name, est_Rt[, -3]), file = rt_file, row.names = FALSE)
  write.csv(temp_report, file = reports_file, row.names = FALSE, na = "")

  cat("  Exported", virus_name, "cases data to portal files\n")
}

#' Rename and shift a normalized epiweek_end column back to the caller's
#' original convention.  If the input used `epiweek_start`, values are shifted
#' back by 6 days; otherwise the data frame is returned unchanged.  Preserves
#' the original column position so downstream consumers reading by index still
#' work.
#'
#' @param df Data frame containing a column named `from_col`
#' @param from_col Internal column name (always "epiweek_end")
#' @param to_col Caller's original column name ("epiweek_end" or "epiweek_start")
denormalize_date_column <- function(df, from_col, to_col) {
  if (to_col == from_col) {
    return(df)
  }
  pos <- match(from_col, names(df))
  df[[to_col]] <- as.Date(df[[from_col]]) - 6
  df[[from_col]] <- NULL
  new_order <- append(setdiff(names(df), to_col), to_col, after = pos - 1)
  df[, new_order, drop = FALSE]
}


#' Standardize "partial data" terminology in data frames
#'
#' @param data_frame Data frame with potential "type" column containing EpiNow2 terminology
#' @return Data frame with standardized terminology ("partial data" → "partial-data estimate")
standardize_partial_data_labels <- function(data_frame) {
  if ("type" %in% names(data_frame)) {
    partial_idx <- which(data_frame$type == "estimate based on partial data")
    data_frame$type[partial_idx] <- "partial-data estimate"
  }
  return(data_frame)
}

#' Create comprehensive report combining historical and forecast data
#'
#' Combines historical case observations with EpiNow2 estimates and forecasts
#' into a single comprehensive dataset. Extends data range to include future
#' forecast dates beyond the historical observation period.
#'
#' @param virus_name Character string: virus name for Disease column
#' @param virus_data Data frame with raw historical virus surveillance data
#' @param est_report1 Data frame with processed EpiNow2 estimates (includes Disease column)
#'
#' @return Data frame with columns: Disease, epiweek_end, cases, Type, Lower90, Lower50, Lower20, Upper20, Upper50, Upper90
#'
#' @details
#' Processing workflow:
#' 1. Starts with historical case data (epiweek_end, cases columns)
#' 2. Adds empty estimate columns (Type, confidence intervals)
#' 3. Fills estimates for dates that match historical data
#' 4. Extends data range for forecast-only dates beyond historical period
#' 5. Creates weekly forecast sequence from last historical date + 7 days
#'
#' Date handling: Uses 7-day increments for weekly forecast extension
#' Missing values: Uses NA for dates without estimates or observations
create_comprehensive_report <- function(virus_name, virus_data, est_report1) {

  # Start with historical data
  temp_report <- cbind(
    Disease = virus_name,
    virus_data[, c("epiweek_end", "cases")]
  )

  # Add empty columns for estimates
  temp_report$Type <- NA
  temp_report$Median <- NA
  temp_report$Lower90 <- NA
  temp_report$Lower50 <- NA
  temp_report$Lower20 <- NA
  temp_report$Upper20 <- NA
  temp_report$Upper50 <- NA
  temp_report$Upper90 <- NA

  # Fill in estimates where dates match historical data
  for (ii in seq_len(nrow(temp_report))) {
    matching_idx <- which(est_report1$date == temp_report$epiweek_end[ii])
    if (length(matching_idx) > 0) {
      temp_report[ii, 4:11] <- c(
        est_report1[matching_idx, 4:11]
      )
    }
  }

  # Add forecast-only dates that extend beyond historical data
  max_historical_date <- max(as.Date(temp_report$epiweek_end))
  max_forecast_date <- max(est_report1$date)

  if (max_forecast_date > max_historical_date) {
    new_dates <- seq(max_historical_date + 7, max_forecast_date, by = 7)

    # Add empty rows first
    aux_ind <- nrow(temp_report) + 1
    for (ii in seq_along(new_dates)) {
      temp_report <- rbind(temp_report, NA)
    }
    aux_ind2 <- nrow(temp_report)

    # Fill in the new rows
    st <- 1
    for (ii in aux_ind:aux_ind2) {
      temp_report$Disease[ii] <- virus_name
      temp_report$epiweek_end[ii] <- new_dates[st]
      jj <- as.Date(new_dates[st])
      aux0 <- which(est_report1$date == jj)
      if (length(aux0) > 0) {
        temp_report[ii, 4:11] <- c(est_report1[aux0, 4:11])
      }
      st <- st + 1
    }
  }

  return(temp_report)
}


#' Process hospital data for portal export
#'
#' Processes EpiNow2 hospitalization forecasting results into standardized CSV files.
#' Unlike case data processing, this focuses on observed + forecast data only,
#' filtering to weekly intervals and relevant date ranges for hospital admissions.
#'
#' @param virus_name Character string: virus name for file naming and Disease column
#' @param virus_results EpiNow2 results object from hospitalization analysis
#' @param portal_dir Directory path for output CSV files
#'
#' @return NULL (creates CSV files as side effects)
#'
#' @details
#' Creates two output files:
#' - {virus_name}_hosp_Rt.csv: Hospitalization R_t estimates with confidence intervals
#' - {virus_name}_hosp_reports.csv: Hospital admission data (observed + forecasts)
#'
#' Key differences from case processing:
#' - Filters to observed data and forecasts only (no historical extension)
#' - Uses weekly forecast intervals starting from last observation date + 7 days
#' - More selective date filtering for hospital-specific reporting needs
#'
#' Processing steps:
#' 1. Extracts R_t and reported_cases (admissions) from EpiNow2 results
#' 2. Merges observed admissions with estimates by date matching
#' 3. Filters to relevant date ranges (observed + weekly forecasts)
#' 4. Exports CSV files with Disease column and confidence intervals
process_hospital_data <- function(virus_name, virus_results, portal_dir) {

  cat("Processing hospital data for", virus_name, "...\n")

  # Extract estimates
  estim <- virus_results$estimates$summarised
  est_rt <- estim[estim$variable == "R", ]
  est_report <- estim[estim$variable == "reported_cases", ]
  obs_cases <- virus_results$estimates$observations

  # Add observations to estimates
  est_report$Observations <- NA
  for (ii in seq_along(obs_cases$date)) {
    aux0 <- which(est_report$date == obs_cases$date[ii])
    est_report$Observations[aux0] <- obs_cases$confirm[ii]
  }

  # Standardize terminology
  est_rt <- standardize_partial_data_labels(est_rt)

  # Prepare report data with disease column
  est_report1 <- cbind(Disease = virus_name,
                       est_report[, c(1, 14, 4, 5, 8:13)])
  est_report1 <- standardize_partial_data_labels(est_report1)

  # Filter to observed and forecast data only
  filter_condition <- !is.na(est_report1$Observations) |
                      est_report1$type == "forecast"
  est_report2 <- subset(est_report1, filter_condition)

  # Create weekly forecast dates
  aux_date <- max(as.Date(obs_cases$date))
  new_dates <- seq(as.Date(aux_date + 7), max(est_report2$date), by = 7)
  date_condition <- est_report2$date <= aux_date |
                    est_report2$date %in% new_dates
  est_report2 <- subset(est_report2, date_condition)

  # Write output files
  rt_file <- file.path(portal_dir, paste0(virus_name, "_hosp_Rt.csv"))
  reports_file <- file.path(portal_dir, paste0(virus_name, "_hosp_reports.csv"))

  write.csv(cbind(Disease = virus_name, est_rt[, -3]),
            file = rt_file, row.names = FALSE)
  write.csv(est_report2, file = reports_file, row.names = FALSE, na = "")

  cat("  Exported", virus_name, "hospital data to portal files\n")
}

#' Generate all portal files
#'
#' Main orchestration function that processes all viruses (COVID, Influenza, RSV)
#' for both cases and hospitalizations data, creating comprehensive CSV exports
#' for external portal consumption. Uses the standardized paths structure with
#' input data and results directories.
#'
#' @param paths Named list containing all required directory paths:
#'   \item{current_data_dir}{Directory containing current surveillance data}
#'   \item{results_dir}{Directory containing EpiNow2 forecast results}
#'   \item{portal_dir}{Output directory for portal CSV files}
#'
#' @return NULL (creates multiple CSV files as side effects)
#'
#' Output files generated (12 total):
#' - Cases: COVID_case_Rt.csv, COVID_case_reports.csv, Influenza_case_Rt.csv,
#'   Influenza_case_reports.csv, RSV_case_Rt.csv, RSV_case_reports.csv
#' - Hospitalizations: COVID_hosp_Rt.csv, COVID_hosp_reports.csv, Influenza_hosp_Rt.csv,
#'   Influenza_hosp_reports.csv, RSV_hosp_Rt.csv, RSV_hosp_reports.csv
#'
#' Processing workflow:
#' 1. Loads Excel data files for all three viruses
#' 2. Determines output date from most recent COVID data + 6 days
#' 3. Processes cases data for each virus using EpiNow2 results
#' 4. Processes hospitalization data (with graceful handling of missing files)
#' 5. Exports standardized CSV files with Disease columns and confidence intervals
#'
#' @examples
#' \dontrun{
#' # Process all portal files for current directory
#' generate_all_portal_files(".")
#'
#' # Process for specific directory structure
#' generate_all_portal_files("/path/to/epinow2/analysis")
#' }
generate_all_portal_files <- function(paths, viruses,
                                      include_cases = TRUE,
                                      include_hospitalizations = TRUE) {
  cat("Using paths:\n")
  cat("  Current data:", paths$current_data_dir, "\n")
  cat("  Results input:", paths$results_dir, "\n")
  cat("  Portal output:", paths$portal_dir, "\n")

  # Load data for each requested virus (needed for cases processing and to
  # determine the output date stamp when only hospitalizations are enabled).
  virus_data_list <- setNames(
    lapply(viruses, function(v) load_input_data(paths, v)),
    viruses
  )

  first_data <- virus_data_list[[1]]
  output_date <- format(as.Date(max(first_data$epiweek_end)) + 6, "%b%d-%Y")
  cat("Processing results for date:", output_date, "\n")

  if (include_cases) {
    cat("\n=== Processing Cases Data ===\n")
    for (virus in viruses) {
      forecast_results <- load_forecast_results(paths, virus, output_date, FALSE)
      process_cases_data(virus, virus_data_list[[virus]], forecast_results, paths$portal_dir)
    }
  }

  if (include_hospitalizations) {
    cat("\n=== Processing Hospital Data ===\n")
    for (virus in viruses) {
      forecast_results <- load_forecast_results(paths, virus, output_date, TRUE)
      process_hospital_data(virus, forecast_results, paths$portal_dir)
    }
  }

  cat("\n=== Portal data generation completed ===\n")
}
