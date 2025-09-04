library(lubridate)
library(readxl)
library(data.table)


#' Process virus data date columns
#'
#' Converts disease surveillance dates and epiweek dates to standardized Date
#' objects.  Creates additional date columns needed for analysis and
#' visualization.
#'
#' For CSV input, we have a disease_year which spans calendar years.  It holds
#' the last 2 digits of the calendar years starting with July and ending with
#' June, separated with an underscore (e.g., 7/1/2022 and 6/30/2023 both yield
#' "22_23").  Since the forecast code expects a calendar year, we replace this
#' field with just the year from the epiweek_start column.
#'
#' NOTES:
#' - We might want to go back to the July-June year format
#' - Not really sure what the `date` field represents.  This was from original
#'   make-figures.R
#'
#' @param data Data frame with disease_year, disease_week, epiweek_start columns
#'
#' @return Original data frame plus: date, monthday, epiweek_start (as Date)
#'
process_virus_dates <- function(data) {
  # Helper function to convert disease year/week to date
  convert_to_date <- function(yearD, weekD) {
    date <- ymd(paste(yearD, "01", "01", sep = "-")) + weeks(weekD - 1)
    return(date)
  }

  # Process epiweek_start column
  data$epiweek_start <- tryCatch(
    as.Date(data$epiweek_start),
    error = function(e) {
      stop("Failed to process epiweek_start column: ", e$message)
    }
  )

  # For csv, we need to overwrite.  For excel it should already be this
  data$disease_year <- format(data$epiweek_start, "%Y")

  # Process disease_year/disease_week to create date column (+3 days to get to Thursday)
  data$date <- tryCatch(
    as.Date(mapply(convert_to_date, data$disease_year, data$disease_week) + 3, format = "%Y-%m-%d"),
    error = function(e) {
      stop("Failed to convert disease_year/disease_week to dates: ", e$message)
    }
  )

  # Create month-day column for year-over-year comparisons
  data$monthday <- tryCatch(
    as.Date(format(ymd(data$epiweek_start), "%m-%d"), format = "%m-%d"),
    error = function(e) {
      stop("Failed to create monthday column: ", e$message)
    }
  )

  cat("  Date processing completed\n")
  return(data)
}

#' Load input data for one virus
#'
#' Find the input file with `virus_name` in the file name.  There must be only
#' one, or we stop the run.  Load either csv or excel data into a data frame,
#' process the date columns, and return.
#'
#' @param paths Directory paths for input and output
#' @param virus_name Name of the virus (for file reading and output files)
#'
#' @return data frame with information loaded
#'
load_input_data <- function(paths, virus_name) {
  data_pattern <- switch(virus_name,
                         "COVID" = "COVID",
                         "Influenza" = "FLU",
                         "RSV" = "RSV"
  )
  data_file <- grep(data_pattern,
                    list.files(paths$current_data_dir, full.names = FALSE),
                    value = TRUE)
  if (length(data_file) == 0) {
    stop("No files found matching pattern: ", data_pattern)
  }
  if (length(data_file) > 1) {
    stop("Multiple files found:\n.   ", paste(data_file, sep="    \n"))
  }
  file_path <- file.path(paths$current_data_dir, data_file)
  cat("  Loading data from:", file_path, "\n")
  file_ext <- tools::file_ext(tolower(data_file))

  raw_data <- switch(file_ext,
         "xlsx" = read_excel(file_path),
         "xls"  = read_excel(file_path),
         "csv"  = read.csv(file_path),
         stop("Unsupported file type: ", file_ext)
  )

  process_virus_dates(raw_data)
}

#' Validate virus data structure and content
#'
#' Checks that the loaded virus data has required columns and valid data values.
#' This validation should be called before running forecasts to catch data
#' issues early.  No need to check the result.  This function calls `stop` if
#' any issues are found.
#'
#' @param data Data frame loaded from virus data files
#' @param virus_name Name of the virus (for error messages)
#'
validate_virus_data <- function(data, virus_name) {
  # Check required columns
  required_cols <- c("disease_year", "disease_week", "epiweek_start", "cases")
  missing_cols <- required_cols[!required_cols %in% names(data)]
  if (length(missing_cols) > 0) {
    stop("Missing required columns for ", virus_name, ": ",
         paste(missing_cols, collapse = ", "),
         "\nAvailable columns: ", paste(names(data), collapse = ", "))
  }

  # Check for missing values in critical date columns
  if (any(is.na(data$disease_year)) || any(is.na(data$disease_week))) {
    stop("Missing values found in disease_year or disease_week columns for ", virus_name)
  }

  if (any(is.na(data$epiweek_start))) {
    warning("Some epiweek_start values are missing for ", virus_name)
  }

  # Check cases column has some non-NA values
  if (all(is.na(data$cases))) {
    stop("All case values are NA for ", virus_name)
  }

  # Basic data type checks
  if (!is.numeric(data$disease_year) || !is.numeric(data$disease_week)) {
    stop("disease_year and disease_week must be numeric for ", virus_name)
  }

  cat("  Data validation passed for", virus_name, "\n")
}
