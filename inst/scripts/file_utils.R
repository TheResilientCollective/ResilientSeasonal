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
#' field with just the year from the epiweek_end column.
#'
#' NOTES:
#' - We might want to go back to the July-June year format
#' - Not really sure what the `date` field represents.  This was from original
#'   make-figures.R
#'
#' @param data Data frame with disease_year, disease_week, and either
#'   epiweek_end or epiweek_start columns
#'
#' @return Original data frame plus: date, monthday, epiweek_end (as Date).
#'   Carries an attribute `date_col` recording which date column the input
#'   used ("epiweek_end" or "epiweek_start"), so downstream output can be
#'   emitted in the caller's original convention.
#'
process_virus_dates <- function(data) {
  # Surface a clear error when input columns are missing, before later
  # operations produce confusing length-0 / NULL-replacement errors.
  has_end   <- "epiweek_end"   %in% names(data)
  has_start <- "epiweek_start" %in% names(data)
  if (!has_end && !has_start) {
    stop("Input must contain either 'epiweek_end' or 'epiweek_start' column.",
         "\nAvailable columns: ", paste(names(data), collapse = ", "))
  }
  required <- c("disease_year", "disease_week")
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0) {
    stop("Missing required input columns: ", paste(missing_cols, collapse = ", "),
         "\nAvailable columns: ", paste(names(data), collapse = ", "))
  }

  # Track which date column the input used so output can preserve it.
  date_col <- if (has_end) "epiweek_end" else "epiweek_start"

  # Normalize to epiweek_end semantics (Saturday end of CDC MMWR week).
  # If only epiweek_start was provided, derive epiweek_end as start + 6 days.
  if (!has_end) {
    data$epiweek_end <- as.Date(data$epiweek_start) + 6
  }

  # Helper function to convert disease year/week to date
  convert_to_date <- function(yearD, weekD) {
    date <- ymd(paste(yearD, "01", "01", sep = "-")) + weeks(weekD - 1)
    return(date)
  }

  # Process epiweek_end column
  data$epiweek_end <- tryCatch(
    as.Date(data$epiweek_end),
    error = function(e) {
      stop("Failed to process epiweek_end column: ", e$message)
    }
  )

  # For csv, we need to overwrite.  For excel it should already be this
  data$disease_year <- as.integer(format(data$epiweek_end, "%Y"))

  # Process disease_year/disease_week to create date column (+3 days to get to Thursday)
  data$date <- tryCatch(
    as.Date(mapply(convert_to_date, data$disease_year, data$disease_week) + 3, format = "%Y-%m-%d"),
    error = function(e) {
      stop("Failed to convert disease_year/disease_week to dates: ", e$message)
    }
  )

  # Create month-day column for year-over-year comparisons
  data$monthday <- tryCatch(
    as.Date(format(ymd(data$epiweek_end), "%m-%d"), format = "%m-%d"),
    error = function(e) {
      stop("Failed to create monthday column: ", e$message)
    }
  )

  attr(data, "date_col") <- date_col

  cat("  Date processing completed\n")
  return(data)
}

#' Get the input date column convention from a processed virus data frame
#'
#' Returns the column name ("epiweek_end" or "epiweek_start") that the caller
#' provided in the original input.  Defaults to "epiweek_end" if the attribute
#' is missing (e.g., the data frame went through an operation that dropped
#' attributes).
#'
#' @param data Data frame returned from `process_virus_dates`/`load_input_data`
#' @return Character string: "epiweek_end" or "epiweek_start"
input_date_col <- function(data) {
  col <- attr(data, "date_col")
  if (is.null(col)) "epiweek_end" else col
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
#' The required columns depend on which data types (cases and/or
#' hospitalizations) the run will actually use.  `cases` is checked only when
#' `include_cases` is TRUE; `weekly_admissions` only when
#' `include_hospitalizations` is TRUE.  Shared date columns are always checked.
#'
#' @param data Data frame loaded from virus data files
#' @param virus_name Name of the virus (for error messages)
#' @param include_cases Whether the run will process case data (default TRUE)
#' @param include_hospitalizations Whether the run will process hospitalization
#'   data (default TRUE)
#'
validate_virus_data <- function(data, virus_name,
                                include_cases = TRUE,
                                include_hospitalizations = TRUE) {
  # Shared date columns are always required
  required_cols <- c("disease_year", "disease_week", "epiweek_end")
  if (include_cases) {
    required_cols <- c(required_cols, "cases")
  }
  if (include_hospitalizations) {
    required_cols <- c(required_cols, "weekly_admissions")
  }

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

  if (any(is.na(data$epiweek_end))) {
    warning("Some epiweek_end values are missing for ", virus_name)
  }

  if (include_cases && all(is.na(data$cases))) {
    stop("All case values are NA for ", virus_name)
  }

  if (include_hospitalizations && all(is.na(data$weekly_admissions))) {
    stop("All weekly_admissions values are NA for ", virus_name)
  }

  # Basic data type checks
  if (!is.numeric(data$disease_year) || !is.numeric(data$disease_week)) {
    stop("disease_year and disease_week must be numeric for ", virus_name)
  }

  cat("  Data validation passed for", virus_name, "\n")
}
