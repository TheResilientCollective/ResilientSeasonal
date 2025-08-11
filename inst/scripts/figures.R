#' EpiNow2 Figure Generation
#'
#' This script provides functions for creating comprehensive visualizations
#' from EpiNow2 seasonal virus forecasting results. It generates multiple
#' types of plots including incidence comparisons, year-over-year trends,
#' R_t estimates, and forecast validation plots.
#'
#' Key features:
#' - Multi-virus incidence comparison plots
#' - Year-over-year seasonal pattern analysis
#' - EpiNow2 forecast visualization (R_t, infections, hospitalizations)
#' - Forecast validation against observed data
#' - Cross-virus R_t comparisons (cases vs hospitalizations)
#' - High-resolution PNG output with consistent styling
#' - Automated date labeling and legend management
#'
#' Output plot types:
#' - compare-infections-{date}.png: Current year multi-virus comparison
#' - {virus}-compare-years-{date}.png: Year-over-year seasonal patterns
#' - {virus}-Rt-{date}.png: Reproduction number estimates
#' - {virus}-infections-{date}.png: Case/hospitalization forecasts
#' - {virus}-{type}-{prev_date}vsReal-{date}.png: Forecast validation
#' - {virus}-Rt-cases-hosp_{date}.png: R_t comparison plots
#'
#' @author ResilientSeasonal Development Team

# Load required libraries
library(EpiNow2)
library(ggplot2)
library(lubridate)
library(readxl)
library(gridExtra)
library(data.table)

#' Convert disease year and week to date
#'
#' @param yearD Disease surveillance year (e.g., 2024)
#' @param weekD Disease surveillance week number (1-53)
#' @return Date object representing the start of the specified disease week
convert_to_date <- function(yearD, weekD) {
  date <- ymd(paste(yearD, "01", "01", sep = "-")) + weeks(weekD - 1)
  return(date)
}

#' Load and prepare virus data
#'
#' @param data_dir Directory to look for virus case data excel files
#' @param virus_name Name of the virus for file pattern matching
#' @param filename Optional specific filename to load (if NULL, chooses most recent)
#' @return Data frame with processed date columns
load_virus_data <- function(data_dir, virus_name, filename = NULL) {

  # Validate virus name
  pattern_map <- list(
    "COVID" = "COVID",
    "Influenza" = "FLU",
    "RSV" = "RSV"
  )

  pattern <- pattern_map[[virus_name]]
  if (is.null(pattern)) {
    stop("Unknown virus name '", virus_name, "'. Valid options: ",
         paste(names(pattern_map), collapse = ", "))
  }

  cat("Loading data for", virus_name, "...\n")

  # Find matching files
  if (is.null(filename)) {
    all_files <- list.files(data_dir, full.names = FALSE)
    matching_files <- grep(pattern, all_files, value = TRUE)

    if (length(matching_files) == 0) {
      stop("No data files found for virus '", virus_name, "' in directory: ", data_dir,
           "\nLooked for files containing pattern: '", pattern, "'")
    }

    if (length(matching_files) > 1) {
      # Get file info with creation times
      file_paths <- file.path(data_dir, matching_files)
      file_info <- file.info(file_paths)

      # Choose most recent file
      most_recent_idx <- which.max(file_info$mtime)
      chosen_file <- matching_files[most_recent_idx]

      cat("  Multiple files found for", virus_name, ". Choosing most recent:", chosen_file, "\n")
    } else {
      chosen_file <- matching_files[1]
    }

    file_path <- chosen_file
  } else {
    # Use specified filename
    if (!file.exists(file.path(data_dir, filename))) {
      stop("Specified file '", filename, "' not found in directory: ", data_dir)
    }
    file_path <- filename
    cat("  Using specified file:", filename, "\n")
  }

  # Load data
  full_path <- file.path(data_dir, file_path)
  data <- tryCatch(
    read_excel(full_path),
    error = function(e) {
      stop("Failed to read Excel file '", file_path, "': ", e$message)
    }
  )

  cat("  Successfully loaded", nrow(data), "rows from:", file_path, "\n")

  # Validate required date columns
  has_disease_date <- "disease_year" %in% names(data) && "disease_week" %in% names(data)
  has_epiweek <- "epiweek_start" %in% names(data)

  if (!has_disease_date) {
    stop("Missing required date columns for ", virus_name,
         ". Need 'disease_year' and 'disease_week' columns. Available: ",
         paste(names(data), collapse = ", "))
  }

  if (!has_epiweek) {
    stop("Missing required 'epiweek_start' column for ", virus_name,
         ". Available columns: ", paste(names(data), collapse = ", "))
  }

  # Process disease_year/disease_week to create date column
  if (any(is.na(data$disease_year)) || any(is.na(data$disease_week))) {
    stop("Missing values found in disease_year or disease_week columns for ", virus_name)
  }

  data$date <- tryCatch(
    as.Date(mapply(convert_to_date, data$disease_year, data$disease_week) + 3, format = "%Y-%m-%d"),
    error = function(e) {
      stop("Failed to convert disease_year/disease_week to dates for ", virus_name, ": ", e$message)
    }
  )

  cat("  Processed dates from disease_year/disease_week columns\n")

  # Process epiweek_start column
  data$epiweek_start <- tryCatch(
    as.Date(data$epiweek_start),
    error = function(e) {
      stop("Failed to process epiweek_start column for ", virus_name, ": ", e$message)
    }
  )

  if (any(is.na(data$epiweek_start))) {
    warning("Some epiweek_start values could not be converted to dates for ", virus_name)
  }

  cat("  Processed epiweek_start column\n")

  # Create month-day column for year comparisons
  data$monthday <- tryCatch(
    as.Date(format(ymd(data$epiweek_start), "%m-%d"), format = "%m-%d"),
    error = function(e) {
      stop("Failed to create monthday column for ", virus_name, ": ", e$message)
    }
  )

  # Validate essential data columns
  if (!"cases" %in% names(data)) {
    stop("Required 'cases' column missing for ", virus_name,
         ". Available columns: ", paste(names(data), collapse = ", "))
  }

  if (all(is.na(data$cases))) {
    stop("All case values are NA for ", virus_name)
  }

  cat("  Data validation completed for", virus_name, "\n")
  return(data)
}

#' Create current year comparison plot (all viruses together)
#'
#' Generates a multi-virus comparison plot showing case trends for COVID-19,
#' Influenza, and RSV from January 1st of the current year onwards. Creates
#' a line plot with distinct colors for each virus to facilitate comparison
#' of seasonal patterns and relative magnitudes.
#'
#' @param paths List containing directory paths (figures_dir for output)
#' @param covid_data Data frame with COVID-19 case data (requires epiweek_start, cases columns)
#' @param flu_data Data frame with Influenza case data (requires epiweek_start, cases columns)
#' @param rsv_data Data frame with RSV case data (requires epiweek_start, cases columns)
#' @param output_date Character string for date suffix in filename (format: "MonDD-YYYY")
#'
#' @return NULL (creates PNG file as side effect)
#'
#' @details
#' Output file: compare-infections-{output_date}.png
#' Resolution: 8x5.2 inches at 300 DPI
#' Color scheme: SARS-CoV-2 (red), Influenza (blue), RSV (dark green)
#' Data filtering: Only includes data from 2024-01-01 onwards
#'
#' @examples
#' \dontrun{
#' create_current_year_comparison(
#'   paths = list(figures_dir = "./Figures"),
#'   covid_data = covid_df,
#'   flu_data = flu_df,
#'   rsv_data = rsv_df,
#'   output_date = "Apr26-2025"
#' )
#' }
create_current_year_comparison <- function(paths, covid_data, flu_data,
                                           rsv_data, output_date) {

  virus_colors <- c("SARS-CoV-2" = "red", "Influenza" = "blue", "RSV" = "darkgreen")
  ppi <- 300

  filename <- file.path(paths$figures_dir, paste0("compare-infections-", output_date, ".png"))
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  p <- ggplot() +
    geom_line(
      data = covid_data[covid_data$date >= "2024-01-01", ],
      aes(x = epiweek_start, y = cases, color = "SARS-CoV-2"),
      linewidth = 1.5
    ) +
    geom_line(
      data = flu_data[flu_data$date >= "2024-01-01", ],
      aes(x = epiweek_start, y = cases, color = "Influenza"),
      linewidth = 1.5
    ) +
    geom_line(
      data = rsv_data[rsv_data$date >= "2024-01-01", ],
      aes(x = epiweek_start, y = cases, color = "RSV"),
      linewidth = 1.5
    ) +
    xlab("Date") +
    ylab("Number of cases") +
    ggtitle("Current Year") +
    theme_bw() +
    scale_color_manual(name = "legend", values = virus_colors) +
    theme(legend.title = element_blank())

  print(p)
  dev.off()

  cat("  Created current year comparison:", filename, "\n")
}

#' Create year-over-year comparison plot for a single virus
#'
#' Generates a seasonal comparison plot showing case trends for a single virus
#' across multiple years (2022-2025). Uses month-day alignment to compare
#' seasonal patterns independent of absolute dates. Handles virus-specific
#' start dates (COVID starts from April 2022, others from January 2022).
#'
#' @param paths List containing directory paths (figures_dir for output)
#' @param virus_data Data frame with virus case data (requires epiweek_start, cases, monthday columns)
#' @param virus_name Character string: "COVID", "Influenza", or "RSV"
#' @param output_date Character string for date suffix in filename (format: "MonDD-YYYY")
#'
#' @return NULL (creates PNG file as side effect)
#'
#' @details
#' Output file: {virus_name_lower}-compare-years-{output_date}.png
#' Resolution: 8x5.2 inches at 300 DPI
#' Color scheme: 2022 (blue), 2023 (dark green), 2024 (red), 2025 (orange)
#' COVID-19 special handling: Starts from April 2022 instead of January 2022
#' Year filtering: Automatically filters data into year ranges and only plots years with data
#'
#' @examples
#' \dontrun{
#' create_year_comparison(
#'   paths = list(figures_dir = "./Figures"),
#'   virus_data = covid_df,
#'   virus_name = "COVID",
#'   output_date = "Apr26-2025"
#' )
#' }
create_year_comparison <- function(paths, virus_data, virus_name, output_date) {

  year_colors <- c("2022" = "blue", "2023" = "darkgreen", "2024" = "red", "2025" = "orange")
  ppi <- 300

  # Determine title and filename
  plot_title <- switch(virus_name,
    "COVID" = "SARS-CoV-2",
    "Influenza" = "Influenza",
    "RSV" = "RSV"
  )

  filename <- file.path(paths$figures_dir,
                         paste0(tolower(virus_name), "-compare-years-", output_date, ".png"))
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  # Filter by years and create plot
  p <- ggplot()

  # Add lines for each year (adjust start date for COVID)
  start_date_2022 <- if (virus_name == "COVID") "2022-04-01" else "2022-01-01"

  if (nrow(virus_data[virus_data$epiweek_start >= start_date_2022 & virus_data$epiweek_start < "2023-01-01", ]) > 0) {
    p <- p + geom_line(
      data = virus_data[virus_data$epiweek_start >= start_date_2022 & virus_data$epiweek_start < "2023-01-01", ],
      aes(x = monthday, y = cases, color = "2022"),
      linewidth = 1.5
    )
  }

  if (nrow(virus_data[virus_data$epiweek_start >= "2023-01-01" & virus_data$epiweek_start < "2024-01-01", ]) > 0) {
    p <- p + geom_line(
      data = virus_data[virus_data$epiweek_start >= "2023-01-01" & virus_data$epiweek_start < "2024-01-01", ],
      aes(x = monthday, y = cases, color = "2023"),
      linewidth = 1.5
    )
  }

  if (nrow(virus_data[virus_data$epiweek_start >= "2024-01-01" & virus_data$epiweek_start < "2025-01-01", ]) > 0) {
    p <- p + geom_line(
      data = virus_data[virus_data$epiweek_start >= "2024-01-01" & virus_data$epiweek_start < "2025-01-01", ],
      aes(x = monthday, y = cases, color = "2024"),
      linewidth = 1.5
    )
  }

  if (nrow(virus_data[virus_data$epiweek_start >= "2025-01-01", ]) > 0) {
    p <- p + geom_line(
      data = virus_data[virus_data$epiweek_start >= "2025-01-01", ],
      aes(x = monthday, y = cases, color = "2025"),
      linewidth = 1.5
    )
  }

  p <- p +
    xlab("Date") +
    ylab("Number of cases") +
    ggtitle(plot_title) +
    scale_x_date(date_labels = "%b %d") +
    theme_bw() +
    scale_color_manual(name = "legend", values = year_colors) +
    theme(legend.title = element_blank())

  print(p)
  dev.off()

  cat("  Created year comparison for", virus_name, ":", filename, "\n")
}

#' Replace "partial data" with "preliminary data" in legend of estimate plots
#'
#' Estimates that are within the reporting delay window are labeled "partial
#' data" in epinow2.  Here we prefer "preliminary data"
#'
#' @param plot_data Plot data from EpiNow2 results
#' @return Modified plot data
relabel_partial_data_legend <- function(plot_data) {
  if ("type" %in% names(plot_data$data)) {
    partial_idx <- which(plot_data$data$type == "Estimate based on partial data")
    plot_data$data$type[partial_idx] <- "Estimate based on preliminary data"
  }
  return(plot_data)
}

#' Create EpiNow2 forecast plots for a virus
#'
#' Generates comprehensive forecast visualization plots from EpiNow2 results
#' including R_t estimates, infection/case forecasts, validation plots, and
#' comparison plots. Handles both cases and hospitalizations data types with
#' appropriate labeling and specialized plot types.
#'
#' @param paths List containing directory paths (results_dir, figures_dir, current_data_dir)
#' @param virus_name Character string: "COVID", "Influenza", or "RSV"
#' @param data_type Character string: "cases" for case data or "hosp" for hospitalizations
#' @param output_date Character string for date suffix in filename (format: "MonDD-YYYY")
#'
#' @return NULL (creates multiple PNG files as side effects)
#'
#' @details
#' Creates multiple plot types:
#' - R_t estimate plot: {virus}-Rt[-hosp]-{date}.png
#' - Infections/cases plot: {virus}-infections[-hosp]-{date}.png
#' - Validation plot: {virus}-{type}-{prev_date}vsReal-{date}.png
#' - R_t comparison (cases only): {virus}-Rt-cases-hosp_{date}.png
#' - Hospital reports (hosp only): {virus}-hosp-{date}.png
#'
#' Resolution: 8x5.2 inches at 300 DPI
#' Legend handling: Replaces "partial data" with "preliminary data"
#' Date formatting: Weekly breaks with "Mon DD" format
#'
#' @examples
#' \dontrun{
#' create_forecast_plots(
#'   paths = list(results_dir = "./Results", figures_dir = "./Figures"),
#'   virus_name = "COVID",
#'   data_type = "cases",
#'   output_date = "Apr26-2025"
#' )
#' }
create_forecast_plots <- function(paths, virus_name, data_type = "cases", output_date) {

  cat("  Creating forecast plots for", virus_name, data_type, "\n")

  # Load results
  suffix <- if (data_type == "hosp") "-hosp" else ""
  results_file <- file.path(paths$results_dir,
                            paste0("epinow-", virus_name, suffix, "-", output_date, ".rds"))

  if (!file.exists(results_file)) {
    cat("    WARNING: Results file not found:", results_file, "\n")
    return()
  }

  results <- readRDS(results_file)

  suffix_label <- if (data_type == "hosp") "-hosp" else ""
  data_label <- if (data_type == "hosp") "Admissions" else "New cases"

  # Create date breaks for x-axis
  date_breaks <- as.Date.numeric(seq(
    as.numeric(as.Date(min(results$plots$R$data$date) - 1)),
    as.numeric(as.Date(max(results$plots$R$data$date) + 7)),
    by = 7
  ))

  ppi <- 300

  # 1. R_t plot
  rt_plot <- relabel_partial_data_legend(results$plots$R)
  filename <- file.path(paths$figures_dir,
                        paste0(tolower(virus_name), "-Rt", suffix_label, "-", output_date, ".png"))
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  p <- rt_plot + scale_x_continuous(breaks = date_breaks,
                                    labels = format(date_breaks, "%b %d"))
  print(p)
  dev.off()

  # 2. Infections/Cases plot
  infections_plot <- relabel_partial_data_legend(results$plots$infections)
  filename <- file.path(paths$figures_dir,
                        paste0(tolower(virus_name), "-infections", suffix_label, "-", output_date, ".png"))
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  p <- infections_plot +
    labs(y = paste(data_label, "per week")) +
    scale_x_continuous(breaks = date_breaks, labels = format(date_breaks, "%b %d"))
  print(p)
  dev.off()

  # 3. Create validation plot against previous week if available
  create_validation_plot(paths, virus_name, data_type, output_date, date_breaks)

  # 4. For cases, create comparison with hospitalization R_t
  if (data_type == "cases") {
    create_rt_comparison(paths, virus_name, output_date, date_breaks, results$plots$R)
  }

  # 5. For hospitalizations, create specific hospital plots
  if (data_type == "hosp") {
    create_hospital_plots(paths, virus_name, output_date, date_breaks, results)
  }
}

#' Create validation plot comparing last week's forecast to actual data
#'
#' Generates a validation plot that overlays actual observed data (red bars)
#' on top of the previous week's forecast to assess forecast accuracy.
#' Loads previous week's EpiNow2 results and current observed data to create
#' a visual comparison plot.
#'
#' @param paths List containing directory paths (results_dir, current_data_dir, figures_dir)
#' @param virus_name Character string: "COVID", "Influenza", or "RSV"
#' @param data_type Character string: "cases" or "hosp" for data type
#' @param output_date Character string for current date suffix (format: "MonDD-YYYY")
#' @param date_breaks Vector of Date objects for x-axis breaks
#'
#' @return NULL (creates PNG file as side effect, or returns early if previous results missing)
#'
#' @details
#' Output file: {virus}-{type}-{prev_date}vsReal-{output_date}.png
#' where {type} is "infections" for cases or "hosp" for hospitalizations
#'
#' Resolution: 8x5.2 inches at 300 DPI
#' Validation method: Red bars show last 3 actual observations overlaid on forecast
#' Previous date calculation: Automatically calculated as max(data$date) - 1
#' Graceful handling: Returns early if previous week's results file not found
#'
#' @examples
#' \dontrun{
#' create_validation_plot(
#'   paths = paths_list,
#'   virus_name = "COVID",
#'   data_type = "cases",
#'   output_date = "Apr26-2025",
#'   date_breaks = seq(as.Date("2025-03-01"), as.Date("2025-05-01"), by = 7)
#' )
#' }
create_validation_plot <- function(paths, virus_name, data_type, output_date, date_breaks) {

  # Load virus data to get actual observations
  virus_data <- load_virus_data(paths$current_data_dir, virus_name)

  # Create test data (last few observations)
  if (data_type == "hosp") {
    actual_data <- data.frame(
      date = as.Date(virus_data$epiweek_start),
      confirm = virus_data$weekly_admissions
    )
  } else {
    actual_data <- data.frame(
      date = as.Date(virus_data$epiweek_start),
      confirm = virus_data$cases
    )
  }

  numrow <- nrow(actual_data)
  test_data <- cbind(actual_data[(numrow - 2):numrow, ], type = "Forecast")

  # Load previous week's results
  prev_date <- format(max(actual_data$date) - 1, "%b%d-%Y")
  suffix <- if (data_type == "hosp") "-hosp" else ""
  prev_results_file <- file.path(paths$results_dir,
                                 paste0("epinow-", virus_name, suffix, "-", prev_date, ".rds"))

  if (!file.exists(prev_results_file)) {
    cat("    Previous week results not found for validation plot\n")
    return()
  }

  results_prior_week <- readRDS(prev_results_file)
  reports_plot <- relabel_partial_data_legend(results_prior_week$plots$reports)

  suffix_label <- if (data_type == "hosp") "-hosp" else "-infections"
  base_name <- paste0(tolower(virus_name), suffix_label, "-", prev_date, "vsReal-", output_date, ".png")
  filename <- file.path(paths$figures_dir, base_name)

  ppi <- 300
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  y_label <- if (data_type == "hosp") "Admissions per week" else "New reports per week"

  p <- reports_plot +
    labs(y = y_label) +
    geom_col(data = test_data, aes(x = date, y = confirm), color = "red", width = 0.5) +
    scale_x_continuous(breaks = date_breaks, labels = format(date_breaks, "%b %d"))

  print(p)
  dev.off()
}

#' Create R_t comparison between cases and hospitalizations
#'
#' Generates a comparison plot showing R_t estimates from both case data and
#' hospitalization data for the same virus. Overlays hospitalization R_t
#' (line + ribbon) on top of the cases R_t plot to compare the two estimates.
#' Includes special styling for RSV with enhanced ribbon visibility.
#'
#' @param paths List containing directory paths (results_dir, figures_dir)
#' @param virus_name Character string: "COVID", "Influenza", or "RSV"
#' @param output_date Character string for date suffix in filename (format: "MonDD-YYYY")
#' @param date_breaks Vector of Date objects for x-axis breaks
#' @param cases_rt_plot ggplot object containing the cases R_t plot from EpiNow2
#'
#' @return NULL (creates PNG file as side effect, or returns early if hosp results missing)
#'
#' @details
#' Output file: {virus}-Rt-cases-hosp_{output_date}.png
#' Resolution: 8x5.2 inches at 300 DPI
#'
#' Overlay method:
#' - Base plot: Cases R_t estimates (from cases_rt_plot parameter)
#' - Overlay: Hospitalizations R_t median line + 20% confidence ribbon
#'
#' Special RSV styling:
#' - Ribbon color: violetred2 with alpha 0.8 (more visible)
#' - Other viruses: black ribbon with alpha 0.1 (subtle)
#'
#' Data extraction: Uses data.table to extract R_t estimates from hospitalization results
#' Graceful handling: Returns early if hospitalization results file not found
#'
#' @examples
#' \dontrun{
#' create_rt_comparison(
#'   paths = paths_list,
#'   virus_name = "RSV",
#'   output_date = "Apr26-2025",
#'   date_breaks = date_breaks_vector,
#'   cases_rt_plot = rsv_cases_rt_plot
#' )
#' }
create_rt_comparison <- function(paths, virus_name, output_date, date_breaks, cases_rt_plot) {

  # Load hospitalization results
  hosp_file <- file.path(paths$results_dir, paste0("epinow-", virus_name, "-hosp-", output_date, ".rds"))

  if (!file.exists(hosp_file)) {
    cat("    Hospitalization results not found for R_t comparison\n")
    return()
  }

  hosp_results <- readRDS(hosp_file)
  hosp_data <- as.data.table(hosp_results$estimates$summarised)
  hosp_rt <- hosp_data[variable == "R", .(date, median, lower_20, upper_20)]
  hosp_rt$type <- rep("Hosp", length(hosp_rt$date))

  # Standardize cases R_t plot
  cases_rt_std <- relabel_partial_data_legend(cases_rt_plot)

  filename <- file.path(paths$figures_dir,
                        paste0(tolower(virus_name), "-Rt-cases-hosp_", output_date, ".png"))

  ppi <- 300
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  # Special coloring for RSV
  ribbon_color <- if (virus_name == "RSV") "violetred2" else "black"
  ribbon_alpha <- if (virus_name == "RSV") 0.8 else 0.1

  p <- cases_rt_std +
    geom_line(data = hosp_rt, aes(x = date, y = median)) +
    geom_ribbon(data = hosp_rt, aes(ymin = lower_20, ymax = upper_20),
                fill = ribbon_color, alpha = ribbon_alpha) +
    scale_x_continuous(breaks = date_breaks, labels = format(date_breaks, "%b %d"))

  print(p)
  dev.off()
}

#' Create hospital-specific plots
#'
#' Generates hospital admission plots from EpiNow2 hospitalization results.
#' Creates a reports plot showing observed and forecasted hospital admissions
#' with appropriate labeling and date formatting.
#'
#' @param paths List containing directory paths (figures_dir for output)
#' @param virus_name Character string: "COVID", "Influenza", or "RSV" (used for filename)
#' @param output_date Character string for date suffix in filename (format: "MonDD-YYYY")
#' @param date_breaks Vector of Date objects for x-axis breaks
#' @param results EpiNow2 results object containing hospitalization estimates
#'
#' @return NULL (creates PNG file as side effect)
#'
#' @details
#' Output file: {virus}-hosp-{output_date}.png
#' Resolution: 8x5.2 inches at 300 DPI
#' Y-axis label: "Admissions per week"
#' Legend handling: Replaces "partial data" with "preliminary data"
#' Date formatting: Uses provided date_breaks with "Mon DD" format
#'
#' @examples
#' \dontrun{
#' create_hospital_plots(
#'   paths = list(figures_dir = "./Figures"),
#'   virus_name = "COVID",
#'   output_date = "Apr26-2025",
#'   date_breaks = date_breaks_vector,
#'   results = covid_hosp_results
#' )
#' }
create_hospital_plots <- function(paths, virus_name, output_date, date_breaks, results) {

  # Hospital reports plot
  reports_plot <- relabel_partial_data_legend(results$plots$reports)

  filename <- file.path(paths$figures_dir, paste0(tolower(virus_name), "-hosp-", output_date, ".png"))

  ppi <- 300
  png(file = filename, height = 5.2 * ppi, width = 8 * ppi, res = ppi, units = "px")

  p <- reports_plot +
    labs(y = "Admissions per week") +
    scale_x_continuous(breaks = date_breaks, labels = format(date_breaks, "%b %d"))

  print(p)
  dev.off()
}

#' Generate all figures
#'
#' Creates all figure types for EpiNow2 results visualization including incidence
#' comparisons, year-over-year trends, R_t estimates, and forecast validation.
#' Uses the standardized paths structure with input data and results directories.
#'
#' @param paths Named list containing all required directory paths:
#'   \item{current_data_dir}{Directory containing current surveillance data}
#'   \item{results_dir}{Directory containing EpiNow2 forecast results}
#'   \item{figures_dir}{Output directory for figure files}
#'
generate_all_figures <- function(paths) {
  cat("Using paths:\n")
  cat("  Current data:", paths$current_data_dir, "\n")
  cat("  Results input:", paths$results_dir, "\n")
  cat("  Figures output:", paths$figures_dir, "\n")

  cat("=== Creating EpiNow2 Figures ===\n")

  # Load all virus data
  cat("\nLoading virus data...\n")
  covid_data <- load_virus_data(paths$current_data_dir, "COVID")
  flu_data <- load_virus_data(paths$current_data_dir, "Influenza")
  rsv_data <- load_virus_data(paths$current_data_dir, "RSV")

  # Determine output date from most recent COVID data
  output_date <- format(max(covid_data$epiweek_start) + 6, "%b%d-%Y")
  cat("Output date:", output_date, "\n")

  # Create incidence comparison plots
  cat("\nCreating incidence comparison plots...\n")
  create_current_year_comparison(paths, covid_data, flu_data, rsv_data, output_date)

  cat("\nCreating year-over-year comparison plots...\n")
  create_year_comparison(paths, covid_data, "COVID", output_date)
  create_year_comparison(paths, flu_data, "Influenza", output_date)
  create_year_comparison(paths, rsv_data, "RSV", output_date)

  # Create forecast plots for each virus and data type
  cat("\nCreating forecast plots...\n")
  viruses <- c("COVID", "Influenza", "RSV")
  data_types <- c("cases", "hosp")

  for (virus in viruses) {
    cat("\nProcessing", virus, "...\n")
    for (dtype in data_types) {
      create_forecast_plots(paths, virus, dtype, output_date)
    }
  }

  cat("\n=== All figures completed ===\n")
}
