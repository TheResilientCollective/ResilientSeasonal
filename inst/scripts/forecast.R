#' EpiNow2 Seasonal Virus Forecasting
#'
#' This script provides functions for running EpiNow2 forecasting on seasonal
#' respiratory viruses (COVID-19, Influenza, RSV). It includes virus-specific
#' parameter configurations, automated estimation workflows, and standardized
#' output handling.
#'
#' Key features:
#' - Virus-specific epidemiological parameters with literature citations
#' - Standardized EpiNow2 workflow with MCMC sampling
#' - Automatic file handling with date-stamped outputs
#' - Both cases and hospitalizations forecasting
#' - Configurable lookback periods and forecast horizons
#'
#' @author ResilientSeasonal Development Team
#' @references
#' Park, Sun et al. PNAS 120: e2221887120 (COVID generation time)
#' Chan et al. medRxiv 2024.08.17.24312064 (Influenza parameters)
#' Cohen et al. Nat Commun 116 (2024) (RSV generation time)
#' Lessler et al. Lancet Infect Dis 9: 291 (2009) (RSV incubation)

# Load required libraries
library(EpiNow2)

#' Run EpiNow2 estimation and save results
#'
#' Performs Bayesian estimation of reproduction number (R_t) and case forecasting
#' using the EpiNow2 package. Includes MCMC sampling with configurable parameters
#' and automatic file output with date-stamped filenames.
#'
#' @param data Data frame with date and confirm columns containing case/hospitalization data
#' @param generation_time Generation time distribution object (from EpiNow2)
#' @param delays Combined delay distribution (incubation + reporting delays)
#' @param rt_prior R_t prior distribution object (e.g., LogNormal(mean = 1.15, sd = 0.2))
#' @param stan_params List with samples, warmup, cores parameters for MCMC
#' @param forecast_horizon Number of days to forecast ahead (default 21)
#' @param output_name Base name for output file (without extension)
#' @param results_dir Directory path to save RDS results files
#' @param lookback_days Number of days to include in estimation window (default 180)
#'
#' @return EpiNow2 results object containing estimates, forecasts, and diagnostic plots
#'
#' @details
#' The function automatically:
#' - Subsets data to the specified lookback period
#' - Runs EpiNow2 with the provided parameters
#' - Saves results to an RDS file with date-stamped naming
#' - Performs MCMC diagnostics checking
#' - Logs progress and file locations
#'
#' @examples
#' \dontrun{
#' # Example usage for COVID-19 cases
#' results <- run_epinow_estimation(
#'   data = covid_data,
#'   generation_time = covid_generation_time,
#'   delays = incubation_delay + reporting_delay,
#'   rt_prior = LogNormal(mean = 1.15, sd = 0.2),
#'   stan_params = list(samples = 4000, warmup = 600, cores = 4),
#'   output_name = "epinow-COVID",
#'   results_dir = "./Results"
#' )
#' }
run_epinow_estimation <- function(data, generation_time, delays, rt_prior, stan_params,
                                  forecast_horizon = 21, output_name, results_dir,
                                  lookback_days = 180) {

  # Prepare data with lookback period
  min_date <- as.Date(max(data$date)) - lookback_days
  data_subset <- subset(data, data$date >= min_date)

  cat("Running EpiNow2 for:", output_name, "\n")
  cat("  Data range:", min(data_subset$date), "to", max(data_subset$date), "\n")
  cat("  MCMC samples:", stan_params$samples, "warmup:", stan_params$warmup, "\n")

  accumulated_data <- fill_missing(data_subset,
                                   missing_dates = "accumulate",
                                   initial_accumulate = 7)
  # Run EpiNow2 estimation
  results <- epinow(
    data = accumulated_data,
    generation_time = generation_time_opts(generation_time),
    delays = delay_opts(delays),
    rt = rt_opts(prior = rt_prior),
    forecast = forecast_opts(horizon = forecast_horizon),
    stan = stan_opts(
      samples = stan_params$samples,
      warmup = stan_params$warmup,
      cores = stan_params$cores
    ),
    obs = obs_opts(week_effect = FALSE)
  )

  # Generate output filename with date
  forecast_date <- max(data$date) + 6
  date_suffix <- format(forecast_date, "%b%d-%Y")
  filename <- file.path(results_dir, paste0(output_name, "-", date_suffix, ".rds"))

  # Save results
  saveRDS(results, file = filename)
  cat("  Saved results to:", filename, "\n")

  # Check MCMC diagnostics
  rstan::check_hmc_diagnostics(results$estimates$fit)

  return(results)
}

#' Run EpiNow2 for cases and/or hospitalizations
#'
#' @param paths Directory paths for input and output
#' @param virus_name Name of the virus (for file reading and output files)
#' @param include_cases Process case data (default TRUE)
#' @param include_hospitalizations Process hospitalization data (default TRUE)
#'
#' @return List with `cases` and/or `hospitalizations` results (entries for
#'   skipped data types are omitted)
run_virus_analysis <- function(paths, virus_name,
                               include_cases = TRUE,
                               include_hospitalizations = TRUE) {

  cat("\n=== Processing", virus_name, "===\n")

  virus_params <- gen_virus_parameters(virus_name)

  # Read report delay file (only needed for cases)
  report_delay <- NULL
  if (include_cases) {
    delay_filename <- paste0("report-delays-", virus_name, ".RDS")
    report_delay <- readRDS(file = file.path(paths$report_delays_dir, delay_filename))
    cat("  Loaded report delays from:", delay_filename, "\n")
  }

  # Read data file
  raw_data <- load_input_data(paths, virus_name)

  results <- list()

  if (include_cases) {
    cases_data <- data.frame(
      date = raw_data$epiweek_end,
      confirm = raw_data$cases
    )

    results$cases <- run_epinow_estimation(
      data = cases_data,
      generation_time = virus_params$generation_time,
      delays = virus_params$incubation + report_delay,
      rt_prior = virus_params$rt_prior,
      stan_params = virus_params$stan_cases,
      output_name = paste0("epinow-", virus_name),
      results_dir = paths$results_dir,
      lookback_days = 180
    )
  }

  if (include_hospitalizations) {
    hosp_data <- data.frame(
      date = raw_data$epiweek_end,
      confirm = raw_data$weekly_admissions
    )

    results$hospitalizations <- run_epinow_estimation(
      data = hosp_data,
      generation_time = virus_params$generation_time,
      delays = virus_params$incubation + virus_params$ed_delay,
      rt_prior = virus_params$rt_prior,
      stan_params = virus_params$stan_hospitalizations,
      output_name = paste0("epinow-", virus_name, "-hosp"),
      results_dir = paths$results_dir,
      lookback_days = 120
    )
  }

  return(results)
}

#' Virus-specific parameters and priors
#'
#' Sources
#' - COVID
#'   - generation_time
#'     - From CFA website, based on Park, Sun et al PNAS 120: e2221887120
#'   - incubation
#'     - CFA does not have enough data to define this
#'     - So, using a gamma distribution with mean 4.2 and sd=1.64
#' - Influenza
#'   - generation_time
#'     - From CFA website, mean=3.52 and sd=2.10, based on Chan et al
#'   - incubation
#'     - From CFA website, based on Chan et al 2024 (in medaRxiv)
#'       doi.org/10.1101/2024.08.17.24312064
#' - RSV
#'   - generation_time
#'     - From the paper by Cohen et al Nat Commun 116 (2024) (in South Africa!)
#'   - incubation
#'     - From the paper Lessler et al, Lancet Infect Dis 9: 291 (2009)
#' - All
#'   - ed_delay
#'     - For emergency department visits the delay from symptom onset is from CFA
#'
#' @param virus_name Name of the virus to get parameters for
#' @return List of priors and simulator parameters
gen_virus_parameters <- function(virus_name) {
  if (virus_name == "COVID") {
    return (list(
      generation_time = LogNormal(
        meanlog = log(2.9),
        sdlog = log(1.64),
        max = 12,
        cdf_cutoff = plnorm(1, log = 2.9, sd = 1.64)
      ),

      incubation = Gamma(
        shape = (4.2 / 1.64)^2,
        scale = 1.64^2 / 4.2,
        max = 14
      ),

      ed_delay = LogNormal(
        meanlog = log(4.17),
        sdlog = log(6.27),
        max = 30,
        cdf_cutoff = 0
      ),

      rt_prior = LogNormal(mean = 1.15, sd = 0.2),

      stan_cases = list(samples = 4000, warmup = 600, cores = 4),
      stan_hospitalizations = list(samples = 4000, warmup = 500, cores = 4)
    ))
  }

  if (virus_name == "Influenza") {
    return (list(
      generation_time = Gamma(
        mean = 3.52,
        sd = 2.10,
        max = 9,
        cdf_cutoff = pgamma(1, shape = (3.52 / 2.10)^2, scale = 2.10^2 / 3.52)
      ),

      incubation = Gamma(
        shape = (1.55 / 0.66)^2,
        scale = 0.66^2 / 1.55,
        max = 5
      ),

      ed_delay = Gamma(
        shape = (3.52 / 2.91)^2,
        scale = 2.91^2 / 3.52,
        max = 15,
        cdf_cutoff = 0
      ),

      rt_prior = LogNormal(mean = 1.1, sd = 0.2),

      stan_cases = list(samples = 4000, warmup = 500, cores = 4),
      stan_hospitalizations = list(samples = 3000, warmup = 200, cores = 4)
    ))
  }

  if (virus_name == "RSV") {
    return (list(
      generation_time = Gamma(
        mean = 8.4,
        sd = 4,
        max = 16,
        cdf_cutoff = pgamma(1, shape = (8.4 / 4)^2, scale = 4^2 / 8.4)
      ),

      incubation = LogNormal(
        meanlog = 4.4,
        sdlog = 1.24,
        max = 8
      ),

      # For emergency department visits the delay from symptom onset
      # assuming the same as influenza from CFA
      ed_delay = Gamma(
        shape = (3.52 / 2.91)^2,
        scale = 2.91^2 / 3.52,
        max = 15,
        cdf_cutoff = 0
      ),

      rt_prior = LogNormal(mean = 1.0, sd = 0.2),

      stan_cases = list(samples = 3000, warmup = 300, cores = 4),
      stan_hospitalizations = list(samples = 3000, warmup = 300, cores = 4)
    ))
  }
  stop(paste0("Unrecognized virus name:", virus_name))
}

#' Run all forecast options
#'
#' Generate EpiNow2 forecasts for the requested viruses and data types.
#'
#' @param paths Named list containing all required directory paths:
#'   \item{current_data_dir}{Directory containing current surveillance data}
#'   \item{report_delays_dir}{Directory containing report delay data}
#'   \item{results_dir}{Output directory for forecast results}
#' @param viruses Character vector of virus names to process
#' @param include_cases Process case data
#' @param include_hospitalizations Process hospitalization data
#'
generate_all_forecasts <- function(paths, viruses,
                                   include_cases = TRUE,
                                   include_hospitalizations = TRUE) {
  cat("Using paths:\n")
  cat("  Current data:", paths$current_data_dir, "\n")
  cat("  Report delays:", paths$report_delays_dir, "\n")
  cat("  Results output:", paths$results_dir, "\n")

  for (virus in viruses) {
    run_virus_analysis(paths, virus,
                       include_cases = include_cases,
                       include_hospitalizations = include_hospitalizations)
  }

  cat("\n=== All virus analyses completed ===\n")
}
