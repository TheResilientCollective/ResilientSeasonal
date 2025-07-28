
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ResilientSeasonal

<!-- badges: start -->

<!-- badges: end -->

**EpiNow2-based forecasting simulator for seasonal respiratory viruses
(COVID-19, Influenza, RSV)**

ResilientSeasonal provides a containerized forecasting system that
generates weekly predictions for seasonal respiratory viruses using the
EpiNow2 Bayesian framework. The package is designed for integration with
the ResilientSims simulation platform.

## Overview

This package contains:

- **Forecasting Models**: EpiNow2-based Bayesian models for COVID-19,
  Influenza, and RSV
- **Data Processing**: Automated handling of surveillance data from
  multiple sources
- **Visualization**: Comprehensive plotting functions for forecast
  results and comparisons
- **Containerization**: Docker-ready structure for deployment in
  simulation environments

## Key Features

- **Multi-pathogen forecasting**: Simultaneous modeling of COVID-19,
  Influenza, and RSV
- **Weekly updates**: Designed for recurring forecast generation with
  new surveillance data
- **Comparison tools**: Validation plots comparing current forecasts
  with previous results
- **Flexible output**: Multiple output formats including figures, data
  files, and structured results
- **Resource management**: Optimized for high-memory, long-running
  computational environments

## Installation

You can install the development version of ResilientSeasonal from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("TheResilientCollective/ResilientSeasonal")
```

## Usage

The package is designed to run as a containerized simulator. The main
workflow includes:

1.  **Data Input**: Current surveillance data (Excel format) and delay
    distributions (RDS format)
2.  **Forecasting**: Execute EpiNow2 models for each pathogen
3.  **Visualization**: Generate forecast plots and comparison figures
4.  **Output**: Structured results for downstream analysis

``` r
# The package runs via main wrapper script
# See inst/scripts/ for the complete workflow
source("inst/scripts/running-epinow2-seasonal-virus-forecast.R")
source("inst/scripts/make-figures.R")
source("inst/scripts/make-files-portal.R")
```

## Input Data Requirements

- **Surveillance Data**: Excel files with time series data for each
  pathogen
- **Delay Distributions**: RDS files containing reporting delay
  parameters
- **Configuration**: JSON parameters for forecast horizons and model
  settings

## Output Structure

- **Forecast Results**: Time series predictions with uncertainty
  intervals
- **Validation Plots**: Comparison of current vs. previous forecasts
- **Summary Files**: Structured output for integration with external
  systems

## Computational Requirements

- **Memory**: ~8GB RAM for full three-pathogen forecasting
- **Runtime**: Approximately 2 hours for complete workflow
- **Storage**: ~250MB output files per forecast run

## Development

To render this README:

``` r
devtools::build_readme()
```

## License

GPL (\>= 3)

## Authors

- Ruy Ribeiro (Los Alamos National Laboratory)
- Rishi Graham (UC San Diego)
