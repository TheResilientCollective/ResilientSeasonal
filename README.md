
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ResilientSeasonal

<!-- badges: start -->

<!-- badges: end -->

**EpiNow2-based forecasting simulator for seasonal respiratory viruses
(COVID-19, Influenza, RSV)**

ResilientSeasonal provides a refactored, modular forecasting system that
generates weekly predictions for seasonal respiratory viruses using the
EpiNow2 Bayesian framework. The package is designed both for direct use
as well as integration with theResilientSims simulation platform.

## Overview

High level structure:

- **Core Forecasting Functions**: EpiNow2-based Bayesian models for
  COVID-19, Influenza, and RSV (`forecast.R`)
- **Visualization Pipeline**: Comprehensive plotting functions for
  forecast results and comparisons (`figures.R`)
- **Portal Data Export**: Standardized CSV generation for external
  platforms like AirTable (`portal.R`)
- **Command Line Interface**: Direct execution via `main.R` with
  argument parsing
- **ResilientSims Integration**: Docker-compatible wrapper via
  `resilient_wrapper.R`

## Key Features

- **Multi-pathogen forecasting**: Simultaneous modeling of COVID-19,
  Influenza, and RSV
- **Modular architecture**: Clean separation of forecasting,
  visualization, and export functions
- **Flexible execution**: Direct command-line use or containerized
  execution through ResilientSims
- **Comprehensive outputs**: EpiNow2 results (.rds), validation plots
  (.png), and portal exports (.csv)
- **Resource management**: Optimized for high-memory, long-running
  computational environments

## Installation

You can install the development version of ResilientSeasonal from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("TheResilientCollective/ResilientSeasonal")
```

For development or direct usage, clone the repository and use `renv` for
dependency management:

``` bash
git clone https://github.com/TheResilientCollective/ResilientSeasonal.git
cd ResilientSeasonal
R -e "renv::restore()"
```

## Standard Usage

### Project Structure

The main functionality is organized in `inst/scripts/` with:

- **`forecast.R`**: EpiNow2 forecasting functions with virus-specific
  parameters
- **`figures.R`**: Visualization functions for plots and validation
  charts
- **`portal.R`**: Data export functions for external portal consumption
- **`seasonal_forecast.R`**: Main orchestration function that
  coordinates the complete pipeline

### Command Line Interface

The `main.R` script provides a command-line interface for direct
execution:

``` bash
# Run complete forecasting pipeline
Rscript inst/scripts/main.R --input_dir ./data --output_dir ./results

# Skip figure generation (faster execution)
Rscript inst/scripts/main.R --input_dir ./data --output_dir ./results --skip_figures

# Skip portal file generation
Rscript inst/scripts/main.R --input_dir ./data --output_dir ./results --skip_portal
```

### Core Function Usage

The `seasonal_forecast.R` script provides the main interface function:

``` r
# Load the core function
source("inst/scripts/seasonal_forecast.R")

# Run complete forecasting pipeline
run_seasonal_forecast(
  input_dir = "./data",
  output_dir = "./results",
  skip_figures = FALSE,    # Generate visualization plots
  skip_portal = FALSE      # Generate portal CSV files
)
```

### Input Data Requirements

The expected directory structure for input data:

    input_dir/
    ├── CurrentData/
    │   ├── COVID_DATA_*.xlsx
    │   ├── FLU_DATA_*.xlsx
    │   └── RSV_DATA_*.xlsx
    └── ReportDelays/
        ├── report-delays-COVID.RDS
        ├── report-delays-Influenza.RDS
        └── report-delays-RSV.RDS

**Required files:** - **Surveillance Data**: Excel files with time
series case/hospitalization data - **Delay Distributions**: RDS files
containing EpiNow2-compatible reporting delay parameters - **Column
Requirements**: Data files must contain `date` and `confirm` columns

### Output Structure

The pipeline generates organized output in the specified directory:

    output_dir/
    ├── Results/                    # EpiNow2 forecast results
    │   ├── epinow-COVID-*.rds
    │   ├── epinow-Influenza-*.rds
    │   └── epinow-RSV-*.rds
    ├── Figures/                    # Visualization plots (if enabled)
    │   ├── compare-infections-*.png
    │   ├── covid-Rt-*.png
    │   └── [additional plots]
    └── ForAirTable/               # Portal export files (if enabled)
        ├── COVID_Rt.csv
        ├── COVID_reports.csv
        └── [additional CSV files]

**Output Types:** - **EpiNow2 Results**: Time series predictions with
uncertainty intervals (.rds format) - **Validation Plots**: Multi-virus
comparisons and forecast validation charts (.png format) - **Portal
Files**: Standardized CSV exports for external platforms

## ResilientSims Integration

For containerized execution through the ResilientSims platform, use the
`resilient_wrapper.R` script. This script:

- Reads Docker environment variables for input/output paths
- Parses runtime parameters from JSON configuration
- Executes the core forecasting pipeline
- Creates ResilientSims-compatible results summary

Call this wrapper in the `execution_command` parameter when uploading to
the ResilientSims API. Example POST body:

``` json
{
...
"execution_command": "cd $SIMULATOR_CODE_DIR && Rscript resilient_wrapper.R"
}
```

## Computational Requirements

- **Memory**: ~4-8GB RAM for full three-pathogen forecasting
- **CPU**: 4+ cores recommended for parallel MCMC sampling
- **Runtime**: ~10 Min on a docker image with above specs, running on a
  16 core 2023 MacBook Pro.
- **Storage**: ~300MB output files per forecast run

## Development

To render this README:

``` r
devtools::build_readme()
```

## Refactoring Notes

In repackaging this code and refactoring for use with ResilientSims api,
I (Rishi) have tried to ensure backward compatibility as much as
possible. Some things I have changed for ease of use or standardization:

- generated figure filenames all start with lower case virus name and
  “-”
  - previously there was some variation
- hardcoded paths to input and output directories have been
  parameterized
  - the rds files for report delay input were expected in the same
    directory as scripts
    - now expected under a parameterized ReportDelays directory
  - the expected filename report-delays-influenza.RDS has been changed
    to report-delays-Influenza.RDS so that all 3 files use the
    virus_name variable without converting to lower case
- extra figures generated here
  - I extracted the figure generation logic into reusable functions and
    some of them are now called from a loop, generating some extra
    figures
- fixed a bug in rsv-Rt-cases-hosp_Apr26-2025.png plot generation
  - original make-figures.R line 389 was using the plot from the wrong
    run
- results files now use “.rds” extension
  - this helps with file type recognition
- changed Rt priors to LogNormal distribution rather than list of hyper
  parameters
  - specifying as a list is deprecated
  - internally, these were fed to LogNormal, so I just pulled that out

## License

GPL (\>= 3)

## Authors

- Ruy Ribeiro (Los Alamos National Laboratory)
- Rishi Graham (UC San Diego)
