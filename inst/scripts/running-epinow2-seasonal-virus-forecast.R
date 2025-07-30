

# Install EpiNow2 if you haven't already
#install.packages("EpiNow2")
#install.packages("epinowcast", repos = "https://epinowcast.r-universe.dev")

# rm(list=ls())
#
# library(rstudioapi)
# if (interactive()) {
#   setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
# } else {
#   setwd(dirname(sys.frame(1)$ofile))
# }

# Configure file paths (only set if not already defined)
if (!exists("current_data_dir")) current_data_dir <- "./CurrentData/"
if (!exists("report_delays_dir")) report_delays_dir <- "./ReportDelays/"
if (!exists("results_dir")) results_dir <- "./Results/"

# Load the EpiNow2 package
library(EpiNow2)
library(ggplot2)
library(lubridate)
library(readxl)
library(data.table)




### COVID

repDelay <- readRDS(file=paste0(report_delays_dir, "report-delays-COVID.RDS"))
fileDat <- grep(pattern = "COVID", list.files(current_data_dir, full.names = F), value = T)
covid_data1 <- read_excel(paste0(current_data_dir, fileDat))


#### CASES


covid_data <- data.frame(date=as.Date(covid_data1$epiweek_start), confirm=covid_data1$cases)

# https://www.cdc.gov/cfa-behind-the-model/php/data-research/rt-estimates/index.html
#
# From CFA website, based on Park, Sun et al PNAS 120: e2221887120
coff_1day <- plnorm(1, log=2.9, sd=1.64)
dist_genTime <- LogNormal(meanlog=log(2.9), sdlog=log(1.64), max=12, cdf_cutoff=coff_1day )
# CFA does not have enough data to define this
# So, I am using a gamma distribution with mean 4.2 and sd=1.64
kshape <- (4.2/1.64)^2
thetascale <- 1.64^2/4.2
delay_Incubation <- Gamma(shape = kshape, scale = thetascale, max = 14)
# Delay for a case to be reported after symptoms (i.e., incubation)
delay_Report <- repDelay


minDate <- as.Date(max(covid_data$date))-180
dataToFit <- subset(covid_data, covid_data$date>=minDate)

# Estimate the reproduction number and cases
results <- epinow(
  data = dataToFit,
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_Report),                    #
  rt = rt_opts(prior = list(mean = 1.15, sd = 0.2)),          ### Use an appropriate prior, usually 1 0.2
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 4000,warmup = 600,cores = 4),    #2000, 400
  obs = obs_opts(week_effect = F)
)


forName <- max(covid_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-COVID-",forName)
saveRDS(object = results, file=fileName)



rstan::check_hmc_diagnostics(results$estimates$fit)



#### Hospitalizations
covid_data <- data.frame(date=as.Date(covid_data1$epiweek_start), confirm=covid_data1$weekly_admissions)

#For emergency department visits the delay from symptom onset is from CFA
delay_ED <- LogNormal(meanlog = log(4.17), sdlog = log(6.27), max=30, cdf_cutoff=0)


minDate <- as.Date(max(covid_data$date))-120
# Estimate the reproduction number
results <- epinow(
  data = subset(covid_data, covid_data$date>=minDate),
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_ED),                    #
  rt = rt_opts(prior = list(mean = 1.15, sd = 0.2)),          ### Use an appropriate prior, usually 1 0.2
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 4000,warmup = 500,cores = 4),
  obs = obs_opts(week_effect = F)
)


forName <- max(covid_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-COVID-hosp-",forName)
saveRDS(object = results, file=fileName)
#results <- readRDS(file="./Results/epinow-COVID-hosp-Feb22-2025")



rstan::check_hmc_diagnostics(results$estimates$fit)


### INFLUENZA
repDelay <- readRDS(file=paste0(report_delays_dir, "report-delays-influenza.RDS"))
fileDat <- grep(pattern = "FLU", list.files(current_data_dir, full.names = F), value = T)
influenza_data1 <- read_excel(paste0(current_data_dir, fileDat))


### CASES
influenza_data <- data.frame(date=as.Date(influenza_data1$epiweek_start), confirm=influenza_data1$cases)

# From CFA website, mean=3.52 and sd=2.10. based on Chan et al
coff_1day <- pgamma(1, shape=(3.52/2.10)^2, scale=2.10^2/3.52)
dist_genTime <- Gamma(mean=3.52, sd=2.10, max=9, cdf_cutoff=coff_1day )
# From CFA website, based on Chan et al 2024 (in medaRxiv) doi.org/10.1101/2024.08.17.24312064
kshape <- (1.55/0.66)^2
thetascale <- 0.66^2/1.55
delay_Incubation <- Gamma(shape = kshape, scale = thetascale, max = 5) #Gamma(shape = 8.94, scale = 0.34, max = 14)
# Delay for a case to be reported after symptoms (i.e., incubation)
delay_Report <- repDelay


minDate <- as.Date(max(influenza_data$date))-180
dataToFit <- subset(influenza_data, influenza_data$date>=minDate)
# Estimate the reproduction number
results_flu <- epinow(
  data = dataToFit,
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_Report),                    #
  rt = rt_opts(prior = list(mean = 1.1, sd = 0.2)),
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 4000,warmup = 500,cores = 4),
  obs = obs_opts(week_effect = F)
)


forName <- max(influenza_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-Influenza-",forName)
saveRDS(results_flu, file=fileName)
#results_flu <- readRDS(file="./Results/epinow-Influenza-Apr26-2025")


rstan::check_hmc_diagnostics(results_flu$estimates$fit)


#### Hospitalizations
influenza_data <- data.frame(date=as.Date(influenza_data1$epiweek_start), confirm=influenza_data1$weekly_admissions)

#For emergency department visits the delay from symptom onset is from CFA
kshape1 <- (3.52/2.91)^2
thetascale1 <- 2.91^2/3.52
delay_ED <- Gamma(shape = kshape1, scale = thetascale1, max=15, cdf_cutoff=0)

minDate <- as.Date(max(influenza_data$date))-120
# Estimate the reproduction number
results_flu <- epinow(
  data = subset(influenza_data, influenza_data$date>=minDate),
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_ED),                    #
  rt = rt_opts(prior = list(mean = 1.1, sd = 0.2)),
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 3000,warmup = 200,cores = 4),
  obs = obs_opts(week_effect = F)
)


forName <- max(influenza_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-Influenza-hosp-",forName)
saveRDS(results_flu, file=fileName)



rstan::check_hmc_diagnostics(results_flu$estimates$fit)


###### RSV

repDelay <- readRDS(file=paste0(report_delays_dir, "report-delays-RSV.RDS"))
fileDat <- grep(pattern = "RSV", list.files(current_data_dir, full.names = F), value = T)
rsv_data1 <- read_excel(paste0(current_data_dir, fileDat))


### CASES
rsv_data <- data.frame(date=as.Date(rsv_data1$epiweek_start), confirm=rsv_data1$cases)

# From the paper by Cohen et al Nat Commun 116 (2024) (in South Africa!)
coff_1day <- pgamma(1, shape=(8.4/4)^2, scale=4^2/8.4)
dist_genTime <- Gamma(mean=8.4, sd=4, max=16, cdf_cutoff=coff_1day )
# From the paper Lessler et al, Lancet Infe Dis 9: 291 (2009)
delay_Incubation <- LogNormal(meanlog = 4.4, sdlog = 1.24, max = 8) #Gamma(shape = 8.94, scale = 0.34, max = 14)
# Delay for a case to be reported after symptoms (i.e., incubation)
delay_Report <- repDelay

minDate<- as.Date(max(rsv_data$date))-180 #180
# Estimate the reproduction number
results_rsv <- epinow(
  data = subset(rsv_data, rsv_data$date>=minDate),
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_Report),                    #
  rt = rt_opts(prior = list(mean =1.0, sd = 0.2)),
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 3000,warmup = 300,cores = 4),
  obs = obs_opts(week_effect = F)
)


forName <- max(rsv_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-RSV-",forName)
saveRDS(object = results_rsv, file = fileName)
#results_rsv <- readRDS(file="./Results/epinow-RSV-Apr26-2025")



rstan::check_hmc_diagnostics(results_rsv$estimates$fit)



#### HOSPITALIZATIONS
# From Jan 29 there is a column epiweek_start with data
rsv_data <- data.frame(date=as.Date(rsv_data1$epiweek_start), confirm=rsv_data1$weekly_admissions)

#For emergency department visits the delay from symptom onset I am assuming the same as influenza from CFA
kshape1 <- (3.52/2.91)^2
thetascale1 <- 2.91^2/3.52
delay_ED <- Gamma(shape = kshape1, scale = thetascale1, max=15, cdf_cutoff=0)

minDate<- as.Date(max(rsv_data$date))-120
# Estimate the reproduction number
results_rsv <- epinow(
  data = subset(rsv_data, rsv_data$date>=minDate),
  generation_time = generation_time_opts(dist_genTime),
  delays = delay_opts(delay_Incubation + delay_ED),                    #
  rt = rt_opts(prior = list(mean =1.0, sd = 0.2)),
  forecast = forecast_opts(horizon = 21),
  stan = stan_opts(samples = 3000,warmup = 300,cores = 4),
  obs = obs_opts(week_effect = F)
)


forName <- max(rsv_data$date)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0(results_dir, "epinow-RSV-hosp-",forName)
saveRDS(object = results_rsv, file = fileName)



rstan::check_hmc_diagnostics(results_rsv$estimates$fit)




