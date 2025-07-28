

rm(list=ls())

library(rstudioapi)
if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
} else {
  setwd(dirname(sys.frame(1)$ofile))
}

# Load the EpiNow2 package
library(EpiNow2)
library(shiny)
library(readr)
library(ggplot2)
library(lubridate)
library(readxl)
library(gridExtra)
library(data.table)
library(httr)
library(jsonlite)


convert_to_date <- function(yearD, weekD) {
  date <- ymd(paste(yearD,"01","01",sep="-")) + weeks(weekD-1)
  return(date)
}


# MAKE INCIDENCE FIGURES FROM DATA 

fileDat <- grep(pattern = "RSV", list.files("./CurrentData/", full.names = F), value = T)
rsv_cases <- read_excel(paste0("./CurrentData/",fileDat))
fileDat <- grep(pattern = "FLU", list.files("./CurrentData/", full.names = F), value = T)
flu_cases <- read_excel(paste0("./CurrentData/",fileDat))
fileDat <- grep(pattern = "COVID", list.files("./CurrentData/", full.names = F), value = T)
covid_cases <- read_excel(paste0("./CurrentData/",fileDat))


rsv_cases$date <- as.Date(mapply(convert_to_date, rsv_cases$disease_year, rsv_cases$disease_week)+3, format="%Y-%m-%d")
flu_cases$date <- as.Date(mapply(convert_to_date, flu_cases$disease_year, flu_cases$disease_week)+3, format="%Y-%m-%d")
covid_cases$date <- as.Date(mapply(convert_to_date, covid_cases$disease_year, covid_cases$disease_week)+3, format="%Y-%m-%d")

# From Jan 29 there is a epiweek_start date columns that I am using
rsv_cases$epiweek_start <- as.Date(rsv_cases$epiweek_start)
flu_cases$epiweek_start <- as.Date(flu_cases$epiweek_start)
covid_cases$epiweek_start <- as.Date(covid_cases$epiweek_start)



CType <- c("SARS-CoV-2" = "red", "Influenza"="blue", "RSV"="darkgreen") 

ppi <- 300

forName <- max(covid_cases$epiweek_start)+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0("./Figures/compare-infections-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- ggplot() + 
  geom_line(data = covid_cases[covid_cases$date>="2024-01-01",], aes(x = epiweek_start, y = cases, color = "SARS-CoV-2"), linewidth=1.5) +
  geom_line(data = flu_cases[flu_cases$date>="2024-01-01",], aes(x = epiweek_start, y = cases, color = "Influenza"), linewidth=1.5) +
  geom_line(data = rsv_cases[rsv_cases$date>="2024-01-01",], aes(x = epiweek_start, y = cases, color = "RSV"), linewidth=1.5) +
  xlab('Date') +
  ylab('Number of cases')+
  ggtitle("Current Year") + 
  theme_bw() +
  scale_color_manual(name = "legend", values = CType)+
  #  scale_linetype_manual(name = "legend", values = LType)+
  theme( legend.title = element_blank())  #legend.position = c(.2, .8), , legend.key.width = unit(2, "cm")
print(p)
dev.off()

rsv_cases$monthday <- as.Date(format(ymd(rsv_cases$epiweek_start), "%m-%d"), format="%m-%d")
covid_cases$monthday <- as.Date(format(ymd(covid_cases$epiweek_start), "%m-%d"), format="%m-%d")
flu_cases$monthday <- as.Date(format(ymd(flu_cases$epiweek_start), "%m-%d"), format="%m-%d")


CType1 <- c("2022"="blue", "2023"="darkgreen", "2024"="red", "2025"="orange")
ppi <- 300
fileName <- paste0("./Figures/covid-compare-years-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- ggplot() + 
  geom_line(data = covid_cases[covid_cases$epiweek_start>="2022-04-01" & covid_cases$epiweek_start<"2023-01-01",,], aes(x = monthday, y = cases, color = "2022"), linewidth=1.5) +
  geom_line(data = covid_cases[covid_cases$epiweek_start>="2023-01-01" & covid_cases$epiweek_start<"2024-01-01",], aes(x = monthday, y = cases, color = "2023"), linewidth=1.5) +
  geom_line(data = covid_cases[covid_cases$epiweek_start>="2024-01-01" & covid_cases$epiweek_start<"2025-01-01",], aes(x = monthday, y = cases, color = "2024"), linewidth=1.5) +
  geom_line(data = covid_cases[covid_cases$epiweek_start>="2025-01-01",], aes(x = monthday, y = cases, color = "2025"), linewidth=1.5) +
  xlab('Date') +
  ylab('Number of cases')+
  ggtitle("SARS-CoV-2") +
  scale_x_date(date_labels = "%b %d") +
  theme_bw() +
  scale_color_manual(name = "legend", values = CType1)+
  #  scale_linetype_manual(name = "legend", values = LType)+
  theme( legend.title = element_blank())  #legend.position = c(.2, .8), , legend.key.width = unit(2, "cm")
print(p)
dev.off()

fileName <- paste0("./Figures/influenza-compare-years-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- ggplot() + 
  geom_line(data = flu_cases[flu_cases$epiweek_start>="2022-01-01" & flu_cases$epiweek_start<"2023-01-01",,], aes(x = monthday, y = cases, color = "2022"), linewidth=1.5) +
  geom_line(data = flu_cases[flu_cases$epiweek_start>="2023-01-01" & flu_cases$epiweek_start<"2024-01-01",], aes(x = monthday, y = cases, color = "2023"), linewidth=1.5) +
  geom_line(data = flu_cases[flu_cases$epiweek_start>="2024-01-01" & flu_cases$epiweek_start<"2025-01-01",], aes(x = monthday, y = cases, color = "2024"), linewidth=1.5) +
  geom_line(data = flu_cases[flu_cases$epiweek_start>="2025-01-01",], aes(x = monthday, y = cases, color = "2025"), linewidth=1.5) +
  xlab('Date') +
  ylab('Number of cases')+
  ggtitle("Influenza") +
  scale_x_date(date_labels = "%b %d") +
  theme_bw() +
  scale_color_manual(name = "legend", values = CType1)+
  #  scale_linetype_manual(name = "legend", values = LType)+
  theme( legend.title = element_blank())  #legend.position = c(.2, .8), , legend.key.width = unit(2, "cm")
print(p)
dev.off()

fileName <- paste0("./Figures/RSV-compare-years-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- ggplot() + 
  geom_line(data = rsv_cases[rsv_cases$epiweek_start>="2022-01-01" & rsv_cases$epiweek_start<"2023-01-01",,], aes(x = monthday, y = cases, color = "2022"), linewidth=1.5) +
  geom_line(data = rsv_cases[rsv_cases$epiweek_start>="2023-01-01" & rsv_cases$epiweek_start<"2024-01-01",], aes(x = monthday, y = cases, color = "2023"), linewidth=1.5) +
  geom_line(data = rsv_cases[rsv_cases$epiweek_start>="2024-01-01" & rsv_cases$epiweek_start<"2025-01-01",], aes(x = monthday, y = cases, color = "2024"), linewidth=1.5) +
  geom_line(data = rsv_cases[rsv_cases$epiweek_start>="2025-01-01",], aes(x = monthday, y = cases, color = "2025"), linewidth=1.5) +
  xlab('Date') +
  ylab('Number of cases')+
  ggtitle("RSV") +
  scale_x_date(date_labels = "%b %d") +
  theme_bw() +
  scale_color_manual(name = "legend", values = CType1)+
  #  scale_linetype_manual(name = "legend", values = LType)+
  theme( legend.title = element_blank())  #legend.position = c(.2, .8), , legend.key.width = unit(2, "cm")
print(p)
dev.off()


####
#### FORECAST FIGURES
####

# COVID
fileName <- paste0("./Results/epinow-COVID-",forName)
results <- readRDS(fileName)
our_Rt <- results$plots$R

# CASES
### Make figures
aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results$plots[["R"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results$plots[["R"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/covid-Rt-",forName, ".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results$plots$R +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


aux <- which(results$plots[["infections"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results$plots[["infections"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/covid-infections-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results$plots$infections +
  labs(y = "New cases per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


#How well did we do last week?
covid_data <- data.frame(date=as.Date(covid_cases$epiweek_start), confirm=covid_cases$cases)
numrow <- nrow(covid_data)
test_data <- cbind(covid_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(covid_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-COVID-",forName2)
results_prior_week <- readRDS(fileName2)

aux <- which(results_prior_week$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/covid-infections-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week$plots$reports +
  labs(y = "New reports per week") +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


### Compare Rt with hospital Rt
fileName <- paste0("./Results/epinow-COVID-hosp-",forName)
hosp_aux <- readRDS(fileName)
hosp_aux2 <- as.data.table(hosp_aux$estimates$summarised)
hosp_Rt <- hosp_aux2[variable=="R", .(date, median, lower_20, upper_20)]
hosp_Rt$type <- rep("Hosp", length(hosp_Rt$date))

aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(our_Rt[["data"]]$date)-1)),as.numeric(as.Date(max(our_Rt[["data"]]$date)+7)),by=7))
aux <- which(our_Rt[["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
our_Rt[["data"]][["type"]][aux] <- "Estimate based on preliminary data"

fileName <- paste0("./Figures/covid-Rt-cases-hosp_",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- our_Rt +
  geom_line(data=hosp_Rt, aes(x=date, y=median))+
  geom_ribbon(data=hosp_Rt, aes(ymin=lower_20, ymax = upper_20), alpha=0.1) +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


### HOSPITALIZATIONS
### Make figures

results <- hosp_aux

aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"


ppi <- 300
fileName <- paste0("./Figures/covid-hosp-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results$plots$reports +
  labs(y = "Admissions per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

#How well did we do last week?
covid_data <- data.frame(date=as.Date(covid_cases$epiweek_start), confirm=covid_cases$weekly_admissions)
numrow <- nrow(covid_data)
test_data <- cbind(covid_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(covid_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-COVID-hosp-",forName2)
results_prior_week <- readRDS(fileName2)

aux <- which(results_prior_week$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/covid-hosp-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week$plots$reports +
  labs(y = "Admissions per week") +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +   # Notice the +6
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


###### INFLUENZA

fileName <- paste0("./Results/epinow-Influenza-",forName)
results_flu <- readRDS(fileName)
our_Rt <- results_flu$plots$R


### CASES
### Make figures
aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results_flu$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results_flu$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results_flu$plots[["R"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_flu$plots[["R"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/influenza-Rt-",forName, ".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_flu$plots$R +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


aux <- which(results_flu$plots[["infections"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_flu$plots[["infections"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/influenza-infections-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_flu$plots$infections +
  labs(y = "New cases per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

#How well did we do last week?
influenza_data <- data.frame(date=as.Date(flu_cases$epiweek_start), confirm=flu_cases$cases)
numrow <- nrow(influenza_data)
test_data <- cbind(influenza_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(influenza_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-Influenza-",forName2)
results_prior_week_flu <- readRDS(fileName2)

aux <- which(results_prior_week_flu$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week_flu$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/influenza-infections-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week_flu$plots$reports +
  labs(y = "New reports per week") +
  #  ylim(0, 10000) +
  #  xlim(as.Date("2024-07-27"), as.Date("2025-01-27")) +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +   # Note the +6
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()



### Compare Rt with hospital Rt
fileName <- paste0("./Results/epinow-influenza-hosp-",forName)
hosp_aux <- readRDS(fileName)
hosp_aux2 <- as.data.table(hosp_aux$estimates$summarised)
hosp_Rt <- hosp_aux2[variable=="R", .(date, median, lower_20, upper_20)]
hosp_Rt$type <- rep("Hosp", length(hosp_Rt$date))

aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(our_Rt[["data"]]$date)-1)),as.numeric(as.Date(max(our_Rt[["data"]]$date)+7)),by=7))
aux <- which(our_Rt[["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
our_Rt[["data"]][["type"]][aux] <- "Estimate based on preliminary data"

fileName <- paste0("./Figures/influenza-Rt-cases-hosp_",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- our_Rt +
  geom_line(data=hosp_Rt, aes(x=date, y=median))+
  geom_ribbon(data=hosp_Rt, aes(ymin=lower_20, ymax = upper_20), alpha=0.1) +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


### HOSPITALIZATIONS
results_flu <- hosp_aux

aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results_flu$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results_flu$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results_flu$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_flu$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/influenza-hosp-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_flu$plots$reports +
  labs(y = "Admissions per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

#How well did we do last week?
influenza_data <- data.frame(date=as.Date(flu_cases$epiweek_start), confirm=flu_cases$weekly_admissions)
numrow <- nrow(influenza_data)
test_data <- cbind(influenza_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(influenza_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-Influenza-hosp-",forName2)
results_prior_week_flu <- readRDS(fileName2)

aux <- which(results_prior_week_flu$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week_flu$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/influenza-hosp-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week_flu$plots$reports +
  labs(y = "Admissions per week") +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +    #Note the +6 here
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()



##### RSV
### Make figures

fileName <- paste0("./Results/epinow-RSV-",forName)
results_rsv <- readRDS(fileName)
our_Rt <- results$plots$R

### CASES
aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results_rsv$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results_rsv$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results_rsv$plots[["R"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_rsv$plots[["R"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/rsv-Rt-",forName, ".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_rsv$plots$R +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

aux <- which(results_rsv$plots[["infections"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_rsv$plots[["infections"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/rsv-infections-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_rsv$plots$infections +
  labs(y = "New cases per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

#How well did we do last week?
rsv_data <- data.frame(date=as.Date(rsv_cases$epiweek_start), confirm=rsv_cases$cases)
numrow <- nrow(rsv_data)
test_data <- cbind(rsv_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(rsv_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-RSV-",forName2)
results_prior_week_rsv <- readRDS(fileName2)

aux <- which(results_prior_week_rsv$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week_rsv$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/rsv-infections-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week_rsv$plots$reports  +
  labs(y = "New reports per week") +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +    # Note the +6
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


### Compare Rt with hospital Rt
fileName <- paste0("./Results/epinow-RSV-hosp-",forName)
hosp_aux <- readRDS(fileName)
hosp_aux2 <- as.data.table(hosp_aux$estimates$summarised)
hosp_Rt <- hosp_aux2[variable=="R", .(date, median, lower_20, upper_20)]
hosp_Rt$type <- rep("Hosp", length(hosp_Rt$date))

aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(our_Rt[["data"]]$date)-1)),as.numeric(as.Date(max(our_Rt[["data"]]$date)+7)),by=7))
aux <- which(our_Rt[["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
our_Rt[["data"]][["type"]][aux] <- "Estimate based on preliminary data"


fileName <- paste0("./Figures/RSV-Rt-cases-hosp_",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- our_Rt +
  geom_line(data=hosp_Rt, aes(x=date, y=median))+
  geom_ribbon(data=hosp_Rt, aes(ymin=lower_20, ymax = upper_20), fill="violetred2", alpha=0.8) +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


### Hospitalizations
### Make figures
results_rsv <- hosp_aux
aux2 <- as.Date.numeric(seq(as.numeric(as.Date(min(results_rsv$plots[["R"]][["data"]]$date)-1)),as.numeric(as.Date(max(results_rsv$plots[["R"]][["data"]]$date)+7)),by=7))
aux <- which(results_rsv$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_rsv$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/rsv-hosp-",forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_rsv$plots$reports +
  labs(y = "Admissions per week") +
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()


#How well did we do last week?
rsv_data <- data.frame(date=as.Date(rsv_cases$epiweek_start), confirm=rsv_cases$weekly_admissions)
numrow <- nrow(rsv_data)
test_data <- cbind(rsv_data[(numrow-2):numrow,], type="Forecast")

forName2 <- max(rsv_data$date)-1
forName2 <- format(forName2,"%b%d-%Y")
fileName2 <- paste0("./Results/epinow-RSV-hosp-",forName2)
results_prior_week_rsv <- readRDS(fileName2)

aux <- which(results_prior_week_rsv$plots[["reports"]][["data"]][["type"]]=="Estimate based on partial data")  #[165:176]
results_prior_week_rsv$plots[["reports"]][["data"]][["type"]][aux] <- "Estimate based on preliminary data"

ppi <- 300
fileName <- paste0("./Figures/RSV-hosp-",forName2,"vsReal-", forName,".png")
png(file=fileName, height = 5.2*ppi, width=8*ppi, res=ppi, units="px") # quality=100, 
p <- results_prior_week_rsv$plots$reports  +
  labs(y = "Admissions per week") +
  geom_col(data=test_data, aes(x=date, y=confirm), color="red", width = 0.5) +    # Note the +6
  scale_x_continuous(breaks = aux2, labels = format(aux2, "%b %d"))
print(p)
dev.off()

