

# Portal: CoSD-ILI-Report
# Pages: #1 - weekly summary

rm(list=ls())

library(rstudioapi)
if (interactive()) {
  setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
} else {
  setwd(dirname(sys.frame(1)$ofile))
}


#library(EpiNow2)
library(ggplot2)
library(lubridate)
library(readxl)
library(gridExtra)
library(data.table)


fileDat <- grep(pattern = "RSV", list.files("./CurrentData/", full.names = F), value = T)
datRSV <- read_excel(paste0("./CurrentData/",fileDat))
fileDat <- grep(pattern = "FLU", list.files("./CurrentData/", full.names = F), value = T)
datFLU <- read_excel(paste0("./CurrentData/",fileDat))
fileDat <- grep(pattern = "COVID", list.files("./CurrentData/", full.names = F), value = T)
datCOVID <- read_excel(paste0("./CurrentData/",fileDat))

forName <- as.Date(max(datCOVID$epiweek_start))+6
forName <- format(forName,"%b%d-%Y")
fileName <- paste0("./Results/epinow-COVID-",forName)
resCOVID <- readRDS(fileName)
fileName <- paste0("./Results/epinow-Influenza-",forName)
resFLU <- readRDS(fileName)
fileName <- paste0("./Results/epinow-RSV-",forName)
resRSV <- readRDS(fileName)

### COVID
auxD <- "COVID"
estim <- resCOVID$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resCOVID$estimates$observations
est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(est_report$date==obsCases$date[ii])
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"


dataDis <- datCOVID

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"

auxDate <- min(est_report1$date)
#tempReport <- cbind(Disease=auxD, subset(dataDis[,c(3,4)], dataDis$epiweek_start<auxDate))
tempReport <- cbind(Disease=auxD, dataDis[,c(3,4)])
tempReport$Type <- NA
tempReport$Lower90 <- NA
tempReport$Lower50 <- NA
tempReport$Lower20 <- NA
tempReport$Upper20 <- NA
tempReport$Upper50 <- NA
tempReport$Upper90 <- NA
#auxDataSet <- data.frame(Disease=auxD, epiweek_start=est_report1$date, cases=NA, Lower=est_report1$lower_90, Upper=est_report1$upper_90)
#tempReport <- rbind(tempReport,auxDataSet) 
#auxInd <- which(dataDis$epiweek_start>=auxDate)

#for (ii in auxInd) {
#  aux1 <- which(tempReport$epiweek_start==dataDis$epiweek_start[ii])
#  if (length(aux1)>0) tempReport$cases[aux1] <- dataDis$cases[ii]
#}

for (ii in 1:length(tempReport$Disease)) {
  auxInd <- which(est_report1$date==tempReport$epiweek_start[ii])
  if (length(auxInd)==0) next
  else { 
    tempReport[ii, 4:10] <- c(est_report1[auxInd, 4], est_report1[auxInd, 6:11])
  }
}
auxInd <- length(tempReport$epiweek_start)+1
newDates <- seq(max(as.Date(tempReport$epiweek_start))+7,max(est_report1$date) ,by=7)
for (ii in 1:length(newDates)) tempReport <- rbind(tempReport, NA)
auxInd2 <- length(tempReport$epiweek_start)
st <- 1
for (ii in auxInd:auxInd2) {
  tempReport$Disease[ii] <- auxD
  tempReport$epiweek_start[ii] <- newDates[st]
  jj <- as.Date(newDates[st])
  aux0 <- which(est_report1$date==jj)
  tempReport[ii, 4:10] <- c(est_report1[aux0, 4], est_report1[aux0, 6:11])
  st <- st+1
}




write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")
write.csv(tempReport, file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")


### INFLUENZA
estim <- resFLU$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resFLU$estimates$observations

est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(obsCases$date[ii]==est_report$date)
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"

auxD <- "Influenza"

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"


dataDis <- datFLU

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"

auxDate <- min(est_report1$date)
#tempReport <- cbind(Disease=auxD, subset(dataDis[,c(3,4)], dataDis$epiweek_start<auxDate))
tempReport <- cbind(Disease=auxD, dataDis[,c(3,4)])
tempReport$Type <- NA
tempReport$Lower90 <- NA
tempReport$Lower50 <- NA
tempReport$Lower20 <- NA
tempReport$Upper20 <- NA
tempReport$Upper50 <- NA
tempReport$Upper90 <- NA

for (ii in 1:length(tempReport$Disease)) {
  auxInd <- which(est_report1$date==tempReport$epiweek_start[ii])
  if (length(auxInd)==0) next
  else { 
    tempReport[ii, 4:10] <- c(est_report1[auxInd, 4], est_report1[auxInd, 6:11])
  }
}

auxInd <- length(tempReport$epiweek_start)+1
newDates <- seq(max(as.Date(tempReport$epiweek_start))+7,max(est_report1$date) ,by=7)
for (ii in 1:length(newDates)) tempReport <- rbind(tempReport, NA)
auxInd2 <- length(tempReport$epiweek_start)
st <- 1
for (ii in auxInd:auxInd2) {
  tempReport$Disease[ii] <- auxD
  tempReport$epiweek_start[ii] <- newDates[st]
  jj <- as.Date(newDates[st])
  aux0 <- which(est_report1$date==jj)
  tempReport[ii, 4:10] <- c(est_report1[aux0, 4], est_report1[aux0, 6:11])
  st <- st+1
}

write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")
write.csv(tempReport, file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")


### RSV
estim <- resRSV$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resRSV$estimates$observations

est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(obsCases$date[ii]==est_report$date)
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"

auxD <- "RSV"

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"

dataDis <- datRSV
est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"

auxDate <- min(est_report1$date)
#tempReport <- cbind(Disease=auxD, subset(dataDis[,c(3,4)], dataDis$epiweek_start<auxDate))
tempReport <- cbind(Disease=auxD, dataDis[,c(3,4)])
tempReport$Type <- NA
tempReport$Lower90 <- NA
tempReport$Lower50 <- NA
tempReport$Lower20 <- NA
tempReport$Upper20 <- NA
tempReport$Upper50 <- NA
tempReport$Upper90 <- NA

for (ii in 1:length(tempReport$Disease)) {
  auxInd <- which(est_report1$date==tempReport$epiweek_start[ii])
  if (length(auxInd)==0) next
  else { 
    tempReport[ii, 4:10] <- c(est_report1[auxInd, 4], est_report1[auxInd, 6:11])
  }
}

auxInd <- length(tempReport$epiweek_start)+1
newDates <- seq(max(as.Date(tempReport$epiweek_start))+7,max(est_report1$date) ,by=7)
for (ii in 1:length(newDates)) tempReport <- rbind(tempReport, NA)
auxInd2 <- length(tempReport$epiweek_start)
st <- 1
for (ii in auxInd:auxInd2) {
  tempReport$Disease[ii] <- auxD
  tempReport$epiweek_start[ii] <- newDates[st]
  jj <- as.Date(newDates[st])
  aux0 <- which(est_report1$date==jj)
  tempReport[ii, 4:10] <- c(est_report1[aux0, 4], est_report1[aux0, 6:11])
  st <- st+1
}


write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")
write.csv(tempReport, file=paste("./ForAirTable/",auxD,"_reports.csv", sep=""),row.names = F, na="")



#### FOR Hospitals
fileName <- paste0("./Results/epinow-COVID-hosp-",forName)
resCOVID <- readRDS(fileName)
fileName <- paste0("./Results/epinow-Influenza-hosp-",forName)
resFLU <- readRDS(fileName)
fileName <- paste0("./Results/epinow-RSV-hosp-",forName)
resRSV <- readRDS(fileName)

### COVID
auxD <- "COVID"
estim <- resCOVID$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resCOVID$estimates$observations
est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(est_report$date==obsCases$date[ii])
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"
est_report2 <- subset(est_report1, !is.na(est_report1$Observations) | est_report1$type=="forecast" )

auxDate <- max(as.Date(obsCases$date))
newDates <- seq(as.Date(auxDate+7),max(est_report2$date) ,by=7)
est_report2 <- subset(est_report2, est_report2$date<=auxDate | est_report2$date %in% newDates) 


write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"hosp_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"hosp_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")
write.csv(est_report2, file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")


### INFLUENZA
auxD <- "Influenza"
estim <- resFLU$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resFLU$estimates$observations
est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(est_report$date==obsCases$date[ii])
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"
est_report2 <- subset(est_report1, !is.na(est_report1$Observations) | est_report1$type=="forecast" )

auxDate <- max(as.Date(obsCases$date))
newDates <- seq(as.Date(auxDate+7),max(est_report2$date) ,by=7)
est_report2 <- subset(est_report2, est_report2$date<=auxDate | est_report2$date %in% newDates) 

write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"hosp_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"hosp_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")
write.csv(est_report2, file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")



### RSV
auxD <- "RSV"
estim <- resRSV$estimates$summarised
est_Rt <- estim[estim$variable=="R",]
est_inf <- estim[estim$variable=="infections",]
est_report <- estim[estim$variable=="reported_cases",]
obsCases <- resRSV$estimates$observations
est_report$Observations <- NA
for (ii in 1:length(obsCases$date)){
  aux0 <- which(est_report$date==obsCases$date[ii])
  est_report$Observations[aux0] <- obsCases$confirm[ii]
}

auxTemp <- which(est_Rt$type=="estimate based on partial data")
est_Rt$type[auxTemp] <- "partial-data estimate"

est_report1 <- cbind(Disease=auxD, est_report[,c(1,14,4,5,8:13)])
auxTemp <- which(est_report1$type=="estimate based on partial data")
est_report1$type[auxTemp] <- "partial-data estimate"
est_report2 <- subset(est_report1, !is.na(est_report1$Observations) | est_report1$type=="forecast" )

auxDate <- max(as.Date(obsCases$date))
newDates <- seq(as.Date(auxDate+7),max(est_report2$date) ,by=7)
est_report2 <- subset(est_report2, est_report2$date<=auxDate | est_report2$date %in% newDates) 


write.csv(cbind(Disease=auxD, est_Rt[,-3]), file=paste("./ForAirTable/",auxD,"hosp_Rt.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_inf[,-3]), file=paste("./ForAirTable/",auxD,"hosp_infections.csv", sep=""),row.names = F)
#write.csv(cbind(Disease=auxD, est_report[,-3]), file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")
write.csv(est_report2, file=paste("./ForAirTable/",auxD,"hosp_reports.csv", sep=""),row.names = F, na="")





