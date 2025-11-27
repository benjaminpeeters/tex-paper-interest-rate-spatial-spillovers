#!/usr/bin/env Rscript

########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th 
#
########################################################################
source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions

source("dataParameters.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")

#===================

#---
time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD') # , 'CHN'
HKGmergeCHN = FALSE
knn = length(set)
if(HKGmergeCHN){knn=knn-1}
source("dataAdjustment.r")
#---

Wall = W
Wus = W
for(i in 1:length(W)){
	Wus[[i]] = Wus[[i]] # /Wus[[i]]
	Wus[[i]][,colnames(wus)!='USA'] = 0
	Wus[[i]][colnames(wus)=='USA',] = 0
	ratio = (mean(Wall[[i]])/mean(Wus[[i]]))
	Wus[[i]] = Wus[[i]]*ratio*1
}


kernel = c('uniform', 'epanechnikov')[2]
nOpt =  31 

est1 = SRlocal2W(Y,W1=Wus, W2=Wall, nstep=nOpt)
lTime1 = time[est1$time]
plot(lTime1[11:length(lTime1)], est1$gam[11:length(lTime1)], type='l')



#---
time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD', 'MYS', 'SGP', 'ARG', 'IDN', 'KOR', 'THA', 'CHN', "HKG") # , 'CHN'
HKGmergeCHN = TRUE
knn = length(set)
if(HKGmergeCHN){knn=knn-1}
source("dataAdjustment.r")
#---

Wall = W
Wus = W
for(i in 1:length(W)){
	Wus[[i]] = Wus[[i]] # /Wus[[i]]
	Wus[[i]][,colnames(wus)!='USA'] = 0
	Wus[[i]][colnames(wus)=='USA',] = 0
	ratio = (mean(Wall[[i]])/mean(Wus[[i]]))
	Wus[[i]] = Wus[[i]]*ratio*1
}


# 1)
#kernel = c('uniform', 'epanechnikov')[2]
#nOpt =  35

#est2bis = SRlocal2W(Y,W1=Wus, W2=Wall, nstep=nOpt)
#lTime2 = time[est2$time]
#plot(lTime2, est2$gam, type='l')

# 2)
kernel = c('uniform', 'epanechnikov')[2]
nOpt =  31

est2bis = SRlocal2W(Y,W1=Wus, W2=Wall, nstep=nOpt)
lTime2 = time[est2$time]
gamma2 = est2$gam
gamma2[1:100] = gamma2[1]
plot(lTime2, gamma2, type='l')


#---
time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "CAN", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', 'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE', 'CHN', 'HKG') # "CHN"
HKGmergeCHN = TRUE
knn = length(set)
if(HKGmergeCHN){knn=knn-1}
source("dataAdjustment.r")
#---

Wall = W
Wus = W
for(i in 1:length(W)){
	Wus[[i]] = Wus[[i]] # /Wus[[i]]
	Wus[[i]][,colnames(wus)!='USA'] = 0
	Wus[[i]][colnames(wus)=='USA',] = 0
	ratio = (mean(Wall[[i]])/mean(Wus[[i]]))
	Wus[[i]] = Wus[[i]]*ratio*1
}


kernel = c('uniform', 'epanechnikov')[2]
nOpt =  31 

est3 = SRlocal2W(Y,W1=Wus, W2=Wall, nstep=nOpt)
lTime3 = time[est3$time]
plot(lTime3, est3$gam, type='l')



