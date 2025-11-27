#!/usr/bin/env Rscript

########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th 
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

options(mc.cores = 7)

# Libraries

library(devtools)
#install_github("benjaminpeeters/TVSR", upgrade= 'always', quiet=T, force=T)
library(TVSR)
library(BePe)

load(file = "../modifiedData/regressors.rdata")

INFLATION = INFLATION*100
INFLATION_1 = INFLATION
IPP_1 = IPP*100
UNEMPL_1 = UNEMPL*100

load(file = 'data/dataRegressors2.rdata')

INFLATION_2 = INFLATION
IPP_2 = IPP
UNEMPL_2 = UNEMPL
# load three additional regressors: 
# 1/ inflation, variable: INFLATION
# 2/ unemployment, variable: UNEMPL
# 3/ industrial production: IPP

library(latex2exp)
library(segmented)
library(plm)


####################################
########### PARAMETERS #############
####################################

set = 7
b = 2
kernel = "epanechnikov"
pdf = FALSE
events = FALSE
smoothBool = TRUE
dataRegressors = 2


if(dataRegressors==1){Tb = '2017-10-01'
}else if(dataRegressors==2){ Tb = '2021-01-01'; Tb = '2020-06-01'}



#########################################
########### LOCAL FUNCTIONS #############
#########################################

gridTime <- function()
{
	lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
	lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
}


gridEvents <- function(){
	
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
	lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(0,max(Cftvw)+0.1), col="blue") # LB bankrupt
	lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(0,max(Cftvw)+0.1), col="blue") # euro
	lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(0,max(Cftvw)+0.1), col="blue") # tequila crisis
	lines(c(as.POSIXct("2000-03-20"), as.POSIXct("2000-03-20")), c(0,max(Cftvw)+0.1), col="blue") # dot-com bubble burst
	lines(c(as.POSIXct("2001-09-11"), as.POSIXct("2001-09-11")), c(0,max(Cftvw)+0.1), col="blue") # 09-11
	lines(c(as.POSIXct("2012-07-26"), as.POSIXct("2012-07-26")), c(0,max(Cftvw)+0.1), col="blue") # dragi
	
}

gridHoriz <- function(values, borders){
	for(v in values){lines(c(time[1],time[dim(Y)[2]] ), c(v,v), col='gray', lty=3)}
	for(b in borders){lines(c(time[1],time[dim(Y)[2]] ), c(b,b), col='gray', lty=3, lwd=3)}
}

#####################################
########### SIMULATIONS #############
#####################################

if(set>=1){
	# load data used for the baseline scenario
	load(file='data/set1.rdata')
	
	setINFLATION = c('CAN', 'GBR', 'EUR', 'USA', 'JPN', 'CHE', 'NOR', 'SWE', 'DNK', 'IND', 'MEX', 'MYS', 'ZAF', 'ECU', 'DZA', 'IRN', 'GHA', 'NPL', 'JOR', 'MRT', 'GMB', 'JAM')
	
	Ta = '1986-07-01'; 
	
}
if(set>=2){
	
	# load data used for the baseline scenario
	load(file='data/set2.rdata')
	
	setINFLATION = c(setINFLATION, 'COL', 'ISL', 'PHL', 'HUN')
	
	Ta = '1987-11-01'; 
	
}
if(set>=3){
	
	# load data used for the baseline scenario
	load(file='data/set3.rdata')
	
	setINFLATION = c(setINFLATION, 'THA', 'KOR', 'SGP', 'IDN', 'PAK')
	
	Ta = '1992-01-01'; 
	
}
if(set>=4){
	
	# load data used for the baseline scenario
	load(file='data/set4.rdata')
	
	setINFLATION = c(setINFLATION, 'TUN', 'LAO', 'POL', 'RUS', 'BLR', 'KAZ', 'UKR', 'CZE')
	
	Ta = '1994-01-01'; 
	
}
if(set>=5){
	
	# load data used for the baseline scenario
	load(file='data/set5.rdata')
	
	setINFLATION = c(setINFLATION,  'CHL', 'BOL', 'PER', 'BRA', 'SLV', 'SAU', 'AZE', 'MAR', 'ISR', 'EGY', 'KEN', 'ETH', 'TUR')
	
	Ta = '1995-05-01'; 
	
}
if(set>=6){
	
	# load data used for the baseline scenario
	load(file='data/set6.rdata')
	
	setINFLATION = c(setINFLATION, 'GUY', 'HRV', 'HTI', 'MDG', 'VNM')
	
	Ta = '1996-01-01'; 
	
}
if(set>=7){
	
	# load data used for the baseline scenario
	load(file='data/set7.rdata')
	
	setINFLATION = c(setINFLATION, 'ALB', 'ARM', 'KGZ', 'KWT', 'MDA', 'MKD', 'MWI', 'SRB')
	
	Ta = '2001-01-01'; 
	
}


#UNEMPL[rownames(Y), ]*INFLATION[rownames(Y), ]



# 'ISR', 'ECU'
setINFLATION = c('CAN', 'EUR', 'USA', 'JPN', 'CHE', 'NOR', 'SWE', 'DNK', 'COL',  'HUN', 'THA', 'KOR', 'POL', 'RUS', 'CHL', 'PER', 'BRA', 'ISL', 'TUR', 'HRV')


UNEMPL[setINFLATION, ]*INFLATION[setINFLATION, ]

### PREPARING DATA FOR SIMULATIONS ###



timeINFLATION_Y = which(colnames(Y) == Ta):which(colnames(Y) == Tb)
timeINFLATION_INF = which(colnames(INFLATION) == Ta):which(colnames(INFLATION) == Tb)
timeINFLATION_UNEMPL = which(colnames(UNEMPL) == Ta):which(colnames(UNEMPL) == Tb)
timeINFLATION_IPP = which(colnames(IPP) == Ta):which(colnames(IPP) == Tb)


Yinfl = Y[setINFLATION,timeINFLATION_Y]
Winfl = W[timeINFLATION_Y]
for(t in 1:length(Winfl)){Winfl[[t]] = Winfl[[t]][setINFLATION,setINFLATION]}
Xinfl = INFLATION[setINFLATION,timeINFLATION_INF]
Xunem = UNEMPL[setINFLATION,timeINFLATION_UNEMPL]
Xipro = IPP[setINFLATION,timeINFLATION_IPP]



#plot(as.POSIXct(colnames(Xunem)), Xunem['USA',], type='l')
#lines(as.POSIXct(colnames(Xunem)), smooth(Xunem['USA',]), col='red')
#filtered = filter(Xunem['USA',], c(0.5,1,1.5,2,2.5,2,1.5,1,0.5)/12.5, circular=T)
#lines(as.POSIXct(colnames(Xunem)), filtered, col='green')


### ADJUSTEMENT FOR SIMULATIONS ###



XinflList = list()
XinflListW = list()
for(i in 1:length(Winfl)){
	XinflList[[i]] = cbind(Xinfl[,i], Xipro[,i])
	XinflListW[[i]] = cbind(Xinfl[,i], Winfl[[i]]%*%Xinfl[,i], Xipro[,i], Winfl[[i]]%*%Xipro[,i])
}

YinflLong = long(Yinfl)
colnames(YinflLong) = c('ISO3', 'Year', 'Y')
XinflLong = long(Xinfl)
XiproLong = long(Xipro)
dbInflLong = data.frame(YinflLong, X=XinflLong[,3], Ipro=XiproLong[,3])

plmInfl1 = plm(Y ~ X + Ipro, data=dbInflLong, model='pooling')
YinflFilter1 = YinflLong
YinflFilter1[,3] = plmInfl1$residuals
YinflFilter1 = as.matrix(YinflFilter1[, 3])

plmInfl2 = plm(Y ~ X + Ipro, data=dbInflLong, model='within', effect = 'twoways')
YinflFilter2 = YinflLong
YinflFilter2[,3] = plmInfl2$residuals
YinflFilter2 = as.matrix(YinflFilter2[, 3])

Time = time[(b+1):(length(time)-b)]
TimeInflFull = time[timeINFLATION_Y]
TimeInfl = TimeInflFull[(b+1):(length(TimeInflFull)-b)]
ones = rep(1,length(TimeInfl))

### CHECK PREPARATIONS OF DATA ###

# INFLATION[rownames(Y),]
# UNEMPL[setINFLATION,]
# IPP[setINFLATION,]



#ISNA <- function(db){	return(sum(is.na(db)))}

#L = dim(Y)[1]
#layout(matrix( c(1,2,3,4,5,6), ncol=2))
#plot(TimeInflFull, L-apply(INFLATION[rownames(Y),],2,ISNA)[as.character(TimeInflFull)], type='l', main = 'INFLATION', ylab = ''); grid()
#plot(TimeInflFull, L-apply(UNEMPL[rownames(Y),],2,ISNA)[as.character(TimeInflFull)], type='l', main = 'UNEMPL', ylab = ''); grid()
#plot(TimeInflFull, L-apply(IPP[rownames(Y),],2,ISNA)[as.character(TimeInflFull)], type='l', main = 'IPP', ylab = ''); grid()
#plot()
#plot(TimeInflFull, L-apply(IPP[rownames(Y),]*INFLATION[rownames(Y),],2,ISNA)[as.character(TimeInflFull)], type='l', main = 'INFLATION x IPP', ylab = ''); grid()
#plot(TimeInflFull, L-apply(UNEMPL[rownames(Y),]*INFLATION[rownames(Y),],2,ISNA)[as.character(TimeInflFull)], type='l', main = 'INFLATION x UNEMPL', ylab = ''); grid()


#L = length(setINFLATION)
#layout(matrix( c(1,2,3), ncol=1))
#plot(TimeInflFull, L-apply(Xunem,2,ISNA), type='l'); grid()
#plot(TimeInflFull, L-apply(Xipro,2,ISNA), type='l'); grid()
#plot(TimeInflFull, L-apply(Xipro*Xunem,2,ISNA), type='l'); grid()


### SIMULATIONS ###

resBaseline = LKSR(Y=Y, W=W, X=NULL, b=b, kernel=kernel)
resInflWoInfl = LKSR(Y=Yinfl, W=Winfl, X=NULL, b=b, kernel=kernel)
resInfl = LKSR(Y=Yinfl, W=Winfl, X=XinflList, b=b, kernel=kernel)
resInflW = LKSR(Y=Yinfl, W=Winfl, X=XinflListW, b=b, kernel=kernel)
resInflFilter1 = LKSR(Y=YinflFilter1, W=Winfl, X=NULL, b=b, kernel=kernel)
resInflFilter2 = LKSR(Y=YinflFilter2, W=Winfl, X=NULL, b=b, kernel=kernel)

### Rho, and Beta ###

RhoBase = resBaseline$RHO
RhoInflWoInfl = resInflWoInfl$RHO
RhoInfl = resInfl$RHO
RhoInflW = resInflW$RHO
RhoInflFilter1 = resInflFilter1$RHO
RhoInflFilter2 = resInflFilter2$RHO

betaInfl = resInfl$BETA[1,]
betaInflW = resInflW$BETA[1,]
betaInflFilter1 = plmInfl1$coefficients[2]*ones
betaInflFilter2 = plmInfl2$coefficients[1]*ones



betaIpro = resInfl$BETA[2,]
betaIproW = resInflW$BETA[3,]
betaIproFilter1 = plmInfl1$coefficients[3]*ones
betaIproFilter2 = plmInfl2$coefficients[2]*ones




#####################################
############## GRAPH ################
#####################################


x11(height=10.5, width=17)
layout(matrix( c(1,1,1,2,3), ncol=1))
plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(-1,1), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

gridHoriz(borders=c(-1,1), values=c(0.5,-0.5))
gridTime()
lines(Time, RhoBase, col="green", lwd=2)
lines(TimeInfl, RhoInflWoInfl, col="gray", lwd=2, lty=2)
lines(TimeInfl, RhoInfl, col="red", lwd=3)
lines(TimeInfl, RhoInflW, col="orange", lwd=3, lty=2)
lines(TimeInfl, RhoInflFilter1, col="blue", lwd=3)
lines(TimeInfl, RhoInflFilter2, col="cyan3", lwd=3, lty=2)


textLeg = c(paste0('Baseline model (set',set,' in paper)'), 
		'Baseline adjusted for sample', 
		expression(paste("baseline + ", beta[t] * i[t])),
		expression(paste("baseline + ", beta[t] * i[t] +  rho[t]^i * W[t] * i[t]  )),
		'Filter for inflation w/o FE', 'Filter for inflation with FE')
legend('bottomleft', legend=textLeg , col = c('green', 'gray', 'red', 'orange', 'blue', 'cyan3'), lty = c(1,2,1,2,1,2), bg='white', cex=1.5 , lwd=2, ncol=2)

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(min(betaInfl),max(betaInfl)), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2, 
     main=expression(paste("Coefficients for inflation: ", beta[t])), ylab="", xlab="",xaxs="i",yaxs="i")
lines(TimeInfl, betaInfl, col='red', lwd=3); 
lines(TimeInfl, betaInflW, col="orange", lwd=3, lty=2)
lines(TimeInfl, betaInflFilter1, col="blue", lwd=3)
lines(TimeInfl, betaInflFilter2, col="cyan3", lwd=3, lty=2)
gridTime()


plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(min(betaIpro),max(betaIpro)), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2, 
     main=expression(paste("Coefficients for industrial production: ", beta[t])), ylab="", xlab="",xaxs="i",yaxs="i")
lines(TimeInfl, betaIpro, col='red', lwd=3); 
lines(TimeInfl, betaIproW, col="orange", lwd=3, lty=2)
lines(TimeInfl, betaIproFilter1, col="blue", lwd=3)
lines(TimeInfl, betaIproFilter2, col="cyan3", lwd=3, lty=2)
gridTime()


