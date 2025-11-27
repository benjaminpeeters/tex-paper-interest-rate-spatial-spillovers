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

load(file = 'data/dataRegressors2.rdata')
# load three additional regressors: 
# 1/ inflation, variable: INFLATION (with INFLATION_MACROBOND = data from macrobond, and not the IMF)
# 2/ unemployment, variable: UNEMPL
# 3/ industrial production: IPP

library(latex2exp)
library(segmented)
library(plm)


####################################
########### PARAMETERS #############
####################################

set = c(3,6,7)[3]
b = 2
kernel = "epanechnikov"
pdf = FALSE
events = FALSE
smoothBool = TRUE
dataRegressors = c('IMF', 'MACROBOND', 'BOTH')[1]



Tb = '2021-01-01'

#if(dataRegressors==1){Tb = '2017-10-01'
#}else if(dataRegressors==2){ Tb = '2021-01-01'}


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

ISNA <- function(data){ return(sum(is.na(data)))}

IsInInflationData <- function(TaY = NULL, verbose=TRUE){
	
	setY = rownames(Y)
	if(is.null(TaY) ){TaY = colnames(Y)[1]}
	
	iTaY = which(colnames(INFLATION) == TaY)
	iTb = which(colnames(INFLATION) == Tb)
	
	setINFLATION = NULL
	close = NULL
	potential = NULL
	closeMACRO = NULL
	potentialMACRO = NULL
	
	for(cs in setY){
		
		isna = ISNA(INFLATION[cs,iTaY:iTb])
		if(isna ==0){
			setINFLATION = c(setINFLATION,cs)
		}else{
			if(isna < 12){close = c(close, paste0(' - ',cs,' (',isna,') - '))
			}else if(isna < 36){potential = c(potential, paste0(' - ',cs,' (',isna,') - '))
			}
			
			isna = ISNA(INFLATION_MACROBOND[cs,iTaY:iTb])
			if(isna < 12){closeMACRO = c(closeMACRO, paste0(' - ',cs,' (',isna,') - '))
			}else if(isna < 36){potentialMACRO = c(potentialMACRO, paste0(' - ',cs,' (',isna,') - '))
			}
			
		}
	}
	
	if(verbose){
		cat(' --', TaY,' - Close:', close, ' --||||-- Potential: ', potential, '\n')
		cat('            MACRO - Close:', closeMACRO, ' --||||-- Potential: ', potentialMACRO, '\n')
	}
	
	return(setINFLATION)
}

#####################################
########### SIMULATIONS #############
#####################################

# load data used for the baseline scenario
load(file=paste0('data/set',set,'.rdata'))

if(set%in%c(6,7)){
	noArg = -which(rownames(Y)=='ARG')
	Y = Y[noArg,]
	for(t in 1:length(W)){W[[t]] = W[[t]][noArg,noArg]}
}

# to decide which Ta to take and if useful to include Macrobond data
#Ta_grid = colnames(Y)[1:70]
#SET = rep(NA,length(Ta_grid))
#for(i in 1:length(Ta_grid)){
#	SET[i] = length(IsInInflationData( Ta_grid[i] ))
#}
#plot(as.POSIXct(Ta_grid), SET, type='l')


if(set==1){
	cat('\n  NUMBER OF DATA FOR INFLATION TOO SMALL \n\n')
}else if(set==2){
	cat('\n  NUMBER OF DATA FOR INFLATION TOO SMALL \n\n')
}else if(set==3){
#	setINFLATION = c(setINFLATION, 'THA', 'KOR', 'SGP', 'IDN', 'PAK')
	Ta = colnames(Y)[1]
}else if(set==4){
#	setINFLATION = c(setINFLATION, 'TUN', 'LAO', 'POL', 'RUS', 'BLR', 'KAZ', 'UKR', 'CZE')
	Ta = '1995-01-01';
	cat('\n  BETTER TO TAKE SET 6 \n\n')
}else if(set==5){
#	setINFLATION = c(setINFLATION,  'CHL', 'BOL', 'PER', 'BRA', 'SLV', 'SAU', 'AZE', 'MAR', 'ISR', 'EGY', 'KEN', 'ETH', 'TUR')
	Ta = '1995-05-01';
	cat('\n  BETTER TO TAKE SET 6 \n\n') 
}else if(set==6){
#	setINFLATION = c(setINFLATION, 'GUY', 'HRV', 'HTI', 'MDG', 'VNM')
	Ta = '1996-01-01'; 
}else if(set==7){
#	setINFLATION = c(setINFLATION, 'ALB', 'ARM', 'KWT', 'MDA', 'MKD', 'MWI', 'SRB') # 'KGZ',
	Ta = '2001-01-01'; 
}

setINFLATION = IsInInflationData(Ta, verbose=FALSE)

#outTry = c('BLR') #, 'BOL', 'VNM', 'IND', 'PAK', 'CHL', 'PER', 'SLV', 'KEN')
#setINFLATION = setINFLATION[!setINFLATION%in%outTry]


#INFLATION[rownames(Y)[!rownames(Y)%in%setINFLATION]]


#if(dataRegressors==2 & set==7){
#	Ta = '2002-01-01'
#	setINFLATION = c(setINFLATION,  'BGD') # 'KGZ',
#}

#INFLATION[rownames(Y),]

### PREPARING DATA FOR SIMULATIONS ###

timeINFLATION_Y = which(colnames(Y) == Ta):which(colnames(Y) == Tb)
timeINFLATION_INF = which(colnames(INFLATION) == Ta):which(colnames(INFLATION) == Tb)

Yinfl = Y[setINFLATION,timeINFLATION_Y]
Winfl = W[timeINFLATION_Y]
for(t in 1:length(Winfl)){Winfl[[t]] = Winfl[[t]][setINFLATION,setINFLATION]}
Xinfl = INFLATION[setINFLATION,timeINFLATION_INF]


#ttt =  format(seq(as.POSIXct("2006-01-01"), as.POSIXct("2018-01-01"), "month"), "%Y-%m-%d")
#for(cs in rownames(Xinfl)){
#	plot(as.POSIXct(ttt), Yinfl[cs,ttt], main=cs, type='l', lwd=3)
#	lines(as.POSIXct( c('2010-03-01', '2010-03-01')), c(-10^10,10^10), main=cs, type='l', lwd=3, col='red')
#	lines(as.POSIXct( c('2011-09-01', '2011-09-01')), c(-10^10,10^10), main=cs, type='l', lwd=3, col='red')
#	pause()
#}
# x11(); plot(TimeInflFull,Y['BGD',as.character(TimeInflFull)], type='l')





if(smoothBool){
	
	for(cs in rownames(Xinfl)){
		
		Xinfl[cs,] = smooth(smooth(Xinfl[cs,]))
#		Yinfl[cs,] = smooth(smooth(Yinfl[cs,]))
		
	}
	
}






XinflList = list()
XinflListW = list()
for(i in 1:length(Winfl)){
	XinflList[[i]] = cbind(Xinfl[,i])
	XinflListW[[i]] = cbind(Xinfl[,i], Winfl[[i]]%*%Xinfl[,i])
}

YinflLong = long(Yinfl)
colnames(YinflLong) = c('ISO3', 'Year', 'Y')
XinflLong = long(Xinfl)
dbInflLong = data.frame(YinflLong, X=XinflLong[,3])

#plmInfl1 = plm(Y ~ X, data=dbInflLong, model='pooling')
#YinflFilter1 = YinflLong
#YinflFilter1[,3] = plmInfl1$residuals
#YinflFilter1 = as.matrix(YinflFilter1[, 3])

#plmInfl2 = plm(Y ~ X, data=dbInflLong, model='within', effect = 'twoways')
#YinflFilter2 = YinflLong
#YinflFilter2[,3] = plmInfl2$residuals
#YinflFilter2 = as.matrix(YinflFilter2[, 3])


### SIMULATIONS ###

resBaseline = LKSR(Y=Y, W=W, X=NULL, b=b, kernel=kernel)
resInflWoInfl = LKSR(Y=Yinfl, W=Winfl, X=NULL, b=b, kernel=kernel)
#resInfl = LKSR(Y=Yinfl, W=Winfl, X=XinflList, b=b, kernel=kernel)
resInflW = LKSR(Y=Yinfl, W=Winfl, X=XinflListW, b=b, kernel=kernel)
#resInflFilter1 = LKSR(Y=YinflFilter1, W=Winfl, X=NULL, b=b, kernel=kernel)
#resInflFilter2 = LKSR(Y=YinflFilter2, W=Winfl, X=NULL, b=b, kernel=kernel)

### Time, Rho, and Beta ###

Time = time[(b+1):(length(time)-b)]
TimeInflFull = time[timeINFLATION_Y]
TimeInfl = time[timeINFLATION_Y]
TimeInfl = TimeInfl[(b+1):(length(TimeInfl)-b)]
ones = rep(1,length(TimeInfl))

RhoBase = resBaseline$RHO
RhoInflWoInfl = resInflWoInfl$RHO
#RhoInfl = resInfl$RHO
RhoInflW = resInflW$RHO
#RhoInflFilter1 = resInflFilter1$RHO
#RhoInflFilter2 = resInflFilter2$RHO

#betaInfl = resInfl$BETA
betaInflW = resInflW$BETA[1,]
#betaInflFilter1 = plmInfl1$coefficients[length(plmInfl1$coefficients)]*ones
#betaInflFilter2 = plmInfl2$coefficients[length(plmInfl2$coefficients)]*ones



#####################################
############## GRAPH ################
#####################################

istart=1

L1 = length(Time)
L2 = length(TimeInfl)

x11(height=10.5, width=17)
#layout(matrix( c(1,1,2), ncol=1))
plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(-0.0,0.9), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

gridHoriz(borders=c(-1,1), values=c(0.5,-0.5))
gridTime()
lines(Time[istart:L1], RhoBase[istart:L1], col="green", lwd=2)
lines(TimeInfl[istart:L2], RhoInflWoInfl[istart:L2], col="gray", lwd=2, lty=2)
lines(TimeInfl[istart:L2], RhoInflW[istart:L2], col="red", lwd=3)
#lines(TimeInfl, RhoInflW, col="orange", lwd=3, lty=2)
#lines(TimeInfl, RhoInflFilter1, col="blue", lwd=3)
#lines(TimeInfl, RhoInflFilter2, col="cyan3", lwd=3, lty=2)


textLeg = c(paste0('Baseline model (set',set,' in paper)'), 
		'Baseline adjusted for sample', 
		expression(paste("Model with inflation")))
#		expression(paste("baseline + ", beta[t] * i[t] +  rho[t]^i * W[t] * i[t]  )) )
legend('bottomright', legend=textLeg , col = c('green', 'gray', 'red'), lty = c(1,2,1), bg='white', cex=1.5 , lwd=2, ncol=1)

#textLeg = c(paste0('Baseline model (set',set,' in paper)'), 
#		'Baseline adjusted for sample', 
#		expression(paste("baseline + ", beta[t] * i[t])),
#		expression(paste("baseline + ", beta[t] * i[t] +  rho[t]^i * W[t] * i[t]  )),
#		'Filter for inflation w/o FE', 'Filter for inflation with FE')
#legend('bottomleft', legend=textLeg , col = c('green', 'gray', 'red', 'orange', 'blue', 'cyan3'), lty = c(1,2,1,2,1,2), bg='white', cex=1.5 , lwd=2, ncol=2)

#plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(min(betaInfl),max(betaInfl)), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2, 
#     main=expression(paste("Coefficients for inflation: ", beta[t])), ylab="", xlab="",xaxs="i",yaxs="i")
#lines(TimeInfl, betaInfl, col='red', lwd=3); 
#lines(TimeInfl, betaInflW, col="orange", lwd=3, lty=2)
#lines(TimeInfl, betaInflFilter1, col="blue", lwd=3)
#lines(TimeInfl, betaInflFilter2, col="cyan3", lwd=3, lty=2)
#gridTime()





###########################################
############## FINAL GRAPH ################
###########################################




if(set==7){istart = 3}else if(set==6){istart=10}else if(set==3){istart=1}

if(set==7){ylim1 = 0.47}else if(set==6){ylim1 = 0.4}else if(set==3){ylim1=0}





x11(height=10.5, width=17)

par(mar=c(5, 4, 4, 6) + 0.1)

plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=c(ylim1,0.805), col='gray', type="l", lwd=2, cex.axis=2, cex.main=2.5, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i", yaxt='n')
axis(2, at = seq(0.4,0.8,by=0.1), cex.axis=2)

gridHoriz(borders=c(-1,1), values=seq(0.4,0.8,by=0.1))
gridTime()
lines(Time[istart:L1], RhoBase[istart:L1], col="green", lwd=3)
lines(TimeInfl[istart:L2], RhoInflWoInfl[istart:L2], col="blue", lwd=3, lty=2)

#lines(TimeInfl, RhoInflW, col="orange", lwd=3, lty=2)
#lines(TimeInfl, RhoInflFilter1, col="blue", lwd=3)
#lines(TimeInfl, RhoInflFilter2, col="cyan3", lwd=3, lty=2)


textLeg = c(paste0('Baseline model (left scale)'), 
		'Baseline adjusted for sample (left scale)', 
		expression(paste("Model with inflation (right scale)")))
#		expression(paste("baseline + ", beta[t] * i[t] +  rho[t]^i * W[t] * i[t]  )) )
legend('bottomright', legend=textLeg , col = c('green', 'blue', 'red'), lty = c(1,2,1), bg='white', cex=2.7 , lwd=3, ncol=1)


## Allow a second plot on the same graph
par(new=TRUE)

plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=c(0.001,0.81), col='gray', type="l", lwd=2,
     main='', ylab="", xlab="", xaxs="i", yaxs="i", axes=FALSE)

lines(TimeInfl[istart:L2], RhoInflW[istart:L2], col="red", lwd=4)
axis(4, ylim=c(0,1),cex.axis=2.5, cex.main=2,yaxs="i")







#rownames(Y)[!rownames(Y)%in%setINFLATION]

plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=c(0.001,0.81), col='gray', type="l", lwd=2,
     main='', ylab="", xlab="", xaxs="i", yaxs="i")

lines(TimeInfl[istart:L2], RhoInflW[istart:L2], col="red", lwd=4)
#axis(4, ylim=c(0,1),cex.axis=2.5, cex.main=2,yaxs="i")




par(new=TRUE)
ZZ = apply(Xinfl,2, function(x) Max(x))
plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=lim(ZZ), col='gray', type="l", lwd=2,
     main='', ylab="", xlab="", xaxs="i", yaxs="i")
lines(TimeInflFull,ZZ, col='gray', lwd=2)




par(new=TRUE)
XX = apply(Yinfl,2, function(x) Max(x))
plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=c(Q(XX,0),Q(XX,0.92)), col='blue', type="l", lwd=3, lty=1,
     main='', ylab="", xlab="", xaxs="i", yaxs="i")

lines(TimeInflFull,XX,col='blue', lwd=3, lty=1)


par(new=TRUE)
plot(c(time[istart],time[dim(Y)[2]] ), c(0,0), ylim=c(Q(ZZ-XX,0),Q(ZZ-XX,0.92)), col='blue', type="l", lwd=3, lty=1,
     main='', ylab="", xlab="", xaxs="i", yaxs="i")

lines(TimeInflFull,ZZ-XX,col='orange', lwd=3, lty=2)






