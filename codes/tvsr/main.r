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
install_github("benjaminpeeters/TVSR", upgrade= 'always', quiet=T, force=T)
library(TVSR)

data(set1, package = "TVSR")

library(latex2exp)
library(segmented)

####################################
########### PARAMETERS #############
####################################

b = 2
kernel = "epanechnikov"
pdf = FALSE
events = FALSE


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

res = LKSR(Y=Y, W=W, X=NULL, b=b, kernel=kernel)

Rho = res$RHO
Var = res$VAR
Trd = res$TRD

Time = time[(b+1):(length(time)-b)]


### SCALE FACTOR ###

ScaleFactor = Cftvw[(b+1):(length(time)-b)]
ScaleFactor = ScaleFactor/ScaleFactor[1]

## if the user wants an alternative measure of the scale factor
#scaleEV = rep(NA, length(time))
#for(t in 1:length(time)){
#	scaleEV[t] = sum(W[[t]])
#}
#scaleEV = scaleEV/scaleEV[1]

#lscaleEV = scaleEV[(b+1):(length(time)-b)]
#lSS = Rho*lscaleEV


### SENSITIVITY ###

Sensitivity = Rho/ScaleFactor
Sensitivity = Sensitivity/Sensitivity[1]

### SMOOTHED AFFINE CURVES ###

# affine courbes / linear curves
lin.mod <- lm(Rho ~ Time)
segFit <- segmented(lin.mod, npsi=2)$fitted.values

# smooth curves around the break points
N = 81; n = ((N-1)/2)
L = length(Time)
segSmooth = filter(x=segFit, filter= rep(1,N))[n:(L-n)]/N
segSmooth = c(segFit[1:(n)],segSmooth[-1],segFit[(L-n+1):L])


# same for sensitivity
segFitSensitivity <- segmented(lm(Sensitivity ~ Time), npsi=2)$fitted.values

N = 45; n = ((N-1)/2)
segSmoothSensitivity = filter(x=segFitSensitivity, filter= rep(1,N))[n:(L-n)]/N
segSmoothSensitivity = c(segFitSensitivity[1:(n)],segSmoothSensitivity[-1],segFitSensitivity[(L-n+1):L])


###############################
########### PLOTS #############
###############################


if(pdf){ pdf(pdfName); }else{  x11(height=10.5, width=17)}

layout(matrix( c(1, 1, 2, 3), ncol=2))

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.,1), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

gridHoriz(borders=c(-1,1), values=c(0.2,0.4,0.6,0.8))
gridTime()
if(events) gridEvents()


lines(Time, Rho, col="green", lwd=4)
lines(Time,segSmooth,col='black', lwd=2, lty=2)


### SCALE FACTOR ###

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.8,max(ScaleFactor)+0.2), col='gray', type="l", 
		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")

gridHoriz(borders=c(1), values=2:20)
gridTime()

lines(Time, ScaleFactor, col="green", lwd=4)


### SENSITIVITY ###

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(min(Sensitivity)-0.2,max(Sensitivity)+0.2), col='gray', type="l", 
	lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitivity: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")

gridHoriz(borders=c(1), values=2:20)
gridTime()

lines(Time, Sensitivity, col="green", lwd=4)
lines(Time,segSmoothSensitivity,col='black', lwd=2, lty=2)


if(pdf){dev.off()}

