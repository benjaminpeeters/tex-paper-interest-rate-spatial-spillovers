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


# Load data and spatial functions
source("start.r")
time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")

#######################

interestRate = c("CHN", "HKG", "TWN")[2]

kernel = c('uniform', 'epanechnikov')[2]

shape = c('standard', 'line')[2]

nOpt =  7
no2 = (nOpt-1)/2

#########################

x11(height=10.5, width=17)
if(shape=='standard'){
	layout(matrix( c(1, 1, 2, 3), ncol=2))
	ylimit = c(0.,1)
}else if(shape=='line'){
	layout(matrix( c(1, 2, 3), ncol=3))
	ylimit = c(0.1,.9)
}


if(interestRate=="CHN"){
	
	
	# china interest rate
	set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD', 'MYS', 'SGP', 'ARG', 'IDN', 'KOR', 'THA', 'CHN') # , 'CHN'
	replaceCHN = FALSE
	
	source("dataAdjustment.r")
	
	########################################################################
	
	########################################################################
	#######################  ESTIMATION PROCESS  ###########################
	########################################################################
	
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
	
	lRho = lEstim$rho
	lVar = lEstim$var
	lTrd = lEstim$trd
	
	no2 = (nOpt-1)/2
	lTime = time[(no2+1):(length(time)-no2)]
	
	
	########################################################################
	########################  GRAPH RHO  ###################################
	########################################################################
	
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=ylimit, col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
	     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lRho, col="green", lwd=4)
	
	# affin curve
	breakTime = as.POSIXct("1998-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	rho1 = lRho[t1]
	rho2 = lRho[t2]
	
	lm1 = lm(rho1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(rho2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	lRhoLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 71
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	movAvg = filter(x=lRhoLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(lRhoLin[1:(nn-1)],movAvg,lRhoLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	########################################################################
	############## SCALE FACTOR(S) and SENSITIVENESS #######################
	########################################################################
	
	
	scaleEV = rep(NA, length(time))
	for(t in 1:length(time)){
		
		scaleEV[t] = sum(W[[t]])
		
	}
	scaleEV = scaleEV/scaleEV[1]
	
	
	lscaleEV = scaleEV[(no2+1):(length(time)-no2)]
	lSS = lRho*lscaleEV
	
	
	#----
	
	Cftvw = Cftvw/Cftvw[1]
	
	lCftvw = Cftvw[(no2+1):(length(time)-no2)]
	lratio = lRho/lCftvw
	lratio = lratio/lratio[1]
	
	
	########################################################################
	############################# GRAPHS ###################################
	########################################################################
	
	# === scale factor
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.8,max(Cftvw)+0.2), col='gray', type="l", 
			lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)
	
	lines(lTime, lCftvw, col="green", lwd=4)
	
	# === affin curve
	
	
	breakTime = as.POSIXct("2001-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	s1 = lCftvw[t1]
	s2 = lCftvw[t2]
	
	lm1 = lm(s1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(s2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	sLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 91
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	sMovAvg = filter(x=sLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(sLin[1:(nn-1)],sMovAvg,sLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	
	# === ratio rho_t/scale factor
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0,1.1), col='gray', type="l", 
		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitiveness: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lratio, col="green", lwd=4)
	
	# === affin curve
	
	breakTime = as.POSIXct("1998-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	ratio1 = lratio[t1]
	ratio2 = lratio[t2]
	
	lm1 = lm(ratio1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(ratio2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	lRatioLin = c(a1*t1 + b1, a2*t2 + b2)
	
	
	NN = 91
	nn = (NN-1)/2
	LL = length(lTime)
	select = nn:(LL-nn)
	ratioMovAvg = filter(x=lRatioLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(lRatioLin[1:(nn-1)],ratioMovAvg,lRatioLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	
}else if(interestRate=="HKG"){
	
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	
	# HONG KONG INTEREST RATE
	
	set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD', 'MYS', 'SGP', 'ARG', 'IDN', 'KOR', 'THA', 'CHN', 'HKG') # , 'CHN'
	replaceCHN = "HKG"
	
	source("dataAdjustment.r")
	
	
	########################################################################
	#######################  ESTIMATION PROCESS  ###########################
	########################################################################
	
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
	
	lRho = lEstim$rho
	lVar = lEstim$var
	lTrd = lEstim$trd
	
	no2 = (nOpt-1)/2
	lTime = time[(no2+1):(length(time)-no2)]
	
	
	########################################################################
	########################  GRAPH RHO  ###################################
	########################################################################
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=ylimit, col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
	     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lRho, col="green", lwd=4)
	
	# affin curve
	breakTime = as.POSIXct("1999-09-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	rho1 = lRho[t1]
	rho2 = lRho[t2]
	
	lm1 = lm(rho1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(rho2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	lRhoLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 91
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	movAvg = filter(x=lRhoLin, filter= rep(1,NN))[select]/NN
	
#	lines(lTime,lRhoLin,col='red', lwd=2, lty=1)
	lines(lTime,c(lRhoLin[1:(nn-1)],movAvg,lRhoLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	########################################################################
	############## SCALE FACTOR(S) and SENSITIVENESS #######################
	########################################################################
	
	
	scaleEV = rep(NA, length(time))
	for(t in 1:length(time)){
		
		scaleEV[t] = sum(W[[t]])
		
	}
	scaleEV = scaleEV/scaleEV[1]
	
	
	lscaleEV = scaleEV[(no2+1):(length(time)-no2)]
	lSS = lRho*lscaleEV
	
	
	#----
	
	Cftvw = Cftvw/Cftvw[1]
	
	lCftvw = Cftvw[(no2+1):(length(time)-no2)]
	lratio = lRho/lCftvw
	lratio = lratio/lratio[1]
	
	
	########################################################################
	############################# GRAPHS ###################################
	########################################################################
	
	# === scale factor
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.8,max(Cftvw)+0.2), col='gray', type="l", 
			lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)
	
	lines(lTime, lCftvw, col="green", lwd=4)
	
	# === affin curve
	
	
	breakTime = as.POSIXct("2001-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	s1 = lCftvw[t1]
	s2 = lCftvw[t2]
	
	lm1 = lm(s1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(s2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	sLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 91
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	sMovAvg = filter(x=sLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(sLin[1:(nn-1)],sMovAvg,sLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	
	# === ratio rho_t/scale factor
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0,1.1), col='gray', type="l", 
		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitiveness: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lratio, col="green", lwd=4)
	
	# === affin curve
	
	breakTime = as.POSIXct("1998-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	ratio1 = lratio[t1]
	ratio2 = lratio[t2]
	
	lm1 = lm(ratio1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(ratio2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	lRatioLin = c(a1*t1 + b1, a2*t2 + b2)
	
	
	NN = 91
	nn = (NN-1)/2
	LL = length(lTime)
	select = nn:(LL-nn)
	ratioMovAvg = filter(x=lRatioLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(lRatioLin[1:(nn-1)],ratioMovAvg,lRatioLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	###############################################################################################################
	
	# TAIWAN INTEREST RATE
	
	
}else if(interestRate=="TWN"){
	
	
	set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD', 'MYS', 'SGP', 'ARG', 'IDN', 'KOR', 'THA', 'CHN', 'TWN') # , 'CHN'
	replaceCHN = "TWN"
	
	source("dataAdjustment.r")
	
	########################################################################
	#######################  ESTIMATION PROCESS  ###########################
	########################################################################
	
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
	
	lRho = lEstim$rho
	lVar = lEstim$var
	lTrd = lEstim$trd
	
	no2 = (nOpt-1)/2
	lTime = time[(no2+1):(length(time)-no2)]
	
	
	########################################################################
	########################  GRAPH RHO  ###################################
	########################################################################
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=ylimit, col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
	     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lRho, col="green", lwd=4)
	
	# affin curve
	breakTime = as.POSIXct("1998-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	rho1 = lRho[t1]
	rho2 = lRho[t2]
	
	lm1 = lm(rho1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(rho2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	lRhoLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 71
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	movAvg = filter(x=lRhoLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,lRhoLin,col='red', lwd=2, lty=1)
	lines(lTime,c(lRhoLin[1:(nn-1)],movAvg,lRhoLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	########################################################################
	############## SCALE FACTOR(S) and SENSITIVENESS #######################
	########################################################################
	
	
	scaleEV = rep(NA, length(time))
	for(t in 1:length(time)){
		
		scaleEV[t] = sum(W[[t]])
		
	}
	scaleEV = scaleEV/scaleEV[1]
	
	
	lscaleEV = scaleEV[(no2+1):(length(time)-no2)]
	lSS = lRho*lscaleEV
	
	
	#----
	
	Cftvw = Cftvw/Cftvw[1]
	
	lCftvw = Cftvw[(no2+1):(length(time)-no2)]
	lratio = lRho/lCftvw
	lratio = lratio/lratio[1]
	
	
	########################################################################
	############################# GRAPHS ###################################
	########################################################################
	
	# === scale factor
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.8,max(Cftvw)+0.2), col='gray', type="l", 
			lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)
	
	lines(lTime, lCftvw, col="green", lwd=4)
	
	# === affin curve
	
	
	breakTime = as.POSIXct("2001-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	s1 = lCftvw[t1]
	s2 = lCftvw[t2]
	
	lm1 = lm(s1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(s2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	sLin = c(a1*t1 + b1, a2*t2 + b2)
	
	NN = 91
	nn = ((NN-1)/2)
	LL = length(lTime)
	select = nn:(LL-nn)
	sMovAvg = filter(x=sLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(sLin[1:(nn-1)],sMovAvg,sLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	
	# === ratio rho_t/scale factor
	
	plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0,1.1), col='gray', type="l", 
		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitiveness: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
	
	
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
	
	lines(lTime, lratio, col="green", lwd=4)
	
	# === affin curve
	
	breakTime = as.POSIXct("1998-01-01")
	t1 = seq(1,sum(time<=breakTime))
	t2 = seq(1,length(lTime))[-t1]
	
	ratio1 = lratio[t1]
	ratio2 = lratio[t2]
	
	lm1 = lm(ratio1 ~t1)
	b1 = lm1$coefficients[1]
	a1 = lm1$coefficients[2]
	
	lm2 = lm(ratio2 ~t2)
	b2 = lm2$coefficients[1]
	a2 = lm2$coefficients[2]
	
	
	lRatioLin = c(a1*t1 + b1, a2*t2 + b2)
	
	
	NN = 91
	nn = (NN-1)/2
	LL = length(lTime)
	select = nn:(LL-nn)
	ratioMovAvg = filter(x=lRatioLin, filter= rep(1,NN))[select]/NN
	
	lines(lTime,c(lRatioLin[1:(nn-1)],ratioMovAvg,lRatioLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)
	
	
}
