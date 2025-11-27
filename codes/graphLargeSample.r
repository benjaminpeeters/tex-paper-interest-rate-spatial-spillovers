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

# benchmark set
set = c("AUS", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', "CAN",'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE')
HKGmergeCHN = FALSE

source("dataAdjustment.r")

########################################################################

kernel = c('uniform', 'epanechnikov')[2]

nOpt =  7
no2 = (nOpt-1)/2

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

x11(height=10.5, width=17)
layout(matrix( c(1, 1, 2, 3), ncol=2))

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.,1), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
#lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-1,1), col="blue") # LB bankrupt
#lines(c(as.POSIXct("2007-02-1"), as.POSIXct("2007-02-1")), c(-1,1), col="blue") #  HSBC, one of the world's largest banks, wrote down its holdings of subprime-related mortgage securities by $10.5 billion, the first major subprime related loss to be reported
#lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-1,1), col="blue") # euro
#lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-1,1), col="blue") # tequila crisis
#lines(c(as.POSIXct("2000-03-20"), as.POSIXct("2000-03-20")), c(-1,1), col="blue") # dot-com bubble burst
#lines(c(as.POSIXct("2001-09-11"), as.POSIXct("2001-09-11")), c(-1,1), col="blue") # 09-11
#lines(c(as.POSIXct("2012-07-26"), as.POSIXct("2012-07-26")), c(-1,1), col="blue") # dragi
#lines(c(as.POSIXct("2010-01-26"), as.POSIXct("2012-07-26")), c(-1,1), col="blue") # Greek government-debt crisis revelation
#lines(c(as.POSIXct("2011-11-26"), as.POSIXct("2011-11-26")), c(-1,1), col="blue") # Greek government-debt crisis Long-term interest rates peak

lines(lTime, lRho, col="green", lwd=4)

# affin curve
breakTime = as.POSIXct("1999-4-01")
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

NN = 61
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


breakTime = as.POSIXct("2000-01-01")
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

NN = 61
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

breakTime = as.POSIXct("1999-09-01")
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


NN = 51
nn = (NN-1)/2
LL = length(lTime)
select = nn:(LL-nn)
ratioMovAvg = filter(x=lRatioLin, filter= rep(1,NN))[select]/NN

lines(lTime,c(lRatioLin[1:(nn-1)],ratioMovAvg,lRatioLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)


