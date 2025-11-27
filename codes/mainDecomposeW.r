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

# Load data and spatial functions

#Y = Y - apply(Y,1,mean)
#Y = Y - apply(Y,2,mean)

#source('dataAdjustment.r')
#library(bbemkr)
#smoothNW = function(cycles, h=50){
#	x = 1:length(cycles) # as.numeric(names(cycles))
	
#	yNoNa = cycles[!is.na(cycles)]
#	xNoNa = 1:length(yNoNa) #as.numeric(names(yNoNa))
	
#	NW = NadarayaWatsonkernel(xNoNa, yNoNa, h, gridpoint = xNoNa )
#	estNW = NW$mh
#	names(estNW) = xNoNa
	
#	smoothNW = rep(NA, length(cycles))
#	names(smoothNW) = names(cycles)
#	smoothNW[as.character(xNoNa)] = estNW
	
#	return(estNW)
#}

#Ys = Y 
#for(i in 1:dim(Y)[1]) Ys[i,] = smoothNW(Y[i,])
 
#plot(Y[1,]);  lines(Ys[1,])

#Y = Y-Ys
#lines(smoothNW(Y[1,]));

#L = dim(Ycredit)[2]
#Y = Ycredit[set,228:L]
#time = colnames(Y)

#wadd = wperi

#ratio = (mean(w)/mean(wadd))^1.3

#print(ratio)
#w = ratio*wadd 
#wmulti = w

pdf=FALSE

#Y = INFLATION

library(latex2exp)

#library(tikzDevice)
#tikz("tikz-test.tex")

#dev.off()

#TTT = dim(Y)[2]
#Y['EUR', (TTT-40):TTT] = Y['EUR', (TTT-40):TTT] +2
#Y['USA', (TTT-40):TTT] = Y['EUR', (TTT-40):TTT] -0

if(pdf){ pdf(pdfName); }else{  x11(height=10.5, width=17)}

layout(matrix( c(1, 1, 2, 3), ncol=2))

#plot(time, spatialMeasure(Y,w, type="aple"), ylim=c(0.1,0.9), type="l", lwd=2, cex=2 
#     main="Spatial correlation estimates", ylab="", xlab="",xaxs="i",yaxs="i")
#lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='gray', lty=2, lwd=2)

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

lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)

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


#- commence à monter en juillet 2004
#- monte jusqu en juillet 2006
#- rebaisse en juillet 2007


#nameLeg = c(expression(rho[t]), expression(rho[t] * sum(W[ijt], ij) / sum(W[ij0], ij)  ) )
# TeX("rho_t sum W_{ijt}/ sum W_{ij0}"))
#colLeg = c("green", "red")
#legend(time[10], .2, lty=1, lwd = 4, nameLeg, col=colLeg, bty="n", cex=2)


#nvalues = c(3,5,7,11,13)
#CV		= rep(NA, length(nvalues))
#CVLL	= rep(NA, length(nvalues))
#iterN = 0
#for(n in nvalues){
#iterN = iterN+1
#kernel = c('uniform', 'epanechnikov')[2]
#no2max = (nvalues[length(nvalues)]-1)/2
#no2 = (n-1)/2
#Ycv = Y[,(no2max-no2+1):(length(time)-no2max+no2)] # pour que l'évaluation de la CV soit sur le même échantillon
#lCV = SRlocal(Y=Ycv, w=w, nstep=n, option="cross-validation", kernel=kernel)
#CV[iterN]		= lCV$cv
#CVLL[iterN]	= lCV$cvll

#}


Wnochina = W
for(i in 1:length(W)){
#	Wnochina[[i]] = Wnochina[[i]] # /Wus[[i]]
	Wnochina[[i]][,colnames(Wnochina[[i]])=='CHN'] = 1.*Wnochina[[i]][,colnames(Wnochina[[i]])=='CHN']
	Wnochina[[i]][colnames(Wnochina[[i]])=='CHN',] = 1.*Wnochina[[i]][colnames(Wnochina[[i]])=='CHN',]
#	ratio = (mean(Wall[[i]])/mean(Wus[[i]]))
#	Wus[[i]] = Wus[[i]]*ratio*1
}


kernel = c('uniform', 'epanechnikov')[2]


nOpt =  5 #7 #nvalues[which.max(CVLL)]
no2 = (nOpt-1)/2
#dim(Y[,(no2REF-no2+1):(length(time)-no2REF+no2)])

#---- CROSS-VALIDATION TEST
#nOptREF = 31
#no2REF = (nOptREF-1)/2
#Y = Y[,(no2REF-no2+1):(length(time)-no2REF+no2)]
#lEstim = SRlocal(Y=Y, W=Wnochina, nstep=nOpt, option="cross-validation", kernel=kernel)
#---- ESTIMATION PROCESS
#lEstim = SRlocal(Y=Y, W=Wnochina, nstep=nOpt, option="estimation", kernel=kernel)
#lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
#----



path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}
load(file = path("setI"))
lEstim = RECORD[[1]]



cat(mean(lEstim$loglikPoint), '\n')
cat(mean(lEstim$loglikSubSample)/nOpt, '\n')

lRho = lEstim$rho
lVar = lEstim$var
lTrd = lEstim$trd

no2 = (nOpt-1)/2
lTime = time[(no2+1):(length(time)-no2)]

lines(lTime, lRho, col="green", lwd=4)


# affine courbes / linear curves

y <-lRho
x <- lTime
lin.mod <- lm(y~x)

segmented.mod <- segmented(lin.mod, npsi=2)

#plot(segmented.mod, add=T, col='blue')

#for(i in 1:max(segmented.mod$id.group)){
#	lines(c(segmented.mod$psi[i,2], segmented.mod$psi[i,2]), c(-10000,1000000))
#	print(lTime[which.min(abs(as.numeric(lTime) - segmented.mod$psi[i,2]))])
#}

#lines(lTime, lRho, col="green", lwd=4)

# smooth curves

NN = 81
nn = ((NN-1)/2)
LL = length(lTime)
select = nn:(LL-nn)
fit = segmented.mod$fitted.values
movAvg = filter(x=fit, filter= rep(1,NN))[select]/NN

lines(lTime,c(fit[1:(nn)],movAvg[-1],fit[(LL-nn+1):LL]),col='black', lwd=2, lty=2)


# =================================

scaleEV = rep(NA, length(time))
for(t in 1:length(time)){
	
	scaleEV[t] = sum(W[[t]])
	
}
scaleEV = scaleEV/scaleEV[1]


lscaleEV = scaleEV[(no2+1):(length(time)-no2)]
lSS = lRho*lscaleEV

#lines(lTime, lSS, col="red", lwd=4)

# ===============================

Cftvw = Cftvw/Cftvw[1]

lCftvw = Cftvw[(no2+1):(length(time)-no2)]
lratio = lRho/lCftvw
lratio = lratio/lratio[1]



# ==== graphs =======

# === scale factor
plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.8,max(Cftvw)+0.2), col='gray', type="l", 
		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(5,5), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(6,6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(7,7), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(8,8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(9,9), col='gray', lty=3)


lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)

#lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
#lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(0,max(Cftvw)+0.1), col="gray", lty=3)
#lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(0,max(Cftvw)+0.1), col="blue") # LB bankrupt
#lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(0,max(Cftvw)+0.1), col="blue") # euro
#lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(0,max(Cftvw)+0.1), col="blue") # tequila crisis
#lines(c(as.POSIXct("2000-03-20"), as.POSIXct("2000-03-20")), c(0,max(Cftvw)+0.1), col="blue") # dot-com bubble burst
#lines(c(as.POSIXct("2001-09-11"), as.POSIXct("2001-09-11")), c(0,max(Cftvw)+0.1), col="blue") # 09-11
#lines(c(as.POSIXct("2012-07-26"), as.POSIXct("2012-07-26")), c(0,max(Cftvw)+0.1), col="blue") # dragi

#for(i in 1:max(segmented.mod$id.group)){
#	lines(c(segmented.mod$psi[i,2], segmented.mod$psi[i,2]), c(-10000,1000000))
#}

lines(lTime, lCftvw, col="green", lwd=4)

#lines(time, sumTrade/sumTrade[1], col="red", lwd=3)
#lines(time, Cftvw, col="blue", lwd=3)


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

#t1plus = c(t1,t1[length(t1)]+1)
#lines(lTime[t1plus], a1*t1plus + b1, col='black', lwd=2, lty=2)
#lines(lTime[t2], a2*t2 + b2, col='black', lwd=2, lty=2)



sLin = c(a1*t1 + b1, a2*t2 + b2)

#lines(lTime, lRhoLin, col='black', lwd=2, lty=2)

NN = 101
nn = ((NN-1)/2)
LL = length(lTime)
select = nn:(LL-nn)
sMovAvg = filter(x=sLin, filter= rep(1,NN))[select]/NN

#lines(lTime,c(sLin[1:(nn-1)],sMovAvg,sLin[(LL-nn+1):LL]),col='black', lwd=2, lty=2)


# === ratio rho_t/scale factor

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(min(lratio)-0.2,max(lratio)+0.2), col='gray', type="l", 
	lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitiveness: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")


#lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.8,1.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.6,1.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.4,1.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.2,1.2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.8,2.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.6,2.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.4,2.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.2,2.2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.8,3.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.6,3.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.4,3.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.2,3.2), col='gray', lty=3)


lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(5,5), col='gray', lty=3, lwd=1)

lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)


#lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-1,1), col="blue") # LB bankrupt
#lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-1,1), col="blue") # euro
#lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-1,1), col="blue") # tequila crisis
#lines(c(as.POSIXct("2000-03-20"), as.POSIXct("2000-03-20")), c(-1,1), col="blue") # dot-com bubble burst
#lines(c(as.POSIXct("2001-09-11"), as.POSIXct("2001-09-11")), c(-1,1), col="blue") # 09-11
#lines(c(as.POSIXct("2012-07-26"), as.POSIXct("2012-07-26")), c(-1,1), col="blue") # dragi


#for(i in 1:max(segmented.mod$id.group)){
#	lines(c(segmented.mod$psi[i,2], segmented.mod$psi[i,2]), c(-10000,1000000))
#}

lines(lTime, lratio, col="green", lwd=4)


# affine courbes / linear curves

y <-lratio
x <- lTime
lin.mod <- lm(y~x)

segmented.mod <- segmented(lin.mod, npsi=2)
#plot(segmented.mod, add=T, col='blue')


# smooth curves
NN = 45
nn = ((NN-1)/2)
LL = length(lTime)
select = nn:(LL-nn)
fit = segmented.mod$fitted.values
movAvg = filter(x=fit, filter= rep(1,NN))[select]/NN

lines(lTime,c(fit[1:(nn)],movAvg[-1],fit[(LL-nn+1):LL]),col='black', lwd=2, lty=2)



if(pdf){dev.off()}










