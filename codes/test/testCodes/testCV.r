########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
source("functions.r")
rm(list=ls(all.names=TRUE))
gc()

source("testParameters.r")
source("testData.r")

load(file = "functions.rdata")

time = seq(1, tSize, by=1) 

W = WTRUE #wObs


#====================================

x11(height=10.5, width=17)
layout(matrix( c(1,2,3,4,4,4), ncol=2))


iterN = 0
nvalues = c(11,19,31)
errSQ	= rep(NA, length(nvalues))
errABS	= rep(NA, length(nvalues))
CV		= rep(NA, length(nvalues))
CVLL	= rep(NA, length(nvalues))
	
for(n in nvalues){
	
	iterN = iterN+1
	kernel = c('uniform', 'epanechnikov')[1]
	lCV = SRlocal(Y=Y, W=W, X=X, nstep=n, option="cross-validation", kernel=kernel)
	
	CV[iterN]		= lCV$cv
	CVLL[iterN]		= lCV$cvll
	
	lEstim = SRlocal(Y=Y, W=W, X=X, nstep=n, option="estimation", kernel=kernel)
	lRho = lEstim$rho
	lTime = lEstim$time
	
	errSQ[iterN]	= mean((RHOT[lTime]-lRho)^2)
	errABS[iterN]	= mean(abs(RHOT[lTime]-lRho))

}


plot(nvalues, CV, col='green', type='l', lwd=3)
plot(nvalues, CVLL, col='green', type='l', lwd=3)

msq = min(errSQ); mabs= min(errABS)
Msq = max(errSQ); Mabs= max(errABS)
plot(nvalues, (errSQ-msq)/(Msq-msq), type='l', col='red')
lines(nvalues, (errABS-mabs)/(Mabs-mabs))

#==== optimal selection result

nOpt = nvalues[which.max(CVLL)]
lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
lRho = lEstim$rho


plot(time, RHOT, ylim=c(-0.2,1), type="l", lwd=4, col='purple',
     main="Spatial correlation estimates", ylab="", xlab="")

lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.75,0.75), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.75,-0.75), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.5,0.5), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.5,-0.5), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.25,0.25), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.25,-0.25), col='gray', lty=3)
lines(lTime, lRho, col="green", lwd=3)



#plot(time, trend, col="purple", lwd=2, type='l', ylim=c(min(lTrd),max(lTrd)))
#lines(lTime, lTrd, col="green", lwd=2)

#plot(time, sqrt(VART), col="purple", lwd=2, type='l', ylim=c(min(sqrt(lVar)),max(sqrt(lVar))))
#lines(lTime, sqrt(lVar), col="green", lwd=2)


#plot(time, beta[1,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[1,]),max(lEstim$beta[1,])))
#lines(lTime, lEstim$beta[1,], col="green", lwd=2)

#plot(time, beta[2,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[2,]),max(lEstim$beta[2,])))
#lines(lTime, lEstim$beta[2,], col="green", lwd=2)
