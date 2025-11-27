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


#N = dim(Y)[1]
#M = rep(NA, dim(Y)[2])
#Sd = rep(NA, dim(Y)[2])
#for(t in 1:(dim(Y)[2])){
#	M[t] = mean(as.numeric(Y[,t])) 
#	Sd[t] = sd(as.numeric(Y[,t])) 
# 	Y[,t] = (Y[,t] - M[t]) /Sd[t]
	
#}



#Yss = Y
#for(i in 1:dim(Y)[1]){
#	Yss[i,] = smooth(Y[i,])
#}


#graphSpatialCorr(Y,wObs,timeTest, RHOT=RHOT)

x11(height=10.5, width=17)
#layout(matrix( c(1,1,1,2,3,4), ncol=2))
layout(matrix( c(1,1,2,3,4,5), ncol=2))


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

#legend(time[length(time)-80], -.3, lty=1,
#	c("I's Moran", "C's Geary", "Getis-Ord", "APLE", "Blasquez", "Real Value"), 
#	col=c("black", "red", "orange", "blue", "green", "purple"))


#moran = spatialMeasure(Y,w, type="moran")
#lines(time, smooth(moran), col="black", lwd=2)
#geary = spatialMeasure(Y,w, type="geary")
#lines(time, smooth(geary), col="red", lwd=2)
#getis = spatialMeasure(Y,w, type="getis")
#lines(time, getis, col="orange", lwd=2)
#aple = spatialMeasure(Y,w, type="aple")
#lines(time, aple, col="blue", lwd=2)
# lines(time, spatialMeasure(Y,w, type="lagsarlm"), col="purple", lwd=2)

#segments = 80
#nstep = length(time)/segments
#static = list()
#best = list(); 
#RHOsteps = NULL; VARsteps = NULL; TRDsteps = NULL
#ALPHAsteps = NULL
#verbose = FALSE

#I = 1:segments
#sigma = 0

#for(i in I){
#	best$lik = -100000
	
#	if(i!=segments){sY = floor((i-1)*nstep+1):floor(i*nstep)}
#	else{sY = floor((i-1)*nstep+1):length(time)}
#	best = SRllstatic(Y[,sY],w, verbose=verbose)
	
#	cat(" - progress :", round(i/segments, digits=2),"  \n",sep="\t")
#	static[[i]] = best
#	RHOsteps = c(RHOsteps, static[[i]]$RHO)
#	VARsteps = c(VARsteps, static[[i]]$VAR)
#	TRDsteps = c(TRDsteps, static[[i]]$TRD)
	
#	sigma = sigma + sum( (static[[i]]$RES)^2 )/nstep
#}

# ==============================================


#segments = 70
#nstep = length(time)/segments
#static = list()
#best = list(); 
#RHOsteps = NULL; VARsteps = NULL; TRDsteps = NULL
#ALPHAsteps = NULL
#verbose = FALSE

#I = 1:segments
#sigma = 0

#for(i in I){
#	best$lik = -100000
	
#	if(i!=segments){sY = floor((i-1)*nstep+1):floor(i*nstep)}
#	else{sY = floor((i-1)*nstep+1):length(time)}
#	best = SRllstatic(Y[,sY],w, verbose=verbose)
	
#	cat(" - progress :", round(i/segments, digits=2),"  \n",sep="\t")
#	static[[i]] = best
#	RHOsteps = c(RHOsteps, static[[i]]$RHO)
#	VARsteps = c(VARsteps, static[[i]]$VAR)
#	TRDsteps = c(TRDsteps, static[[i]]$TRD)
	
#	sigma = sigma + sum( (static[[i]]$RES)^2 )/nstep
#}




#=================================================

nOpt = 9
kernel = c('uniform', 'epanechnikov')[1]

lEstim = SRlocal(Y=Y, W=W, X=X, nstep=nOpt, option="estimation", kernel=kernel)
lRho = lEstim$rho
lTime = lEstim$time
lVar = lEstim$var
lTrd = lEstim$trd

lines(lTime, lRho, col="green", lwd=2)

plot(time, trend, col="purple", lwd=2, type='l', ylim=c(min(lTrd),max(lTrd)))
lines(lTime, lTrd, col="green", lwd=2)

plot(time, sqrt(VART), col="purple", lwd=2, type='l', ylim=c(min(sqrt(lVar)),max(sqrt(lVar))))
lines(lTime, sqrt(lVar), col="green", lwd=2)


plot(time, beta[1,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[1,]),max(lEstim$beta[1,])))
lines(lTime, lEstim$beta[1,], col="green", lwd=2)

plot(time, beta[2,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[2,]),max(lEstim$beta[2,])))
lines(lTime, lEstim$beta[2,], col="green", lwd=2)

stop()


# -------- Time-varying Estimation ---------



sample = list(omegaRho = seq(.0,.0, by=.0), 
		aRho = seq(0.01,0.05, by=0.02), 
		bRho = seq(0.75,.95, by=0.1), 
		f1Rho = atanh(rhoMin),
#		omegaVar = log(1), aVar = 0, bVar=0, f1Var = log(1),
 		omegaVar = log(noiseVarMin), 
 		aVar = seq(0.01,0.05, by=0.02), 
 		bVar = seq(0.75,.95, by=0.1), # /!\ bVar < 1 
 		f1Var = log(noiseVarMax),
		omegaTrd = c(0), 
		aTrd = seq(0.04,0.1, by=0.02), 
		bTrd = seq(.75,0.95, by=0.1), 
		f1Trd = trendMin)

estim =  SRllTV(Y, w) # timeVaryingSR(Y, w, sample)


lines(time, estim$RHO, col="red", lwd=3)

# sd graph
MM = max(sqrt(estim$VAR),sqrt(estim$mResSq))
mm = min(sqrt(estim$VAR),sqrt(estim$mResSq))
plot(time, sqrt(estim$VAR), col="red", type="l", ylim=c(mm,MM), main="Standard Deviations", xlab="", ylab="")
lines(time, sqrt(estim$mResSq), col="black")
lines(lTime, sqrt(lVar), col="green")
lines(time, sqrt(VART), col="purple", lwd=2)
lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(mm,MM), col="gray")
lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(mm,MM), col="gray")
lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(mm,MM), col="gray")

# Common factor graph
end = length(time)
me = rep(NA, end)
for(t in 1:end){ me[t] = mean(Y[,t]); }

MM = max(estim$TRD,me)
mm = min(estim$TRD,me)
plot(time, estim$TRD, type="l", col="red", ylim=c(mm,MM), main="Common factor", xlab="", ylab="")
lines(time, me, col="black")
lines(lTime, lTrd, col="green")
lines(time, trend, col="purple", lwd=2)

lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(mm,MM), col="gray")
lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(mm,MM), col="gray")
lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(mm,MM), col="gray")


# basic graph

stop()

gTVSR(estim, timeTest, RHOT=RHOT)


checkGraph <- function(estim=estim, what="TRD"){
	end = length(timeTest)
	if(what=="VAR"){
		plot(timeTest, estim$mResSq, col="red", type="l", ylim=c(0,10))
		lines(timeTest, VART, col="green", lwd=2)
		lines(timeTest, estim$VAR, lwd=3)
	}else if(what == "TRD"){
		me = rep(NA, end)
		for(t in 1:end){ me[t] = mean(Y[,t]); }
		ylim=c(min(trend-1), max(trend+1))
		plot(timeTest, me, col="red", type="l", ylim=ylim)
		lines(timeTest, trend, col="green", lwd=2)
		lines(timeTest, estim$TRD, lwd=3)
	}
}

#____________________________________
#____________________________________
#____________________________________

#~ load(file = "functions.rdata")
#~ plot(h(fgeneration(Y,w,omega=0, A=0.1, B=0.9, f1=minRho)), ylim=c(0,1), type="l"); lines(RHOT, col="green")

