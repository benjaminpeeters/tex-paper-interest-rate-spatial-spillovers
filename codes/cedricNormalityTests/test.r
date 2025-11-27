########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
#source("functions.r")
#library(spdep)
#library(lattice)
library(parallel)
#library(plm)
#library(splm)
#library(latex2exp)
#library(segmented)


if(!exists("loadTest")){loadTest = TRUE}


if(loadTest==T){
	rm(list=ls(all.names=TRUE))
	gc()
	load(file = "functions.rdata")
	source("testParameters.r")
}else if(loadTest=='First'){
	load(file = "functions.rdata")
	source("testParameters.r")
}

source("testData.r")

time = seq(1, tSize, by=1) 

graph = c(TRUE, FALSE)[2]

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

if(graph){
	x11(height=10.5, width=17)
	#layout(matrix( c(1,1,1,2,3,4), ncol=2))
#	
	if(regBool){layout(matrix( c(1,1,2,3,4,5), ncol=2))
	}else{layout(matrix( c(1,1,2,3), ncol=2))}
	
	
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
}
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


kernel = c('uniform', 'epanechnikov')[1]

if(regBool){
	lEstim = SRlocal(Y=Y, W=W, X=X, nstep=nOpt, option="estimation", kernel=kernel)
}else{
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
}
	
lRho = lEstim$rho
lTime = lEstim$time
lVar = lEstim$var
lTrd = lEstim$trd


if(graph){
	lines(lTime, lRho, col="green", lwd=2)
	
	plot(time, trend, col="purple", lwd=2, type='l', ylim=c(min(lTrd),max(lTrd)))
	lines(lTime, lTrd, col="green", lwd=2)
	
	plot(time, sqrt(VART), col="purple", lwd=2, type='l', ylim=c(min(sqrt(lVar)),max(sqrt(lVar))))
	lines(lTime, sqrt(lVar), col="green", lwd=2)
	
	if(regBool){
		plot(time, beta[1,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[1,]),max(lEstim$beta[1,])))
		lines(lTime, lEstim$beta[1,], col="green", lwd=2)
		
		plot(time, beta[2,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[2,]),max(lEstim$beta[2,])))
		lines(lTime, lEstim$beta[2,], col="green", lwd=2)
	}
}


