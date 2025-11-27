########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
#source("functions.r")

rm(list=ls(all.names=TRUE))
gc()
library(parallel)
library(BePe)
source("testParameters.r")

########################################################################
# SPECIFIC PARAMETERS

graphMC = TRUE
pdf = TRUE
N = 500

########################################################################
# LOOP

L = tSize - nOpt + 1

loadTest = 'First'
RHO = matrix(rep(NA,N*L), ncol = L, nrow = N)
VAR = matrix(rep(NA,N*L), ncol = L, nrow = N)
TRD = matrix(rep(NA,N*L), ncol = L, nrow = N)
for(iter in 1:N){
	
	cat(' ====================== ITERATION = ', iter, ' ====================== \n')
	source("test.r")
	RHO[iter,]  = lRho
	VAR[iter,]  = lVar 
	TRD[iter,]  = lTrd 
#	BETA[iter,]  = lEstim$beta[1,] 
	load = FALSE
}

meanRho = apply(RHO,2,mean)
meanTrd = apply(TRD,2,mean)
meanVar = apply(VAR,2,mean)
#meanBeta = apply(BETA,2,mean)

q3Rho = apply(RHO,2,Q75)
q3Trd = apply(TRD,2,Q75)
q3Var = apply(VAR,2,Q75)
#q3Beta = apply(BETA,2,Q3)

q1Rho = apply(RHO,2,Q25)
q1Trd = apply(TRD,2,Q25)
q1Var = apply(VAR,2,Q25)
#q1Beta = apply(BETA,2,Q1)

########################################################################
# GRAPH

MSE = rep(NA,3)
names(MSE) = c('BIAS','MSE', "Interquartile")

MSE[1] = mean((RHOT[lTime] - meanRho)^2)
cat(' => MSE = ', MSE[1] ,' \n \n ' )

MSE[2] = mean((RHO - RHOT[lTime])^2)
cat(' => MSE2 = ', MSE[2] ,' \n \n ' )

MSE[3] = mean(q3Rho - q1Rho)

if(graphMC){
	if(pdf){pdf(file=paste0('MCestimates-',noiseType,'Noise-N',N,'-MSE',MSE,'.pdf'), height=10.5, width=17)
	}else{x11(height=10.5, width=17)}
	
	#layout(matrix( c(1,1,1,2,3,4), ncol=2))
#	layout(matrix( c(1,1,2,3,4,5), ncol=2))
	layout(matrix( c(1,1,2,3), ncol=2))
	
	plot(time, RHOT, ylim=c(-0.1,1), type="l", lwd=4, col='black', cex.main=2.2, cex.axis=2,
	     main=paste0("Spatial correlation estimates - with ",noiseType," distribution"), ylab="", xlab="")
	
	lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.75,0.75), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.75,-0.75), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.5,0.5), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.5,-0.5), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(0.25,0.25), col='gray', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-0.25,-0.25), col='gray', lty=3)

	lines(lTime, meanRho, col="green", lwd=2)
	lines(lTime, q3Rho, col="red", lwd=2)
	lines(lTime, q1Rho, col="red", lwd=2)
	
	plot(time, trend, col="black", lwd=4, type='l', ylim=c(min(lTrd),max(lTrd)), cex.main=2.5, cex.axis=2,
		main="Common trend", ylab="", xlab="")
	lines(lTime, meanTrd, col="green", lwd=2)
	lines(lTime, q3Trd, col="red", lwd=2)
	lines(lTime, q1Trd, col="red", lwd=2)
	
	plot(time, (VART), col="black", lwd=4, type='l', ylim=c(min((lVar)),max((lVar))), cex.main=2.5, cex.axis=2,
		main="Variance", ylab="", xlab="")
	lines(lTime, (meanVar), col="green", lwd=2)
	lines(lTime, (q3Var), col="red", lwd=2)
	lines(lTime, (q1Var), col="red", lwd=2)
	
#	plot(time, beta, col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[1,]),max(lEstim$beta[1,])))
#	lines(lTime, meanBeta, col="green", lwd=2)
	
#	plot(time, beta[2,], col="purple", lwd=2, type='l', ylim=c(min(lEstim$beta[2,]),max(lEstim$beta[2,])))
#	lines(lTime, lEstim$beta[2,], col="green", lwd=2)
	
	if(pdf){dev.off()}
}

# save
save(file = paste0('MCestimates-',noiseType,'Noise-N',N,'.rdata'), RHO, VAR, TRD, MSE,
	RHOT, trend, VART, time, lTime)



#==========================================================================================


# because error on Normal distribution
#RHO180 = RHO; VAR180 = VAR; TRD180 = TRD; MSE180=MSE
#save(file = paste0('results/MCestimates-',noiseType,'Noise-N',N,'-180error.rdata'),
#		RHO180, VAR180, TRD180, MSE180)

# because error on Normal distribution
#RHO320 = RHO; VAR320 = VAR; TRD320 = TRD; MSE320=MSE
#save(file = paste0('MCestimates-',noiseType,'Noise-N',N,'-320error.rdata'),
#		RHO320, VAR320, TRD320, MSE320)

#RHO = RHO320; RHO[321:500,] = RHO180
#VAR = VAR320; VAR[321:500,] = VAR180
#TRD = TRD320; TRD[321:500,] = TRD180


# RESULTS MSE
##############################################
# NORMAL
# 
#         BIAS           MSE Interquartile 
#  0.007673082   0.134153900   0.165021580 
# 
# 
# STUDENT 
#         BIAS           MSE Interquartile 
#   0.01081761    0.15658445    0.20528691 
#
# Uniform
#         BIAS           MSE Interquartile 
#  0.007279644   0.130178287   0.155603862 

