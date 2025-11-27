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

load(file = "functions.rdata")
load(file = "dataFunctions.rdata")

tSize 	= 400 # number of temporal periods
rowSize = 20
N		= rowSize # number of countries
time = seq(1, tSize, by=1)
knn = 10
rateInit = 1
rateIncrement = 1000
matrixNorm = c('row','eigenvalues')[2]

# noise
noiseSdShape = c("slope-decreasing", "slope", "ramp", "step", "constant")[5]
noiseVarMax = 2
noiseVarMin = 1

rhoShape = c("sin", 'slope', "ramp", "step", "constant")[1]
rhoMax = 0.8
rhoMin = 0.2

### INTERCEPT

alphaInit = 12
alphaEnd = 1
alpha0 = alphaInit
alpha1 = (alphaEnd - alphaInit)/tSize
alpha = alpha0 + alpha1*time
ALPHA = t(matrix(rep(alpha, N), tSize))


sInit = 1
sEnd = 20
s0 = sInit
s1 = (sEnd - sInit)/tSize
s2 = -0.0000001
s = s0 + s1*time + s2*time^3
s = 1 + 0.3*log(time)

s = s0 + s1*time 

### MATRICES

W1shape =  matrix(rexp(N*N, rate=rateInit), nrow=N, ncol=N, dimnames = list(1:N, 1:N))
diag(W1shape) = 0

W1shape = kLargestW(W1shape,knn)

Wshape = list()
Wshape[[1]] = W1shape
for(t in 2:tSize){
	Wshape[[t]] = Wshape[[t-1]] + matrix(rexp(N*N, rate=rateIncrement), nrow=N, ncol=N, dimnames = list(1:N, 1:N))
	diag(Wshape[[t]]) = 0
	Wshape[[t]] = kLargestW(Wshape[[t]],knn)
}

W = list(); Wstar = list(); Wtilde = list()
dN = rep(NA, tSize);
for(t in 1:tSize){
	W[[t]] =  normalizationMatrix(W=Wshape[[t]], type=matrixNorm)
	Wstar[[t]] = W[[t]]*s[[t]]
	dN[t] = sum(W[[t]])/N
	Wtilde[[t]] = W[[t]]/dN[t]
}


### RHO

rho = rep(NA, tSize)

if(rhoShape == "constant"){
	rho = rep(0.4, tSize)
}else if(rhoShape=="step"){

	for(t in 1:tSize){
		if(t < (tSize/2)){ rho[t] = rhoMin}
		else{ rho[t] = rhoMax}
	}

}else if(rhoShape=="slope-increasing"){
	intercept = rhoMin
	slope = (rhoMax-rhoMin)/tSize
	t = 1:tSize
	rho = intercept + slope*t

}else if(rhoShape=="ramp"){
	
	for(t in 1:tSize){
		TT = round(tSize)/ 3
		
		slope = (rhoMax-rhoMin)/TT
		intercept = rhoMin
		
		if(t < TT ){ rho[t] = intercept + slope*t }
		else if(t < (2*TT) ){ rho[t] = intercept + slope*t - (rhoMax-rhoMin) }
		else{ rho[t] = intercept + slope*t - 2*(rhoMax-rhoMin)}
	}

}else if(rhoShape=="sin"){
	
#	for(t in 1:tSize){
		rho = (rhoMax-rhoMin)*((sin(seq( -pi/2, 19*pi/2, length.out=tSize )) +1)/2) + rhoMin
#	}

}

### RESIDUALS

noiseSdMax = sqrt(noiseVarMax)
noiseSdMin = sqrt(noiseVarMin)

e <- matrix(
	data = rnorm(n=rowSize*tSize, mean=0, sd=(noiseSdMax+noiseSdMin)/2), 
	nrow = rowSize, ncol = tSize, byrow = TRUE)

### OUTPUTS

Y <- matrix(
	data = rep(NA, rowSize*tSize),
	nrow = rowSize, ncol = tSize, byrow = TRUE)



for(t in 1:tSize){
	Zz = solve(diag(rowSize) - rho[t]*W[[t]])
	Y[,t] = Zz%*%e[,t]
}


Y = Y+ALPHA


# Check

#R <- t(matrix(rep(rho, rowSize), tSize))
#TREND = ALPHA


#if(trendStructure == 'commonFactor'){
#	commonFactor := y*_t = y_t - cf_t & y*_t = rho_t w y*_t + eps_t
#	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y-TREND) - R*wTrue%*%(Y-TREND) - e)), "\n"))
#	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y-TREND) - t(RHOT*t(wTrue%*% (Y-TREND) )) - betaX_e)), "\n"))
	
#}else if(trendStructure =='spatialCommon'){
#	spatialCommon := y_t = cf_t + rho_t w y_t + eps_t
#	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y) - R*wTrue%*%(Y) - TREND-betaX_e)), "\n"))
#cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y) - t(RHOT*t(wTrue%*% (Y) ))- TREND - betaX_e)), "\n"))
#}



# ====================================================================================
# ====================================================================================
# ====================================================================================
# ====================================================================================
# RECONSTRUCTION
# - data available: Wstar, Y
# - estimates: rho, W, Wtilde
# ====================================================================================
# ====================================================================================
# ====================================================================================
# ====================================================================================



W_est = list(); Wtilde_est = list(); 
dN_est = rep(NA, tSize); s_est =  rep(NA, tSize);

for(t in 1:tSize){
	
	W_est[[t]] = normalizationMatrix(W=Wstar[[t]], type=matrixNorm)
	s_est[[t]] = max(Mod(eigen(Wstar[[t]])$values))
	dN_est[t] = sum(W_est[[t]])/N
}


# Rho estimation



kernel = c('uniform', 'epanechnikov')[2]
nOpt =  15
lEstim = SRlocal(Y=Y, W=W_est, nstep=nOpt, option="estimation", kernel=kernel)
lRho = lEstim$rho
lVar = lEstim$var
lTrd = lEstim$trd
lTime = lEstim$time
rho_est = lRho


# ====================================================================================
# graphs
# ====================================================================================

layout(matrix( c(1, 1, 2,  3, 3, 4), ncol=2))

plot(time, rho, col='green', type='p', ylim=c(0,1))
lines(time, rho*dN, col='black')
grid()
lines(lTime, rho_est, col='red')

plot(time, dN, col='green', type='p')
lines(time, dN_est, col='red', lwd=3)
grid()

plot( time, s, ylim=c(0, 21)  , col='green')
lines(time, s_est, col='red', lwd=3)
grid()

mm = min(rho/s, rho_est/s_est[lTime]);
MM = max(rho/s, rho_est/s_est[lTime]);
plot(time, rho/s, col='green', type='p', ylim=c(mm,MM))
lines(lTime, rho_est/s_est[lTime], col='red', type='l')
grid()




