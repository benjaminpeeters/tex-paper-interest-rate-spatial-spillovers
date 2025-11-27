########################################################################
#	
#	Codes for Paper 1
#	Content: data management (generation of outputs and spatial matrices)
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
#~ rm(list=ls(all.names=TRUE))
#~ gc()

#### PARAMETERS ####

source("testParameters.r")

library(EnvStats)
# for empirical distribution

load(file = "functions.rdata")
load(file = "dataFunctions.rdata")

tName = paste("t", 1:tSize, sep = "")


colSize = rowSize

rowName = paste("rcountry", 1:rowSize, sep = "")
colName = paste("ccountry", 1:colSize, sep = "")

set.seed( as.integer((as.double(Sys.time())*1000+Sys.getpid()) %% 2^31) )

#### MATRICES ####

#W <- array(
#	data = rep(NaN, rowSize*colSize*tSize), 
#	dim = c(rowSize, colSize, tSize), 
#	dimnames = list(rowName, colName, tName))


#for(t in 1:tSize) { 
#	W[,,t] = matrix(runif(rowSize*colSize, min=0, max=10), rowSize, colSize)
## 	W[,,t] = matrix(sqrt(abs(rnorm(rowSize*colSize, mean=0, sd=1))), rowSize, colSize)
## 	W[,,t] = matrix(rpois(rowSize*colSize, lambda=4), rowSize, colSize)

#	diag(W[,,t]) = 0
#}

# # heterogeneity between countries' interconnections
#for( i in 1:rowSize){
#	W[i,,]= W[i,,]*rexp(1, rate=1)
#}


# # Matrice binaire
#if(matrixBinary){
#	for (t in 1:tSize){
#		for( i in 1:rowSize){for( j in 1:rowSize){
#			if(W[i,j,t] < 6){W[i,j,t]=0}
#			else{W[i,j,t]=1}
#		}}
#	}
#}

#for (t in 1:tSize){
#		W[,,t] = normalizationMatrix(kLargestW(W[,,t],knn), type=matrixNorm)
#}

EXP = matrix(rep(rexp(rowSize, rate=1), colSize), rowSize, colSize)

if(matricesDynamics == "dynamics"){
	
	# Common Factor Time-varying Matrices  (Cftvw)
	CftvwMin = 1
	CftvwMax = 5
	intercept = CftvwMin
	slope = (CftvwMax-CftvwMin)/tSize
	t = 1:tSize
	Cftvw = intercept + slope*t
	tCrise = round(2*tSize/3)
	tCrise = tCrise:round(tCrise+tSize/8)
	Cftvw[tCrise] = Cftvw[tCrise] - CftvwMax/5
	Cftvw = predict(loess(Cftvw~t, span = 0.3))
	#plot(Cftvw, type='l')
	
	WTRUE = list(); WOBS = list()
	CftvwEstim = rep(NA, tSize)
	for(i in 1:tSize){
		WTRUE[[i]] = matrix(runif(rowSize*colSize, min=0, max=1), rowSize, colSize, dimnames = list(rowName, colName))
		WTRUE[[i]] = WTRUE[[i]]*EXP*t(EXP)*Cftvw[i]
		
		WOBS[[i]]  = WTRUE[[i]] + matrix(runif(rowSize*colSize, min=0, max=.1), rowSize, colSize)*sum(EXP*t(EXP))/(colSize*colSize)
		
		WTRUE[[i]] = kLargestW(WTRUE[[i]],wTrueKNN)
		WOBS[[i]]  = kLargestW(WOBS[[i]],wObsKNN)
		
		CftvwEstim[i] = max(Mod(eigen(WTRUE[[i]])$values))
		
		WTRUE[[i]] = normalizationMatrix(WTRUE[[i]], type=wTrueMatrixNorm)
		WOBS[[i]]  = normalizationMatrix(WOBS[[i]],  type=wObsMatrixNorm)
		
	}
	
	CftvwEstim = CftvwEstim*mean(Cftvw)/mean(CftvwEstim)
	#plot(CftvwEstim, type='l', lwd=3)
	#lines(Cftvw, col='green')
	wTrue = WTRUE[[1]]
	wObs = WOBS[[1]]
	
	
}else{
	
	wTrue = matrix(runif(rowSize*colSize, min=0, max=1), rowSize, colSize, dimnames = list(rowName, colName))
	wTrue = wTrue*EXP*t(EXP)
	wObs = wTrue + matrix(runif(rowSize*colSize, min=0, max=.1), rowSize, colSize)
	
	wTrue = kLargestW(wTrue,wTrueKNN)
	wObs  = kLargestW(wObs,wObsKNN)
	
	wTrue = normalizationMatrix(wTrue, type=wTrueMatrixNorm)
	wObs  = normalizationMatrix(wObs,  type=wObsMatrixNorm)
	
	
	WTRUE = list(); WOBS = list()
	
	for(i in 1:tSize){
		WTRUE[[i]] = wTrue
		WOBS[[i]]  = wObs
	}
	
	Cftvw = NULL; CftvwEstim = NULL
	
}


#### RESIDUALS ####

noiseSdMax = sqrt(noiseVarMax)
noiseSdMin = sqrt(noiseVarMin)

VART = rep(NA, tSize)

load(file = 'residuals_normalized_for_empirical_distribution.rdata')
# load: empirical_residuals
empirical_residuals = empirical_residuals/sd(empirical_residuals)
# to normalize the variance to 1 (initial variance = 1.7)

noiseGenerator <- function(sd, n){
	
	if(noiseType == "normal"){
		data = rnorm(n=n, mean=0, sd=sd)
	}else if(noiseType == "uniform"){
		# variance = (max - min)^2/12
		# bc min = -max (mean=0) ==> var = (2max)^2/12 = max^2/3
		# max = sqrt(3*var) = sqrt(3)*sd
		max = sqrt(3)*sd
		data = runif(n=n, min = -max, max = max)
	}else if(noiseType == "student"){
		# variance = df/(df-2) (if df > 2)
		# here, df = 3 => var = 3/(3-2) = 3
		df = 3
		vartheo = df/(df-2)
		multiplier = sd/sqrt( vartheo )
		data = rt(n=n, df=df)*multiplier
	}else if(noiseType == "empiricalDistribution"){
		
		data = remp(n,obs=empirical_residuals)
		data = data*sd
	}
	return(data)
}


if(noiseSdShape == "constant"){
	e <- matrix(
#	data = rnorm(n=rowSize*tSize, mean=0, sd=(noiseSdMax+noiseSdMin)/2), 
	data = noiseGenerator(n=rowSize*tSize, sd=(noiseSdMax+noiseSdMin)/2), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))
}else if(noiseSdShape=="step"){
#~ 	for(t in 1:tSize){
#~ 		if(t < (tSize/2)){ RHOT[t] = minRho}
#~ 		else{ RHOT[t] = maxRho}
#~ 	}
}else if(noiseSdShape=="slope-increasing"){
	e <- matrix(
	data = rep(NA, n=rowSize*tSize), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
	dimnames = list(rowName, tName))
	
	a = noiseVarMin
	b = (noiseVarMax-noiseVarMin)/tSize
	
	for(t in 1:tSize){
#		e[,t] = rnorm(n=rowSize, mean=0, sd=sqrt(a + b*t)) 
		e[,t] = noiseGenerator(n=rowSize, sd=sqrt(a + b*t)) 
	}

}else if(noiseSdShape=="slope-decreasing"){
	e <- matrix(
	data = rep(NA, n=rowSize*tSize), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))
    
    a = noiseVarMax
	b = (noiseVarMin-noiseVarMax)/tSize
    
	for(t in 1:tSize){
		VART[t] = a + b*t
#		e[,t] = rnorm(n=rowSize, mean=0, sd=sqrt(a + b*t)) 
		e[,t] = noiseGenerator(n=rowSize, sd=sqrt(a + b*t)) 
	}

}else if(noiseSdShape=="sinus"){
	e <- matrix(
	data = rep(NA, n=rowSize*tSize), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))
    
	for(t in 1:tSize){
		VART[t] = (noiseVarMax - noiseVarMin)*(sin(t/30)+1)/2 + noiseVarMin
#		e[,t] = rnorm(n=rowSize, mean=0, sd=sqrt(a + b*t)) 
		e[,t] = noiseGenerator(n=rowSize, sd=sqrt(VART[t])) 
	}
	
}else if(noiseSdShape=="sinus-slope"){
	e <- matrix(
	data = rep(NA, n=rowSize*tSize), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))
    b = (noiseVarMax-noiseVarMin)/tSize
    
	for(t in 1:tSize){
		VART[t] = b*t + (noiseVarMax - noiseVarMin)*(sin(t/(9*pi) - pi/2)+1)/4 + noiseVarMin
	}
	VART = VART - min(VART)
	VART = VART*(noiseVarMax-noiseVarMin)/max(VART) + noiseVarMin
	for(t in 1:tSize){
#		e[,t] = rnorm(n=rowSize, mean=0, sd=sqrt(a + b*t)) 
		e[,t] = noiseGenerator(n=rowSize, sd=sqrt(VART[t])) 
	}
}else if(noiseSdShape=="ramp"){
	
#~ 	for(t in 1:tSize){
	
#~ 		if(t < 200){ RHOT[t] = 0.005*t}
#~ 		else if(t<400){ RHOT[t] = 0.005*(t-200)}
#~ 		else{ RHOT[t] = 0.005*(t-400)}
#~ 	}

}

graphNoise=FALSE

if(graphNoise){
	time = 1:tSize
	me = rep(NA, tSize)
	for(t in 1:tSize){ me[t] = var(e[,t])}
	est = lm(me~time)
	plot(time, me)
	lines(time, est$coefficients[1] + time*est$coefficients[2], col="red")
}

#### SPATIAL PARAMETER ####

# generation of the time-varying spatial parameter RHO
RHOT = rep(NA, tSize)

if(rhoShape == "constant"){
	RHOT = rep(0.4, tSize)
}else if(rhoShape=="step"){

	for(t in 1:tSize){
		if(t < (tSize/2)){ RHOT[t] = rhoMin}
		else{ RHOT[t] = rhoMax}
	}

}else if(rhoShape=="slope-increasing"){
	intercept = rhoMin
	slope = (rhoMax-rhoMin)/tSize
	t = 1:tSize
	RHOT = intercept + slope*t

}else if(rhoShape=="ramp"){
	
	corrector = 0
	for(t in 1:tSize){
		TT = round(tSize)/ 4
		
		slope = (rhoMax-rhoMin)/TT
		intercept = rhoMin
		
		RHOT[t] = intercept + slope*t - corrector
		
		if(RHOT[t]>rhoMax){corrector = corrector + (RHOT[t]-rhoMin) }
		
#		if(t < TT ){ RHOT[t] = intercept + slope*t }
#		else if(t < (2*TT) ){ RHOT[t] = intercept + slope*t - (rhoMax-rhoMin) }
#		else{ RHOT[t] = intercept + slope*t - 2*(rhoMax-rhoMin)}
	}

}else if(rhoShape=="sin"){
	
#	for(t in 1:tSize){
		RHOT = (rhoMax-rhoMin)*((sin(seq( -pi/2, 5*pi/2, length.out=tSize )) +1)/2) + rhoMin
#	}

}

#### DETERMINANTS ####

# empty...

#### TREND PARAMETER ####

# generation of the time-varying spatial parameter RHO
trend = rep(NA, tSize)

if(trendShape == "constant"){
	trend = rep(((trendMax+trendMin)/2), tSize)
}else if(trendShape=="step"){

	for(t in 1:tSize){
		if(t < (tSize/2)){ trend[t] = trendMin}
		else{ trend[t] = trendMax}
	}

}else if(trendShape=="slope-increasing"){
	a = trendMin
	b = (trendMax-trendMin)/tSize
	t = 1:tSize
	trend = a + b*t

}else if(trendShape=="ramp"){
	
	for(t in 1:tSize){
	
		if(t < 200){ trend[t] = 0.005*t}
		else if(t<400){ trend[t] = 0.005*(t-200)}
		else{ trend[t] = 0.005*(t-400)}
	}

}

TREND = t(matrix(rep(trend, rowSize), tSize))

#### REGRESSORS ####

beta = matrix(rep(NA, 2*tSize), nrow=2)

if(beta1Shape == "constant"){
	beta[1,] = rep(((beta1Max+beta1Min)/2), tSize)
}else if(beta1Shape=="step"){
	for(t in 1:tSize){
		if(t < (tSize/3)){ beta[1,t] = beta1Min}
		else{ beta[1,t] = beta1Max}
	}
}else if(beta1Shape=="slope-increasing"){
	a = beta1Min
	b = (beta1Max-beta1Min)/tSize
	t = 1:tSize
	beta[1,] = a + b*t
}else if(beta1Shape=="two-directions-down"){
	for(t in 1:tSize){
		a = beta1Max 
		b = (beta1Min-beta1Max)/(tSize/3)
		c = beta1Min
		d = (beta1Max-beta1Min)/(2*tSize/3)
		if(t < (tSize/3)){ beta[1,t] = a+b*t}
		else{ beta[1,t] = c+d*(t-(tSize/3))}
	}
}

if(beta2Shape == "constant"){
	beta[2,] = rep(((beta2Max+beta2Min)/2), tSize)
}else if(beta2Shape=="step"){
	for(t in 1:tSize){
		if(t < (2*tSize/3)){ beta[2,t] = beta2Max}
		else{ beta[2,t] = beta2Min}
	}
}else if(beta2Shape=="slope-decreasing"){
	a = beta2Max
	b = (beta2Min-beta2Max)/tSize
	t = 1:tSize
	beta[2,] = a + b*t
}else if(beta2Shape=="two-directions-up"){
	for(t in 1:tSize){
		a = beta2Min 
		b = (beta2Max-beta2Min)/(tSize/2)
		c = beta2Max
		d = (beta2Min-beta2Max)/(tSize/2)
		if(t < (tSize/2)){ beta[2,t] = a+b*t}
		else{ beta[2,t] = c+d*(t-(tSize/2))}
	}
}


X = list()
for(i in 1:tSize){
	X[[i]] = cbind(rnorm(rowSize), rnorm(rowSize))
}

#### OUTPUTS ####

Y <- matrix(
	data = rep(NA, rowSize*tSize),
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))

# generation of the output Y, based on W, RHO and e

betaX_e = NA*e
if(regBool){
	for(t in 1:tSize){
		betaX_e[,t] = X[[t]]%*%beta[,t] + e[,t] 
	}
}else{
	betaX_e = e
}

if(trendStructure == 'commonFactor'){
#	commonFactor := y*_t = y_t - cf_t & y*_t = rho_t w y*_t + eps_t
	if(matricesDynamics == "fixed"){
		for(t in 1:tSize){
			Zz = solve(diag(rowSize) - RHOT[t]*wTrue)
			Y[,t] = Zz%*%betaX_e[,t]
	    }
	}else if (matricesDynamics == "dynamics"){
		for(t in 1:tSize){
			Zz = solve(diag(rowSize) - RHOT[t]*WTRUE[[t]])
			Y[,t] = Zz%*%betaX_e[,t]
		}
	}
	Y = Y+TREND
	
}else if(trendStructure =='spatialCommon'){
#	spatialCommon := y_t = cf_t + rho_t w y_t + eps_t
	if(matricesDynamics == "fixed"){
		for(t in 1:tSize){
			Zz = solve(diag(rowSize) - RHOT[t]*wTrue)
			Y[,t] = Zz%*%(trend[t] + betaX_e[,t])
	    }
	}else if (matricesDynamics == "dynamics"){
		for(t in 1:tSize){
			Zz = solve(diag(rowSize) - RHOT[t]*WTRUE[[t]])
			Y[,t] = Zz%*%(trend[t] + betaX_e[,t])
		}
	}
}






# Check

R <- t(matrix(rep(RHOT, rowSize), tSize))


if(trendStructure == 'commonFactor'){
#	commonFactor := y*_t = y_t - cf_t & y*_t = rho_t w y*_t + eps_t
	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y-TREND) - R*wTrue%*%(Y-TREND) - betaX_e)), "\n"))
	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y-TREND) - t(RHOT*t(wTrue%*% (Y-TREND) )) - betaX_e)), "\n"))
	
}else if(trendStructure =='spatialCommon'){
#	spatialCommon := y_t = cf_t + rho_t w y_t + eps_t
	cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y) - R*wTrue%*%(Y) - TREND-betaX_e)), "\n"))
cat(paste("Sum | Y - rho*w%*%Y - e | = ", sum(abs( (Y) - t(RHOT*t(wTrue%*% (Y) ))- TREND - betaX_e)), "\n"))
}





#### SAVE ####

save(WTRUE, WOBS, wTrue, wObs, Y, RHOT, beta, e, CftvwEstim, Cftvw, file = "testData.rdata")





