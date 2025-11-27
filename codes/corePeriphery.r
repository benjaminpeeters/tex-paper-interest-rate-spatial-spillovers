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

CHN = TRUE

setCountries = c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")[3]

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}
pathCHN = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-wCHN.rdata", sep=''));}

load(file = path('setI'))
nBase = length(RECORD[[8]])
lTimeBase = RECORD[[5]]
nltBase = length(lTimeBase)
timeBase = RECORD[[16]]
ntBase = length(timeBase)

if(!CHN){
	load(file = path(setCountries))
}else if(CHN){
	load(file = pathCHN(setCountries))
}
#load(file = "record-SET1.rdata")

#RECORD = list(lEstim, lRho, lVar, lTrd, lTime, no2, nOpt, set, scaleFactor, sensitiveness, knn, shadowRateBool, Y, W, kernel, time)

rho = RECORD[[2]]
lTime = RECORD[[5]]
scale = RECORD[[9]]
sensi = RECORD[[10]]
n = length(RECORD[[8]])
set = RECORD[[8]]

Y = RECORD[[13]]
W = RECORD[[14]]
kernel = RECORD[[15]]
time = RECORD[[16]]



nn = rownames(Y)
nnDouble = nn
for(i in 1:(dim(Y)[1]-1)){for(j in (i+1):dim(Y)[1]){
		if(nn[i] == nn[j]){nnDouble[j] = 1}
}}
Y = Y[nn[nnDouble!=1],]
set = rownames(Y)
for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
}

cat(paste('N countries: ', dim(Y)[1], ' // starting point: ', colnames(Y)[1], ' \n\n '))

###################################
#setType=19



#time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
#stringTime = format(time, "%Y-%m-%d")
#if(setType == 19){
#	set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD')
#	base = data.frame(
#		name = set, 
#		base = c("USA", "USA", "EUR", "EUR", "NO", "NO", "AUS", "EUR", "EUR", "EUR", "USA", "USA", "USA", "EUR", 'USA', "USA", "USA", "USA", 'USA'))
#}else if(setType==33){
#	set = c("AUS", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', "CAN",'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE')
#	base = data.frame(
#		name = set, 
#		base = c("USA", "EUR",  "NO",  "AUS", "EUR", "EUR", "EUR", "USA", "USA", "USA", "EUR", 'USA', "USA", "USA", 'USA', "USA",'USA', 'USA', 'USA', "EUR", 'EUR', 'USA', 'MYS', 'USA', 'USA', "NO", 'USA', "USA", 'EUR', 'USA', 'USA', 'USA', 'USA'))
#} 
#HKGmergeCHN = FALSE
#knn = length(set)
#source("dataAdjustment.r")

####################################
###### OPTIONS #####################
####################################


matrixBase = c('', '-01spatialMatrix')[1]

ext = TRUE


coreMatrix = c("USA", "4bigWithoutMutualInfluence", 'corePeri', "baseStatic")[1]

kernel = c('uniform', 'epanechnikov')[2]


SUBPERIOD = c('', 'subp1', 'subp2', 'subp3', 'subp4')[1]


gammaTimeVarying = c(FALSE, TRUE)[1] 


if(gammaTimeVarying == FALSE){
	nOpt =  5
}else if(gammaTimeVarying == TRUE){
	nOpt =  25
}


if(ext){
	extName = "-fullData"
	extName = paste("-fullExtended-nOpt",nOpt)
}else{
	extName = '-2'
}

####################################

quarter = round(ntBase/4)
delta = (nOpt-1)/2

if(SUBPERIOD==''){
	subperiod = 1:length(time)
}else if(SUBPERIOD=='subp1'){
	subperiod = 1:(quarter+delta)
}else if(SUBPERIOD=='subp2'){
	subperiod = (quarter-delta):(2*quarter+delta)
}else if(SUBPERIOD=='subp3'){
	subperiod = (2*quarter-delta):(3*quarter+delta)
}else if(SUBPERIOD=='subp4'){
	subperiod = (3*quarter-delta):ntBase
}

timeSub = time[subperiod]

time = time[subperiod]
Y = Y[,subperiod]
W = W[subperiod]

####################################
###### CORE MATRICES ###############
####################################

if(matrixBase == '-01spatialMatrix' ){
	W[[1]] = W[[1]]*0 +1
	diag(W[[1]]) = 0
	W[[1]] = normalizationMatrix(W=W[[1]], type='eigenvalues')
	for(i in 2:length(W)){
		W[[i]] = W[[1]]
	}
}


Wall = W
Wcore = subMatrix(W, coreMatrix)

# -------------

if(gammaTimeVarying == FALSE)
{
	
	iter=0
	gammaGrid =  seq(.0,1, by=.2)
	lLL1  = rep(NA, length(gammaGrid))
	lLL2 = rep(NA, length(gammaGrid))
	lLL3 = rep(NA, length(gammaGrid))
	for(gamma in gammaGrid){
		
		Wgamma = W
		for(i in 1:length(W)){
			Wgamma[[i]] = gamma*Wcore[[i]] + (1-gamma)*Wall[[i]]
		}
		
		lEstim = SRlocal(Y=Y, W=Wgamma, nstep=nOpt, option="estimation", kernel=kernel)
		
		lRho = lEstim$rho
		lTime = time[lEstim$time]
		plot(lTime, lRho, type='l')
		
		Nt = ncol(Y); Nc = nrow(Y)
		In = diag(Nc); Vecn = rep(1,Nc)
		lTrd = lEstim$trd
		lVar = lEstim$var
		loglik =0
		RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
		for(t in lEstim$time){ 
			i = t - t[1] + 1
			RES[,t] = Y[,t] - t(lRho[i]*t(Wgamma[[t]]%*%Y[,t])) - (In - lRho[i]*Wgamma[[t]])%*%(lTrd[i]*Vecn) 
			loglik = loglik + log(det(In -lRho[i]*Wgamma[[t]])) - 0.5*sum(RES[,t]^2)/lVar[i] - 0.5*Nc*log(lVar[i]) - 0.5*Nc*log(2*pi) 
		}
		
		iter = iter+1
		lLL1[iter] = sum(lEstim$loglikPoint)
		lLL2[iter] = loglik 
		lLL3[iter] = sum(lEstim$loglikSubSample)/11
	
	}
	
	layout(matrix( c(1, 2, 3), ncol=1))
	plot(gammaGrid, lLL1, xlab='Gamma', ylab='Log-likelihood', lwd=2)
	plot(gammaGrid, lLL2, lwd=2, col='red')
	plot(gammaGrid, lLL3, lwd=2, col='blue')
	
}else if(gammaTimeVarying == TRUE){
	
#	lEstim = SRlocal2W(Y,W1=Wcore, W2=Wall, nstep=nOpt, option="estimation", kernel=kernel)
#	lTime = time[lEstim$time]
#	plot(lTime, smooth(lEstim$gam), type='l')
	
	
	if(ext){
		lEstim = SRlocal2W(Y,W1=Wcore, W2=Wall, nstep=nOpt, option="estimation", kernel=kernel)
	}else{
		e2p = seq(1,dim(Y)[2],by=4)
		lEstim = SRlocal2W(Y[,e2p],W1=Wcore[e2p], W2=Wall[e2p], nstep=nOpt, option="estimation", kernel=kernel)
	}
	lTime = time[2+(lEstim$time-2)*4]
	lGamma = lEstim$gam
	
	if(CHN){
		addCHN = "-wCHN"
	}else{addCHN = ''}
	
	
	namePdf = paste("resultsGammaOverTime/",setCountries,'-Matrix',coreMatrix,matrixBase,addCHN,extName,".pdf",sep='')
	nameData = paste("resultsGammaOverTime/",setCountries,'-Matrix',coreMatrix,matrixBase,addCHN,extName,".rdata",sep='')
	
	print(nameData)
	
	plot(lTime, lGamma, type='l')
	pdf(namePdf)
	plot(lTime, lGamma, type='l')
	dev.off()
	
	save(lEstim, lTime, lGamma, file = nameData)
}


