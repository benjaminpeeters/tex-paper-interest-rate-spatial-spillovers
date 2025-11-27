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

####################################
###### OPTIONS #####################
####################################

CHN = FALSE

setCountries = c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")[1]


matrixBase = c('', '-01spatialMatrix')[1]

coreMatrix = c("USA_2", "4bigWithoutMutualInfluence", 'corePeri', "baseWithoutUK")[4]

periods = c('All', 'Subp1', 'Subp2', 'Subp3', 'Subp4')[2:5]

NBR_PERIODS = 7

kernel = c('uniform', 'epanechnikov')[2]

nOpt =  5

by = 0.01

gammaGrid =  seq(.0,0.12, by=by)

verbose2 = TRUE

####################################
###### LOAD DATA ###################
####################################

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}
pathCHN = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-wCHN.rdata", sep=''));}

load(file = path('setI'))
timeBase = RECORD[[16]]
ntBase = length(timeBase)

cat(paste(' -- base -- N countries: ', length(RECORD[[8]]), ' // starting point: ', timeBase[1], ' \n'))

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

cat(paste(' -- simu -- N countries: ', dim(Y)[1], ' // starting point: ', colnames(Y)[1], ' \n\n'))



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

####################################
############ SUBPERIODS ############
####################################

subPerFun <- function(nPer)
{
	
	
	basis = round(ntBase/NBR_PERIODS)
	delta = (nOpt-1)/2
	
	if(nPer=='All'){
		subperiod = 1:length(timeBase)
	}else if(nPer==1){
		subperiod = 1:(basis+delta)
	}else if(nPer==NBR_PERIODS){
		subperiod = ( (NBR_PERIODS-1)*basis-delta):ntBase
	}else{
		subperiod = ( (nPer-1)*basis-delta):(nPer*basis+delta)
	}
	
	
	timeBaseSub = timeBase[subperiod]
	subperiod = time %in% timeBaseSub
	#timeSub = as.POSIXct(intersect(as.character(timeBaseSub), as.character(time)))
	
	timeSub = time[subperiod]
	YSub = Y[,subperiod]
	WSub = W[subperiod]
	
	subTYW = list(timeSub, YSub, WSub)
	
	cat(paste(' - initial subperiod = [ ', timeBaseSub[1], ' -- ', timeBaseSub[length(timeBaseSub)], ' ]  \n', sep=''))
	cat(paste(' - ongoing subperiod = [ ', timeSub[1], ' -- ', timeSub[length(timeSub)], ' ] \n\n', sep=''))
	
	return(subTYW)
	
}


gammaStep <- function(Y, Wall, Wcore, kernel, nOpt){

	iter=0
	
	lLL1  = rep(NA, length(gammaGrid))
	lLL2 = rep(NA, length(gammaGrid))
	lLL3 = rep(NA, length(gammaGrid))
	for(gamma in gammaGrid){
		
		Wgamma = Wall
		for(i in 1:length(Wall)){
			Wgamma[[i]] = gamma*Wcore[[i]] + (1-gamma)*Wall[[i]]
		}
		
		lEstim = SRlocal(Y=Y, W=Wgamma, nstep=nOpt, option="estimation", kernel=kernel, verbose=FALSE)
		
#		lRho = lEstim$rho
#		lTime = time[lEstim$time]
	#	plot(lTime, lRho, type='l')
		
		Nt = ncol(Y); Nc = nrow(Y)
#		In = diag(Nc); Vecn = rep(1,Nc)
#		lTrd = lEstim$trd
#		lVar = lEstim$var
#		loglik =0
#		RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
#		for(t in lEstim$time){ 
#			i = t - lEstim$time[1] + 1
#			RES[,t] = Y[,t] - t(lRho[i]*t(Wgamma[[t]]%*%Y[,t])) - (In - lRho[i]*Wgamma[[t]])%*%(lTrd[i]*Vecn) 
#			loglik = loglik + log(det(In -lRho[i]*Wgamma[[t]])) - 0.5*sum(RES[,t]^2)/lVar[i] - 0.5*Nc*log(lVar[i]) - 0.5*Nc*log(2*pi) 
#		}
		
		iter = iter+1
		lLL1[iter] = sum(lEstim$loglikPoint)/(Nt*Nc)
		lLL2[iter] = sum(lEstim$loglikSubSample)/(Nt*Nc)
#		lLL3[iter] = loglik /(Nt*Nc)
	
		if(verbose2 & (iter%%10==0)){cat(paste('   --- iter = ',iter,' \n' ,sep=''))}
	
	}
	
	lLL = list(lLL1, lLL2) # , lLL3
	return(lLL)
}



####################################
########### SIMULATIONS ############
####################################

GAMMA = rep(NA, NBR_PERIODS)
LOGLIK = vector(mode = "list", length = NBR_PERIODS)
TIME <- vector(mode = "list", length = NBR_PERIODS)
TIME_EST <- vector(mode = "list", length = NBR_PERIODS)
i = 0
for(nPer in 1:NBR_PERIODS){
	i = i+1
	
	cat(paste(' ======== Period = ', nPer, ' ======= \n', sep=''))
	subTYW = subPerFun(nPer)
	
	if(length(subTYW[[1]]) > nOpt*2){
	
		timeSub = subTYW[[1]]
		YSub = subTYW[[2]]
		WSub = subTYW[[3]]
		
		Wall = WSub
		Wcore = subMatrix(WSub, coreMatrix)
		
		lLL = gammaStep(YSub, Wall, Wcore, kernel, nOpt)
		
		LOGLIK[[i]] = lLL[[1]]
		gamOpt = gammaGrid[which.max(lLL[[1]])]
		GAMMA[i] = gamOpt 
		TIME[[i]] = timeSub
		TIME_EST[[i]] = timeSub[ (1 + (nOpt-1)/2): (length(timeSub) - (nOpt-1)/2) ]
		
#		#layout(matrix( c(1, 2), ncol=1))
#		plot(gammaGrid, lLL[[1]], xlab='Gamma', ylab='Log-likelihood', lwd=2)
#		lines(c(gamOpt, gamOpt), c(-10^100, 10^100), col= 'gray')
#		#plot(gammaGrid, lLL[[2]], lwd=2, col='red')
#		#plot(gammaGrid, lLL[[3]], lwd=2, col='blue')
		
#		cat(paste(' ======== Period = ', nPer, ' ======= \n', sep=''))
		cat(paste(' ======== Gamma Opt. = ', gamOpt, ' ======= \n', sep=''))
		cat(paste(' +++++++++++++++++++++++++++++++++++++++++ \n\n', sep=''))
		
	}else{ cat(paste(' ======== EMPTY SUBPERIOD ======= \n\n', sep=''))}
}


cat('   GAMMA \n ')
cat(paste(' ++++ ', GAMMA, '\n', sep=''))


i=0
GG = NULL
TT = NULL
for(nPer in 1:NBR_PERIODS){
	i=i+1
	GG = c(GG, rep(GAMMA[i], length(TIME_EST[[i]] )))
	TT = c(TT, as.character(TIME_EST[[i]]) )
}
TT= as.POSIXct(TT)

plot(TT, GG , type='l', lwd=2)
lines(c(as.POSIXct("2008-09-01"), as.POSIXct("2008-09-01")), c(-1,1), col='blue')
grid()


####################################
###### GRAPH AND SAVE ##############
####################################

if(CHN){addCHN = "-wCHN"}else{addCHN = ''}


namePdf = paste("resultsGammaOverTime/subperiodGamma-",setCountries,'-Matrix',coreMatrix,matrixBase,addCHN,"-by",by,'-nbrPer',NBR_PERIODS,".pdf",sep='')
nameData = paste("resultsGammaOverTime/subperiodGamma-",setCountries,'-Matrix',coreMatrix,matrixBase,addCHN,"-by",by,'-nbrPer',NBR_PERIODS,".rdata",sep='')

print(nameData)




#plot(lTime, lGamma, type='l')
pdf(namePdf)
plot(TT, GG , type='l')
dev.off()

save(TT, GG, gammaGrid, LOGLIK, file = nameData)

























