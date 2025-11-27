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

setCountriesList = c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")

NBR_SET = 7

coreMatrix = c("USA_2", "4bigWithoutMutualInfluence", 'corePeri', "baseStatic")[1]

kernel = c('uniform', 'epanechnikov')[2]

nOpt =  5

by = 0.01

gammaGrid =  seq(.0,1, by=by)


col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)

####################################
###### LOAD DATA ###################
####################################

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

load(file = path('setI'))
timeBase = RECORD[[16]]
ntBase = length(timeBase)

cat(paste(' -- base -- N countries: ', length(RECORD[[8]]), ' // starting point: ', timeBase[1], ' \n'))



#RECORD = list(lEstim, lRho, lVar, lTrd, lTime, no2, nOpt, set, scaleFactor, sensitiveness, knn, shadowRateBool, Y, W, kernel, time)




cat(paste(' -- simu -- N countries: ', dim(Y)[1], ' // starting point: ', colnames(Y)[1], ' \n\n'))



####################################
############ SUBPERIODS ############
####################################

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
	
	}
	
	lLL = list(lLL1, lLL2) # , lLL3
	return(lLL)
}



####################################
########### SIMULATIONS ############
####################################

GAMMA = rep(NA, NBR_SET)
LOGLIK = vector(mode = "list", length = NBR_SET)
for(nSet in 1:NBR_SET){
	
	cat(paste(' ======== Set = ', nSet, ' ======= \n', sep=''))
	
	setCountries = setCountriesList[nSet]
	
	load(file = path(setCountries))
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
	
	Wall = W
	Wcore = subMatrix(W, coreMatrix)
	
#	print(Wall[[1]])
#	print(Wcore[[1]])
	
	lLL = gammaStep(Y, Wall, Wcore, kernel, nOpt)
	
	LOGLIK[[nSet]] = lLL[[1]]
	gamOpt = gammaGrid[which.max(lLL[[1]])]
	GAMMA[nSet] = gamOpt 
	
#		#layout(matrix( c(1, 2), ncol=1))
	plot(gammaGrid, lLL[[1]], xlab='Gamma', ylab='Log-likelihood', lwd=2)
#		lines(c(gamOpt, gamOpt), c(-10^100, 10^100), col= 'gray')
#		#plot(gammaGrid, lLL[[2]], lwd=2, col='red')
#		#plot(gammaGrid, lLL[[3]], lwd=2, col='blue')
	
#		cat(paste(' ======== Period = ', nPer, ' ======= \n', sep=''))
	cat(paste(' ======== iter  = ',nSet, ' (finished) ======= \n', sep=''))
	cat(paste(' ======== Gamma Opt. = ', gamOpt, ' ======= \n', sep=''))
	cat(paste(' +++++++++++++++++++++++++++++++++++++++++ \n\n', sep=''))
}


cat('   GAMMA \n ')
cat(paste(' ++++ ', GAMMA, '\n', sep=''))




####################################
###### GRAPH AND SAVE ##############
####################################

#load(file='resultsGammaOverTime/USvsMultiAll-MatrixUSA_2-by0.01.rdata')

Max = max(LOGLIK[[1]],LOGLIK[[2]],LOGLIK[[3]],LOGLIK[[4]],LOGLIK[[5]],LOGLIK[[6]],LOGLIK[[7]])
Min = min(LOGLIK[[1]],LOGLIK[[2]],LOGLIK[[3]],LOGLIK[[4]],LOGLIK[[5]],LOGLIK[[6]],LOGLIK[[7]])

layout(matrix( c(1,1,1,1,1, 1,1,1,1,1, 1,1,1,1,1,  2,2,2,3,3, 2,2,2,3,3 ), ncol=5))

par(oma = c(1,0,0,0) + 0.1, mar = c(4,5,1,0) + 0.1)

plot(gammaGrid, LOGLIK[[1]], cex.axis=2, cex.lab=2, xlab='gamma grid', ylab=bquote('log-likelihood values,' ~ L(gamma)), type='l', lwd=2, col=col[1], ylim = c(Min,Max))
for(nSet in 2:NBR_SET){
	lines(gammaGrid, LOGLIK[[nSet]], lwd=2, col=col[nSet],  lty=lty[nSet])
}
grid()





boxplot(GAMMA, cex.axis=1.7, cex.lab=1.7, ylab='Gamma estimates')
grid()

plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))



legend = c(paste('SET1'), 
			paste('SET2 = SET1 + COL+TUN+ISL+PHL+HUN'), 
			paste('SET3 = SET2 + add. Asia'),
			paste('SET4 = SET3 + add. East Europe'),
			paste('SET5 = SET4 + add. MENA + add. Lat. Am.'),
			paste('SET6 = SET5 + HRV+HTI+MDG+VNM'),
			paste('SET7 = SET6 + 10c'))

legend(-1.25, 1.1, legend = legend, col = col, lty=lty,
               ncol = 1, cex = 1.6, lwd = 3, bty='n')


namePdf = paste("resultsGammaOverTime/USvsMultiAll-Matrix",coreMatrix,"-by",by,".pdf",sep='')
nameData = paste("resultsGammaOverTime/USvsMultiAll-Matrix",coreMatrix,"-by",by,".rdata",sep='')

print(nameData)



#pdf(namePdf)
#plot(gammaGrid, LOGLIK[[1]], xlab='Gamma', ylab='Log-likelihood', lwd=2, col=col[1])
#for(nSet in 2:NBR_SET){
#	lines(gammaGrid, LOGLIK[[nSet]], lwd=2, col=col[nSet])
#}
#grid()
#dev.off()

save(gammaGrid, GAMMA, LOGLIK, file = nameData)
























