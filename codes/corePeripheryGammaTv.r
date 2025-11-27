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

####################################
###### OPTIONS #####################
####################################


matrixBase = c('', '-01spatialMatrix')[1]

ext = TRUE


coreMatrix = c("USA", "4bigWithoutMutualInfluence", 'corePeri', "baseStatic")[1]

kernel = c('uniform', 'epanechnikov')[2]

nOpt =  25


if(ext){
	extName = "-fullData"
	extName = paste("-fullExtended-nOpt",nOpt)
}else{
	extName = '-2'
}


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


#lEstim = SRlocal2W(Y,W1=Wcore, W2=Wall, nstep=nOpt, option="estimation", kernel=kernel)
#lTime = time[lEstim$time]
#plot(lTime, smooth(lEstim$gam), type='l')

####################################
########## SIMULATION ##############
####################################

if(ext){
	lEstim = SRlocal2W(Y,W1=Wcore, W2=Wall, nstep=nOpt, option="estimation", kernel=kernel)
}else{
	e2p = seq(1,dim(Y)[2],by=4)
	lEstim = SRlocal2W(Y[,e2p],W1=Wcore[e2p], W2=Wall[e2p], nstep=nOpt, option="estimation", kernel=kernel)
}
lTime = time[2+(lEstim$time-2)*4]
lGamma = lEstim$gam


####################################
###### GRAPH AND SAVE ##############
####################################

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



