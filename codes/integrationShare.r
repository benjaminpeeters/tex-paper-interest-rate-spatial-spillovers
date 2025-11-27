

source("start.r")


# Load data and spatial functions

load(file = "modifiedData/shortTermInterestRate.rdata")
load(file = "modifiedData/regressors.rdata")
if(matrixType=="geographical"){
	load(file = "modifiedData/spatialMatrix.rdata")
	freqW = "no"
}else if(matrixType=="fdi"){
	load(file = "modifiedData/matrixFDI.rdata")
}else if(matrixType=="tradeNBER"){
	load(file = "modifiedData/matrixTrade.rdata")
}else if(matrixType=="comtrade"){
	load(file = "modifiedData/matrixComtrade.rdata")
}

#if(HKGmergeCHN){
#	setOrigin = set
#	set=set[-(set=="CHN")*seq(1,length(set))]
#}


if(shadowRateBool & !credit ){
	Y = Yshadow[set,]
}else{
	Y = Y[set,]
}


#if(HKGmergeCHN){
#	set = setOrigin
#	set=set[-(set=="HKG")*seq(1,length(set))]
#}

# thanks to previous linear interpolation, there's no column with NA except in bounds/borders
time = time[colSums(is.na(Y)) == 0] 
Y = Y[,colSums(is.na(Y)) == 0] 

# =====================

for(i in 1:length(W)){
	W[[i]] = W[[i]] # [set,set]
	W[[i]] = kLargestW(W[[i]],dim(W[[1]])[1])
}

for(i in 1:length(W)){
	W[[i]][,colnames(W[[i]])=='EUR'] = 0
	W[[i]][colnames(W[[i]])=='EUR',] = 0
}


# ===========================

Wnochina = W
for(i in 1:length(W)){
	Wnochina[[i]][,colnames(Wnochina[[i]])=='CHN'] = 0
	Wnochina[[i]][colnames(Wnochina[[i]])=='CHN',] = 0
}

Wset = W
for(i in 1:length(W)){
	Wset[[i]] = W[[i]][set,set]
}

# ============================


WW = list()
Cftvw = rep(NA, length(W))
WWnochina = list()
Cftvwnochina = rep(NA, length(W))
CftvwSET = rep(NA, length(W))
if(freqW == "years"){
	
	for(t in 1:length(W)){
		
		Cftvw[t] = sum(W[[t]])
		WW[[t]] = normalizationMatrix(W=W[[t]], type=matrixNorm)
		
		Cftvwnochina[t] = sum(Wnochina[[t]])
		WWnochina[[t]] = normalizationMatrix(W=Wnochina[[t]], type=matrixNorm)
		
		CftvwSET[t] = sum(Wset[[t]])
		
	}
	
}

layout(matrix( c(1,1,2,2), ncol=2))

plot(timeW, Cftvw, type='l')
lines(timeW, Cftvwnochina, col='red')
lines(timeW, CftvwSET, col='green')


plot(timeW, CftvwSET/Cftvw, type='l', col='green', ylim=c(0.2, 1))
lines(timeW, Cftvwnochina/Cftvw, col='red')

