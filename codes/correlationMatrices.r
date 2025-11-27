

source("dataParameters.r")
load(file='dataFunctions.rdata')
load(file='functions.rdata')

load(file = "modifiedData/shortTermInterestRate.rdata")
load(file = "modifiedData/regressors.rdata")
if(matrixType=="geographical"){
	load(file = "modifiedData/spatialMatrix.rdata")
}else if(matrixType=="fdi"){
	load(file = "modifiedData/matrixFDI.rdata")
}else if(matrixType=="tradeNBER"){
	load(file = "modifiedData/matrixTrade.rdata")
}else if(matrixType=="comtrade"){
	load(file = "modifiedData/matrixComtrade.rdata")
}





for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
	if(matrixMethod=="knn"){
		W[[i]] = kLargestW(W[[i]],knn)
	}
}


yearsInit = 1980
monthInit = 1
time= seq(as.POSIXct("1980-01-01"), as.POSIXct("2018-09-01"), "month")

WW = list()
Cftvw = rep(NA, length(time))
if(freqW == "years"){
	indexInit = which.max(timeW == yearsInit)
	
	for(t in 1:length(time)){
		
		ind = indexInit + floor((t+monthInit-2)/12)
		if(ind>=length(W)){ind=length(W)}
		
		Cftvw[t] = max(Mod(W[[ind]]))
		WW[[t]] = normalizationMatrix(W=W[[ind]], type=matrixNorm)
		
	}
	
}

W = WW


#pdf('testtest.pdf', width=20,height=10)
DistMatricesGraphNoNMI(W,time)
#dev.off()


# compare FDI and Trade (and geography)

#load(file = "modifiedData/matrixFDI.rdata")
#w = w[set,set]

#if(matrixMethod=="knn"){
#	w = kLargestW(w,knn)
#}
#wFDI = normalizationMatrix(w, type=matrixNorm)


#load(file = "modifiedData/matrixTrade.rdata")
#w = W[[length(W)]][set,set]

#if(matrixMethod=="knn"){
#	w = kLargestW(w,knn)
#}
#wTRADE = normalizationMatrix(w, type=matrixNorm)

#load(file = "modifiedData/spatialMatrix.rdata")
#w = w[set,set]

#if(matrixMethod=="knn"){
#	w = kLargestW(w,knn)
#}
#wGEO = normalizationMatrix(w, type=matrixNorm)




#SSIM(wFDI, wGEO, numBreaks=10000)
#NMI(wFDI, wGEO, numBins=10000)
#NormDistMatrix(wFDI, wGEO, numIter=500)



