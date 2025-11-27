#### PARAMETERS ####


source("dataParameters.r")
load(file='dataFunctions.rdata')
load(file='functions.rdata')

load(file = "modifiedData/shortTermInterestRate.rdata")
load(file = "modifiedData/regressors.rdata")
if(matrixType=="geographical"){
	load(file = "modifiedData/spatialMatrix.rdata")
	freqW = "no"
	 timeW = 1980:2020

}else if(matrixType=="SaTotalWithoutReserve"){
	load(file = "modifiedData/matrixSaTotalWithoutReserve.rdata")
	set = setFDI
}else if(matrixType=="SaTotalWithReserve"){
	load(file = "modifiedData/matrixSaTotalWithReserve.rdata")
	set = setFDI
}else if(matrixType=="SaFdiOnly"){
	load(file = "modifiedData/matrixSaFdiOnly.rdata")
	set = setFDI
}else if(matrixType=="SaEquityDebt"){
	load(file = "modifiedData/matrixSaEquityDebt.rdata")
	set = setFDI
}else if(matrixType=="tradeNBER"){
	load(file = "modifiedData/matrixTrade.rdata")
}else if(matrixType=="comtrade"){
	load(file = "modifiedData/matrixComtrade.rdata")
#	if(matrixType=="comtrade" & constantTrade)
}

if(chn=="HKG"){
	setOrigin = set
	set=set[-(set=="CHN")*seq(1,length(set))]
}


if(shadowRateBool & !credit ){
	Y = Yshadow[set,]
}else{
	Y = Y[set,]
}

# thanks to previous linear interpolation, there's no column with NA except in bounds/borders
time = time[colSums(is.na(Y)) == 0] 
Y = Y[,colSums(is.na(Y)) == 0] 




############
# MATRICES #
############


if(chn=="HKG"){
	set = setOrigin
	set=set[-(set=="HKG")*seq(1,length(set))]
}

if(matrixType=="comtrade"){
for(t in 1:length(timeW)){
	
	w = W[[t]]
	# https://en.wikipedia.org/wiki/Eurozones
	
	w[is.nan(w)]=0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",]  + w[colnames(w)=="ESP",] + w[colnames(w)=="PRT",] + w[colnames(w)=="BEL",] + w[colnames(w)=="NLD",]  + w[colnames(w)=="IRL",] + w[colnames(w)=="LUX",] 
	
	if(timeW[t] >= 1995){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="AUT",] # beginning of the peg
	}
	if(timeW[t] >= 1995){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="FIN",] # beginning of the peg
	}
	if(timeW[t] >= 2001){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="GRC",]
	}
	if(timeW[t] >= 2001){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="GRC",]
	}
	if(timeW[t] >= 2007){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="SVN",]
	}
	if(timeW[t] >= 2008){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="CYP",] + w[colnames(w)=="MLT",]
	}
	if(timeW[t] >= 2009){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="SVK",]
	}
	if(timeW[t] >= 2011){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="EST",]
	}
	if(timeW[t] >= 2014){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="LVA",]
	}
	if(timeW[t] >= 2015){
		w[colnames(w)=="EUR",] = w[colnames(w)=="EUR",] + w[colnames(w)=="LTU",]
	}
	
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	w[colnames(w)=="EUR",colnames(w)=="EUR"] = 0
	
	W[[t]] = w
	
}
}

if(matrixType=="comtrade" & constantTrade){
	
	w = W[[1]]
	for(t in 2:length(W)){
		w = w + W[[t]]
	}
	w = w/length(W)
	
	for(t in 1:length(W)){
		W[[t]] = w 
	}
}

if(matrixType=="comtrade" & logTrade){
	
	for(t in 1:length(W)){
		W[[t]] =  log(W[[t]]+1)
	}
}


if(matrixType=="geographical"){
	W = list()
	for(t in 1:length(time)){W[[t]] = w}
}

for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
	if(matrixMethod=="knn"){
		W[[i]] = kLargestW(W[[i]],knn)
	}
}

X = 0
nend = (dim(Y)[2]-X)
ninit=1

time = time[ninit:nend]
Y = Y[,ninit:nend]

yearsInit = as.numeric(substring(time[ninit],1,4))
monthInit = as.numeric(substring(time[ninit],6,7))

WW = list()
Cftvw = rep(NA, length(time))
sumTrade  = rep(NA, length(time))

lagWyear = 0
indexInit = which.max(timeW == yearsInit-lagWyear)

for(t in 1:length(time)){
	
	# step
#		ind = indexInit + floor((t+monthInit-2)/12)
#		if(ind>=length(W)){ind=length(W)}
#		Cftvw[t] = max(Mod(W[[ind]]))
#		WW[[t]] = normalizationMatrix(W=W[[ind]], type=matrixNorm)
	
	# interpolation linear
	Afloat = ((t+monthInit-1)/12)
	Aint = floor(Afloat)
	
	ind = indexInit + Aint
	indNext = ind+1
	
	relWeight = Afloat - Aint
	if(ind>=length(W)){ind=length(W); indNext= ind}
	
	Wa = (1-relWeight)*W[[ind]] + relWeight*W[[indNext]]
	
	Cftvw[t] = max(Mod(Wa))
	sumTrade[t] = sum(Wa)
	WW[[t]] = normalizationMatrix(W=Wa, type=matrixNorm)
	
}

W = WW

w = W[[1]]


# upper bound of policy interest rates

r = 0
for(i in 1:dim(Y)[1]){
	for(j in 1:dim(Y)[2]){
		if(Y[i,j] > upperBound){Y[i,j] = upperBound; r=r+1;}
	}
}
cat("Nbr of cutted values = ", 100*r/(dim(Y)[1]*dim(Y)[2]),"% of the database \n")


#### SAVE ####

save(W, w, Y, time, Cftvw, sumTrade, file = "modifiedData/data.rdata")




