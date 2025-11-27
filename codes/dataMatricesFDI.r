########################################################################
#	
#	Codes for Paper 1
#	Content: generate spatial matrices
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

#### PARAMETERS ####
source("dataParameters.r")
load(file='dataFunctions.rdata')


n = dim(countryCode)[1]


# data (from https://simplemaps.com/data/world-cities)
data = read.csv('inputs/matrices/Kubelec_Sa_dataset.csv', header = TRUE, sep=",")
data[,1] = name2iso(data[,1]); data[,2] = name2iso(data[,2])

timeW = 1980:2005
WtotWoRes = vector(mode = "list", length = length(timeW))
WtotWRes = vector(mode = "list", length = length(timeW))
Wfdi = vector(mode = "list", length = length(timeW))
WequiDebt = vector(mode = "list", length = length(timeW))
# select a referential year
iter = 1


winit <- matrix(data = rep(0, n*n),
		nrow = n, ncol = n, byrow = TRUE, 
		dimnames = list(countryCode[,2], countryCode[,2]))

iName = rownames(winit)
jName = colnames(winit)

iter = 1
for(refYear in timeW)
{
	dataRefYear = data[data[,3]==refYear,]
	
	# build of the matrix
	
	w = winit
	for(i in 1:(n-1)){ 
	#	print(i/(n-1))
		for(j in (i+1):n){
			here = dataRefYear[ dataRefYear[,1]==iName[i]&dataRefYear[,2]==jName[j]  ,]
			tryCatch({
			w[i,j] = sum(here[,4:9]) # fdi
	       	w[j,i] = w[i,j]
			}, error=function(err){})
	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",] + w[colnames(w)=="ESP",] + w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	
	WtotWoRes[[iter]] = w
	iter = iter+1
}

iter = 1
for(refYear in timeW)
{
	dataRefYear = data[data[,3]==refYear,]
	
	# build of the matrix
	
	w = winit
	for(i in 1:(n-1)){ 
	#	print(i/(n-1))
		for(j in (i+1):n){
			here = dataRefYear[ dataRefYear[,1]==iName[i]&dataRefYear[,2]==jName[j]  ,]
			tryCatch({
			w[i,j] = sum(here[,4:10]) # fdi
	       	w[j,i] = w[i,j]
			}, error=function(err){})
	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",] + w[colnames(w)=="ESP",] + w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	
	WtotWRes[[iter]] = w
	iter = iter+1
}


iter = 1
for(refYear in timeW)
{
	dataRefYear = data[data[,3]==refYear,]
	
	# build of the matrix
	
	w = winit
	for(i in 1:(n-1)){ 
	#	print(i/(n-1))
		for(j in (i+1):n){
			here = dataRefYear[ dataRefYear[,1]==iName[i]&dataRefYear[,2]==jName[j]  ,]
			tryCatch({
			w[i,j] = sum(here[,4:5]) # fdi
	       	w[j,i] = w[i,j]
			}, error=function(err){})
	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",] + w[colnames(w)=="ESP",] + w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	
	Wfdi[[iter]] = w
	iter = iter+1
}


iter = 1
for(refYear in timeW)
{
	dataRefYear = data[data[,3]==refYear,]
	
	# build of the matrix
	
	w = winit
	for(i in 1:(n-1)){ 
	#	print(i/(n-1))
		for(j in (i+1):n){
			here = dataRefYear[ dataRefYear[,1]==iName[i]&dataRefYear[,2]==jName[j]  ,]
			tryCatch({
			w[i,j] = sum(here[,6:9]) # fdi
	       	w[j,i] = w[i,j]
			}, error=function(err){})
	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",] + w[colnames(w)=="ESP",] + w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	
	WequiDebt[[iter]] = w
	iter = iter+1
}







#listC = c()
#for(n in iName){
#	if(sum(W[[iter-1]][n,]) > 0){listC = c(listC,n)}
#}

noList = c('CHN', 'HKG', 'FRA', 'DEU', 'ITA', "PRT", "ESP")

setFDI = c('ARG', 'AUS', 'BRA', "CAN", "IND", "JPN", "KOR", "MEX", "SGP", "GBR", "USA", "EUR")

#### SAVE ####
W = WtotWoRes
save(W, setFDI, timeW, file = "modifiedData/matrixSaTotalWithoutReserve.rdata")

W = WtotWRes
save(W, setFDI, timeW, file = "modifiedData/matrixSaTotalWithReserve.rdata")

W = Wfdi
save(W, setFDI, timeW, file = "modifiedData/matrixSaFdiOnly.rdata")

W = WequiDebt
save(W, setFDI, timeW, file = "modifiedData/matrixSaEquityDebt.rdata")
