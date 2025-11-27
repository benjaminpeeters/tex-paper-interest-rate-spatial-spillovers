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
data = read.csv('inputs/matrices/locationalBanking/table-a6_2-it.csv', skip = 7, header=TRUE, sep=",")

data = data[as.character(data[,9])!='5A:All reporting countries',]

liabilities = data[ as.character(data[,3])=='L:Total liabilities' ,]
claims = data[ as.character(data[,3])=='C:Total claims' ,]

instruments =  'A:All instruments' # 'G:Loans and deposits' #
sectors = 'A:All sectors' # 'N:Non-banks, total' # 

liabilities = liabilities[ as.character(liabilities[,4])==instruments & 
		as.character(liabilities[,10])==sectors ,]
claims = claims[ as.character(claims[,4])==instruments & 
		as.character(claims[,10])==sectors ,]

liabilities = liabilities[,c(9,11,14:ncol(liabilities))]
claims = claims[,c(9,11,14:ncol(claims))]

liabilities[,1] = name2iso(iso2name(substr(as.character(liabilities[,1]), start = 1, stop = 2)))
liabilities[,2] = name2iso(iso2name(substr(as.character(liabilities[,2]), start = 1, stop = 2)))
claims[,1] = name2iso(iso2name(substr(as.character(claims[,1]), start = 1, stop = 2)))
claims[,2] = name2iso(iso2name(substr(as.character(claims[,2]), start = 1, stop = 2)))



# select a referential year
liabilities = liabilities[,c(1,2,72:100)]
claims = claims[,c(1,2,72:100)]


#a = c(1,2,3,4,7,10,12,15,16,17,20,21,22,26,28,29); n=ncol(claims)
#claims[a,c(1,70,100, 130)]

#===================================================================================
#===================================================================================
#===================================================================================
#===================================================================================

data = read.csv('inputs/matrices/locationalBanking/WEBSTATS_LBS_D_PUB_DATAFLOW_csv_col.csv', skip = 0, header=TRUE, sep=",")


liabilities = data[ as.character(data[,6])=='Total liabilities' ,]
claims = data[ as.character(data[,6])=='Total claims' ,]

instruments =  'All instruments' # 'G:Loans and deposits' #
sectors = 'All sectors' # 'N:Non-banks, total' # 

liabilities = liabilities[ as.character(liabilities[,8])==instruments & 
		as.character(liabilities[,20])==sectors ,]
claims = claims[ as.character(claims[,8])==instruments & 
		as.character(claims[,20])==sectors ,]

liabilities = liabilities[,c(17,21,26:ncol(liabilities))]
claims = claims[,c(17,21,26:ncol(claims))]

liabilities[,1] = as.character(liabilities[,1])
liabilities[,2] = as.character(liabilities[,2])
claims[,1] = as.character(claims[,1])
claims[,2] = as.character(claims[,2])


liabilities = liabilities[as.character(liabilities[,1])!='5A',]
liabilities = liabilities[!is.na(liabilities[,1]),]
liabilities = liabilities[as.character(liabilities[,2])!='1C',]
liabilities = liabilities[as.character(liabilities[,2])!='1N',]
liabilities = liabilities[as.character(liabilities[,2])!='1W',]
liabilities = liabilities[as.character(liabilities[,2])!='1Z',]
liabilities = liabilities[as.character(liabilities[,2])!='2B',]
liabilities = liabilities[as.character(liabilities[,2])!='2C',]
liabilities = liabilities[as.character(liabilities[,2])!='2H',]
liabilities = liabilities[as.character(liabilities[,2])!='2N',]
liabilities = liabilities[as.character(liabilities[,2])!='2O',]
liabilities = liabilities[as.character(liabilities[,2])!='2R',]
liabilities = liabilities[as.character(liabilities[,2])!='2S',]
liabilities = liabilities[as.character(liabilities[,2])!='2T',]
liabilities = liabilities[as.character(liabilities[,2])!='2U',]
liabilities = liabilities[as.character(liabilities[,2])!='2W',]
liabilities = liabilities[as.character(liabilities[,2])!='3C',]
liabilities = liabilities[as.character(liabilities[,2])!='4L',]
liabilities = liabilities[as.character(liabilities[,2])!='4T',]
liabilities = liabilities[as.character(liabilities[,2])!='4U',]
liabilities = liabilities[as.character(liabilities[,2])!='4W',]
liabilities = liabilities[as.character(liabilities[,2])!='4Y',]
liabilities = liabilities[as.character(liabilities[,2])!='5J',]
liabilities = liabilities[as.character(liabilities[,2])!='5K',]
liabilities = liabilities[as.character(liabilities[,2])!='5M',]
liabilities = liabilities[as.character(liabilities[,2])!='5R',]
liabilities = liabilities[!is.na(liabilities[,2]),]
liabilities[as.character(liabilities[,2])=='5C',] = "EU"


claims = claims[as.character(claims[,1])!='5A',]
claims = claims[!is.na(claims[,1]),]
claims = claims[as.character(claims[,2])!='1C',]
claims = claims[as.character(claims[,2])!='1N',]
claims = claims[as.character(claims[,2])!='1W',]
claims = claims[as.character(claims[,2])!='1Z',]
claims = claims[as.character(claims[,2])!='2B',]
claims = claims[as.character(claims[,2])!='2C',]
claims = claims[as.character(claims[,2])!='2H',]
claims = claims[as.character(claims[,2])!='2N',]
claims = claims[as.character(claims[,2])!='2O',]
claims = claims[as.character(claims[,2])!='2R',]
claims = claims[as.character(claims[,2])!='2S',]
claims = claims[as.character(claims[,2])!='2T',]
claims = claims[as.character(claims[,2])!='2U',]
claims = claims[as.character(claims[,2])!='2W',]
claims = claims[as.character(claims[,2])!='3C',]
claims = claims[as.character(claims[,2])!='4L',]
claims = claims[as.character(claims[,2])!='4T',]
claims = claims[as.character(claims[,2])!='4U',]
claims = claims[as.character(claims[,2])!='4W',]
claims = claims[as.character(claims[,2])!='4Y',]
claims = claims[as.character(claims[,2])!='5J',]
claims = claims[as.character(claims[,2])!='5K',]
claims = claims[as.character(claims[,2])!='5M',]
claims = claims[as.character(claims[,2])!='5R',]
claims = claims[!is.na(claims[,2]),]
claims[as.character(claims[,2])=='5C',] = "EU"

NN = nrow(liabilities)
for(i in 1:NN){
	nbr = which.max(liabilities[i,1]==countryCode[,3])
	liabilities[i,1] = countryCode[nbr,2]
}
for(i in 1:NN){
	nbr = which.max(liabilities[i,2]==countryCode[,3])
	liabilities[i,2] = countryCode[nbr,2]
}

NN = nrow(claims)
for(i in 1:NN){
	nbr = which.max(claims[i,1]==countryCode[,3])
	claims[i,1] = countryCode[nbr,2]
}
for(i in 1:NN){
	nbr = which.max(claims[i,2]==countryCode[,3])
	claims[i,2] = countryCode[nbr,2]
}


# SELECT YEARS

TiMe = c(122:125) # 2008
TiMe = TiMe + 4*7 # 2007-2008


#LL = dataframe(rep(NA, nrow(liabilities)*3), ncol=3)
NN =nrow(liabilities)
LL = data.frame(REP=rep(NA, NN), CP=NA, Sflow = NA)
LL[, 1] = liabilities[,1]
LL[, 2] = liabilities[,2]





for(i in 1:nrow(LL))
{
	LL[i,3] = as.numeric(mean(abs(as.double(liabilities[i,TiMe]))))
}

NN =nrow(claims)
CC = data.frame(REP=rep(NA, NN), CP=NA, Sflow = NA)
CC[, 1] = claims[,1]
CC[, 2] = claims[,2]

for(i in 1:nrow(CC))
{
	CC[i,3] = as.numeric(mean(abs(as.double(claims[i,TiMe]))))
}



# build of the matrix

w <- matrix(
	data = rep(NA, n*n),
	nrow = n, ncol = n, byrow = TRUE, 
	dimnames = list(countryCode[,2], countryCode[,2]))
	
iName = rownames(w)
jName = colnames(w)
for(i in 1:(n-1)){ 
#for(i in 1:n){
#	print(i/(n-1))
	for(j in (i+1):n){
#	for(j in 1:n){
		hereC= CC[ CC[,1]==iName[i]&CC[,2]==jName[j]  ,3]
		hereL= LL[ LL[,1]==iName[i]&LL[,2]==jName[j]  ,3]
		tryCatch({
		hereC[is.na(hereC)]=0
		hereL[is.na(hereL)]=0
		w[i,j] = sum(hereC) + sum(hereL) # fdi
       	w[j,i] = w[i,j]
		}, error=function(err){})
}}
diag(w) = 0


w[is.na(w)] = 0
set = c("NOR", "SWE", "AUS", "CAN", "GBR", "USA", "DEU", "IND", 'JPN', "MEX", "BRA", 'SGP', 'KOR')

normalizationMatrix(w[set,set], type='eigenvalues')*100

#### SAVE ####

save(w, file = "modifiedData/matrixLBS.rdata")


