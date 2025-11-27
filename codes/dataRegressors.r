########################################################################
#	
#	Codes for Paper 1
#	Content: generate consolidated output data (short term interest rate)
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

#### PARAMETERS ####

source("dataParameters.r")
load(file='dataFunctions.rdata')

#####################################
########### IMPORT DATA #############
#####################################


### import INFLATION data from macrobond ###

inflation = read.csv('inputs/regressors/macrobond/AG_inflation_monthly.csv', header = TRUE, skip=3)
inflation = t(inflation[,2:dim(inflation)[2]])
inflation = inflation[c(-40,-50,-51, -56, -89,-110, -158, -180, -181, -182),]

tt=  format(seq(as.POSIXct("1957-01-01"), as.POSIXct("2018-11-01"), "month"), "%Y-%m-%d")

colnames(inflation) = tt

rownames(inflation) = name2iso(rownames(inflation))

inflation = inflation[,1:(length(tt)-7) ] # to update (for harmonization)

INFLATION <- matrix(
	data = rep(NA, dim(countryCode)[1]*length(time)),
	nrow = dim(countryCode)[1], ncol = length(time), byrow = TRUE,
	dimnames = list(countryCode$ISO3, stringTime))

all.sub <- list(inflation)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

INFLATION = consoMatrix(INFLATION, all.sub)

breakDate = '1999-01-01'

neurocreation = which.max(breakDate==colnames(INFLATION))
INFLATION[rownames(INFLATION)=='EUR',1:neurocreation] = (INFLATION[rownames(INFLATION)=='DEU',1:neurocreation] + INFLATION[rownames(INFLATION)=='FRA',1:neurocreation] + INFLATION[rownames(INFLATION)=='ITA',1:neurocreation]) /3

L = dim(INFLATION)[2]

INFLATION[rownames(INFLATION)=='EUR',(neurocreation+1):L] = INFLATION[rownames(INFLATION)=='EUR',(neurocreation+1):L] + sum( INFLATION[rownames(INFLATION)=='EUR',neurocreation +1 + c(-1)] -  INFLATION[rownames(INFLATION)=='EUR',neurocreation + 1 + c(1)]  )


#for(i in -10:10){
#	n = neurocreation + i
#	INFLATION[rownames(INFLATION)=='EUR',n] = (INFLATION[rownames(INFLATION)=='EUR',n-12] + INFLATION[rownames(INFLATION)=='EUR',n] + INFLATION[rownames(INFLATION)=='EUR',n+12] )/3
#}



#plot(INFLATION[rownames(INFLATION)=='EUR',neurocreation+seq(-30,30,by=1)], type='l')


lastTransformation <- function(Y)
{
	
	YY = linearInterpolation(DER(Y))
	Y[rownames(YY),colnames(YY)] <- YY
	return(Y)
}

INFLATION = lastTransformation(INFLATION)



delta = 12; d = dim(INFLATION)[2]
INFLATION = (INFLATION[,(delta+1):d]-INFLATION[,1:(d-delta)])/INFLATION[,(delta+1):d]

### import UNEMPLOYEMENT data from macrobond ###


unemplr = read.csv('/home/ben/documents/codes/inputs/regressors/macrobond/AG_unemployment_rate_monthly.csv', header = TRUE, skip=3)
unemplr = t(unemplr[,3:dim(unemplr)[2]])


tt=  format(seq(as.POSIXct("1948-01-01"), as.POSIXct("2018-10-01"), "month"), "%Y-%m-%d")
colnames(unemplr) = tt
rownames(unemplr) = name2iso(rownames(unemplr))

ninit = which.max(time[1]==colnames(unemplr))
nend  = which.max(time[length(time)]==colnames(unemplr))
unemplr = unemplr[,ninit:nend]
stringTime = format(time, "%Y-%m-%d")


UNEMPL <- matrix(
	data = rep(NA, dim(countryCode)[1]*length(time)),
	nrow = dim(countryCode)[1], ncol = length(time), byrow = TRUE,
	dimnames = list(countryCode$ISO3, stringTime))

all.sub <- list(unemplr)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

UNEMPL = consoMatrix(UNEMPL, all.sub)


UNEMPL[rownames(UNEMPL)=='EUR',] 
neurocreation = which.max('1997-01-01'==colnames(UNEMPL))
UNEMPL[rownames(UNEMPL)=='EUR',1:neurocreation] = UNEMPL[rownames(UNEMPL)=='DEU',1:neurocreation]

UNEMPL = lastTransformation(UNEMPL)


### import IPP data from macrobond ###


ipp = read.csv('/home/ben/documents/codes/inputs/regressors/macrobond/AG_industrial_production_monthly.csv', header = TRUE, skip=3)
ipp = t(ipp[,3:dim(ipp)[2]])


tt=  format(seq(as.POSIXct("1950-01-01"), as.POSIXct("2018-10-01"), "month"), "%Y-%m-%d")
colnames(ipp) = tt
rownames(ipp) = name2iso(rownames(ipp))

ninit = which.max(time[1]==colnames(ipp))
nend  = which.max(time[length(time)]==colnames(ipp))
ipp = ipp[,ninit:nend]
stringTime = format(time, "%Y-%m-%d")


IPP <- matrix(
	data = rep(NA, dim(countryCode)[1]*length(time)),
	nrow = dim(countryCode)[1], ncol = length(time), byrow = TRUE,
	dimnames = list(countryCode$ISO3, stringTime))

all.sub <- list(ipp)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

IPP = consoMatrix(IPP, all.sub)

breakDate = '1999-12-01'

neurocreation = which.max(breakDate==colnames(IPP))
IPP[rownames(IPP)=='EUR',1:neurocreation] = (IPP[rownames(IPP)=='DEU',1:neurocreation] + IPP[rownames(IPP)=='FRA',1:neurocreation] + IPP[rownames(IPP)=='ITA',1:neurocreation])/3

IPP[rownames(IPP)=='EUR',neurocreation] = (IPP[rownames(IPP)=='EUR',neurocreation-1] + IPP[rownames(IPP)=='EUR',neurocreation+1] )/2

#plot(IPP[rownames(IPP)=='EUR',neurocreation+seq(-30,30,by=1)], type='l')

IPP = lastTransformation(IPP)



d = dim(IPP)[2]

delta = 12
IPP = (IPP[,(delta+1):d]-IPP[,1:(d-delta)])/IPP[,(delta+1):d]



#### SAVE ####

save(INFLATION, UNEMPL, IPP, file = "modifiedData/regressors.rdata")



