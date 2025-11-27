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

#source("../dataParameters.r")
load(file='../dataFunctions.rdata')
library(BePe)
library(stringr)



###########################################################

lastTransformation <- function(Y)
{
	YY = linearInterpolation(DER(Y))
	Y[rownames(YY),colnames(YY)] <- YY
	return(Y)
}

stringTime = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

EMPTY <- matrix(
	data = rep(NA, (dim(countryCode)[1]+1)*length(stringTime)),
	nrow = dim(countryCode)[1]+1, ncol = length(stringTime), byrow = TRUE,
	dimnames = list(c(countryCode$ISO3,'EUR'), stringTime))

#########################################################
########### IMPORT DATA INFLATION-MACROBOND #############
#########################################################

stringTime = format(seq(as.POSIXct("1981-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
EMPTY_MACROBOND <- matrix(
	data = rep(NA, (dim(countryCode)[1]+1)*length(stringTime)),
	nrow = dim(countryCode)[1]+1, ncol = length(stringTime), byrow = TRUE,
	dimnames = list(c(countryCode$ISO3,'EUR'), stringTime))

inflation = read.csv('data/AG_inflation_monthly.csv', header = TRUE, skip=3)
inflation = t(inflation[,2:dim(inflation)[2]])
inflation = inflation[-c(40,50,51,56,89,110,158,180,181,182),]

tt =  format(seq(as.POSIXct("1957-01-01"), as.POSIXct("2022-05-01"), "month"), "%Y-%m-%d")

colnames(inflation) = tt

rownames(inflation)[26] = 'myanmar'
EUR = inflation[52,]



inflation = inflation[-c(52,79,80,86,106,153,173,174),]

#L = length(inflation[,1])
#for(i in 1:L){
#	cat(' -- i=', i,'  cs=', rownames(inflation)[i], ' -- \n')
#	BePe::name2iso(rownames(inflation)[i])
#}


rownames(inflation) = BePe::name2iso(rownames(inflation))
inflation = inflation[,stringTime]

#inflation = as.numeric(inflation)
#ee = as.numeric(inflation)
#inflation = matrix(ee, ncol=ncol(inflation), nrow=nrow(inflation))

#inflation[30:34,630:634]


INFLATION = EMPTY_MACROBOND

INFLATION[rownames(inflation),colnames(inflation)] = inflation



breakDate = '1999-01-01'

neurocreation = which.max(breakDate==colnames(INFLATION))
INFLATION[rownames(INFLATION)=='EUR',1:neurocreation] = (INFLATION[rownames(INFLATION)=='DEU',1:neurocreation] + INFLATION[rownames(INFLATION)=='FRA',1:neurocreation] + INFLATION[rownames(INFLATION)=='ITA',1:neurocreation]) /3

L = dim(INFLATION)[2]

INFLATION[rownames(INFLATION)=='EUR',(neurocreation+1):L] = INFLATION[rownames(INFLATION)=='EUR',(neurocreation+1):L] + sum( INFLATION[rownames(INFLATION)=='EUR',neurocreation +1 + c(-1)] -  INFLATION[rownames(INFLATION)=='EUR',neurocreation + 1 + c(1)]  )



INFLATION[rownames(INFLATION)=='EUR',] = (INFLATION[rownames(INFLATION)=='DEU',] + INFLATION[rownames(INFLATION)=='FRA',] + INFLATION[rownames(INFLATION)=='ITA',]) /3



#for(i in -10:10){
#	n = neurocreation + i
#	INFLATION[rownames(INFLATION)=='EUR',n] = (INFLATION[rownames(INFLATION)=='EUR',n-12] + INFLATION[rownames(INFLATION)=='EUR',n] + INFLATION[rownames(INFLATION)=='EUR',n+12] )/3
#}



#plot(INFLATION[rownames(INFLATION)=='EUR',neurocreation+seq(-30,30,by=1)], type='l')



#INFLATION = lastTransformation(INFLATION)


delta = 12; d = dim(INFLATION)[2]
INFLATION = (INFLATION[,(delta+1):d]-INFLATION[,1:(d-delta)])/INFLATION[,(delta+1):d]


INFLATION_MACROBOND = INFLATION*100


###################################################
########### IMPORT DATA INFLATION-IMF #############
###################################################
stringTime = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

inflation = read.csv('data/CPI_IFS_IMF.csv', header = TRUE, skip=0)
err = c(106, 133, 134, 135, 136, 137, 138, 160, 173, 174)
inflation = inflation[-err,]

#L = length(inflation[,1])
#for(i in 1:L){
#	cat(' -- i=', i,'  cs=', inflation[i,1], ' -- \n')
#	BePe::name2iso(inflation[i,1])
#}

rownames(inflation) = BePe::name2iso(inflation[,1])
inflation = inflation[,-c(1,2,3,4,5,1235,1236)]

tt=  format(seq(as.POSIXct("1920-01-01"), as.POSIXct("2022-01-01"), "month"), "%Y-%m-%d")

colnames(inflation) = tt

stringTime = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
inflation = as.matrix(inflation[,stringTime])


INFLATION <- EMPTY

all.sub <- list(inflation)
# for(db in all.sub) Y[rownames(db),colnames(db)] <- db

INFLATION[rownames(inflation),colnames(inflation)] = inflation


#INFLATION = consoMatrix(INFLATION, all.sub)



INFLATION['EUR',] = (INFLATION['DEU',] + INFLATION['FRA',] + INFLATION['ITA',]) /3



#inflation2 = lastTransformation(inflation)
#inflation[,c(1,1010,1200)]


##################################################
########### IMPORT DATA UNEMPLOYMENT #############
##################################################

unempl = read.csv('data/UNEMPL_IFS_IMF.csv', header = TRUE, skip=0)
#err = c(1)
unempl[1,1] = 'Hong Kong'
unempl[21,1] = 'China'
unempl[23,1] = 'Uzbekistan'
unempl[31,1] = 'Armenia'
unempl[32,1] = 'Netherlands'
unempl[36,1] = 'South Korea'
unempl[39,1] = 'Poland'
unempl[45,1] = 'Slovenia'
unempl[47,1] = 'Slovakia'
unempl[48,1] = 'Estonia'
unempl[54,1] = 'Croatia'

unempl = unempl[-c(33),]

#L = length(unempl[,1])
#for(i in 1:L){
#	cat(' -- i=', i,'  cs=', unempl[i,1], ' -- \n')
#	name2iso(unempl[i,1])
#}




rownames(unempl) = name2iso(unempl[,1])
unempl = unempl[,-c(1,2,3,4,5,873,874)]

tt=  format(seq(as.POSIXct("1950-04-01"), as.POSIXct("2022-03-01"), "month"), "%Y-%m-%d")

colnames(unempl) = tt

stringTime = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
unempl = as.matrix(unempl[,stringTime])


UNEMPL <- EMPTY

UNEMPL[rownames(unempl),colnames(unempl)] = unempl


UNEMPL['EUR',] = (UNEMPL['DEU',] + UNEMPL['FRA',] + UNEMPL['ITA',]) /3




###########################################################
########### IMPORT DATA PRODUCTION INDUSTRIAL #############
###########################################################
# IPP = industrial production percentage != indice des prix à la production

ipp = read.csv('data/INDUSTRIALPRODUCTION_IFS_IMF.csv', header = TRUE, skip=0)

ipp[3,1] = 'Slovenia'
ipp[5,1] = 'South Korea'
ipp[15,1] = 'Poland'
ipp[16,1] = 'Netherlands'
ipp[20,1] = 'Estonia'
ipp[22,1] = "Czech Republic"
ipp[34,1] = 'Slovakia'
ipp[45,1] = 'Croatia'
ipp[46,1] = 'Macedonia Republic of'
ipp[47,1] = 'Serbia'

eur = ipp[4,]
ipp = ipp[-c(4),]

#L = length(ipp[,1])
#for(i in 1:L){
#	cat(' -- i=', i,'  cs=', ipp[i,1], ' -- \n')
#	name2iso(ipp[i,1])
#}

rownames(ipp) = name2iso(ipp[,1])
ipp = ipp[,-c(1,2,3,4,5,861,862)]

tt=  format(seq(as.POSIXct("1951-01-01"), as.POSIXct("2022-03-01"), "month"), "%Y-%m-%d")
colnames(ipp) = tt

stringTime = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
ipp = as.matrix(ipp[,stringTime])


IPP <-  EMPTY

IPP[rownames(ipp),colnames(ipp)] = ipp


IPP['EUR',] = (IPP['DEU',] + IPP['FRA',] + IPP['ITA',]) /3


eur = eur[-c(1,2,3,4,5,861,862)]
names(eur) = tt
eur = eur[stringTime]

haveEUR =  format(seq(as.POSIXct("1996-02-01"), as.POSIXct("2018-04-01"), "month"), "%Y-%m-%d")

mix = 0.5*as.numeric(IPP['EUR',haveEUR] + eur[haveEUR])

#rbind( eur[haveEUR], IPP['EUR',haveEUR],  mix )
IPP['EUR',haveEUR] = mix




#### SAVE ####

save(INFLATION, INFLATION_MACROBOND, UNEMPL, IPP, file = "data/dataRegressors2.rdata")





#plot(as.POSIXct(stringTime), INFLATION_MACROBOND['EUR',],type='l', lwd=2)
#lines(as.POSIXct(stringTime),INFLATION['EUR',],col='red', lwd=2)
#grid()





