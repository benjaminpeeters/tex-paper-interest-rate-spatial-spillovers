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

### import BIS data ###

cbpol = read.csv('inputs/shortTermInterestRate/cbpol_1802.csv', header = FALSE, skip=4)
dataBIS = t(cbpol[,2:dim(cbpol)[2]])

colnames(dataBIS) = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-02-01"), "month"), "%Y-%m-%d")

header_cbpol = scan('inputs/shortTermInterestRate/cbpol_1802.csv', nlines = 3, what= character(), sep=",")
header_cbpol = header_cbpol[80:117]
rownames(dataBIS) = header_cbpol


l = countryNameShift(dataBIS)
dataBIS = l[[1]]
rownames(dataBIS)[ l[[2]][1] ] = "HKG"
rownames(dataBIS)[ l[[2]][2] ] = "PRK"
rownames(dataBIS)[ l[[2]][3] ] = "MKD"
rownames(dataBIS)[ l[[2]][4] ] = "RUS"
rownames(dataBIS)[ l[[2]][5] ] = "USA"

### import OECD data ###

DP_LIVE = read.csv('inputs/shortTermInterestRate/OECD/selection_DP_LIVE.csv', header = TRUE)
dataOECD = t(DP_LIVE[,2:dim(DP_LIVE)[2]])

colnames(dataOECD) = format(seq(as.POSIXct("1956-01-01"), as.POSIXct("2018-04-01"), "month"), "%Y-%m-%d")

### import datastream (beginning only) ###

datastreamDB = read.csv('inputs/shortTermInterestRate/datastream/Master IFS Data File v10.csv', header = TRUE, skip=1)
datastreamDB = datastreamDB[2:3312,c(2,3,4,12)]

tt = format(seq(as.POSIXct("1956-01-01"), as.POSIXct("2018-04-01"), "month"), "%Y-%m-%d")
datastream = t(as.matrix(rep(NA, length(tt))))
colnames(datastream) = tt

nameOld = 0; noma = 0;
for(i in 1:dim(datastreamDB)[1]){
	nameNew = name2iso(datastreamDB[i,1])
	if( nameNew != nameOld ){ # new country
		noma = noma +1
		if(noma!=1){
			datastream <- rbind(datastream, rep(NA, length(tt)))# insert a column
		}
		rownames(datastream)[noma] = nameNew
	}
	
	date = paste(as.character(datastreamDB[i,2]), as.character(3*datastreamDB[i,3]), '01', sep='-')
	TT = format(as.POSIXct(date), "%Y-%m-%d")
	
	datastream[ noma, colnames(datastream)==TT] = as.numeric(as.character(datastreamDB[i,4]))
	
	nameOld = nameNew
}


### import Central Banks data ###

mexicoDB = read.csv('inputs/shortTermInterestRate/IRSTCI01MXM156N.csv', header = TRUE)
mexico = t(mexicoDB[,2])
colnames(mexico) = format(seq(as.POSIXct("1975-08-01"), as.POSIXct("2018-08-01"), "month"), "%Y-%m-%d")
mexico = t(as.matrix(mexico[1,1:(ncol(mexico))], nrow=1, ncol= (ncol(mexico))))
rownames(mexico) = "MEX"




#indonesiaDB = read.csv('inputs/shortTermInterestRate/TABEL1_25_indonesia_1990-2003.csv', skip=5, header = TRUE)
#indonesiaDB = indonesiaDB[c(2,9),38:(dim(indonesiaDB)[2]-4)]

#indonesia = mexico*NA
#colnames(indonesia) = format(seq(as.POSIXct("1975-08-01"), as.POSIXct("2018-08-01"), "month"), "%Y-%m-%d")

#indonesia[,208] = as.numeric(as.character(indonesiaDB[2,2]))
#for(i in 6:28){
#	#indonesia[,212:234] = indonesiaDB[2,6:28]
#	indonesia[,206+i] = as.numeric(as.character(indonesiaDB[2,i]))
#}
#for(i in 39:134){
#	indonesia[,207+i] = as.numeric(as.character(indonesiaDB[2,i]))
#}


### import Shadow rates data ###
shadowRates = read.csv('inputs/shortTermInterestRate/shadowRates/us-ea-jp-uk-ssrs-month-end-update.csv', header = FALSE, skip=6)
timeShadow = shadowRates[,1]
shadowRates = shadowRates[,2:5]
colnames(shadowRates) = c("USA", "EUR", "JPN", "GBR")
shadowRates = t(as.matrix(shadowRates))
tt= format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2018-11-01"), "month"), "%Y-%m-%d")
shadowRates = shadowRates[,1:length(tt)]
colnames(shadowRates) = tt
 
#plot(time, Y[rownames(Y)=="USA",], type='l')
#lines(seq(as.POSIXct("1995-01-01"), as.POSIXct("2018-11-01"), "month"), shadowRates[rownames(shadowRates)=="USA",], col='red')

shadowRates = shadowRates[,1:(length(tt)-2) ] #


### import policy rates data from macrobond ###
MacroBondRates = read.csv('inputs/shortTermInterestRate/macrobond/AG_policy_rate_monthly.csv', header = TRUE, skip=3)
MacroBondRates = t(MacroBondRates[,2:dim(MacroBondRates)[2]])
MacroBondRates = MacroBondRates[1:81,]

tt=  format(seq(as.POSIXct("1954-01-01"), as.POSIXct("2018-11-01"), "month"), "%Y-%m-%d")

colnames(MacroBondRates) = tt
rownames(MacroBondRates) = name2iso(rownames(MacroBondRates))

MacroBondRates = MacroBondRates[,1:(length(tt)-2) ] # to update (for harmonization)


### import data for China (FRED) ###
ChinaDB = read.csv('inputs/shortTermInterestRate/INTDSRCNM193N_CHINA.csv', header = TRUE, sep=',')

china = ChinaDB[,2]
china = as.numeric(as.character(china))
china = t(as.matrix(china))
colnames(china) = format(seq(as.POSIXct("1990-03-01"), as.POSIXct("2019-08-01"), "month"), "%Y-%m-%d")

china[is.na(china)] = 3.25
china = t(as.matrix(china[,1:342])) # manage the end
#china = t(as.matrix(china[1,1:(ncol(china))], nrow=1, ncol= (ncol(china))))
rownames(china) = "CHN"



### import credit creation data from macrobond ###
MacroBondCredit = read.csv('inputs/shortTermInterestRate/macrobond/AG_credit_quarterly.csv', header = TRUE, skip=3)
MacroBondCredit = t(MacroBondCredit[,2:dim(MacroBondCredit)[2]])
MacroBondCredit = MacroBondCredit[c(-1, -13, -14, -17, -48),]

MacroBondCreditGrowth = (MacroBondCredit[,2:266]-MacroBondCredit[,1:265])/MacroBondCredit[,2:266]

tt = format(seq(as.POSIXct("1952-04-01"), as.POSIXct("2018-04-01"), "quarter"), "%Y-%m-%d")

colnames(MacroBondCreditGrowth) = tt
rownames(MacroBondCreditGrowth) = name2iso(rownames(MacroBondCreditGrowth))

tt = format(seq(as.POSIXct("1952-01-01"), as.POSIXct("2018-04-01"), "quarter"), "%Y-%m-%d")
colnames(MacroBondCredit) = tt
rownames(MacroBondCredit) = name2iso(rownames(MacroBondCredit))


Ycredit  <- matrix(
	data = rep(NA, dim(countryCode)[1]*length(time)),
	nrow = dim(countryCode)[1], ncol = length(time), byrow = TRUE,
	dimnames = list(countryCode$ISO3, stringTime))


all.sub <- list(MacroBondCredit)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

Ycredit = consoMatrix(Ycredit, all.sub)


lastTransformation <- function(Y)
{
	YY = linearInterpolation(DER(Y))
	Y[rownames(YY),colnames(YY)] <- YY
	return(Y)
}

Ycredit = lastTransformation(Ycredit)

delta = 12; d = dim(Ycredit)[2]
Ycredit = (Ycredit[,(delta+1):d]-Ycredit[,1:(d-delta)])/Ycredit[,(delta+1):d]

########################################
########### NEW DATASET 2021 ###########
########################################


#####################################
########### CONSOLIDATION ###########
#####################################

if(database == 'consolidated'){
	Y <- matrix(
		data = rep(NA, dim(countryCode)[1]*length(time)),
		nrow = dim(countryCode)[1], ncol = length(time), byrow = TRUE,
		dimnames = list(countryCode$ISO3, stringTime))
    
	all.sub <- list(china, mexico, dataBIS, MacroBondRates, dataOECD, datastream)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

	Y = consoMatrix(Y, all.sub)
	
	Y[rownames(Y)=="EUR", ] = Y[rownames(Y)=="DEU", ]
	
	Yshadow = Y
	Yshadow[rownames(shadowRates),colnames(shadowRates)] <- shadowRates
	# /!\ Vérifier que les données des différentes bases de données correspondent bien !!! 
	# car cette méthode écrase les valeurs de BIS contenu dans OECD
}



Ybis = dataBIS
Yoecd = dataOECD
Ymacrobond = MacroBondRates

lastTransformation <- function(Y)
{
	
	YY = linearInterpolation(DER(Y))
	Y[rownames(YY),colnames(YY)] <- YY
	return(Y)
}

Y = lastTransformation(Y)
Yshadow = lastTransformation(Yshadow)

#### SAVE ####

#save(Y, Yshadow, Ybis, Yoecd, Ymacrobond, Ycredit, file = "modifiedData/shortTermInterestRate.rdata")



