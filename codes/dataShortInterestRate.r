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
#library(reshape)
library(reshape2)


source("dataParameters.r")
load(file='dataFunctions.rdata')

#####################################
########### IMPORT DATA #############
#####################################

### import BIS data ###

#cbpol = read.csv('inputs/shortTermInterestRate/cbpol_1802.csv', header = FALSE, skip=4)
#dataBIS = t(cbpol[,2:dim(cbpol)[2]])

#colnames(dataBIS) = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-02-01"), "month"), "%Y-%m-%d")

#header_cbpol = scan('inputs/shortTermInterestRate/cbpol_1802.csv', nlines = 3, what= character(), sep=",")
#header_cbpol = header_cbpol[80:117]
#rownames(dataBIS) = header_cbpol


#l = countryNameShift(dataBIS)
#dataBIS = l[[1]]
#rownames(dataBIS)[ l[[2]][1] ] = "HKG"
#rownames(dataBIS)[ l[[2]][2] ] = "PRK"
#rownames(dataBIS)[ l[[2]][3] ] = "MKD"
#rownames(dataBIS)[ l[[2]][4] ] = "RUS"
#rownames(dataBIS)[ l[[2]][5] ] = "USA"

### import OECD data ###

#DP_LIVE = read.csv('inputs/shortTermInterestRate/OECD/selection_DP_LIVE.csv', header = TRUE)
#dataOECD = t(DP_LIVE[,2:dim(DP_LIVE)[2]])

#colnames(dataOECD) = format(seq(as.POSIXct("1956-01-01"), as.POSIXct("2018-04-01"), "month"), "%Y-%m-%d")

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

### BIS new import ###

cbpol2 = read.csv('inputs/shortTermInterestRate/NEWDATA2021/cbpol_2104.csv', header = FALSE, skip=4)
dataBIS2 = t(cbpol2[,2:dim(cbpol2)[2]])

colnames(dataBIS2) = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

header_cbpol = scan('inputs/shortTermInterestRate/NEWDATA2021/cbpol_2104.csv', nlines = 3, what= character(), sep=",")
header_cbpol = header_cbpol[80:117]
rownames(dataBIS2) = header_cbpol

l = countryNameShift(dataBIS2)
dataBIS2 = l[[1]]
rownames(dataBIS2)[ l[[2]][1] ] = "HKG"
rownames(dataBIS2)[ l[[2]][2] ] = "PRK"
rownames(dataBIS2)[ l[[2]][3] ] = "MKD"
rownames(dataBIS2)[ l[[2]][4] ] = "RUS"
rownames(dataBIS2)[ l[[2]][5] ] = "USA"

dataBIS = dataBIS2

dataBIS['IND',dim(dataBIS)[2]] = dataBIS['IND',dim(dataBIS)[2]-1]

####!!!
rownames(dataBIS)[rownames(dataBIS)=='PRK'] = 'KOR'


### OECD ###
# https://data.oecd.org/interest/short-term-interest-rates.htm

DP_LIVE2 = read.csv('inputs/shortTermInterestRate/NEWDATA2021/DP_LIVE_13052021214423592_OECD2021.csv', header = TRUE)
DP_LIVE2 = DP_LIVE2[,c(-2,-3,-4,-8)]
DP_LIVE2 = DP_LIVE2[DP_LIVE2[,2]=='M',]
DP_LIVE2 = DP_LIVE2[,c(-2)]


#reshape(DP_LIVE2, timevar='TIME', idvar= 'LOCATION')

#reshape(DP_LIVE2, timevar='TIME', idvar= 'LOCATION', direction='wide', ids = DP_LIVE2[,1])

dataOECD2 = acast(DP_LIVE2, LOCATION ~ TIME)  # t(DP_LIVE2[,2:dim(DP_LIVE2)[2]])

colnames(dataOECD2) = format(seq(as.POSIXct("1956-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

dataOECD2 =  dataOECD2[-13,] # delete "EA19"
dataOECD = dataOECD2

### shadow rates 1 ###
# https://www.ljkmfa.com/test-test/international-ssrs/

SShadowRates = read.csv('inputs/shortTermInterestRate/NEWDATA2021/International_SSR_estimates_NEW_202104_monthlyEnd.csv', header = TRUE, skip=6)
#SShadowRates = read.csv('inputs/shortTermInterestRate/NEWDATA2021/International_SSR_estimates_NEW_202104_monthlyAverage.csv', header = TRUE, skip=6)
SShadowRates = SShadowRates[- (317:323),]
#rownames(SShadowRates) = format(seq(as.POSIXct("1995-02-01"), as.POSIXct("2021-05-01"), "month"), "%Y-%m-%d")
rownames(SShadowRates) = format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
SShadowRates = t(SShadowRates[,-1]) 
rownames(SShadowRates) = c("USA", "EUR", "JPN", "GBR", "CHE", "CAN", "AUS", "NZL")


shadowRates = SShadowRates

### shadow rates 2 ###
# https://sites.google.com/view/jingcynthiawu/shadow-rates

library('gdata')


shadowRatesECB = read.xls('inputs/shortTermInterestRate/NEWDATA2021/shadowrate_ECB.xls', header=FALSE)
shadowRatesECB = shadowRatesECB[,-1]
names(shadowRatesECB) = format(seq(as.POSIXct("2004-10-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")


shadowRatesUS = read.xls('inputs/shortTermInterestRate/NEWDATA2021/shadowrate_US.xls', header=FALSE)
shadowRatesUS = shadowRatesUS[,-1]
names(shadowRatesUS) = format(seq(as.POSIXct("1990-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")


shadowRatesUK = read.xls('inputs/shortTermInterestRate/NEWDATA2021/shadowrate_UK.xls', header=FALSE)
shadowRatesUK = shadowRatesUK[,-1]
names(shadowRatesUK) = format(seq(as.POSIXct("1990-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")


shadowRatesJingWu <- matrix(
		data = rep(NA, 3*length(stringTime)),
		nrow = 3, ncol = length(stringTime), byrow = TRUE,
		dimnames = list(c("EUR", "USA", "GBR"), stringTime))

shadowRatesJingWu['EUR',names(shadowRatesECB)] = shadowRatesECB
shadowRatesJingWu['USA',names(shadowRatesUS)] = shadowRatesUS
shadowRatesJingWu['GBR',names(shadowRatesUK)] = shadowRatesUK


#cc = c("EUR", "USA", "GBR")[2]
#plot(as.POSIXct(colnames(shadowRatesJingWu)), shadowRatesJingWu[cc,])
#lines(as.POSIXct(colnames(shadowRates)), shadowRates[cc,], col='red')
#lines(as.POSIXct(colnames(dataBIS)), dataBIS[cc,], col='green')
#grid()


##### COUNTRY SPECIFIC #####

# ALGERIA
timeDZA = format(seq(as.POSIXct("1963-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

DZA = rep(NA, length(timeDZA))
names(DZA) = timeDZA

DZA[1:109] = 3.75
DZA[110:286] = 2.75
DZA[287:317] = 5
DZA[318:329] = 7
DZA[330:346] = 10.5
DZA[347:376] = 11.5
DZA[377:392] = 15
DZA[393:404] = 14
DZA[405:412] = 13
DZA[413:414] = 12.5
DZA[415:419] = 12
DZA[420:422] = 11
DZA[423:441] = 9.5
DZA[442:445] = 8.5
DZA[446:454] = 7.5
DZA[455:469] = 6
DZA[470:486] = 5.5
DZA[487:495] = 4.5
DZA[496:645] = 4
DZA[646:653] = 3.5
DZA[654:687] = 3.75
DZA[688] = 3.25
DZA[689:length(DZA)] = 3


DZA = t(as.matrix(DZA))
rownames(DZA) = "DZA"

#sum((1:length(timeDZA))*(timeDZA == '2020-04-01'))

# SINGAPORE
SGP = read.csv('inputs/shortTermInterestRate/NEWDATA2021/SGPInterestRates.csv', header = TRUE, skip=4)
#SGP = SGP[,-5]
colnames(SGP) = c('Year', "Month", "Day", "interbankOvernight", "OvernightAverage", "sgsRepoOvernight")
month = SGP$Month
MM = month == "Apr" | month == "Aug" | month == "Dec" | month == "Feb" | month == "Jan" | month == "Jul" | month == "Jun" | month == "Mar" | month == "May" | month == "Nov" | month == "Oct" | month == "Sep"
SGP = SGP[MM,]
SGP[,4] = as.numeric(as.character(SGP[,4]) )
SGP[,5] = as.numeric(as.character(SGP[,5]) )
SGP[,6] = as.numeric(as.character(SGP[,6]) )

SGP[!is.na(SGP[,5]),4] = SGP[!is.na(SGP[,5]),5]
SGP = SGP[-dim(SGP)[1],-c(1,2,3, 5,6)]


SGP = t(as.matrix(as.numeric(as.character(SGP) )))
colnames(SGP) = format(seq(as.POSIXct("1987-07-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
rownames(SGP) = "SGP"

#BANGLADESH
#https://www.bb.org.bd/econdata/intrate.php

timeBGD = format(seq(as.POSIXct("2019-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
BGD = rep(NA, length(timeBGD))
BGD[1:18] = 5
BGD[19:28] = 4

BGD = t(as.matrix(BGD))
colnames(BGD) = timeBGD
rownames(BGD) = "BGD"

#PAK
#https://www.sbp.org.pk/ecodata/index2.asp

timePAK = format(seq(as.POSIXct("1991-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
PAK = rep(NA, length(timePAK))
PAK = t(as.matrix(PAK))
colnames(PAK) = timePAK
rownames(PAK) = "PAK"

from <- function(D,t,value){
	time = colnames(D)
	timeModif = cumsum(time==t)*seq(dim(D)[2])
	D[,timeModif] = value
	return(D)
}

PAK = from(PAK, '1991-02-01', 10)
PAK = from(PAK, '1991-03-01', 12)
PAK = from(PAK, '1991-10-01', 13)
PAK = from(PAK, '1992-01-01', 14)
PAK = from(PAK, '1992-12-01', 15)
PAK = from(PAK, '1993-08-01', 17)
PAK = from(PAK, '1994-03-01', 15)
PAK = from(PAK, '1995-02-01', 15.5)
PAK = from(PAK, '1995-10-01', 16.5)
PAK = from(PAK, '1995-12-01', 17)
PAK = from(PAK, '1996-10-01', 20)
PAK = from(PAK, '1997-06-01', 19)
PAK = from(PAK, '1997-07-01', 18.5)
PAK = from(PAK, '1997-10-01', 18)
PAK = from(PAK, '1998-07-01', 16.5)
PAK = from(PAK, '1999-03-01', 15.5)
PAK = from(PAK, '1999-04-01', 14)
PAK = from(PAK, '1999-05-01', 13)
PAK = from(PAK, '2000-01-01', 11)
PAK = from(PAK, '2000-09-01', 12)
PAK = from(PAK, '2000-10-01', 13)
PAK = from(PAK, '2001-06-01', 14)
PAK = from(PAK, '2001-07-01', 13)
PAK = from(PAK, '2001-08-01', 12)
PAK = from(PAK, '2001-10-01', 10)
PAK = from(PAK, '2002-01-01', 9)
PAK = from(PAK, '2002-11-01', 7.5)
PAK = from(PAK, '2005-04-01', 9)
PAK = from(PAK, '2006-07-01', 9.5)
PAK = from(PAK, '2007-08-01', 10)
PAK = from(PAK, '2008-02-01', 10.5)
PAK = from(PAK, '2008-05-01', 12)
PAK = from(PAK, '2008-07-01', 13)
PAK = from(PAK, '2008-11-01', 15)
PAK = from(PAK, '2009-04-01', 14)
PAK = from(PAK, '2009-08-01', 13)
PAK = from(PAK, '2009-11-01', 12.5)
PAK = from(PAK, '2010-08-01', 13)
PAK = from(PAK, '2010-09-01', 13.5)
PAK = from(PAK, '2010-11-01', 14)
PAK = from(PAK, '2011-08-01', 13.5)
PAK = from(PAK, '2011-10-01', 12)
PAK = from(PAK, '2012-08-01', 10.5)
PAK = from(PAK, '2012-10-01', 10)
PAK = from(PAK, '2012-12-01', 9.5)
PAK = from(PAK, '2013-02-01', 9.5)

PAK = from(PAK, '2013-06-01', 9)
PAK = from(PAK, '2013-09-01', 9.5)
PAK = from(PAK, '2013-11-01', 10)
PAK = from(PAK, '2014-11-01', 9.5)
PAK = from(PAK, '2015-01-01', 8.5)
PAK = from(PAK, '2015-03-01', 8)

PAK = PAK - 1 # convert from reverse repo to target rate estimate

PAK = from(PAK, '2015-05-01', 6.5)
PAK = from(PAK, '2015-09-01', 6)
PAK = from(PAK, '2016-05-01', 5.75)
PAK = from(PAK, '2018-01-01', 6)
PAK = from(PAK, '2018-05-01', 6.5)
PAK = from(PAK, '2018-07-01', 7.5)
PAK = from(PAK, '2018-10-01', 8.5)
PAK = from(PAK, '2018-12-01', 10)
PAK = from(PAK, '2019-02-01', 10.25)
PAK = from(PAK, '2019-04-01', 10.75)
PAK = from(PAK, '2019-05-01', 12.25)
PAK = from(PAK, '2019-07-01', 13.25)
PAK = from(PAK, '2020-03-01', 12.5)
PAK = from(PAK, '2020-03-01', 11)
PAK = from(PAK, '2020-04-01', 9)
PAK = from(PAK, '2020-05-01', 8)
PAK = from(PAK, '2020-06-01', 7)


# UKRAINE
# https://countryeconomy.com/key-rates/ukraine
# https://tradingeconomics.com/ukraine/interest-rate

timeUKR = format(seq(as.POSIXct("1992-06-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
UKR = rep(NA, length(timeUKR))
UKR = t(as.matrix(UKR))
colnames(UKR) = timeUKR
rownames(UKR) = "UKR"



UKR = from(UKR, '1992-06-01', 30)
UKR = from(UKR, '1992-11-01', 80)
UKR = from(UKR, '1993-02-01', 100)
UKR = from(UKR, '1993-04-01', 240)
UKR = from(UKR, '1994-07-01', 175)
#

UKR = from(UKR, '1994-08-01', 140)
UKR = from(UKR, '1994-10-01', 300)
UKR = from(UKR, '1994-12-01', 252)
UKR = from(UKR, '1995-03-01', 204)
UKR = from(UKR, '1995-03-01', 170)
UKR = from(UKR, '1995-04-01', 150)
UKR = from(UKR, '1995-05-01', 96)
UKR = from(UKR, '1995-06-01', 75)
UKR = from(UKR, '1995-07-01', 60)
UKR = from(UKR, '1995-08-01', 70)
UKR = from(UKR, '1995-10-01', 95)
UKR = from(UKR, '1995-12-01', 110)
UKR = from(UKR, '1996-01-01', 105)
UKR = from(UKR, '1996-03-01', 90)
UKR = from(UKR, '1996-04-01', 70)
UKR = from(UKR, '1996-05-01', 63)
UKR = from(UKR, '1996-06-01', 50)
UKR = from(UKR, '1996-07-01', 40)
UKR = from(UKR, '1997-01-01', 35)
UKR = from(UKR, '1997-03-01', 25)
UKR = from(UKR, '1997-05-01', 21)
UKR = from(UKR, '1997-07-01', 18)
UKR = from(UKR, '1997-08-01', 16)
UKR = from(UKR, '1997-11-01', 35)
UKR = from(UKR, '1998-02-01', 44)
UKR = from(UKR, '1998-03-01', 41)
UKR = from(UKR, '1998-05-01', 51)
UKR = from(UKR, '1998-07-01', 82)
UKR = from(UKR, '1998-12-01', 60)
UKR = from(UKR, '1999-04-01', 50)
UKR = from(UKR, '1999-05-01', 45)
UKR = from(UKR, '2000-02-01', 35)
UKR = from(UKR, '2000-03-01', 32)
UKR = from(UKR, '2000-04-01', 29)
UKR = from(UKR, '2000-08-01', 27)
UKR = from(UKR, '2001-03-01', 25)
UKR = from(UKR, '2001-04-01', 21)
UKR = from(UKR, '2001-06-01', 19)
UKR = from(UKR, '2001-08-01', 17)
UKR = from(UKR, '2001-09-01', 15)
UKR = from(UKR, '2001-12-01', 12.5)
UKR = from(UKR, '2002-03-01', 11.5)
UKR = from(UKR, '2002-04-01', 10)
UKR = from(UKR, '2002-07-01', 8)
UKR = from(UKR, '2002-12-01', 7)
UKR = from(UKR, '2004-06-01', 7.5)
UKR = from(UKR, '2004-10-01', 8)
UKR = from(UKR, '2004-11-01', 9)
UKR = from(UKR, '2005-08-01', 9.5)
UKR = from(UKR, '2006-06-01', 8.5)
UKR = from(UKR, '2007-06-01', 8)
UKR = from(UKR, '2008-01-01', 10)
UKR = from(UKR, '2008-04-01', 12)
UKR = from(UKR, '2009-06-01', 11)
UKR = from(UKR, '2009-08-01', 10.25)
UKR = from(UKR, '2010-06-01', 9.5)
UKR = from(UKR, '2010-07-01', 8.5)
UKR = from(UKR, '2010-08-01', 7.75)
UKR = from(UKR, '2012-03-01', 7.5)
UKR = from(UKR, '2013-06-01', 7)
UKR = from(UKR, '2013-08-01', 6.5)
UKR = from(UKR, '2014-04-01', 9.5)
UKR = from(UKR, '2014-07-01', 12.5)
UKR = from(UKR, '2014-11-01', 14)
UKR = from(UKR, '2015-02-01', 19.5)
UKR = from(UKR, '2015-03-01', 30)
UKR = from(UKR, '2015-08-01', 27)
UKR = from(UKR, '2015-09-01', 22)
UKR = from(UKR, '2016-04-01', 19)
UKR = from(UKR, '2016-05-01', 18)
UKR = from(UKR, '2016-06-01', 16.5)
UKR = from(UKR, '2016-07-01', 15.5)
UKR = from(UKR, '2016-09-01', 15)
UKR = from(UKR, '2016-10-01', 14)
UKR = from(UKR, '2017-04-01', 13)
UKR = from(UKR, '2017-05-01', 12.5)
UKR = from(UKR, '2017-10-01', 13.5)
UKR = from(UKR, '2017-12-01', 14.5)
UKR = from(UKR, '2018-01-01', 16)
UKR = from(UKR, '2018-03-01', 17)
UKR = from(UKR, '2018-07-01', 17.5)
UKR = from(UKR, '2018-09-01', 18)
UKR = from(UKR, '2019-04-01', 17.5)
UKR = from(UKR, '2019-07-01', 17)
UKR = from(UKR, '2019-09-01', 16.5)
UKR = from(UKR, '2019-10-01', 15.5)
UKR = from(UKR, '2019-12-01', 13.5)
UKR = from(UKR, '2020-01-01', 11)
UKR = from(UKR, '2020-03-01', 10)
UKR = from(UKR, '2020-04-01', 8)
UKR = from(UKR, '2020-06-01', 6)
UKR = from(UKR, '2021-03-01', 6.5)
UKR = from(UKR, '2021-04-01', 7.5)



# IRAN
# https://tradingeconomics.com/iran/interest-rate


timeIRN = format(seq(as.POSIXct("1973-07-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
IRN = rep(NA, length(timeIRN))
IRN = t(as.matrix(IRN))
colnames(IRN) = timeIRN
rownames(IRN) = "IRN"



IRN = from(IRN, '1973-07-01', 11)
IRN = from(IRN, '1977-12-01', 12)
IRN = from(IRN, '1979-12-01', 10)
IRN = from(IRN, '1984-12-01', 12)
IRN = from(IRN, '1990-12-01', 13)
IRN = from(IRN, '1993-12-01', 18)
IRN = from(IRN, '1995-12-01', 19)
IRN = from(IRN, '2001-12-01', 18)
IRN = from(IRN, '2002-06-01', 17)
IRN = from(IRN, '2003-03-01', 16)
IRN = from(IRN, '2004-03-01', 15)
IRN = from(IRN, '2004-03-01', 16)
IRN = from(IRN, '2006-01-01', 14)
IRN = from(IRN, '2007-04-01', 12)
IRN = from(IRN, '2010-12-01', 14)
IRN = from(IRN, '2011-11-01', 15)
IRN = from(IRN, '2014-06-01', 22)
IRN = from(IRN, '2015-04-01', 21)
IRN = from(IRN, '2015-12-01', 20)
IRN = from(IRN, '2016-08-01', 18)



# ECUADOR
# 1 - https://www.bce.fin.ec/en/index.php/component/k2/item/17-monetary-and-financial-statistics
# 2- https://tradingeconomics.com/ecuador/interest-rate

timeECU = format(seq(as.POSIXct("1970-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
ECU = rep(NA, length(timeECU))
ECU = t(as.matrix(ECU))
colnames(ECU) = timeECU
rownames(ECU) = "ECU"
timeDoubleECU = seq(1970, 2021.33333333333333333333, by=0.083333333333333333333333) # + 0.083333333333333333333

# from 2-
ecuAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/ecuadorDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeECU)){
	
	i = which.min(abs(timeDoubleECU[t] - ecuAutomeris$V1))
	ECU[t] = ecuAutomeris$V2[i]
	
}
ECU = ECU - 0.025


# from 1-
ECU = from(ECU, '2014-09-01', 8.16)
ECU = from(ECU, '2014-10-01', 7.86)
ECU = from(ECU, '2014-11-01', 8.34)
ECU = from(ECU, '2014-12-01', 8.13)
ECU = from(ECU, '2015-01-01', 8.19)
ECU = from(ECU, '2015-02-01', 7.84)
ECU = from(ECU, '2015-03-01', 7.41)
ECU = from(ECU, '2015-04-01', 7.31)
ECU = from(ECU, '2015-05-01', 8.09)
ECU = from(ECU, '2015-06-01', 8.45)
ECU = from(ECU, '2015-07-01', 8.7)
ECU = from(ECU, '2015-08-01', 8.54)
ECU = from(ECU, '2015-09-01', 8.06)
ECU = from(ECU, '2015-10-01', 9.11)
ECU = from(ECU, '2015-11-01', 9.22)
ECU = from(ECU, '2015-12-01', 9.12)
ECU = from(ECU, '2016-01-01', 9.15)
ECU = from(ECU, '2016-02-01', 8.88)
ECU = from(ECU, '2016-03-01', 8.86)
ECU = from(ECU, '2016-04-01', 9.03)
ECU = from(ECU, '2016-05-01', 8.89)
ECU = from(ECU, '2016-06-01', 8.66)
ECU = from(ECU, '2016-07-01', 8.67)
ECU = from(ECU, '2016-08-01', 8.21)
ECU = from(ECU, '2016-09-01', 8.78)
ECU = from(ECU, '2016-10-01', 8.71)
ECU = from(ECU, '2016-11-01', 8.38)
ECU = from(ECU, '2016-12-01', 8.1)
ECU = from(ECU, '2017-01-01', 8.02)
ECU = from(ECU, '2017-02-01', 8.25)
ECU = from(ECU, '2017-03-01', 8.14)
ECU = from(ECU, '2017-04-01', 8.13)
ECU = from(ECU, '2017-05-01', 7.37)
ECU = from(ECU, '2017-06-01', 7.72)
ECU = from(ECU, '2017-07-01', 8.15)
ECU = from(ECU, '2017-08-01', 7.58)
ECU = from(ECU, '2017-09-01', 8.19)
ECU = from(ECU, '2017-10-01', 7.86)
ECU = from(ECU, '2017-11-01', 7.79)
ECU = from(ECU, '2017-12-01', 7.83)
ECU = from(ECU, '2018-01-01', 7.72)
ECU = from(ECU, '2018-02-01', 7.41)
ECU = from(ECU, '2018-03-01', 7.26)
ECU = from(ECU, '2018-04-01', 7.63)
ECU = from(ECU, '2018-05-01', 6.67)
ECU = from(ECU, '2018-06-01', 7.33)
ECU = from(ECU, '2018-07-01', 7.48)
ECU = from(ECU, '2018-08-01', 7.63)
ECU = from(ECU, '2018-09-01', 8.01)
ECU = from(ECU, '2018-10-01', 8.34)
ECU = from(ECU, '2018-11-01', 8.47)
ECU = from(ECU, '2018-12-01', 8.69)
ECU = from(ECU, '2019-01-01', 7.99)
ECU = from(ECU, '2019-02-01', 8.82)
ECU = from(ECU, '2019-03-01', 8.75)
ECU = from(ECU, '2019-04-01', 8.62)
ECU = from(ECU, '2019-05-01', 8.62)
ECU = from(ECU, '2019-06-01', 8.02)
ECU = from(ECU, '2019-07-01', 8.26)
ECU = from(ECU, '2019-08-01', 8.74)
ECU = from(ECU, '2019-09-01', 8.65)
ECU = from(ECU, '2019-10-01', 8.79)
ECU = from(ECU, '2019-11-01', 8.68)
ECU = from(ECU, '2019-12-01', 8.78)
ECU = from(ECU, '2020-01-01', 8.68)
ECU = from(ECU, '2020-02-01', 8.81)
ECU = from(ECU, '2020-03-01', 8.77)
ECU = from(ECU, '2020-04-01', 8.4)
ECU = from(ECU, '2020-05-01', 8.98)
ECU = from(ECU, '2020-06-01', 9.10)
ECU = from(ECU, '2020-07-01', 9.12)
ECU = from(ECU, '2020-08-01', 9.03)
ECU = from(ECU, '2020-09-01', 9.02)
ECU = from(ECU, '2020-10-01', 8.96)
ECU = from(ECU, '2020-11-01', 8.83)
ECU = from(ECU, '2020-12-01', 8.5)
ECU = from(ECU, '2021-01-01', 8.58)
ECU = from(ECU, '2021-02-01', 8.38)
ECU = from(ECU, '2021-03-01', 8.12)
ECU = from(ECU, '2021-04-01', 8.28)
ECU = from(ECU, '2021-05-01', 9.33)



# BELIZE
# 1 - https://tradingeconomics.com/belize/interest-rate

timeBLZ = format(seq(as.POSIXct("2010-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
BLZ = rep(NA, length(timeBLZ))
BLZ = t(as.matrix(BLZ))
colnames(BLZ) = timeBLZ
rownames(BLZ) = "BLZ"
timeDoubleBLZ = seq(2010, 2021.33333333333333333333, by=0.083333333333333333333333) # + 0.083333333333333333333

# from 2-
blzAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/belizeDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeBLZ)){
	
	i = which.min(abs(timeDoubleBLZ[t] - blzAutomeris$V1))
	BLZ[t] = blzAutomeris$V2[i]
	
}

BLZ = BLZ - 0.004939


# UZBEKISTAN
# 1 - https://tradingeconomics.com/uzbekistan/interest-rate

timeUZB = format(seq(as.POSIXct("1994-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
UZB = rep(NA, length(timeUZB))
UZB = t(as.matrix(UZB))
colnames(UZB) = timeUZB
rownames(UZB) = "UZB"
timeDoubleUZB = seq(1994, 2021.33333333333333333333, by=0.083333333333333333333333) # + 0.083333333333333333333

uzbAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/uzbDatasetAutomeris.csv', header = FALSE, skip=0)

UZB = from(UZB, '1994-01-01', 150)
for(t in 1:length(timeUZB)){
	
	i = which.min(abs(timeDoubleUZB[t] - uzbAutomeris$V1))
	UZB[t] = uzbAutomeris$V2[i]
	
}

# BELARUS
# 1 - https://tradingeconomics.com/belarus/interest-rate

timeBLR = format(seq(as.POSIXct("1991-06-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
BLR = rep(NA, length(timeBLR))
BLR = t(as.matrix(BLR))
colnames(BLR) = timeBLR
rownames(BLR) = "BLR"

timeDoubleBLR = seq(1991.5, 2021.33333333333333333333, by=0.083333333333333333333333) 
blrAutomeris_1 = read.csv('inputs/shortTermInterestRate/NEWDATA2021/belarusDatasetAutomeris_1.csv', header = FALSE, skip=0)

for(t in 1:length(timeBLR)){
	
	i = which.min(abs(timeDoubleBLR[t] - blrAutomeris_1$V1))
	BLR[t] = blrAutomeris_1$V2[i]
	
}

timeDoubleBLR = seq(2001.5, 2021.33333333333333333333, by=0.083333333333333333333333) 
blrAutomeris_2 = read.csv('inputs/shortTermInterestRate/NEWDATA2021/belarusDatasetAutomeris_2.csv', header = FALSE, skip=0)

for(t in 1:length(timeDoubleBLR) ){
	tbis = t + (length(timeBLR) - length(timeDoubleBLR))
	i = which.min(abs(timeDoubleBLR[t] - blrAutomeris_2$V1))
	BLR[tbis] = blrAutomeris_2$V2[i]
#	print(t)
#	print(tbis)
#	print('--- \n')
}



# GHANA
#https://tradingeconomics.com/ghana/interest-rate
timeGHA = format(seq(as.POSIXct("2018-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
GHA = rep(NA, length(timeGHA))
GHA = t(as.matrix(GHA))
colnames(GHA) = timeGHA
rownames(GHA) = "GHA"
#timeDoubleGHA = seq(2018, 2021.33333333333333333333, by=0.083333333333333333333333) # + 0.083333333333333333333

#ghaAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/ghanaDatasetAutomeris.csv', header = FALSE, skip=0)

#for(t in 1:length(timeGHA)){
	
#	i = which.min(abs(timeDoubleGHA[t] - ghaAutomeris$V1))
#	GHA[t] = ghaAutomeris$V2[i]
	
#}


GHA = from(GHA, '2018-01-01', 20)
GHA = from(GHA, '2018-04-01', 18)
GHA = from(GHA, '2018-06-01', 17)
GHA = from(GHA, '2019-02-01', 16)
GHA = from(GHA, '2020-04-01', 14.5)


# Sierra Leone
#https://tradingeconomics.com/sierra-leone/interest-rate
timeSLE = format(seq(as.POSIXct("2018-08-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
SLE = rep(NA, length(timeSLE))
SLE = t(as.matrix(SLE))
colnames(SLE) = timeSLE
rownames(SLE) = "SLE"

SLE = from(SLE, '2018-08-01', 16.5)
SLE = from(SLE, '2020-03-01', 15)
SLE = from(SLE, '2021-12-01', 14)

# NEPAL
#https://tradingeconomics.com/nepal/interest-rate
timeNPL = format(seq(as.POSIXct("2018-08-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
NPL = rep(NA, length(timeNPL))
NPL = t(as.matrix(NPL))
colnames(NPL) = timeNPL
rownames(NPL) = "NPL"

NPL = from(NPL, '2018-08-01', 6.5)
NPL = from(NPL, '2019-09-01', 6)
NPL = from(NPL, '2020-04-01', 5)


# GAMBIA
#https://tradingeconomics.com/gambia/interest-rate
timeGMB = format(seq(as.POSIXct("2018-06-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
GMB = rep(NA, length(timeGMB))
GMB = t(as.matrix(GMB))
colnames(GMB) = timeGMB
rownames(GMB) = "GMB"

GMB = from(GMB, '2018-06-01', 13.5)
GMB = from(GMB, '2019-03-01', 12.5)
GMB = from(GMB, '2020-03-01', 12)
GMB = from(GMB, '2020-05-01', 10)


# VIETNAM
#https://tradingeconomics.com/vietnam/interest-rate
timeVNM = format(seq(as.POSIXct("2018-05-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
VNM = rep(NA, length(timeVNM))
VNM = t(as.matrix(VNM))
colnames(VNM) = timeVNM
rownames(VNM) = "VNM"

VNM = from(VNM, '2018-05-01', 6.25)
VNM = from(VNM, '2019-09-01', 6)
VNM = from(VNM, '2020-03-01', 5)
VNM = from(VNM, '2020-05-01', 4.5)
VNM = from(VNM, '2020-10-01', 4)

# AZERBAIJAN
#https://tradingeconomics.com/azerbaijan/interest-rate
timeAZE = format(seq(as.POSIXct("2018-06-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
AZE = rep(NA, length(timeAZE))
AZE = t(as.matrix(AZE))
colnames(AZE) = timeAZE
rownames(AZE) = "AZE"

AZE = from(AZE, '2018-06-01', 10)
AZE = from(AZE, '2018-11-01', 9.75)
AZE = from(AZE, '2019-02-01', 9.25)
AZE = from(AZE, '2019-03-01', 9)
AZE = from(AZE, '2019-04-01', 8.75)
AZE = from(AZE, '2019-06-01', 8.5)
AZE = from(AZE, '2019-07-01', 8.25)
AZE = from(AZE, '2019-10-01', 8)
AZE = from(AZE, '2019-11-01', 7.75)
AZE = from(AZE, '2019-12-01', 7.5)
AZE = from(AZE, '2020-02-01', 7.25)
AZE = from(AZE, '2020-07-01', 7.)
AZE = from(AZE, '2020-08-01', 6.75)
AZE = from(AZE, '2020-11-01', 6.5)
AZE = from(AZE, '2020-12-01', 6.25)

# JORDAN
#https://tradingeconomics.com/jordan/interest-rate
#https://www.cbj.gov.jo/Pages/viewpage.aspx?pageID=210
#http://statisticaldb.cbj.gov.jo/?node=ZGlYdE9vRjVvbmc9
timeJOR = format(seq(as.POSIXct("1965-12-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
JOR = rep(NA, length(timeJOR))
JOR = t(as.matrix(JOR))
colnames(JOR) = timeJOR
rownames(JOR) = "JOR"

JOR = from(JOR, '1965-12-01', 5.5)
JOR = from(JOR, '1966-04-01', 5.25)
JOR = from(JOR, '1972-08-01', 5)
JOR = from(JOR, '1976-12-01', 5.5)
JOR = from(JOR, '1979-12-01', 6)
JOR = from(JOR, '1981-09-01', 6.5)
JOR = from(JOR, '1983-09-01', 6.25)
JOR = from(JOR, '1986-11-01', 5.75)
JOR = from(JOR, '1988-09-01', 7)
JOR = from(JOR, '1989-01-01', 8)
JOR = from(JOR, '1989-09-01', 8.5)
JOR = from(JOR, '1997-07-01', 8.25)
JOR = from(JOR, '1997-10-01', 8)
JOR = from(JOR, '1997-12-01', 7.75)
JOR = from(JOR, '1998-08-01', 9)
JOR = from(JOR, '1999-07-01', 8.5)
JOR = from(JOR, '1999-10-01', 8)
JOR = from(JOR, '2000-01-01', 7)
JOR = from(JOR, '2000-08-01', 6.5)
JOR = from(JOR, '2001-02-01', 6)
JOR = from(JOR, '2001-03-01', 5.75)
JOR = from(JOR, '2001-05-01', 5.5)
JOR = from(JOR, '2001-10-01', 5)
JOR = from(JOR, '2002-11-01', 4.5)
JOR = from(JOR, '2003-04-01', 3.25)
JOR = from(JOR, '2003-06-01', 2.5)
JOR = from(JOR, '2004-07-01', 2.75)
JOR = from(JOR, '2004-08-01', 3)
JOR = from(JOR, '2004-09-01', 3.25)
JOR = from(JOR, '2004-11-01', 3.5)
JOR = from(JOR, '2004-12-01', 3.75)
JOR = from(JOR, '2005-02-01', 4)
JOR = from(JOR, '2005-03-01', 4.25)
JOR = from(JOR, '2005-05-01', 4.5)
JOR = from(JOR, '2005-07-01', 4.75)
JOR = from(JOR, '2005-08-01', 5)
JOR = from(JOR, '2005-09-01', 5.5)
JOR = from(JOR, '2005-10-01', 6)
JOR = from(JOR, '2005-11-01', 6.25)
JOR = from(JOR, '2005-12-01', 6.5)
JOR = from(JOR, '2006-02-01', 6.75)
JOR = from(JOR, '2006-04-01', 7)
JOR = from(JOR, '2006-05-01', 7.25)
JOR = from(JOR, '2006-06-01', 7.5)
JOR = from(JOR, '2007-09-01', 7)
JOR = from(JOR, '2008-01-01', 6.75)
JOR = from(JOR, '2008-11-01', 6.25)
JOR = from(JOR, '2009-03-01', 5.75)
JOR = from(JOR, '2009-04-01', 5.25)
JOR = from(JOR, '2009-12-01', 4.75)
JOR = from(JOR, '2010-02-01', 4.25)
JOR = from(JOR, '2011-06-01', 4.5)
JOR = from(JOR, '2012-02-01', 5)
JOR = from(JOR, '2013-08-01', 4.75)
JOR = from(JOR, '2013-10-01', 4.5)
JOR = from(JOR, '2014-01-01', 4.25)
JOR = from(JOR, '2014-02-01', 4)
JOR = from(JOR, '2015-07-01', 3.75)
#JOR = from(JOR, '2017-02-01', 4.25)
JOR = from(JOR, '2017-03-01', 4.5)
JOR = from(JOR, '2017-06-01', 4.75)
JOR = from(JOR, '2017-12-01', 5)
JOR = from(JOR, '2018-03-01', 5.25)
JOR = from(JOR, '2018-10-01', 5.5)
JOR = from(JOR, '2018-12-01', 5.75)
JOR = from(JOR, '2019-08-01', 5.5)
JOR = from(JOR, '2019-09-01', 5.25)
JOR = from(JOR, '2019-10-01', 5)
JOR = from(JOR, '2020-03-01', 3.5)


# shift from Re – Discount Rate to CBJ Main Rate
JOR = JOR - 1


# TUNISIA
# https://www.bct.gov.tn/bct/siteprod/tableau_statistique_a.jsp?params=PL203105&la=an
# after 2007: https://tradingeconomics.com/tunisia/interest-rate

timeTUN = format(seq(as.POSIXct("1987-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
TUN = rep(NA, length(timeTUN))
TUN = t(as.matrix(TUN))
colnames(TUN) = timeTUN
rownames(TUN) = "TUN"

TUN = read.csv('inputs/shortTermInterestRate/NEWDATA2021/BCT_statistqueTUNISIA.csv', header = TRUE, skip=3)
rownames(TUN) = 1987:2021
TUN = TUN[,-1]
TUN = melt(t(TUN))
TUN = t(as.matrix(TUN[,-c(1,2)]))
TUN = t(as.matrix(TUN[,-((dim(TUN)[2]-7):dim(TUN)[2])]))
colnames(TUN) = timeTUN
rownames(TUN) = 'TUN'


# KAZAHKSTAN
#https://tradingeconomics.com/kazakhstan/interest-rate
# https://www.nationalbank.kz/en/page/stavka-refinansirovaniya-nbk

timeKAZ = format(seq(as.POSIXct("1992-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
KAZ = rep(NA, length(timeKAZ))
KAZ = t(as.matrix(KAZ))
colnames(KAZ) = timeKAZ
rownames(KAZ) = "KAZ"

# base rate
KAZ = from(KAZ, '1992-01-01', 25)
KAZ = from(KAZ, '1992-06-01', 65)
KAZ = from(KAZ, '1993-08-01', 140)
KAZ = from(KAZ, '1993-09-01', 170)
KAZ = from(KAZ, '1993-12-01', 240)
KAZ = from(KAZ, '1994-01-01', 270)
KAZ = from(KAZ, '1994-03-01', 300)
KAZ = from(KAZ, '1994-09-01', 270)
KAZ = from(KAZ, '1994-11-01', 250)
KAZ = from(KAZ, '1994-12-01', 230)
# 1month
KAZ = from(KAZ, '1995-01-01', 152)
KAZ = from(KAZ, '1995-02-01', 141)
KAZ = from(KAZ, '1995-03-01', 130)
KAZ = from(KAZ, '1995-03-01', 117)
KAZ = from(KAZ, '1995-04-01', 98)
KAZ = from(KAZ, '1995-05-01', 80)
KAZ = from(KAZ, '1995-06-01', 65)
# base rate
KAZ = from(KAZ, '1995-07-01', 55)
KAZ = from(KAZ, '1995-09-01', 45)
KAZ = from(KAZ, '1995-11-01', 52.5)
KAZ = from(KAZ, '1996-01-01', 59)
KAZ = from(KAZ, '1996-02-01', 50)
KAZ = from(KAZ, '1996-03-01', 44)
KAZ = from(KAZ, '1996-04-01', 40)
KAZ = from(KAZ, '1996-06-01', 36)
KAZ = from(KAZ, '1996-07-01', 32)
KAZ = from(KAZ, '1996-09-01', 30)
KAZ = from(KAZ, '1996-09-01', 32)
KAZ = from(KAZ, '1996-10-01', 35)
KAZ = from(KAZ, '1997-05-01', 30)
KAZ = from(KAZ, '1997-06-01', 24)
KAZ = from(KAZ, '1997-07-01', 21)
KAZ = from(KAZ, '1997-10-01', 18.5)
KAZ = from(KAZ, '1998-08-01', 20.5)
KAZ = from(KAZ, '1998-11-01', 25)
KAZ = from(KAZ, '1999-07-01', 22)
KAZ = from(KAZ, '1999-08-01', 20)
KAZ = from(KAZ, '1999-11-01', 18)
KAZ = from(KAZ, '2000-03-01', 16)
KAZ = from(KAZ, '2000-06-01', 14)
KAZ = from(KAZ, '2001-02-01', 12.5)
KAZ = from(KAZ, '2001-06-01', 12)
KAZ = from(KAZ, '2001-09-01', 11)
KAZ = from(KAZ, '2001-11-01', 9)
KAZ = from(KAZ, '2002-03-01', 8)
KAZ = from(KAZ, '2002-11-01', 7.5)
KAZ = from(KAZ, '2003-07-01', 7)
KAZ = from(KAZ, '2005-02-01', 7.5)
KAZ = from(KAZ, '2005-07-01', 8)
KAZ = from(KAZ, '2006-04-01', 8.5)
KAZ = from(KAZ, '2006-07-01', 9)
KAZ = from(KAZ, '2007-12-01', 11)
KAZ = from(KAZ, '2008-07-01', 10.5)
KAZ = from(KAZ, '2009-01-01', 10)
KAZ = from(KAZ, '2009-02-01', 9.5)
KAZ = from(KAZ, '2009-05-01', 9)
KAZ = from(KAZ, '2009-06-01', 8.5)
KAZ = from(KAZ, '2009-07-01', 8)
KAZ = from(KAZ, '2009-08-01', 7.5)
KAZ = from(KAZ, '2009-09-01', 7)
KAZ = from(KAZ, '2011-03-01', 7.5)
KAZ = from(KAZ, '2012-02-01', 7)
KAZ = from(KAZ, '2012-04-01', 6.5)
KAZ = from(KAZ, '2012-06-01', 6)
KAZ = from(KAZ, '2012-08-01', 5.5)
KAZ = from(KAZ, '2017-04-01', 11)
KAZ = from(KAZ, '2017-06-01', 10.5)
KAZ = from(KAZ, '2017-08-01', 10.25)
KAZ = from(KAZ, '2018-01-01', 9.75)
KAZ = from(KAZ, '2018-03-01', 9.5)
KAZ = from(KAZ, '2018-04-01', 9.25)
KAZ = from(KAZ, '2018-06-01', 9)
KAZ = from(KAZ, '2018-10-01', 9.25)
KAZ = from(KAZ, '2019-04-01', 9)
KAZ = from(KAZ, '2019-09-01', 9.25)
KAZ = from(KAZ, '2020-03-01', 12)
KAZ = from(KAZ, '2020-04-01', 9.5)
KAZ = from(KAZ, '2020-07-01', 9)

# MOROCCO
# https://tradingeconomics.com/morocco/interest-rate

timeMAR = format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
MAR = rep(NA, length(timeMAR))
MAR = t(as.matrix(MAR))
colnames(MAR) = timeMAR
rownames(MAR) = "MAR"

MAR = from(MAR, '1995-01-01', 7)
MAR = from(MAR, '1996-11-01', 6.5)
MAR = from(MAR, '1998-02-01', 6)
MAR = from(MAR, '1999-03-01', 5.5)
MAR = from(MAR, '1999-09-01', 5)
MAR = from(MAR, '2001-03-01', 4.75)
MAR = from(MAR, '2001-11-01', 4.25)
MAR = from(MAR, '2002-03-01', 3.75)
MAR = from(MAR, '2002-12-01', 3.25)
MAR = from(MAR, '2008-09-01', 3.5)
MAR = from(MAR, '2009-03-01', 3.25)
MAR = from(MAR, '2012-02-01', 3)
MAR = from(MAR, '2014-09-01', 2.75)
MAR = from(MAR, '2014-12-01', 2.5)
MAR = from(MAR, '2016-03-01', 2.25)
MAR = from(MAR, '2020-03-01', 2.)
MAR = from(MAR, '2020-06-01', 1.5)

# MAURITANIA
# https://tradingeconomics.com/mauritania/interest-rate

timeMRT = format(seq(as.POSIXct("1964-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
MRT = rep(NA, length(timeMRT))
MRT = t(as.matrix(MRT))
colnames(MRT) = timeMRT
rownames(MRT) = "MRT"

MRT = from(MRT, '1964-01-01', 3.5)
MRT = from(MRT, '1972-02-01', 5.5)
MRT = from(MRT, '1975-08-01', 5)
MRT = from(MRT, '1980-09-01', 6)
MRT = from(MRT, '1985-10-01', 6.5)
MRT = from(MRT, '1989-02-01', 7)
MRT = from(MRT, '1992-11-01', 10)
MRT = from(MRT, '1993-07-01', 11)
MRT = from(MRT, '1998-07-01', 18)
MRT = from(MRT, '2000-05-01', 16)
MRT = from(MRT, '2000-07-01', 13)
MRT = from(MRT, '2001-11-01', 11)
MRT = from(MRT, '2005-04-01', 13)
MRT = from(MRT, '2005-11-01', 14)
MRT = from(MRT, '2007-11-01', 12)
MRT = from(MRT, '2009-12-01', 9)
MRT = from(MRT, '2018-11-01', 6.5)
MRT = from(MRT, '2020-03-01', 5)




# Saudi Arabia
#https://tradingeconomics.com/saudi-arabia/interest-rate

timeSAU = format(seq(as.POSIXct("1992-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
SAU = rep(NA, length(timeSAU))
SAU = t(as.matrix(SAU))
colnames(SAU) = timeSAU
rownames(SAU) = "SAU"

timeDoubleSAU = seq(1992.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
sauAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/sauDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeSAU)){
	i = which.min(abs(timeDoubleSAU[t] - sauAutomeris$V1))
	SAU[t] = sauAutomeris$V2[i]
}


repoRateSAU = read.csv('inputs/shortTermInterestRate/NEWDATA2021/saudiArabiaRepoRate.csv', header = FALSE, skip=0, sep='\t')
repoRateSAU = repoRateSAU[,3]
names(repoRateSAU) = format(seq(as.POSIXct("2007-01-01"), as.POSIXct("2021-3-01"), "month"), "%Y-%m-%d")


SAU[,181:(dim(SAU)[2]-1)] = repoRateSAU
SAU[,dim(SAU)[2]] = 1

# ARGENTINA
# https://tradingeconomics.com/argentina/interest-rate
#http://www.bcra.gob.ar/PublicacionesEstadisticas/Cuadros_estandarizados_series_estadisticas_i.asp?prevPage=stat
timeARG = format(seq(as.POSIXct("1979-01-01"), as.POSIXct("1991-07-01"), "month"), "%Y-%m-%d")
ARG = rep(NA, length(timeARG))
ARG = t(as.matrix(ARG))
colnames(ARG) = timeARG
rownames(ARG) = "ARG"

timeDoubleARG = seq(1979.0, 1991.5, by=0.083333333333333333333333) 
argAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/argDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeARG)){
	i = which.min(abs(timeDoubleARG[t] - argAutomeris$V1))
	ARG[t] = argAutomeris$V2[i]
}


# Yemen
# https://tradingeconomics.com/yemen/interest-rate
timeYEM = format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
YEM = rep(NA, length(timeYEM))
YEM = t(as.matrix(YEM))
colnames(YEM) = timeYEM
rownames(YEM) = "YEM"

timeDoubleYEM = seq(1995.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
yemAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/yemDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeYEM)){
	i = which.min(abs(timeDoubleYEM[t] - yemAutomeris$V1))
	YEM[t] = yemAutomeris$V2[i]
}

# Lebanon
# https://tradingeconomics.com/lebanon/interest-rate
# https://www.banqueduliban.gov.lb/statistics/download.php


LBN = read.csv('inputs/shortTermInterestRate/NEWDATA2021/RepoRateLebanon.csv', header = TRUE, skip=0)
timeLBN = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

LBN = LBN[-(1:36),]
LBN[is.na(LBN[,3]),3] = LBN[is.na(LBN[,3]),2] + median(LBN[,3]- LBN[,2], na.rm=T)

LBN = c(LBN[,3], 10)
names(LBN) = timeLBN
LBN = t(as.matrix(LBN))
rownames(LBN) = 'LBN'

# El Salvador
#https://www.bcr.gob.sv/bcrsite/?cat=1000&title=Base%20de%20Datos%20Econ%C3%B3mica-Financiera&lang=en
#https://tradingeconomics.com/el-salvador/interest-rate 

timeSLV = format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
SLV = rep(NA, length(timeSLV))
SLV = t(as.matrix(SLV))
colnames(SLV) = timeSLV
rownames(SLV) = "SLV"

timeDoubleSLV = seq(1995.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
slvAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/elsalvadorDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeSLV)){
	i = which.min(abs(timeDoubleSLV[t] - slvAutomeris$V1))
	SLV[t] = slvAutomeris$V2[i]
}

# Croatia
# https://tradingeconomics.com/croatia/interest-rate 

timeHRV = format(seq(as.POSIXct("1994-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
HRV = rep(NA, length(timeHRV))
HRV = t(as.matrix(HRV))
colnames(HRV) = timeHRV
rownames(HRV) = "HRV"

timeDoubleHRV = seq(1994.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
hrvAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/croatiaDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeHRV)){
	i = which.min(abs(timeDoubleHRV[t] - hrvAutomeris$V1))
	HRV[t] = hrvAutomeris$V2[i]
}

# Ethiopia
# https://tradingeconomics.com/ethiopia/interest-rate 

timeETH = format(seq(as.POSIXct("1995-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
ETH = rep(NA, length(timeETH))
ETH = t(as.matrix(ETH))
colnames(ETH) = timeETH
rownames(ETH) = "ETH"

timeDoubleETH = seq(1995.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
ethAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/ethiopiaDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeETH)){
	i = which.min(abs(timeDoubleETH[t] - ethAutomeris$V1))
	ETH[t] = ethAutomeris$V2[i]
}


# Bolivia
# https://tradingeconomics.com/bolivia/interest-rate 

timeBOL = format(seq(as.POSIXct("1990-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
BOL = rep(NA, length(timeBOL))
BOL = t(as.matrix(BOL))
colnames(BOL) = timeBOL
rownames(BOL) = "BOL"

timeDoubleBOL = seq(1990.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
bolAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/boliviaDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeBOL)){
	i = which.min(abs(timeDoubleBOL[t] - bolAutomeris$V1))
	BOL[t] = bolAutomeris$V2[i]
}

# Laos
# https://tradingeconomics.com/laos/interest-rate
# http://www.bol.gov.la/en/Money_and_Banking

timeLAO = format(seq(as.POSIXct("1992-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
LAO = rep(NA, length(timeLAO))
LAO = t(as.matrix(LAO))
colnames(LAO) = timeLAO
rownames(LAO) = "LAO"

LAO = from(LAO, '1992-01-01', 24)
LAO = from(LAO, '1995-01-01', 35)
LAO = from(LAO, '2003-01-01', 20)
LAO = from(LAO, '2008-01-01', 12)
LAO = from(LAO, '2008-02-01', 10)
LAO = from(LAO, '2008-05-01', 8)
LAO = from(LAO, '2008-10-01', 7)
LAO = from(LAO, '2009-01-01', 6)
LAO = from(LAO, '2009-02-01', 5)
LAO = from(LAO, '2009-09-01', 4)
LAO = from(LAO, '2010-06-01', 4)
LAO = from(LAO, '2010-09-01', 5)
LAO = from(LAO, '2015-07-01', 4.5)
LAO = from(LAO, '2016-08-01', 4.25)
LAO = from(LAO, '2017-11-01', 4)
LAO = from(LAO, '2020-03-01', 3)


# Haiti
# https://tradingeconomics.com/haiti/interest-rate 

timeHTI = format(seq(as.POSIXct("1995-06-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
HTI = rep(NA, length(timeHTI))
HTI = t(as.matrix(HTI))
colnames(HTI) = timeHTI
rownames(HTI) = "HTI"

timeDoubleHTI = seq(1995.5, 2021.33333333333333333333, by=0.083333333333333333333333) 
htiAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/haitiDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeHTI)){
	i = which.min(abs(timeDoubleHTI[t] - htiAutomeris$V1))
	HTI[t] = htiAutomeris$V2[i]
}


# Malaysia
# https://tradingeconomics.com/malaysia/interest-rate
MYS = format(seq(as.POSIXct("1995-06-01"), as.POSIXct("2021-04-01"), "quarter"), "%Y-%m-%d")


MYS_WB_y = format(seq(as.POSIXct("1966-06-01"), as.POSIXct("2019-06-01"), "year"), "%Y-%m-%d")
MYS_WB_v = c(5, 5.083, 5.5, 5.5, 5.5, 5.5, 5, 5.417, 6.375, 5.708, 5.5, 5.208, 5.042, 5.5, 6.229, 9.678, 9.75, 8.021, 9.5, 8.813, 7.083, 3, 3.292, 4.562, 5.721, 7.111, 7.935, 7.026, 4.893, 5.933, 7.085, 7.777, 8.513, 4.124, 3.363, 3.374, 3.205, 3.067, 3, 3, 3.149, 3.166, 3.126, 2.082, 2.503, 2.911, 2.981, 2.97, 3.048, 3.134, 3.028, 2.925, 3.143, 2.983)
names(MYS_WB_v) = MYS_WB_y


MYS_M = mean(datastream['MYS',MYS_WB_y[24:34]] - MYS_WB_v[MYS_WB_y[24:34]])


datastream['MYS',MYS_WB_y[16:24]] =  MYS_WB_v[MYS_WB_y[16:24]] - MYS_M


# EGYPT
# https://www.cbe.org.eg/en/EconomicResearch/Statistics/Pages/DiscountRates.aspx
# https://tradingeconomics.com/egypt/interest-rate

timeEGY = format(seq(as.POSIXct("1991-01-01"), as.POSIXct("2021-4-01"), "month"), "%Y-%m-%d")
EGY = rep(NA, length(timeEGY))
EGY = t(as.matrix(EGY))
colnames(EGY) = timeEGY
rownames(EGY) = "EGY"

EGY = from(EGY, '1991-01-01', 17)
EGY = from(EGY, '1991-02-01', 18.2)
EGY = from(EGY, '1991-03-01', 20)
EGY = from(EGY, '1991-05-01', 20.6)
EGY = from(EGY, '1991-06-01', 21)
EGY = from(EGY, '1991-07-01', 21.5)
EGY = from(EGY, '1991-08-01', 21.3)
EGY = from(EGY, '1991-10-01', 21.4)
EGY = from(EGY, '1991-11-01', 21.2)
EGY = from(EGY, '1991-12-01', 20)
EGY = from(EGY, '1992-01-01', 20.8)
EGY = from(EGY, '1992-02-01', 20.4)
EGY = from(EGY, '1992-03-01', 20)
EGY = from(EGY, '1992-04-01', 19.8)
EGY = from(EGY, '1992-07-01', 19.5)
EGY = from(EGY, '1992-08-01', 19.1)
EGY = from(EGY, '1992-10-01', 18.7)
EGY = from(EGY, '1992-12-01', 18.4)
EGY = from(EGY, '1993-02-01', 18)
EGY = from(EGY, '1993-04-01', 17.8)
EGY = from(EGY, '1993-05-01', 17)
EGY = from(EGY, '1993-07-01', 16.5)
EGY = from(EGY, '1993-08-01', 16.7)
EGY = from(EGY, '1993-09-01', 16.9)
EGY = from(EGY, '1993-12-01', 16.5)
EGY = from(EGY, '1994-01-01', 16.25)
EGY = from(EGY, '1994-03-01', 16)
EGY = from(EGY, '1994-04-01', 15.75)
EGY = from(EGY, '1994-05-01', 15.5)
EGY = from(EGY, '1994-06-01', 15.25)
EGY = from(EGY, '1994-07-01', 15)
EGY = from(EGY, '1994-08-01', 14.5)
EGY = from(EGY, '1994-10-01', 14.25)
EGY = from(EGY, '1994-11-01', 14)
EGY = from(EGY, '1995-11-01', 13.5)
EGY = from(EGY, '1996-11-01', 13.25)
EGY = from(EGY, '1996-12-01', 13)
EGY = from(EGY, '1997-03-01', 12.75)
EGY = from(EGY, '1997-05-01', 12.25)
EGY = from(EGY, '1998-12-01', 12)
EGY = from(EGY, '2001-04-01', 11)
EGY = from(EGY, '2002-11-01', 10)
EGY = from(EGY, '2006-01-01', 9)
EGY = from(EGY, '2008-06-01', 10)
EGY = from(EGY, '2008-08-01', 11)
EGY = from(EGY, '2008-09-01', 11.5)
EGY = from(EGY, '2009-02-01', 10.5)
EGY = from(EGY, '2009-03-01', 10)
EGY = from(EGY, '2009-05-01', 9.5)
EGY = from(EGY, '2009-06-01', 9)
EGY = from(EGY, '2009-08-01', 8.5)
EGY = from(EGY, '2011-11-01', 9.5)
EGY = from(EGY, '2013-03-01', 10.25)
EGY = from(EGY, '2013-08-01', 9.75)
EGY = from(EGY, '2013-09-01', 9.25)
EGY = from(EGY, '2013-12-01', 8.75)
EGY = from(EGY, '2014-07-01', 9.75)
EGY = from(EGY, '2015-01-01', 9.25)
EGY = from(EGY, '2015-12-01', 9.75)
EGY = from(EGY, '2016-03-01', 11.25)
EGY = from(EGY, '2016-06-01', 12.25)
EGY = from(EGY, '2016-11-01', 15.25)
EGY = from(EGY, '2017-05-01', 17.25)
EGY = from(EGY, '2017-07-01', 19.25)
EGY = from(EGY, '2018-02-01', 18.25)
EGY = from(EGY, '2018-04-01', 17.25)
EGY = from(EGY, '2019-02-01', 16.25)
EGY = from(EGY, '2019-08-01', 14.75)
EGY = from(EGY, '2019-09-01', 13.75)
EGY = from(EGY, '2019-11-01', 12.75)
EGY = from(EGY, '2020-03-01', 9.75)
EGY = from(EGY, '2020-09-01', 9.25)
EGY = from(EGY, '2020-11-01', 8.75)


# Kenya
#https://tradingeconomics.com/kenya/interest-rate
#https://www.centralbank.go.ke/rates/central-bank-rate/

timeKEN = format(seq(as.POSIXct("1991-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
KEN = rep(NA, length(timeKEN))
KEN = t(as.matrix(KEN))
colnames(KEN) = timeKEN
rownames(KEN) = "KEN"

timeDoubleKEN = seq(1991.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
kenAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/kenyaDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeKEN)){
	i = which.min(abs(timeDoubleKEN[t] - kenAutomeris$V1))
	KEN[t] = kenAutomeris$V2[i]
}


#Moldova

timeMDA = format(seq(as.POSIXct("2001-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
MDA = rep(NA, length(timeMDA))
MDA = t(as.matrix(MDA))
colnames(MDA) = timeMDA
rownames(MDA) = "MDA"

timeDoubleMDA = seq(2001.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
mdaAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/mdaDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeMDA)){
	i = which.min(abs(timeDoubleMDA[t] - mdaAutomeris$V1))
	MDA[t] = mdaAutomeris$V2[i]
}



# ALBANIA
#https://tradingeconomics.com/albania/interest-rate

timeALB = format(seq(as.POSIXct("2001-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
ALB = rep(NA, length(timeALB))
ALB = t(as.matrix(ALB))
colnames(ALB) = timeALB
rownames(ALB) = "ALB"

timeDoubleALB = seq(2001.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
albAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/albDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeALB)){
	i = which.min(abs(timeDoubleALB[t] - albAutomeris$V1))
	ALB[t] = albAutomeris$V2[i]
}

#Armenia
#https://tradingeconomics.com/armenia/interest-rate
timeARM = format(seq(as.POSIXct("2010-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
ARM = rep(NA, length(timeARM))
ARM = t(as.matrix(ARM))
colnames(ARM) = timeARM
rownames(ARM) = "ARM"

timeDoubleARM = seq(2010.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
armAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/armDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeARM)){
	i = which.min(abs(timeDoubleARM[t] - armAutomeris$V1))
	ARM[t] = armAutomeris$V2[i]
}

# JAMAICA
#http://www.boj.org.jm/statistics/econdata/stats_list.php?type=6
# https://tradingeconomics.com/jamaica/interest-rate


JAM = read.csv('inputs/shortTermInterestRate/NEWDATA2021/Table_32jamaica.csv', header = TRUE, skip=3)
timeJAM = format(seq(as.POSIXct("1994-04-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
JAM = t(JAM[,c(1,4)])

SAME = rep(NA, dim(JAM)[2])
for(t in 1:(dim(JAM)[2]-1)){
	
	SAME[t] = JAM[1,t] == JAM[1,t+1]
	
}
JAM[,SAME] = NA
JAM = JAM[,(1:dim(JAM)[2])*!is.na(JAM[2,])]

JAM = cbind(JAM, c('2021-04-01', 1))

rownames(JAM) = c('month', 'rate')
colnames(JAM) = timeJAM

JAM = t(as.matrix(as.numeric(JAM[2,])))
colnames(JAM) = timeJAM
rownames(JAM) = "JAM"

### add 3-month bills before 1994

timeJAM = format(seq(as.POSIXct("1982-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

JAM2 = matrix(rep(NA,length(timeJAM)), nrow=1)
colnames(JAM2) = timeJAM
rownames(JAM2) = "JAM"

JAM2[148:length(timeJAM)] = JAM

jamBILL = read.csv('inputs/shortTermInterestRate/NEWDATA2021/Table_31a_jamaicaBIS.csv', header = TRUE, skip=0)

jamBILL = t(as.matrix(jamBILL[,3]))
colnames(jamBILL) = timeJAM[1:dim(jamBILL)[2]]


JAM2[1,1:148] = jamBILL[1,1:148] 

JAM = JAM2



# VENEZUELA
# https://tradingeconomics.com/venezuela/interest-rate
# http://www.bcv.org.ve/estadisticas/tasas-interes-instrumentos-politica-monetaria

# ! https://countryeconomy.com/key-rates/venezuela => better

timeVEN = format(seq(as.POSIXct("1998-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
VEN = rep(NA, length(timeVEN))
VEN = t(as.matrix(VEN))
colnames(VEN) = timeVEN
rownames(VEN) = "VEN"

timeDoubleVEN = seq(1998.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
venAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/venDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeVEN)){
	i = which.min(abs(timeDoubleVEN[t] - venAutomeris$V1))
	VEN[t] = venAutomeris$V2[i]
}





#kyrgyzstan
# www.nbkr.kg
# https://www.nbkr.kg/index1.jsp?item=123&lang=ENG
timeKGZ = format(seq(as.POSIXct("2012-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
KGZ = rep(NA, length(timeKGZ))
KGZ = t(as.matrix(KGZ))
colnames(KGZ) = timeKGZ
rownames(KGZ) = "KGZ"

timeDoubleKGZ = seq(2012.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
kgzAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/kgzDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeKGZ)){
	i = which.min(abs(timeDoubleKGZ[t] - kgzAutomeris$V1))
	KGZ[t] = kgzAutomeris$V2[i]
}



#Kuwait
# https://tradingeconomics.com/kuwait/interest-rate
# https://www.cbk.gov.kw/
timeKWT = format(seq(as.POSIXct("1999-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
KWT = rep(NA, length(timeKWT))
KWT = t(as.matrix(KWT))
colnames(KWT) = timeKWT
rownames(KWT) = "KWT"

timeDoubleKWT = seq(1999.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
kwtAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/kwtDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeKWT)){
	i = which.min(abs(timeDoubleKWT[t] - kwtAutomeris$V1))
	KWT[t] = kwtAutomeris$V2[i]
}

#Madagascar
# https://tradingeconomics.com/madagascar/interest-rate
# www.banque-centrale.mg
#https://www.banky-foibe.mg/
# https://www.banky-foibe.mg/politique-monetaire-2

timeMDG = format(seq(as.POSIXct("1994-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
MDG = rep(NA, length(timeMDG))
MDG = t(as.matrix(MDG))
colnames(MDG) = timeMDG
rownames(MDG) = "MDG"

timeDoubleMDG = seq(1994.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
mdgAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/mdgDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeMDG)){
	i = which.min(abs(timeDoubleMDG[t] - mdgAutomeris$V1))
	MDG[t] = mdgAutomeris$V2[i]
}

# Malawi
#https://tradingeconomics.com/malawi/interest-rate
timeMWI = format(seq(as.POSIXct("2001-01-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")
MWI = rep(NA, length(timeMWI))
MWI = t(as.matrix(MWI))
colnames(MWI) = timeMWI
rownames(MWI) = "MWI"

timeDoubleMWI = seq(2001.0, 2021.33333333333333333333, by=0.083333333333333333333333) 
mwiAutomeris = read.csv('inputs/shortTermInterestRate/NEWDATA2021/mwiDatasetAutomeris.csv', header = FALSE, skip=0)

for(t in 1:length(timeMWI)){
	i = which.min(abs(timeDoubleMWI[t] - mwiAutomeris$V1))
	MWI[t] = mwiAutomeris$V2[i]
}

#####################################
########### CONSOLIDATION ###########
#####################################


#stringTime = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

if(database == 'consolidated'){
	Y0 <- matrix(
		data = rep(NA, dim(countryCode)[1]*length(stringTime)),
		nrow = dim(countryCode)[1], ncol = length(stringTime), byrow = TRUE,
		dimnames = list(countryCode$ISO3, stringTime))
    
	all.sub <- list(dataBIS, china, mexico, DZA, SGP, BGD, PAK, UKR, IRN, ECU, BLZ, GHA, SLE, NPL, GMB, VNM, TUN, UZB, BLR, AZE, JOR, KAZ, MAR, SAU, MRT, ARG, YEM, LBN, SLV, HRV, ETH, BOL, LAO, HTI, KEN, EGY, JAM, dataOECD, MacroBondRates, datastream, MWI, MDG, KWT, ARM, KGZ, MDA, ALB, VEN)
#	for(db in all.sub) Y[rownames(db),colnames(db)] <- db

	Y = consoMatrix(Y0, all.sub)
	
	
#	Yshadow = Y
#	Yshadow[rownames(shadowRates),colnames(shadowRates)] <- shadowRates
	
#	all.sub.shadow <- list(shadowRatesJingWu, shadowRates, dataBIS, china, mexico, DZA, SGP, BGD, PAK, UKR, IRN, ECU, BLZ, GHA, SLE, NPL, GMB, VNM, TUN, UZB, BLR, AZE, JOR, KAZ, dataOECD, MacroBondRates, datastream)
	all.sub.shadow <- list(shadowRatesJingWu, shadowRates, Y)
	Yshadow = consoMatrix(Y0, all.sub.shadow)
	# /!\ Vérifier que les données des différentes bases de données correspondent bien !!! 
	# car cette méthode écrase les valeurs de BIS contenu dans OECD
	
	beforeEMU = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("1999-01-01"), "month"), "%Y-%m-%d")
	Y[rownames(Y)=="EUR",beforeEMU ] = Y[rownames(Y)=="DEU",beforeEMU ]
	Yshadow[rownames(Yshadow)=="EUR",beforeEMU ] = Yshadow[rownames(Yshadow)=="DEU",beforeEMU ]
}

LL = dim(Y)[2]
Y['GUY', (LL-36):LL] = 5
Yshadow['GUY', (LL-36):LL] = 5


Y['PER',1:11+587] = (1:11 - 6.5)*(-0.58) + 15
Yshadow['PER', ] = Y['PER', ]

Ybis = dataBIS2
Yoecd = dataOECD2
Ymacrobond = MacroBondRates

lastTransformation <- function(Y)
{
	
	YY = linearInterpolation(DER(Y))
	Y[rownames(YY),colnames(YY)] <- YY
	return(Y)
}

Y = lastTransformation(Y)
Yshadow = lastTransformation(Yshadow)


#cc = c("EUR", "USA", "GBR")[1]
#plot(as.POSIXct(colnames(Yshadow)), Yshadow[cc,])
#lines(as.POSIXct(colnames(Y)), Y[cc,], col='red')
#grid()


#plot(as.POSIXct(colnames(SGP)), SGP, type='l')
#lines(as.POSIXct(colnames(MacroBondRates)), MacroBondRates['SGP',], col='red')
#grid()


#### SAVE ####

save(Y, Yshadow, Ybis, Yoecd, Ymacrobond, Ycredit, file = "modifiedData/shortTermInterestRate.rdata")


#########################################
########## WEBSITE DATASET ##############
#########################################


colnames(Y) = substr(colnames(Y),1,7)
colnames(Yshadow) = substr(colnames(Yshadow),1,7)


Sum <- function(x) return(sum(x, na.rm=T))
haveData = apply(!is.na(Y),1,Sum)
keep = names(haveData[haveData > 1])

Y = Y[keep,]
Yshadow = Yshadow[keep,]


dfPolicyRate = data.frame(iso2name(rownames(Y)),Y)
colnames(dfPolicyRate) = c('Countries', colnames(Y) )

L = dim(dfPolicyRate)[2]
N = dim(dfPolicyRate)[1]
header = data.frame(iso2name(rownames(dfPolicyRate)), 
				rownames(dfPolicyRate),
				rep('No', N))
colnames(header) = c('Countries', 'ISO3', 'Shadow rates')


#names(header) =names(dfPolicyRate)

dfPolicyRate = merge(header, dfPolicyRate)

shadows = rownames(shadowRates)


dfPolicyRateShadow = data.frame(iso2name(rownames(Yshadow[shadows,])),Yshadow[shadows,])
colnames(dfPolicyRateShadow) = c('Countries', colnames(Yshadow[shadows,]) )

headerShadow = data.frame(iso2name(rownames(dfPolicyRateShadow)), 
				rownames(dfPolicyRateShadow),
				rep('Yes', dim(dfPolicyRateShadow)[1]))
colnames(headerShadow) = c('Countries', 'ISO3', 'Shadow rates')

dfPolicyRateShadow = merge(headerShadow, dfPolicyRateShadow)

df = dfPolicyRate
df[nrow(df) + 1:8,] = dfPolicyRateShadow
df[,3] = as.factor(c(rep('No', N), rep('Yes', dim(df)[1]-N)))

df = df[order(df[,2]),]
rownames(df) = 1:dim(df)[1]


save(df, dfPolicyRate, dfPolicyRateShadow, file = "website/dbMonetaryPolicyInterestRates.rdata")

write.csv(df, file = "website/dbMonetaryPolicyInterestRates.csv")
#write.xlsx(dfPolicyRate, file = "modifiedData/dbMonetaryPolicyInterestRates.csv")








