########################################################################
#	
#	Codes for Paper 1
#	Content: data management (generation of outputs and spatial matrices)
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

#### PARAMETERS ####

tSize = 500
tName = paste("t", 1:tSize, sep = "")

rowSize = 20
colSize = rowSize

rowName = paste("rcountry", 1:rowSize, sep = "")
colName = paste("ccountry", 1:colSize, sep = "")


#### MATRICES ####

prodSize = rowSize*colSize

for(t in 1:tSize) { 
	nam = paste("W", t, sep = "")
	assign(nam, matrix(abs(rnorm(prodSize)), rowSize, colSize) )
}

W <- array(
	data = rep(NaN, rowSize*colSize*tSize), 
	dim = c(rowSize, colSize, tSize), 
	dimnames = list(rowName, colName, tName))



for(t in 1:tSize) { 
	W[,,t] = get(paste("W", t, sep = ""))
	diag(W[,,t]) = 0
}

# standardisation
for (t in 1:tSize){
	for( i in 1:rowSize){
		W[i,,t] = W[i,,t]/sum(W[i,,t])
	}
}

#### OUTPUTS ####


Y <- matrix(
	data = rep(NA, rowSize*tSize),
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))

e <- matrix(
	data = rnorm(rowSize*tSize), 
	nrow = rowSize, ncol = tSize, byrow = TRUE,
    dimnames = list(rowName, tName))

# Fixed RHO
# rhoT = .6
# solve() calculate the inverse
# Z = solve(diag(rowSize) - rhoT*W[,,1]) 
# for(t in 1:tSize){
#	Y[,t] = Z%*%e[,t]
# }

# time-varying RHO
RHOT = rep(NA, tSize)
for(t in 1:tSize){
	if(t < 200){ RHOT[t] = 0.005*t}
	else if(t<400){ RHOT[t] = 0.005*(t-200)}
	else{ RHOT[t] = 0.005*(t-400)}
	Z = solve(diag(rowSize) - RHOT[t]*W[,,1])
        Y[,t] = Z%*%e[,t]
}


# import BIS data
cbpol = read.csv('../papers1/data/ShortTermInterestRate/BIS/cbpol_1802.csv', header = FALSE, skip=4)
header_cbpol = scan('../papers1/data/ShortTermInterestRate/BIS/cbpol_1802.csv', nlines = 3, what= character(), sep=",")
header_cbpol = header_cbpol[80:117]

TimeBIS = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-02-01"), "month")

time = cbpol[,1]
bisdata = cbpol[,2:dim(cbpol)[2]]
names(bisdata) = header_cbpol
rownames(bisdata) = TimeBIS

# import OCDE

TimeOECD = seq(as.POSIXct("1956-01-01"), as.POSIXct("2018-04-01"), "month")

DP_LIVE = read.csv('../papers1/data/ShortTermInterestRate/OECD/selection_DP_LIVE.csv', header = T)

oecdData = DP_LIVE[,2:dim(DP_LIVE)[2]]
rownames(oecdData) = TimeOECD

# function to calculate number of available interest rate estimation at every period
valueTime <- function(data, quiet = TRUE)
{

	# nombre de valeurs à chaque période
	totValue = dim(data)[2]
	totTime = dim(data)[1]
	nbrValue = rep(NA, totTime)
	
	# rm: dim(shortRate)[2] doit être égal à tSize
	for(t in 1:totTime)
	{
		nbrValue[t] = sum(is.na(data)[t,])
	}
	nbrValue = totValue - nbrValue
	
	if(!quiet){ plot(Time, nbrValue)}
	return(nbrValue)
}



# consolidation of all databases

data = 'OECD'  # 'BIS'

if(data=='BIS'){
	consolidatedData = bisdata
	Time = TimeBIS
}else if(data=='OECD'){
	consolidatedData = oecdData
	Time = TimeOECD
}


# determine a subset of shortRate to estimation

nbrValue = valueTime(consolidatedData)

totTime = dim(consolidatedData)[1]

if(data=='BIS'){
	init = 486 # based on valueTime graph
	useful = consolidatedData[init:totTime, !is.na(consolidatedData[init,])]
	useful = useful[,c(1:7,9:14)] # trop de valeur manquante en 8
	Time = Time[init:length(Time)]
} else if( data=='OECD'){
	init = 217 # (8) # 169 (6 countries)
	useful = consolidatedData[init:totTime, !is.na(consolidatedData[init,])]
	Time = Time[init:length(Time)]
}

graph = F
if(graph){
	plot(Time, useful[,1], type="l", ylim=c(-1,25))
	N = dim(useful)[2]
	for(n in 2:N){
		lines(Time, useful[,n] , col = n)
	}

	W <- matrix( data = rep(1, n*n), nrow = n, ncol = n, byrow = T) - diag(n)
	M = rep(NA, length(Time))
	Sd = rep(NA, length(Time))
	for(n in 1:length(Time)){
		M[n] = mean(as.numeric(useful[n,c(1,3:N)]), na.rm=T) # median
		Sd[n] = sd(as.numeric(useful[n,c(1,3:N)]), na.rm=T)
	}
	lines(Time, M, lwd=3)
	lines(Time, M+Sd, lwd=3, col='green')
	lines(Time, M-Sd, lwd=3, col='green')
	legend(Time[length(Time)-120], 25, names(useful), col=1:N, lty=1)
}


### geographical matrix

# formule de distance entre 2 points:

rad2deg = function(rad){ (rad*180)/pi }
deg2rad = function(deg){ (deg*pi/180) }

geoDist <- function(p1,p2){

	# les données doivent être en radian
	lat1 = deg2rad(p1[1]); long1 = deg2rad(p1[2])
	lat2 = deg2rad(p2[1]); long2 = deg2rad(p2[2])
	
	geoDist = acos(sin(lat1)*sin(lat2) + cos(lat1)*cos(lat2)*cos(long1 - long2))*6371
	return(geoDist)
}

# data countries test

AU = c(-35.266666, 149.133333)
BR = c(-15.783333, -47.916666)
CA = c(45.4166666, -75.7)
CH = c(46.9166666, 7.466666)
DK = c(55.6666666, 12.583333)
GB = c(51.5, -0.08333333)
IN = c(28.6, 77.2)
NO = c(59.916666, 10.75)
NZ = c(-41.3, 174.78333)
PH = c(14.6, 120.966666)
SE = c(59.33333, 18.05)
US = c(38.88333, -77)
ZA = c(-25.7, 28.216666)

BEL = c(50.8333, 4.33333)
DEU = c(52.516666, 13.4)
FRA = c(48.866666, 2.33333)

if(data=="BIS"){
	coord <- list(AU=AU, BR=BR, CA=CA, CH=CH, DK=DK,
	      GB=GB, IN=IN, NO=NO, NZ=NZ, PH=PH, 
	      SE=SE, US=US, ZA=ZA)
} else if(data=="OECD"){
	coord <- list(BEL=BEL, DEU=DEU, FRA=FRA, USA=US,
		      NZL=NZ, CAN=CA, AUS=AU, CHE=CH)
}

# Function generating weighted matrices


wtf_bilat = read.csv('../papers1/data/CapitalFlows/wtf_bilat.csv')

UCL = c("USA", "Denmark", "Norway", "Sweden", "UK", "Switz.Liecht", "India", "Philippines", "South Africa", "Canada", "New Zealand", "Australia") # useful countries list

UCLshort = c("US","DK","NO","SE","GB","CH","IN","PH","ZA","CA","NZ","AU")

index = rep(0, dim(wtf_bilat)[1])
for( i in 1:length(UCL) ){
	for( j in 1:length(UCL)){

	if(j != i) index = index + as.integer(wtf_bilat$importer==UCL[i] & wtf_bilat$exporter==UCL[j])
	
}}

index = seq(1,dim(wtf_bilat)[1])*index

# print(wtf_bilat[index, c(3,5,24)])

wtf_bilat = wtf_bilat[index,] 


bitrade = data.frame(im = rep(NA, nrow(wtf_bilat)), ex = rep(NA, nrow(wtf_bilat)), trade80_90 = rep(NA, nrow(wtf_bilat)) ) 

for(i in 1:nrow(bitrade)){
	im = (UCL == as.character(wtf_bilat$importer[i]))
	bitrade[i,1] = UCLshort[im] 
	ex = (UCL == as.character(wtf_bilat$exporter[i]))
	bitrade[i,2] = UCLshort[ex]
	bitrade[i,3] = mean(as.numeric(wtf_bilat[i,seq(24,44, by=1)]),na.rm=T)
}


weightMatrix <- function(coord, type='geographical')
{
	n = length(coord)
	if(type=='constant'){
		W <- matrix( data = rep(1, n*n), nrow = n, ncol = n, byrow = T) - diag(n)
	}else if(type=="geographical"){
		W <- matrix(
			data = rep(NA, n*n),
			nrow = n, ncol = n, byrow = TRUE) 
    			# dimnames = list(rowName, tName))
		for(i in 1:n){
		for(j in i:n){
			if(i==j){ W[i,j] =0}
			else{
				W[i,j] = (1/geoDist(coord[[i]], coord[[j]]))
		       		W[j,i] = W[i,j]
			}
		}}
	}else if(type=="trade"){
		W <- matrix(
			data = rep(NA, n*n),
			nrow = n, ncol = n, byrow = TRUE) 
		for(i in 1:n){
		for(j in i:n){
			if(i==j){ W[i,j] =0}
			else{
				imi = bitrade$im == names(coord)[i]
				exi = bitrade$ex == names(coord)[i]
				imj = bitrade$im == names(coord)[j]
				exj = bitrade$ex == names(coord)[j]
				ind = (imi*exj + imj*exi)*seq(1,length(imi))
				W[i,j] = sum( bitrade[ind,3] )
		       		W[j,i] = W[i,j]
			}
		}}
			
	}

	return(W)
}

normalizationMatrix <- function(W)
{
	n = sqrt(length(W))
	for(i in 1:n){
		W[i,] = W[i,]/sum(W[i,])
	}
	
	#for(i in 1:n){for(j in 1:n){
	#	if(W[i,j] < 0.02){ W[i,j] = 0}
	#}}
	#for(i in 1:n){
	#	W[i,] = W[i,]/sum(W[i,])
	#}
	
	return(W)
}




#### DETERMINANTS ####



#### INPUTS ####


Wgeo = normalizationMatrix(weightMatrix(coord,type="geographical")) 


Ygeo = t(useful)

# Adjustment
if(data=='BIS'){
	# use = c(1,3,4,5,6,8,9,11,12,13)
	use = c(1,3,4,5,6,7,8,9,10,11,12,13)

	Ygeo = Ygeo[use, 1:380]
	Wgeo = normalizationMatrix(Wgeo[use,use])
}else if(data=='OECD'){
	#use = c(1,2,3,4,6,8)

	#Ygeo = Ygeo[use, 1:380]
	#Wgeo = normalizationMatrix(Wgeo[use,use])

}

Ygeo[is.na(Ygeo)] = 1


# first differences
# Ygeo[,2:532] = Ygeo[,2:532]-Ygeo[,1:531]


#### SAVE ####

save(Wgeo, Ygeo, RHOT, Time, file = "data.rdata")


