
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

#####################################
########### TRADE MATRIX ############
#####################################

data = read.csv('inputs/matrices/trade/DataJobID-2162898_2162898_aggregate_2021.csv')

# data
#data2 = read.csv('inputs/matrices/trade/wits_aggregate.csv') # old
data = data[,c(2,5,7,8,10)]
data[,1] = as.character(data[,1])
data[,2] = as.character(data[,2])


#data = data[as.character(data[,1])!='World',]
#data = data[as.character(data[,2])!='World',]

Ti=1980; Tf=2020
dimension = n*n*(Tf-Ti+1)

Years = NULL
for( t in Ti:Tf){
	Years = c(Years, rep(t, n*n))
}

Reporter = NULL
for( isoReporter in countryCode[,2] ){
	Reporter = c(Reporter, rep(isoReporter, n))
}
Reporter = rep(Reporter, Tf-Ti+1)
Reporter = as.character(Reporter)

Partner = NULL
Partner = countryCode[,2]
Partner = rep(Partner, n)
Partner = rep(Partner, Tf-Ti+1)
Partner = as.character(Partner)

bitrade = data.frame(years = Years, reporter = Reporter, partner = Partner,
						exReporter = rep(NA, dimension), imReporter = rep(NA, dimension),
						exPartner = rep(NA, dimension), imPartner = rep(NA, dimension) ) 


# delete all X/X couple (no import/export from itself)
bitrade = bitrade[-seq(1,dimension)*(bitrade[,2]==bitrade[,3]),]
dimension = dim(bitrade)[1]



#i = which.max(bitrade[,2] == "GBR" & bitrade[,3] == "USA" & bitrade[,1] == 1980)

#j =  which.max(data[,1] == "GBR" & data[,2] == "USA" & data[,3] == 1980)

tab <- matrix(
	data = rep(NA, dimension*3),
	nrow = dimension, ncol = 3, byrow = TRUE)
s = 0
for(i in 1:n){ set = c(1:n)[-i] 
	for(j in set){
		if(i<j){
			index = (n-1)*(i-1) + j - 1
		}else{
			index = (n-1)*(i-1) + j
		}
		s=s+1
		tab[s,] = c(i,j,index)
	}
}



for(i in 1:dimension){
	
	row = data[,1] == bitrade[i,2] & data[,2] == bitrade[i,3] & data[,3] == bitrade[i,1]
	if(sum(row) > 0){
		dataRow = data[row,]
		k = which.max(bitrade[,2]== dataRow[1,2] & bitrade[,3]== dataRow[1,1] & bitrade[,1]== dataRow[1,3]) # ?which.max
#		Kij = tab[i,2:1]
#		if(Kij[1]<Kij[2]){
#			k = (n-1)*(Kij[1]-1) + Kij[2] - 1
#		}else{
#			k = (n-1)*(Kij[1]-1) + Kij[2]
#		}
#		cat(" - k =", k,"      knew=", knew," \n")
		for( j in 1:sum(row)){
			if( dataRow[j,4] == "Export" ){
				bitrade[i,4] = dataRow[j,5]
				bitrade[k,7] = dataRow[j,5]
			}else{ # if import
				bitrade[i,5] = dataRow[j,5]
				bitrade[k,6] = dataRow[j,5]
			}
		}
		
	}
	if(i%%2000==0){print(i/dimension)}
}

save(bitrade, file = "modifiedData/comtrade.rdata")

timeW = seq(Ti,Tf, by=1)
freqW = "years"

# build of the matrix

w <- matrix(
	data = rep(NA, n*n),
	nrow = n, ncol = n, byrow = TRUE, 
	dimnames = list(countryCode[,2], countryCode[,2]))

W = list()

cat(" ================================== \n")
cat(" - total iteration =", length(timeW),"\n")


#S = 0
#for(i in 1:n){ set = c(1:n)[-i] 
#	for(j in set){
#		if(i<j){
#			index1 = (n-1)*(i-1) + j - 1
#		}else{
#			index1 = (n-1)*(i-1) + j
#		}
#		index2 = which.max(bitradeT[,2] == countryCode[i,2] & bitradeT[,3] == countryCode[j,2])
#		cat(" - index1 =", index1,"      index2 =", index2," \n")
#		S = S + abs(index1-index2)
#	}
#}


for(t in 1:length(timeW)){
	cat(" - iter =",t,"; ", round(100*t/length(timeW))," % \n")
	bitradeT = bitrade[ bitrade[,1]== timeW[t], ]
	for(i in 1:n){ set = c(1:n)[-i] 
		for(j in set){
			if(i<j){
				index = (n-1)*(i-1) + j-1
			}else{
				index = (n-1)*(i-1) + j
			}
#			index = which.max(bitradeT[,2] == countryCode[i,2] & bitradeT[,3] == countryCode[j,2])
			ex = mean(c(bitradeT[index,4], bitradeT[index,6]), na.rm=TRUE)
			im = mean(c(bitradeT[index,5], bitradeT[index,7]), na.rm=TRUE)
			w[i,j] = (ex + im)/2
		}
	}
	# if symmetry
#	for(i in 1:(n-1)){
#	for(j in (i+1):n){
#		w[i,j] = ...
#		w[j,i] = w[i,j]
#	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",]  + w[colnames(w)=="ESP",] # w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	w[colnames(w)=="EUR",colnames(w)=="EUR"] = 0
	
	W[[t]] = w
	
}





#### SAVE ####

save(w, W, timeW, freqW, file = "modifiedData/matrixComtrade.rdata")



