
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

# data

data = read.csv('inputs/matrices/trade/wtf_bilat.csv')
data = data[,c(3,5,6:44)]

data = data[as.character(data[,1])!='World',]
data = data[as.character(data[,2])!='World',]

# potentielles erreurs pour d'autres pays !!!
germanFR = data[as.character(data[,1])=='Fm German FR',]
german = data[as.character(data[,1])=='Germany',]
for(i in 1:159){
	nAmE = as.character(germanFR[i,2])
	for(j in 1:181){
			if(as.character(german[j,2])==nAmE){
				german[j,1:31] = germanFR[i,1:31]
			}
		}
		
}
german[,1] = "Germany"

data[as.character(data[,1])=='Germany',] = german

germanFR = data[as.character(data[,2])=='Fm German FR',]
german = data[as.character(data[,2])=='Germany',]
for(i in 1:159){
	nAmE = as.character(germanFR[i,1])
	for(j in 1:183){
			if(as.character(german[j,1])==nAmE){
				german[j,1:31] = germanFR[i,1:31]
			}
		}
		
}
german[,2] = "Germany"

data[as.character(data[,2])=='Germany',] = german


data = data[as.character(data[,1])!='Fr Ind O' &
		as.character(data[,1])!='Asia NES' &
		as.character(data[,1])!='US NES' &
		as.character(data[,1])!='Areas NES' &
		as.character(data[,1])!='Fm Yugoslav' &
		as.character(data[,1])!='Yugoslavia' &
		as.character(data[,1])!='Czechoslovak' &
		as.character(data[,1])!='Fm German FR' &
		as.character(data[,1])!='Fm German DR' &
		as.character(data[,1])!='Fm USSR' &
		as.character(data[,1])!='Fm Yemen AR' &
		as.character(data[,1])!='Fm Yemen Ar' &
		as.character(data[,1])!='Afr.Other' &
		as.character(data[,1])!='Afr.Other NS' &
		as.character(data[,1])!='Eur.Other NE' &
		as.character(data[,1])!='Neutral Zone' &
		as.character(data[,1])!='TFYR Macedna' &
		as.character(data[,1])!='Br.Antr.Terr' &
		as.character(data[,1])!='Asia West NS' &
		as.character(data[,1])!='Africa N.NES' &
		as.character(data[,1])!='EEC NES' &
		as.character(data[,1])!='CACM NES' &
		as.character(data[,1])!='LAIA NES' &
		as.character(data[,1])!='E Europe NES' &
		as.character(data[,1])!='Carib. NES' &
		as.character(data[,1])!='China FTZ' &
		as.character(data[,1])!='China SC' &
		as.character(data[,1])!='Occ.Pal.Terr' &
		as.character(data[,1])!='Eur. EFTA NS' &
		as.character(data[,1])!='Int Org' &
		!is.na(as.character(data[,1])) &
		as.character(data[,1])!='Oth.Oceania',]
data = data[as.character(data[,2])!='Fr Ind O' &
		as.character(data[,2])!='Asia NES' &
		as.character(data[,2])!='US NES' &
		as.character(data[,2])!='Areas NES' &
		as.character(data[,2])!='Fm Yugoslav' &
		as.character(data[,2])!='Yugoslavia' &
		as.character(data[,2])!='Czechoslovak' &
		as.character(data[,2])!='Fm German FR' &
		as.character(data[,2])!='Fm German DR' &
		as.character(data[,2])!='Fm USSR' &
		as.character(data[,2])!='Fm Yemen AR' & # /!\
		as.character(data[,2])!='Fm Yemen Ar' &
		as.character(data[,2])!='Afr.Other' &
		as.character(data[,2])!='Afr.Other NS' &
		as.character(data[,2])!='Eur.Other NE' &
		as.character(data[,2])!='Neutral Zone' &
		as.character(data[,2])!='TFYR Macedna' &
		as.character(data[,2])!='Br.Antr.Terr' &
		as.character(data[,2])!='Asia West NS' &
		as.character(data[,2])!='Africa N.NES' &
		as.character(data[,2])!='EEC NES' &
		as.character(data[,2])!='CACM NES' &
		as.character(data[,2])!='LAIA NES' &
		as.character(data[,2])!='E Europe NES' &
		as.character(data[,2])!='Carib. NES' &
		as.character(data[,2])!='China FTZ' &
		as.character(data[,2])!='China SC' &
		as.character(data[,2])!='Occ.Pal.Terr' &
		as.character(data[,2])!='Eur. EFTA NS' &
		as.character(data[,2])!='Int Org' &
		!is.na(as.character(data[,2])) &
		as.character(data[,2])!='Oth.Oceania',]


data[,1] = name2iso(data[,1]) 
data[,2] = name2iso(data[,2]) 

bitrade = data.frame(im = rep(NA, nrow(data)), 
						ex = rep(NA, nrow(data)), 
						trade80_90 = rep(NA, nrow(data)) ) 

bitrade[,1] = data[,1]
bitrade[,2] = data[,2]

timeW = seq(1962,2000, by=1)
freqW = "years"

# mean |e| 94 & 96
periode = 4 + 35:37

#for(i in 1:nrow(bitrade)){
#	bitrade[i,3] = mean(as.numeric(data[i,periode]),na.rm=T)
#}


# build of the matrix

w <- matrix(
	data = rep(NA, n*n),
	nrow = n, ncol = n, byrow = TRUE, 
	dimnames = list(countryCode[,2], countryCode[,2]))

W = list()

cat(" ================================== \n")
cat(" - total interation =", length(timeW),"\n")

for(t in 1:length(timeW)){
	cat(" - iter =",t,"; ", round(100*t/length(timeW))," % \n")
	for(i in 1:(n-1)){
	for(j in (i+1):n){
			imi = bitrade$im == countryCode[i,2]
			exi = bitrade$ex == countryCode[i,2]
			imj = bitrade$im == countryCode[j,2]
			exj = bitrade$ex == countryCode[j,2]
			ind = (imi*exj + imj*exi)*seq(1,length(imi))
			if(sum(ind)!=0){
				w[i,j] = sum( data[ind,2+t] )
				w[j,i] = w[i,j]
			}
	}}
	diag(w) = 0
	
	w[colnames(w)=="EUR",] = w[colnames(w)=="DEU",] + w[colnames(w)=="FRA",] + w[colnames(w)=="ITA",]  + w[colnames(w)=="ESP",] # w[colnames(w)=="PRT",] 
	w[, colnames(w)=="EUR"] = w[colnames(w)=="EUR",] 
	w[colnames(w)=="EUR",colnames(w)=="EUR"] = 0
	
	W[[t]] = w
	
}



#### SAVE ####

save(w, W, timeW, freqW, file = "modifiedData/matrixTrade.rdata")



