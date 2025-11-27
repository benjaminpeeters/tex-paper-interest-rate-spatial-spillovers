
rm(list=ls(all.names=TRUE))
gc()

library(stringr)

### Country names ###

name2iso <- function(name){
	if(!is.character(name)){name=as.character(name)}
	
	for(i in 1:length(name)){
		
		name[i]=gsub("\\.\\.\\.\\."," ", name[i])
		name[i]=gsub("\\.\\.\\."," ", name[i])
		name[i]=gsub("\\.\\."," ", name[i])
		name[i]=gsub("\\."," ", name[i])
		
		if(name[i]=='Hong Kong'){name[i] = countryCode[47,1]
		}else if(name[i]=='United States' | name[i]=='USA' | name[i]=='US'){name[i] = countryCode[235,1]
		}else if(name[i]=='Cent Afr Rep'){name[i] = countryCode[43,1]
		}else if(name[i]=='Congo'){name[i] = countryCode[53,1] # /!\
		}else if(name[i]=='Dem Rp Congo'){name[i] = countryCode[54,1]
		}else if(name[i]=='Congo Democratic Republic '){name[i] = countryCode[54,1]
		}else if(name[i]=='Cote Divoire'){name[i] = countryCode[57,1]
		}else if(name[i]=='Ivory Coast'){name[i] = countryCode[57,1]
		}else if(name[i]=='Dominican Rp'){name[i] = countryCode[65,1]
		}else if(name[i]=='Neth Ant Aru'){name[i] = countryCode[157,1]
		}else if(name[i]=='GuineaBissau'){name[i] = countryCode[95,1]
		}else if(name[i]=='Guinea Bissau'){name[i] = countryCode[95,1]
		}else if(name[i]=='St Helena'){name[i] = countryCode[186,1]
		}else if(name[i]=='Tanzania'){name[i] = countryCode[219,1]
		}else if(name[i]=='St Kt-Nev-An'){name[i] = countryCode[187,1]
		}else if(name[i]=='Saint Kitts Nevis'){name[i] = countryCode[187,1]
		}else if(name[i]=='Trinidad Tbg'){name[i] = countryCode[225,1]
		}else if(name[i]=='Trinidad Tobago'){name[i] = countryCode[225,1]
		}else if(name[i]=='Falkland Is'){name[i] = countryCode[73,1]
		}else if(name[i]=='Suriname'){name[i] = countryCode[211,1]
		}else if(name[i]=='Iran'){name[i] = countryCode[105,1]
		}else if(name[i]=='Syria'){name[i] = countryCode[216,1]
		}else if(name[i]=='Untd Arab Em'){name[i] = countryCode[233,1]
		}else if(name[i]=='China HK SAR'){name[i] = countryCode[47,1]
		}else if(name[i]=='China,P R :Hong Kong'){name[i] = countryCode[47,1]
		}else if(name[i]=='Korea Rep '){name[i] = countryCode[119,1]
		}else if(name[i]=='South Korea'){name[i] = countryCode[119,1]
		}else if(name[i]=='Lao P Dem R'){name[i] = countryCode[122,1]
		}else if(name[i]=='Laos'){name[i] = countryCode[122,1]
		}else if(name[i]=='China MC SAR'){name[i] = countryCode[48,1]
		}else if(name[i]=='Macao'){name[i] = countryCode[48,1]
		}else if(name[i]=='Taiwan'){name[i] = countryCode[217,1]
		}else if(name[i]=='Korea D P Rp'){name[i] = countryCode[118,1]
		}else if(name[i]=='Belgium-Lux'){name[i] = countryCode[22,1]
		}else if(name[i]=='France,Monac'){name[i] = countryCode[77,1]
		}else if(name[i]=='UK'){name[i] = countryCode[234,1]
		}else if(name[i]=='Switz Liecht'){name[i] = countryCode[215,1]
		}else if(name[i]=='Czech Rep'){name[i] = countryCode[61,1]
		}else if(name[i]=='Russian Fed'){name[i] = countryCode[183,1]
		}else if(name[i]=='Russia'){name[i] = countryCode[183,1]
		}else if(name[i]=='Bosnia Herzg'){name[i] = countryCode[28,1]
		}else if(name[i]=='Bosnia Herzegovina'){name[i] = countryCode[28,1]
		}else if(name[i]=='New Calednia'){name[i] = countryCode[158,1]
		}else if(name[i]=='Papua N Guin'){name[i] = countryCode[172,1]
		}else if(name[i]=='Eq Guinea'){name[i] = countryCode[69,1]
		}else if(name[i]=='Venezuela'){name[i] = countryCode[240,1]
		}else if(name[i]=='Vietnam'){name[i] = countryCode[241,1]
		}else if(name[i]=='St Pierre Mq'){name[i] = countryCode[190,1]
		}else if(name[i]=='Sao Tome Principe'){name[i] = countryCode[194,1]
		}else if(name[i]=='Fm Yemen Dm'){name[i] = countryCode[245,1]
		}else if(name[i]=='Fr Guiana'){name[i] = countryCode[78,1]
		}else if(name[i]=='Rep Moldova'){name[i] = countryCode[145,1]
		}else if(name[i]=='Antigua Barbuda'){name[i] = countryCode[10,1]
		}else if(name[i]=='Brunei'){name[i] = countryCode[34,1]
		}else if(name[i]=='Burma Myanmar '){name[i] = countryCode[152,1]
		}else if(name[i]=='CIS Mongolia'){name[i] = countryCode[147,1]
		}else if(name[i]=='Macedonia'){name[i] = countryCode[131,1]
		}else if(name[i]=='Sint Maarten'){name[i] = countryCode[189,1]
		}else if(name[i]=='Saint Vincent The Grenadines'){name[i] = countryCode[191,1]
		}else if(name[i]=='Timor Leste'){name[i] = countryCode[121,1]
		}else if(name[i]=='Korea'){name[i] = countryCode[119,1]}
		
		name[i] = str_to_lower(name[i])
		
		name[i] = countryCode[name[i]==str_to_lower(countryCode[,1]),2]
	}
	return(name)
} 


iso2name <- function(iso){
	if(!is.character(iso)){iso=as.character(iso)}
	
	if(nchar(iso[1])==2){
		for(i in 1:length(iso)){
			iso[i] = countryCode[iso[i]==countryCode[,3],1]
		}
	}else if(nchar(iso[1])==3){
		for(i in 1:length(iso)){
			iso[i] = countryCode[iso[i]==countryCode[,2],1]
		}
	}
	return(iso)
} 

countryNameShift <- function(db){
	mismatching = NULL
	countrySize = dim(db)[1]
	for(i in 1:countrySize){
		if(sum(rownames(db)[i]==countryCode[,1])==1){
			rownames(db)[i] = countryCode[rownames(db)[i]==countryCode[,1],2]
		} else {
			mismatching = c(mismatching, i)
		}
	}
	
	return(list(db,mismatching))
} 


### Spatial Matrices ###

normalizationMatrix <- function(W, type, threshold=0)
{
	if(type=='eigenvalues'){
		alpha = max(Mod(eigen(W)$values))
#		alpha = sum(W)/ncol(W)
		W = W/alpha
	}else if(type=='row'){
		n = sqrt(length(W))
		for(i in 1:n){ W[i,] = W[i,]/sum(W[i,])}
	
		for(i in 1:n){for(j in 1:n){
			if(W[i,j] < threshold){ W[i,j] = 0}
		}}
		for(i in 1:n){ W[i,] = W[i,]/sum(W[i,]) }
	}
	
	return(W)
}

### Output Functions ###

# Return values of Y for a specific country

cc <- function(Y, country)
{
	return(Y[rownames(Y)==country,])
}

# graph of Y for the country n

plotY <- function(n)
{
	if(is.numeric(n)){
		plot(time, Y[n,], main=rownames(Y)[n], type='l') 
	}else if(is.character(n)){
		plot(time, cc(Y,n), main=n, type='l' )
	}
}

# Linear Interpolation

linearInterpolation <- function(Y)
{
	for(i in 1:dim(Y)[1]){
		Y[i,] = approx(time,Y[i,],time)$y
	}
	return(Y)
}

# Delete empty rows

DER <- function(Y)
{
	I = NULL
	for(i in 1:dim(Y)[1]){
		if(sum(is.na(Y[i,])) == dim(Y)[2]){
			I = c(I,i)
		}
	}
	Y = Y[-I,]
}

### Assessment of data availability ###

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


### Transformation in data.frame ###

mat2df <- function(Y,GF)
{
	Nc = dim(Y)[1]
	Nt = dim(Y)[2]
	countries = rep(NA, (Nc*Nt))
	for(i in 1:(Nc*Nt)){
		if((i%%Nt)==0){ u = i%/%Nt }else{ u = i%/%Nt + 1}
		countries[i] = rownames(Y)[u]
	}
	df = data.frame(countries, rep(time,Nc), as.vector(t(Y)), rep(GF,Nc))
	colnames(df) = c("countries","time", "Y", "GF")
	return(df)
}

df2mat <- function(y)
{
	Y = matrix(y, ncol=length(time), byrow=TRUE)
}

consoMatrix <- function(emptyMat, listAddMat)
{
	addMatrix <- function(basicMat, addMat)
	{
		tempMat = basicMat
		tempMat[rownames(addMat),colnames(addMat)] <- addMat
	
		for(i in 1:dim(tempMat)[1]){
			for(j in 1:dim(tempMat)[2]){
				if(is.na(basicMat[i,j]) & !is.na(tempMat[i,j])){
					basicMat[i,j] = tempMat[i,j]
				}
			}
		}
		
		return(basicMat)
	}
	#-------------
	
	
	N = length(listAddMat)
	
	addMat = listAddMat[[1]]
	
	emptyMat[rownames(addMat),colnames(addMat)] <- addMat
	
	if(N >=2){
		for(i in 1:(N-1)){
			addMat = listAddMat[[i+1]]
			emptyMat = addMatrix(emptyMat,addMat)
		}
	}
	
	return(emptyMat)
	
}

### SAVE ###

save.image(file='dataFunctions.rdata')
