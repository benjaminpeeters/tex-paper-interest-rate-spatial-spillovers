#### PARAMETERS ####

#source("dataParameters.r")
load(file='dataFunctions.rdata')
load(file='functions.rdata')

load(file = "modifiedData/shortTermInterestRate.rdata")
load(file = "modifiedData/regressors.rdata")
if(matrixType=="geographical"){
	load(file = "modifiedData/spatialMatrix.rdata")
	freqW = "no"
}else if(matrixType=="fdi"){
	load(file = "modifiedData/matrixFDI.rdata")
}else if(matrixType=="tradeNBER"){
	load(file = "modifiedData/matrixTrade.rdata")
}else if(matrixType=="comtrade"){
	load(file = "modifiedData/matrixComtrade.rdata")
}

if(replaceCHN=="HKG" | replaceCHN=="TWN"){
	setOrigin = set
	set=set[-(set=="CHN")*seq(1,length(set))]
}


if(shadowRateBool & !credit ){
	Y = Yshadow[set,]
}else{
	Y = Y[set,]
}


if(replaceCHN=="HKG"){
	set = setOrigin
	set=set[-(set=="HKG")*seq(1,length(set))]
}else if(replaceCHN=="TWN"){
	set = setOrigin
	set=set[-(set=="TWN")*seq(1,length(set))]
}

# thanks to previous linear interpolation, there's no column with NA except in bounds/borders
time = time[colSums(is.na(Y)) == 0] 
Y = Y[,colSums(is.na(Y)) == 0] 

#### GLOBAL FACTOR ####

# load(file = "modifiedData/GF.rdata")
# # take into account data limitation about GF
# time = time[1:297]
# Y = Y[,1:297]
# GF = GF[136:length(GF)]

# # GF standardization
# GF = GF/max(max(GF), abs(min(GF)))



#### CUT ####

#end = length(time)
#time = time[170:end]
#Y = Y[,170:end]

#### changes of frequency #####

period = 1 # monthly
#~ period = 3 # quartely
#~ period = 12 # annually

t = seq(1,dim(Y)[2], by=period)
# t = c(180:length(t))
Y = Y[,t] 
#INFLATION = INFLATION[,t] 
time = time[t]
#~ GF = GF[t]



#if(smoothing){
#	for(i in 1:dim(Y)[1]){
#		Y[i,] = smooth.spline(y=Y[i,],x=time, spar=0.3)$y
#	}
#}



#### INDIVIDUAL REGRESSORS ####


INFLATION = INFLATION[set,]
INFLATION = INFLATION[,colSums(is.na(Y)) == 0] 
ninit = which.max(colnames(Y)[1]==colnames(INFLATION))
nend  = which.max(colnames(Y)[ncol(Y)]==colnames(INFLATION))
INFLATION = INFLATION[,ninit:nend]


UNEMPL = UNEMPL[set,]
UNEMPL = UNEMPL[,colSums(is.na(Y)) == 0] 
ninit = which.max(colnames(Y)[1]==colnames(UNEMPL))
nend  = which.max(colnames(Y)[ncol(Y)]==colnames(UNEMPL))
UNEMPL = UNEMPL[,ninit:nend]


IPP = IPP[set,]
IPP = IPP[,colSums(is.na(Y)) == 0] 
ninit = which.max(colnames(Y)[1]==colnames(IPP))
nend  = which.max(colnames(Y)[ncol(Y)]==colnames(IPP))
IPP = IPP[,ninit:nend]

#### 

nend = (dim(Y)[2]-4)
if(sum(filter !='no')>0){ninit = 11+6}else{ninit=1}

time = time[ninit:nend]
INFLATION = INFLATION[,ninit:nend]
UNEMPL = UNEMPL[,ninit:nend]
IPP = IPP[,ninit:nend]
Y = Y[,ninit:nend]

############
# MATRICES #
############


# normalisation par part dans le commerce mondiale (division par la part de marché)
# = équivalent a une normalization en ligne
#wsum = sum(w)
#share = rep(NA,dim(w)[1])
#for(i in 1:dim(w)[1]){
#	share[i] = sum(w[i,])/wsum
#	w[i,] = w[i,]/ share[i]
#}




############################################# taux ouverture
#WW = W
#for(i in 1:length(W)){
#	colSW = colSums(W[[i]])
#	rowSW = rowSums(W[[i]])
#	for(c in 1:dim(W[[i]])[1]){ for(r in 1:dim(W[[i]])[1]){
#		W[[i]][r,c] = W[[i]][r,c]*colSW[c]/rowSW[r]
#	}}
#}

#	for(c in 1:dim(w)[1]){ for(r in 1:dim(w)[1]){
#		w[r,c] = w[r,c]*colSW[c]/rowSW[r]
#	}}


#############################################


if(matrixType=="geographical"){
	W = list()
	for(t in 1:length(time)){W[[t]] = w}
}

for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
	#===========================
#	colSW = colSums(W[[i]])
#	rowSW = rowSums(W[[i]])
#	for(c in 1:dim(W[[i]])[1]){ for(r in 1:dim(W[[i]])[1]){
#		W[[i]][r,c] = W[[i]][r,c]*colSW[c]/rowSW[r]
#	}}
	#===========================
	if(matrixMethod=="knn"){
		W[[i]] = kLargestW(W[[i]],knn)
	}
}


yearsInit = as.numeric(substring(time[ninit],1,4))
monthInit = as.numeric(substring(time[ninit],6,7))


WW = list()
Cftvw = rep(NA, length(time))
if(freqW == "years"){
	indexInit = which.max(timeW == yearsInit)
	
	for(t in 1:length(time)){
		
		# step
#		ind = indexInit + floor((t+monthInit-2)/12)
#		if(ind>=length(W)){ind=length(W)}
#		Cftvw[t] = max(Mod(W[[ind]]))
#		WW[[t]] = normalizationMatrix(W=W[[ind]], type=matrixNorm)
		
		# interpolation linear
		Afloat = ((t+monthInit-1)/12)
		Aint = floor(Afloat)
		
		ind = indexInit + Aint
		indNext = ind+1
		
		
		relWeight = Afloat - Aint
		if(ind>=length(W)){ind=length(W); indNext= ind}
		
		Wa = (1-relWeight)*W[[ind]] + relWeight*W[[indNext]]
		
		Cftvw[t] = max(Mod(Wa))
		WW[[t]] = normalizationMatrix(W=Wa, type=matrixNorm)
		
	}
	
}else if(freqW == "no"){
	
	for(t in 1:length(time)){
		
		WW[[t]] = normalizationMatrix(W=W[[1]], type=matrixNorm)
		
	}
	
}

W = WW

Wus = WW
for(t in 1:length(time)){
	 
	Wus[[t]][,colnames(Wus[[t]])!='USA'] = 0
	Wus[[t]][colnames(Wus[[t]])=='USA',] = 0
	Wus[[t]] = Wus[[t]]*sum(W[[t]])/sum(Wus[[t]])
	
}


w = W[[1]]

# W inter-core interactions vs core-periphery interactions

wcore = w
wcore[,colnames(wcore)!='USA' &
	colnames(wcore)!='EUR' &
	colnames(wcore)!='JPN' &
	colnames(wcore)!='GBR'] = 0

wcore[colnames(wcore)!='USA' &
		colnames(wcore)!='EUR' &
		colnames(wcore)!='JPN' &
		colnames(wcore)!='GBR' ,] = 0

wanch = w
wanch[,colnames(wanch)!='USA' &
	colnames(wanch)!='EUR' &
	colnames(wanch)!='JPN' &
	colnames(wanch)!='GBR'] = 0

wanch[colnames(wanch)=='USA' |
		colnames(wanch)=='EUR' |
		colnames(wanch)=='JPN' |
		colnames(wanch)=='GBR' ,] = 0
		
wperi = w
wperi[,colnames(wperi)=='USA' |
	colnames(wperi)=='EUR' |
	colnames(wperi)=='JPN' |
	colnames(wperi)=='GBR'] = 0

wperi[colnames(wperi)=='USA' |
		colnames(wperi)=='EUR' |
		colnames(wperi)=='JPN' |
		colnames(wperi)=='GBR' ,] = 0
		
 #US vs multipolar

 #w = w/w
wus = w; wmulti = w
wus[,colnames(wus)!='USA'] = 0
wus[colnames(wus)=='USA',] = 0


w = alpha*wmulti + (1 - alpha)*wus
w = w*multWfactor

#-------------




# upper bound of policy interest rates

r = 0
for(i in 1:dim(Y)[1]){
	for(j in 1:dim(Y)[2]){
		if(Y[i,j] > upperBound){Y[i,j] = upperBound; r=r+1;}
	}
}
cat("Nbr of cutted values = ", 100*r/(dim(Y)[1]*dim(Y)[2]),"% of the database \n")

wtot = W[[1]]
for(i in 2:180){
		wtot = wtot + W[[i]]
}
weight = rep(NA, nrow(Y))
for(i in 1:nrow(Y)){
	weight[i] = sum(wtot[i,])
}
weight = cbind(colnames(wtot), weight)


#### SAVE ####

save(W, wtot, w, wus, wmulti, wcore, wperi, wanch, Y, Ycredit, INFLATION, UNEMPL, IPP, time, Cftvw,  file = "modifiedData/data.rdata")




