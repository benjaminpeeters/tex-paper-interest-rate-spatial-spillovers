
rm(list=ls(all.names=TRUE))
gc()

source("functions.r")
source("dataFunctions.r")
source("dataParameters.r")
source("dataAdjustment.r")


kernel = c('uniform', 'epanechnikov')[2]
nOpt =  21 #nvalues[which.max(CVLL)]
knn='all'

#basicSet = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD')

basicSet = c("AUS", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', "CAN",'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE')

#=======================

time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c(basicSet, 'CHN', "HKG") 
HKGmergeCHN = TRUE
source("dataAdjustment.r")

#lEstim1 = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)


#=======================

time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c(basicSet, 'CHN') 
HKGmergeCHN = FALSE
source("dataAdjustment.r")
knn = 19

CHN = Y[(rownames(Y)=='CHN')*seq(1, dim(Y)[1]),]
Ytot = Y
Y = Y[-(rownames(Y)=='CHN')*seq(1, dim(Y)[1]),]
set = basicSet

for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
	if(matrixMethod=="knn"){
		W[[i]] = kLargestW(W[[i]],knn)
	}
	W[[i]] = normalizationMatrix(W=W[[i]], type=matrixNorm)
}


X = list()
randWalk = rep(NA, length(time))
for(t in 1:length(time)){
	X[[t]] = as.matrix(rep(CHN[t], dim(Y)[1]))
	
#	if(t==1){randWalk[t] = rnorm(1,0,1)}
#	else{ randWalk[t] = randWalk[t-1] + rnorm(1,0,1)} 
#	X[[t]] = as.matrix(rep(randWalk[t], dim(Y)[1]))
}


lEstim2 = SRlocal(Y=Y, W=W, X=X, nstep=nOpt, option="estimation", kernel=kernel)

#plot(c(lEstim2$beta), type='l')

plot(lEstim2$rho, type='l')
