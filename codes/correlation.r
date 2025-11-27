
source("dataParameters.r")
load(file='dataFunctions.rdata')
load(file='functions.rdata')

load(file = "modifiedData/shortTermInterestRate.rdata")
load(file = "modifiedData/regressors.rdata")
if(matrixType=="geographical"){
	load(file = "modifiedData/spatialMatrix.rdata")
}else if(matrixType=="fdi"){
	load(file = "modifiedData/matrixFDI.rdata")
}else if(matrixType=="trade"){
	load(file = "modifiedData/matrixTrade.rdata")
}else if(matrixType=="comtrade"){
	load(file = "modifiedData/matrixComtrade.rdata")
}

#set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", 'JPN', "MEX", "TUR", 'MYS', 'COL', 'ISR', 'KOR', "BEL", "FRA", "DEU", "FIN", "ESP", "ITA", "PRT", "GRC", "NLD")
# "IDN", "CHL"
# "THA", "DNK", "SGP"
#  "EUR"
# LUX (pas de données W trade)

#set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "BEL", "FRA", "DEU", "FIN", "ESP", "ITA", "PRT", "GRC", "NLD")

#Y = INFLATION[set,]

# ----

#set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "IND", "ZAF", 'JPN', 'MYS', 'KOR', "FRA", "DEU", "ESP", "PRT", "IRL", "HUN",  "AUS", "NZL", "GRC", "NLD", "THA", "DNK", "SGP")
# "LUX', 'CHL', "IDN", "ITA", "BEL", "ISR", "COL", "TUR", "MEX"
# SAU, RUS< POL, BRA, CZE, CHN, HKG, ARG
# FIN, AUT
# LUX (pas de données W trade)

#set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "BEL", "FRA", "DEU", "FIN", "ESP", "ITA", "PRT", "GRC", "NLD")

#Y = Ycredit[set,]

# -----
#set = set[-which.max(set=="BGD")]

Y = Y[set,]

time = time[colSums(is.na(Y)) == 0] 
Y = Y[,colSums(is.na(Y)) == 0] 

#------



bw = 1*12 #6*12;
ti = (bw/2) + 1; 
tf = length(time) - (bw/2) #- 80
n = length(set)

MC = matrix(rep(NA, n^2), n); colnames(MC) = set; rownames(MC) = set;
quantileMC = matrix(rep(NA, (tf-ti+1)*5), 5); 
rownames(quantileMC) = c("0%","25%","50%","75%","100%"); colnames(quantileMC) = as.character(time[ti:tf])

k=0;
for(t in ti:tf){
	k=k+1
	for(i in 1:n){for(j in 1:n){ 
		MC[i,j] = cor(Y[i,(t-bw/2):(t+bw/2)],Y[j,(t-bw/2):(t+bw/2)]) 
	}}
	 levelplot(MC, col.regions = heat.colors(100)[length(heat.colors(100)):1]   , main="")
#	quantileMC[,k] = quantile(MC[-seq(1,n^2,n+1)]) # on enlève les elements de la diagonale
#	quantileMC[3,k] = mean(MC[-seq(1,n^2,n+1)]) # on enlève les elements de la diagonale
}

# centred
abscisse = time[(ti):(tf)]
# after
#~ abscisse = time[(ti-bw/2):(tf-bw/2)]

plot(abscisse, quantileMC[3,], 
		type="l", lwd=4, ylim=c(-1,1), xlab="", ylab="correlation", col="black")
		
#~ lines(time[ti:tf], rep(0,tf-ti+1), lty=2, lwd=0.5, col="gray")
grid()

lines(c(as.POSIXct("2007-09-15"), as.POSIXct("2007-09-15")), c(-1,1), col="blue", lty=4)
lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-1,1), col="blue", lty=4)

lines(abscisse, quantileMC[2,], lty=1, lwd=2, col="red")
lines(abscisse, quantileMC[4,], lty=1, lwd=2, col="red")
lines(abscisse, quantileMC[1,], lty=3, lwd=1, col="red")
lines(abscisse, quantileMC[5,], lty=3, lwd=1, col="red")


