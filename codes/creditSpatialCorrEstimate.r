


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

set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "IND", "ZAF", 'JPN', 'MYS', 'KOR', "FRA", "DEU", "ESP", "PRT", "IRL", "HUN",  "AUS", "NZL", "GRC", "NLD", "THA", "DNK", "SGP")
# "LUX', 'CHL', "IDN", "ITA", "BEL", "ISR", "COL", "TUR", "MEX"
# SAU, RUS< POL, BRA, CZE, CHN, HKG, ARG
# FIN, AUT
# LUX (pas de données W trade)

set = c("FIN", "FRA", "DEU", "ESP", "PRT", "IRL", "GRC", "NLD", "ITA", "BEL")

#set = c( "CAN", "GBR", "USA", "NOR", "CHE", "SWE", "BEL", "FRA", "DEU", "FIN", "ESP", "ITA", "PRT", "GRC", "NLD")

Y = Ycredit[set,]

time = time[colSums(is.na(Y)) == 0] 
Y = Y[,colSums(is.na(Y)) == 0] 



Y = Y[,26:dim(Y)[2]]
time = time[26:length(time)]

ninit=1
yearsInit = as.numeric(substring(time[ninit],1,4))
monthInit = as.numeric(substring(time[ninit],6,7))

for(i in 1:length(W)){
	W[[i]] = W[[i]][set,set]
	if(matrixMethod=="knn"){
		W[[i]] = kLargestW(W[[i]],knn)
	}
}

WW = list()
Cftvw = rep(NA, length(time))
if(freqW == "years"){
	indexInit = which.max(timeW == yearsInit)
	
	for(t in 1:length(time)){
		
		ind = indexInit + floor((t+monthInit-2)/12)
		if(ind>=length(W)){ind=length(W)}
		
#		Cftvw[t] = max(Mod(W[[ind]]))
		WW[[t]] = normalizationMatrix(W=W[[ind]], type=matrixNorm)
		
	}
	
}

W = WW

# --
#w = W[[26]]
#plot(time, spatialMeasure(Y,w, type="aple"), ylim=c(-0.3,1), type="l", lwd=2, 
#     main="Spatial correlation estimates", ylab="", xlab="",xaxs="i",yaxs="i")
#lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='gray', lty=2, lwd=2)

ni = 1
nf = length(time)
Yt = Y[, ni:nf]
Wt = W[ni:nf]
time = time[ni:nf]

plot(c(time[1],time[length(time)] ), c(0,0), col='gray', ylim=c(-0.3,1), type="l", lwd=2, lty=2,
     main="Spatial correlation estimates", ylab="", xlab="",xaxs="i",yaxs="i")





lines(c(time[1],time[length(time)] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[length(time)] ), c(-1,-1), col='gray', lty=2, lwd=2)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.75,0.75), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.75,-0.75), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.5,0.5), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.5,-0.5), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(0.25,0.25), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(-0.25,-0.25), col='gray', lty=3)




lines(c(as.POSIXct("2012-07-22"), as.POSIXct("2012-07-22")), c(-1,1), col="blue")
# Mario Draghi "whatever it takes"-speech
lines(c(as.POSIXct("2012-07-01"), as.POSIXct("2012-07-01")), c(-1,1), col="blue")
 # mécanisme européen de stabilité (MES) est un dispositif européen de gestion des crises financières de la zone euro qui remplace depuis le 1er juillet 2012, au sein du Pacte budgétaire européen, le Fonds européen de stabilité financière (FESF) et le Mécanisme européen de stabilité financière (MESF) qui avaient été mis en place en réponse à la crise de la dette publique dans la zone euro. Il ne concerne que les États membres de la zone euro. 
lines(c(as.POSIXct("2011-07-22"), as.POSIXct("2011-07-22")), c(-1,1), col="blue")
# July 22, 2011: The EU and IMF agree to give Greece another bailout worth about $155 billion. Greece will also get voluntary loans from the private sector to help cover its financial gap
lines(c(as.POSIXct("2010-05-09"), as.POSIXct("2010-05-09")), c(-1,1), col="blue")
#Fonds européen de stabilité financière (FESF) (en allemand, Europäische Finanzstabilisierungsfazilität (EFSF) ; en anglais, European Financial Stability Facility (EFSF)), communément appelé Fonds de secours européen, est un fonds de stabilisation, sous la forme d'un fonds commun de créances1, approuvé par les 27 États membres de l'Union européenne le 9 mai 2010,
lines(c(as.POSIXct("2009-12-08"), as.POSIXct("2009-12-08")), c(-1,1), col="red")
# 8 December 2009 – Greece's credit rating is downgraded by Fitch from A− to BBB+
lines(c(as.POSIXct("2009-10-20"), as.POSIXct("2009-10-20")), c(-1,1), col="red")
#  Greece's budget deficit is expected to reach ~12.5% of GDP, according to disclosure by George Papaconstantinou, finance minister in Greece's new PASOK government (Cabinet of George Papandreou).[5] This deficit exceeds a threshold of 3% of GDP which was set in the Stability and Growth Pact for all eurozone member states.
lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-1,1), col="red") # subprime crisis
lines(c(as.POSIXct("2000-03-01"), as.POSIXct("2000-03-01")), c(-1,1), col="red") # dot-com crisis
lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-1,1), col="orange") # euro creation
lines(c(as.POSIXct("1997-07-20"), as.POSIXct("1997-07-20")), c(-1,1), col="red") # asian crisis
lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-1,1), col="red") # tequila crisis
lines(c(as.POSIXct("1992-02-07"), as.POSIXct("1992-02-07")), c(-1,1), col="orange") 
# Maastricht Treaty (officially the Treaty on European Union) was signed on 7 February 1992
lines(c(as.POSIXct("1989-06-15"), as.POSIXct("1989-06-15")), c(-1,1), col="orange") 
# European Council accepted the Delors Report
lines(c(as.POSIXct("1985-12-20"), as.POSIXct("1985-12-20")), c(-1,1), col="black") # counter-oil shock
lines(c(as.POSIXct("1982-08-15"), as.POSIXct("1982-08-15")), c(-1,1), col="red") # debt crises
lines(c(as.POSIXct("1978-12-20"), as.POSIXct("1978-12-20")), c(-1,1), col="black") # beginning second oil shock
lines(c(as.POSIXct("1973-10-20"), as.POSIXct("1973-10-20")), c(-1,1), col="black") # first oil shock
lines(c(as.POSIXct("1976-01-20"), as.POSIXct("1976-01-20")), c(-1,1), col="orange") # jamaica agreement
lines(c(as.POSIXct("1973-03-20"), as.POSIXct("1973-03-20")), c(-1,1), col="blue") # floating rates of us dollar
lines(c(as.POSIXct("1973-02-20"), as.POSIXct("1973-02-20")), c(-1,1), col="green") # us dollar devaluation
lines(c(as.POSIXct("1971-12-15"), as.POSIXct("1971-12-15")), c(-1,1), col="orange")
lines(c(as.POSIXct("1971-08-15"), as.POSIXct("1971-08-15")), c(-1,1), col="blue") # Nixon stop dollar-gold convertibility
lines(c(as.POSIXct("1971-05-15"), as.POSIXct("1971-05-15")), c(-1,1), col="blue") 
#May 1971, West Germany left the Bretton Woods system, unwilling to revalue the Deutsche Mark.
lines(c(as.POSIXct("1968-03-01"), as.POSIXct("1968-03-01")), c(-1,1), col="red") # london gold pool collapse
lines(c(as.POSIXct("1967-11-01"), as.POSIXct("1967-11-01")), c(-1,1), col="green") # sterling devaluation
lines(c(as.POSIXct("1966-06-01"), as.POSIXct("1966-06-01")), c(-1,1), col="red")
#In 1964, however, the gold price came under stress and experienced an upward trend reaching a new plateau closer to $35.20 in mid-1966 
lines(c(as.POSIXct("1963-07-01"), as.POSIXct("1963-07-01")), c(-1,1), col="blue") # interest tax equalization
lines(c(as.POSIXct("1961-11-01"), as.POSIXct("1961-11-01")), c(-1,1), col="orange") # london gold pool
lines(c(as.POSIXct("1960-10-01"), as.POSIXct("1960-10-01")), c(-1,1), col="red") # After  a  spike  in  the  London price of gold to $40 in October 1960

# color code
# red = crisis
# black = oil shocks
# blue = US or EU policy intervention
# orange = monetary cooperation agreement
# green = big devaluations

nOpt =  21 #3 #nvalues[which.max(CVLL)]
kernel = c('uniform', 'epanechnikov')[2]

lEstim = SRlocal(Y=Yt, W=Wt, nstep=nOpt, option="estimation", kernel=kernel)
lRho = lEstim$rho
#	lVar = lEstim$var
#	lTrd = lEstim$trd

no2 = (nOpt-1)/2
lTime = time[(no2+1):(length(time)-no2)]

lines(lTime, lRho, col="black", lwd=2)




