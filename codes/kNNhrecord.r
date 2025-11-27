
source("start.r")
######

kernel = c('uniform', 'epanechnikov')[2]


path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

##### load simulations #####

load(file = path("setI"))

rho1 = RECORD[[2]]
time1 = RECORD[[5]]
scale1 = RECORD[[9]]
sensi1 = RECORD[[10]]
n1 = length(RECORD[[8]])


# if no extended time for FDI matrices comparisons (with Sa dataset that stop in 2005)
#Y = Y[,1:which.max(colnames(Y)=='2005-12-01')]
#time = as.POSIXct(colnames(Y))
#W = W[1:length(Y)]


#NO2 =  c(1,2,3,4,5,7,10,15,20)
#NOPT = NO2*2+1

NOPT=nOpt

for(nOpt in NOPT){
	
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
	
	######
	
	lRho = lEstim$rho
	lVar = lEstim$var
	lTrd = lEstim$trd
	
	no2 = (nOpt-1)/2
	lTime = time[(no2+1):(length(time)-no2)]
	
	######
	
	lCftvw = Cftvw[(no2+1):(length(time)-no2)]
	lratio = lRho/lCftvw
	
	scaleFactor = lCftvw 
	sensitiveness = lratio
	
	loglik = sum(lEstim$loglikPoint)
	
	######
	
	RECORD = list(lEstim, lRho, lVar, lTrd, lTime, no2, nOpt, set, scaleFactor, sensitiveness, knn, shadowRateBool, Y, W, kernel, time, loglik)
	

#	nameSimu = paste(nameSet,'-',nameMatrix, '-nOpt',nOpt, nameCHN,'-noTimeExtended', sep='')
#	nameSimu = paste(nameSet,'-',nameMatrix, '-nOpt',nOpt, nameCHN,'-SaEquityDebtDistance-noTimeExtended', sep='')
	
	fileName = paste("recordSimulationResults/record-", nameSimu,".rdata", sep='')
	save(RECORD, file = fileName)
	
	
	plot(time1, rho1, type='l', lty=1, col='green', lwd=3)
	abline(h=seq(0,1,by=0.1), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
	lines( lTime, lRho, lty=2, lwd=3)
	cat(' - ', nameSimu, '\n')
	cat(' - loglik =', loglik, '\n' )
	
}


stop()




##############################
###### GRAPH BANDWIDTH #######
##############################


path = function(X){ return(paste("recordSimulationResults/record-setI-MatrixSpatial-nOpt",X,"-kNN29.rdata", sep=''));}

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta', 'darkgreen', 'yellow4')
lty = c(1:6,2:4)


##### load simulations #####

load(file = path(NOPT[2]))

rhoBase = RECORD[[2]]
timeBase = RECORD[[5]]
scaleBase = RECORD[[9]]
sensiBase = RECORD[[10]]
lBase =length(timeBase)
caliTBase = which.max(timeBase == "2010-01-01 GMT"):which.max(timeBase == "2015-01-01 GMT")


load(file = path(NOPT[1]))
rho1 = RECORD[[2]]
time1 = RECORD[[5]]
scale1 = RECORD[[9]]
sensi1 = RECORD[[10]]
l1 =length(time1)
caliT1 = which.max(time1 == "2010-01-01 GMT"):which.max(time1 == "2015-01-01 GMT")

load(file = path(NOPT[3]))
rho3 = RECORD[[2]]
time3 = RECORD[[5]]
scale3 = RECORD[[9]]
sensi3 = RECORD[[10]]
l3 =length(time3)
caliT3 = which.max(time3 == "2010-01-01 GMT"):which.max(time3 == "2015-01-01 GMT")

load(file = path(NOPT[4]))
rho4 = RECORD[[2]]
time4 = RECORD[[5]]
scale4 = RECORD[[9]]
sensi4 = RECORD[[10]]
l4 =length(time4)
caliT4 = which.max(time4 == "2010-01-01 GMT"):which.max(time4 == "2015-01-01 GMT")

load(file = path(NOPT[5]))
rho5 = RECORD[[2]]
time5 = RECORD[[5]]
scale5 = RECORD[[9]]
sensi5 = RECORD[[10]]
l5 =length(time5)
caliT5 = which.max(time5 == "2010-01-01 GMT"):which.max(time5 == "2015-01-01 GMT")

load(file = path(NOPT[6]))
rho6 = RECORD[[2]]
time6 = RECORD[[5]]
scale6 = RECORD[[9]]
sensi6 = RECORD[[10]]
l6 =length(time6)
caliT6 = which.max(time6 == "2010-01-01 GMT"):which.max(time6 == "2015-01-01 GMT")

load(file = path(NOPT[7]))
rho7 = RECORD[[2]]
time7 = RECORD[[5]]
scale7 = RECORD[[9]]
sensi7 = RECORD[[10]]
l7 =length(time7)
caliT7 = which.max(time7 == "2010-01-01 GMT"):which.max(time7 == "2015-01-01 GMT")

load(file = path(NOPT[8]))
rho8 = RECORD[[2]]
time8 = RECORD[[5]]
scale8 = RECORD[[9]]
sensi8 = RECORD[[10]]
l8 =length(time8)
caliT8 = which.max(time8 == "2010-01-01 GMT"):which.max(time8 == "2015-01-01 GMT")

load(file = path(NOPT[9]))
rho9 = RECORD[[2]]
time9 = RECORD[[5]]
scale9 = RECORD[[9]]
sensi9 = RECORD[[10]]
l9 =length(time9)
caliT9 = which.max(time9 == "2010-01-01 GMT"):which.max(time9 == "2015-01-01 GMT")

# normalization

#scaleBase = scaleBase/scaleBase[1]
#scale1 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale3 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale4 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale5 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale6 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale7 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale8 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]
#scale9 = scaleBase[max(0,(length(timeBase) - length(time1))/2) +1]* scale1/scale1[1]

#sensiBase = sensiBase/sensiBase[1]
#sensi1 =  sensi1/sensi1[1] 
#sensi3 =  sensi3/sensi3[1]; sensi3 = sensi3 + (mean(sensiBase[caliTBase]) - mean(sensi3[caliT3]))
	# sensiBase[max(0,(length(timeBase) - length(time1))/2) +1]* sensi1/sensi1[1]
#sensi3 = sensiBase[max(0,(length(timeBase) - length(time3))/2) +1]* sensi3/sensi3[1]
#sensi4 = sensiBase[max(0,(length(timeBase) - length(time4))/2) +1]* sensi4/sensi4[1]
#sensi5 = sensiBase[max(0,(length(timeBase) - length(time5))/2) +1]* sensi5/sensi5[1]
#sensi6 = sensiBase[max(0,(length(timeBase) - length(time6))/2) +1]* sensi6/sensi6[1]
#sensi7 = sensiBase[max(0,(length(timeBase) - length(time7))/2) +1]* sensi7/sensi7[1]
#sensi8 = sensiBase[max(0,(length(timeBase) - length(time8))/2) +1]* sensi8/sensi8[1]
#sensi9 = sensiBase[max(0,(length(timeBase) - length(time9))/2) +1]* sensi9/sensi9[1]


#pdf('baselineResultsDiffBandwidth.pdf',width=16, height=12)
dev.new(width=16, height=12)

#layout(matrix( c(1, 1, 2, 3), ncol=2))
layout(matrix( c(1, 1, 3, 3, 5, 2, 2, 4, 4, 5), ncol=2))

par(oma = c(0,4,4,0) + 0.1, mar = c(0,0,3,3) + 0.1)

plot(timeBase, rhoBase, ylim=c(0.1,0.82), col=col[1], lty=lty[1], type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste(rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(time1, rho1, col=col[2], lty=lty[2], lwd=3)
lines(time3, rho3, col=col[3], lty=lty[3], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste(rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(time4, rho4, col=col[4], lty=lty[4], lwd=3)
lines(time5, rho5, col=col[5], lty=lty[5], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main='', ylab="", xlab="",xaxs="i",yaxs="i")

lines(time6, rho6, col=col[6], lty=lty[6], lwd=3)
lines(time7, rho7, col=col[7], lty=lty[7], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main='', ylab="", xlab="",xaxs="i",yaxs="i")

lines(time8, rho8, col=col[8], lty=lty[8], lwd=3)
lines(time9, rho9, col=col[9], lty=lty[9], lwd=3)

plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))


legend = c(paste('b = ',NO2[2],', h = ', NOPT[2], sep=''), 
			paste('b = ',NO2[1],', h = ', NOPT[1], sep=''),
			paste('b = ',NO2[3],', h = ', NOPT[3], sep=''),
			paste('b = ',NO2[4],', h = ', NOPT[4], sep=''),
			paste('b = ',NO2[5],', h = ', NOPT[5], sep=''),
			paste('b = ',NO2[6],', h = ', NOPT[6], sep=''),
			paste('b = ',NO2[7],', h = ', NOPT[7], sep=''),
			paste('b = ',NO2[8],', h = ', NOPT[8], sep=''),
			paste('b = ',NO2[9],', h = ', NOPT[9], sep=''))

legend(-.85, 1.2, legend = legend, col = col, lty=lty,
               ncol = 5, cex = 2.2, lwd = 3, bty='n')



#dev.off()




########################################
###### GRAPH k-Nearest Neighbors #######
########################################


path = function(X){ return(paste("recordSimulationResults/record-setI-MatrixSpatial-nOpt5-kNN",X,".rdata", sep=''));}

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta', 'darkgreen', 'yellow4')
lty = c(1:6,2:4)


KNN = c(29, 25, 20, 15, 10, 8, 6, 4, 2)

##### load simulations #####

load(file = path(KNN[1]))

rhoBase = RECORD[[2]]
timeBase = RECORD[[5]]
scaleBase = RECORD[[9]]
sensiBase = RECORD[[10]]

load(file = path(KNN[2]))
rho2 = RECORD[[2]]
time2 = RECORD[[5]]
scale2 = RECORD[[9]]
sensi2 = RECORD[[10]]

load(file = path(KNN[3]))
rho3 = RECORD[[2]]
time3 = RECORD[[5]]
scale3 = RECORD[[9]]
sensi3 = RECORD[[10]]


load(file = path(KNN[4]))
rho4 = RECORD[[2]]
time4 = RECORD[[5]]
scale4 = RECORD[[9]]
sensi4 = RECORD[[10]]

load(file = path(KNN[5]))
rho5 = RECORD[[2]]
time5 = RECORD[[5]]
scale5 = RECORD[[9]]
sensi5 = RECORD[[10]]

load(file = path(KNN[6]))
rho6 = RECORD[[2]]
time6 = RECORD[[5]]
scale6 = RECORD[[9]]
sensi6 = RECORD[[10]]

load(file = path(KNN[7]))
rho7 = RECORD[[2]]
time7 = RECORD[[5]]
scale7 = RECORD[[9]]
sensi7 = RECORD[[10]]

load(file = path(KNN[8]))
rho8 = RECORD[[2]]
time8 = RECORD[[5]]
scale8 = RECORD[[9]]
sensi8 = RECORD[[10]]

load(file = path(KNN[9]))
rho9 = RECORD[[2]]
time9 = RECORD[[5]]
scale9 = RECORD[[9]]
sensi9 = RECORD[[10]]



pdf('baselineResultsDiffKNN.pdf',width=16, height=12)
#dev.new(width=16, height=12)

#layout(matrix( c(1, 1, 2, 3), ncol=2))
layout(matrix( c(1, 1, 3, 3, 5, 2, 2, 4, 4, 5), ncol=2))

par(oma = c(0,4,4,0) + 0.1, mar = c(0,0,3,3) + 0.1)

plot(timeBase, rhoBase, ylim=c(0.1,0.82), col=col[1], lty=lty[1], type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste(rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(time1, rho1, col=col[2], lty=lty[2], lwd=3)
lines(time3, rho3, col=col[3], lty=lty[3], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste(rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(time4, rho4, col=col[4], lty=lty[4], lwd=3)
lines(time5, rho5, col=col[5], lty=lty[5], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main='', ylab="", xlab="",xaxs="i",yaxs="i")

lines(time6, rho6, col=col[6], lty=lty[6], lwd=3)
lines(time7, rho7, col=col[7], lty=lty[7], lwd=3)


plot(timeBase, rhoBase, ylim=c(0.1,0.82), col='green', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main='', ylab="", xlab="",xaxs="i",yaxs="i")

lines(time8, rho8, col=col[8], lty=lty[8], lwd=3)
lines(time9, rho9, col=col[9], lty=lty[9], lwd=3)

plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))


legend = c(paste('k = ',KNN[1], sep=''), 
			paste('k = ',KNN[2], sep=''), 
			paste('k = ',KNN[3], sep=''), 
			paste('k = ',KNN[4], sep=''), 
			paste('k = ',KNN[5], sep=''), 
			paste('k = ',KNN[6], sep=''), 
			paste('k = ',KNN[7], sep=''), 
			paste('k = ',KNN[8], sep=''), 
			paste('k = ',KNN[9], sep=''))

legend(-.85, 1.2, legend = legend, col = col, lty=lty,
               ncol = 5, cex = 2.2, lwd = 3, bty='n')



dev.off()


#######################################
###### GRAPH loglikelyhood k-NN #######
#######################################



path = function(X){ return(paste("recordSimulationResults/record-setI-MatrixSpatial-nOpt5-kNN",X,".rdata", sep=''));}

load(file = path(29))
time = RECORD[[5]]
n = length(RECORD[[8]])


##### load simulations #####

KNN = rep(NA, 29)
LOGLIK = rep(NA,29)
LOGLIK_n = rep(NA,29)

for(i in 1:length(KNN)){
	
	load(file = path(i))
	
	KNN[i] = RECORD[[11]]
	LOGLIK[i] = RECORD[[17]]
	LOGLIK_n[i] = LOGLIK[i]/(n*length(time))
	
}


bestKNN = KNN[which.max(LOGLIK_n)]



pdf('loglikelihoodNOpt5DiffKNN.pdf',width=19, height=8)
#dev.new(width=19, height=8)

layout(matrix( c(1, 2), ncol=2))
par(oma = c(0,0,0,0) + 0.1, mar = c(5,5,2,1) + 0.1)


plot(KNN, LOGLIK_n, type='b', xlab='Number of nearest neighbors, k', ylab='Log-likelihood, L/(n*T)', lwd=2, cex=2, cex.axis=2, cex.lab=2)
grid()
lines(c(bestKNN, bestKNN), c(-10e10, 10e10), col='red', lwd=2)

plot(KNN[8:29], LOGLIK_n[8:29], type='b', xlab='Number of nearest neighbors, k', ylab='Log-likelihood, L/(n*T)', lwd=2, cex=2, cex.axis=2, cex.lab=2)
grid()
lines(c(bestKNN, bestKNN), c(-10e10, 10e10), col='red', lwd=2)

dev.off()


#######################################
###### GRAPH kernel #######
#######################################

pdf('baselineEpaVsUniKernel.pdf',width=15, height=8)
#dev.new(width=15, height=8)

par(oma = c(0,0,0,0) + 0.1, mar = c(2,5,2,2) + 0.1)

plot(time1, rho1, type='l', lty=1, col='green', lwd=3, xlab='', ylab = expression(paste('spatial correlation:', rho[t])), cex.lab=2, cex.axis=2)
abline(h=seq(0,1,by=0.1), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
lines( lTime, lRho, lty=2, lwd=3, col='red')
legend('bottomright', legend = c('Epanechnikov kernel', 'Uniform kernel'), col=c('green', 'red'), lty=c(1,2), cex=2, lwd=3, bty='y', bg='white')


dev.off()



#######################################
###### GRAPH FDI MATRICES #######
#######################################


path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}
load(file = path("setFDI"))

rhoTrade = RECORD[[2]]
timeTrade = RECORD[[5]]
scaleTrade = RECORD[[9]]
sensiTrade = RECORD[[10]]



path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaTotalWithoutReserveDistance-timeExtended.rdata", sep=''));}
load(file = path("setFDI"))
rhoTotWoRes = RECORD[[2]]
timeTotWoRes = RECORD[[5]]
scaleTotWoRes = RECORD[[9]]
sensiTotWoRes = RECORD[[10]]

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaTotalWithReserveDistance-timeExtended.rdata", sep=''));}
load(file = path("setFDI"))
rhoTotWRes = RECORD[[2]]
timeTotWRes = RECORD[[5]]
scaleTotWRes = RECORD[[9]]
sensiTotWRes = RECORD[[10]]


path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaFdiOnlyDistance-timeExtended.rdata", sep=''));}
load(file = path("setFDI"))
rhoFdi = RECORD[[2]]
timeFdi = RECORD[[5]]
scaleFdi = RECORD[[9]]
sensiFdi = RECORD[[10]]

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaEquityDebtDistance-timeExtended.rdata", sep=''));}
load(file = path("setFDI"))
rhoEqDe = RECORD[[2]]
timeEqDe = RECORD[[5]]
scaleEqDe = RECORD[[9]]
sensiEqDe = RECORD[[10]]




pdf('TradeMatrixVsSaMatrices.pdf',width=15, height=8)
#dev.new(width=15, height=8)

par(oma = c(0,0,0,0) + 0.1, mar = c(2,5,2,2) + 0.1)
plot(timeTrade, rhoTrade, type='l', lty=1, col='green', lwd=3, ylim=c(0.,.8), xlab='', ylab = expression(paste('spatial correlation:', rho[t])), cex.lab=2, cex.axis=2)

abline(h=seq(0,1,by=0.1), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)

lines(timeTotWRes, rhoTotWRes, lty=2, lwd=3, col='black')

#lines(timeTotWoRes, rhoTotWoRes, lty=2, lwd=4, col='orange')

lines(timeFdi, rhoFdi, lty=3, lwd=3, col='blue')

lines(timeEqDe, rhoEqDe, lty=4, lwd=3, col='red')


legend = c(expression(paste('Trade Matrix: ', W[t]^multi)), 
	expression(paste("Total exposure: ", W[t]^totFF)), 
	expression(paste('FDI: ', W[t]^FDI)), 
	expression(paste('Equity and Debt: ', W[t]^EqDe)) )

legend('bottomright', legend =legend, col=c('green', 'black', 'blue', 'red'), lty=1:4, cex=2, lwd=3, bty='y', bg='white')


dev.off()

cor(cbind(rhoTrade,rhoTotWRes, rhoFdi, rhoEqDe))


#######################################
###### LOG-LIKELIHHOOD TABLE #######
#######################################


path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-GeographicalDistance.rdata", sep=''));}

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-ConstantTrade.rdata", sep=''));}

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaTotalWithoutReserveDistance-timeExtended.rdata", sep=''));} # timeExtended
path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaTotalWithReserveDistance-noTimeExtended.rdata", sep=''));} #noTimeExtended
path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaFdiOnlyDistance-noTimeExtended.rdata", sep=''));}
path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-SaEquityDebtDistance-noTimeExtended.rdata", sep=''));}

##### load simulations #####

load(file = path("setI"))

load(file = path("setFDI"))

RECORD[[17]]/(length(RECORD[[5]])*length(RECORD[[8]]))
