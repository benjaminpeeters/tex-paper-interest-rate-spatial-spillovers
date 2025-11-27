
source("start.r")
######

kernel = c('uniform', 'epanechnikov')[2]


if(coreMatrix!='Spatial'){
	W = subMatrix(W, coreMatrix)
}

lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)

######

lRho = lEstim$rho
lVar = lEstim$var
lTrd = lEstim$trd

no2 = (nOpt-1)/2
lTime = time[(no2+1):(length(time)-no2)]

#plot(lTime, lRho, col="green", lwd=4)

######

lCftvw = Cftvw[(no2+1):(length(time)-no2)]
lratio = lRho/lCftvw

scaleFactor = lCftvw 
sensitiveness = lratio

loglik = sum(lEstim$loglikPoint)

######

RECORD = list(lEstim, lRho, lVar, lTrd, lTime, no2, nOpt, set, scaleFactor, sensitiveness, knn, shadowRateBool, Y, W, kernel, time, loglik)

fileName = paste("recordSimulationResults/record-", nameSimu,".rdata", sep='')
save(RECORD, file = fileName)


plot(lTime, lRho, type='l')
cat(' - ', nameSimu, '\n')
cat(' - loglik =', loglik, '\n' )





############################################
# Residuals

