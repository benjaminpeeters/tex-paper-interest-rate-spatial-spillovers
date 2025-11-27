
rm(list=ls(all.names=TRUE))
gc()


source("functions.r")
source("dataFunctions.r")


source("dataParameters.r")
source("dataAdjustment.r")

x11(height=10.5, width=17)
layout(matrix( c(1, 1, 2, 3), ncol=2))

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.,1), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)


kernel = c('uniform', 'epanechnikov')[2]
nOpt =  11 #nvalues[which.max(CVLL)]


lEstim1 = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
lRho1 = lEstim1$rho
lVar1 = lEstim1$var
lTrd1 = lEstim1$trd

no2 = (nOpt-1)/2
lTime1 = time[(no2+1):(length(time)-no2)]
lines(lTime1, lRho1, col="green", lwd=4)


time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "CAN", "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "BRA", "TUR", 'BGD', 'CHN', "HKG") 
HKGmergeCHN = TRUE
source("dataAdjustment.r")

lEstim2 = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)

lRho2 = lEstim2$rho
lVar2 = lEstim2$var
lTrd2 = lEstim2$trd

no2 = (nOpt-1)/2
lTime2 = time[(no2+1):(length(time)-no2)]
lines(lTime2, lRho2, col="blue", lwd=4)

time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', "CAN",'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE', 'CHN', 'HKG')
HKGmergeCHN = TRUE
source("dataAdjustment.r")


lEstim3 = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)

lRho3 = lEstim3$rho
lVar3 = lEstim3$var
lTrd3 = lEstim3$trd

no2 = (nOpt-1)/2
lTime3 = time[(no2+1):(length(time)-no2)]
lines(lTime3, lRho3, col="red", lwd=4)


time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2018-09-01"), "month")
stringTime = format(time, "%Y-%m-%d")
set = c("AUS", "DNK",  "USA",  "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "BRA", "TUR", 'BGD', "CAN",'MYS', 'RUS', 'VNM', "GBR", 'CZE', 'CHL', 'SGP', 'ISR', 'ARG', "EUR", 'COL', "MEX", 'HRV', 'IDN', 'KOR', 'THA', 'AZE')
HKGmergeCHN = FALSE
source("dataAdjustment.r")


lEstim4 = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)

lRho4 = lEstim4$rho
lVar4 = lEstim4$var
lTrd4 = lEstim4$trd

no2 = (nOpt-1)/2
lTime4 = time[(no2+1):(length(time)-no2)]
lines(lTime4, lRho4, col="black", lwd=4)


