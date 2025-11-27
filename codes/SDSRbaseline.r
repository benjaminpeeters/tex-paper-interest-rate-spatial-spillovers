

source("start.r")



### SDSR estimates ###

sample = list(omegaRho = seq(.0,.0, by=.02), aRho = c(0.01, 0.05), 
					bRho = seq(0.75,0.95, by=0.1), f1Rho = hinv(0.5),
				omegaVar = seq(.0,.0, by=.02), aVar = c(0.01, 0.05), 
					bVar = seq(0.75,0.95, by=0.1), f1Var = log(15),
				omegaTrd = seq(0, 0, by=.0), aTrd = c(0.01, 0.05), 
					bTrd = seq(0.75, 0.95, by=0.1), f1Trd = mean(Y[,1:2]))

sample = list(	aRho = c(0, 0.01, 0.05, 0.1, 0.5),	bRho = seq(0.2,1, by=0.2),
				aVar = c(0.01, 0.05, 0.1, 0.3),	bVar = seq(0.25,0.95, by=0.25),
				aTrd = c(0.01, 0.05, 0.1, 0.3),	bTrd = seq(0.20,1, by=0.2))

kernel = c('uniform', 'epanechnikov')[2]

estim = SRllTV(Y, w)


### LKSR loading ###

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

##### load simulations #####

load(file = path(nameSet))

rho1 = RECORD[[2]]
time1 = RECORD[[5]]
scale1 = RECORD[[9]]
sensi1 = RECORD[[10]]
n1 = length(RECORD[[8]])



### managing data ###

timeSDSR = time
rhoSDSR = estim$RHO
sensiSDSR = rhoSDSR[3:(length(rhoSDSR)-2) ]/scale1


sensi1 = sensi1/sensi1[1]
sensiSDSR = sensiSDSR/sensiSDSR[1]

#sensiSDSR = sensiSDSR - mean(sensiSDSR - sensi1)
#sensiSDSR = sensiSDSR*sd(sensi1)/sd(sensiSDSR)

### GRAPH ###
legend = c("LKSR", "SDSR")
col = c('green', 'black')
lty = c(1,2)


pdf('SDSRvsLKSRSet7.pdf',width=16, height=7)
#dev.new(width=16, height=7)

layout(matrix( c(1,2), ncol=2))
par( oma = c(2.5,.5,1,0) + 0.1, mar = c(0,5,0,0) + 0.1)

plot(time1, rho1, col=col[1], lwd=4, type='l', lty=lty[1], xlab='', ylab=expression(paste("Spatial correlation: ", rho[t])), main='', cex.axis=1.8, cex.lab=1.8)
abline(h=seq(0,1,by=0.1), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
lines(time, rhoSDSR, type='l', lwd=4, lty=lty[2], col=col[2])

legend('bottomright', legend = legend, col = col, lty=lty, cex = 2, lwd = 3, bty='y', bg='white')


plot(time1, sensi1, col=col[1], lwd=4, type='l', lty=lty[1], ylim=c(0.,2), xlab='', ylab=expression(paste("Sensitiveness: ", theta[t])), main='', cex.axis=1.8, cex.lab=1.8)
abline(h=seq(0,10,by=0.5), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
lines(time1, sensiSDSR, type='l', lwd=4, lty=lty[2], col=col[2])

legend('topright', legend = 'Set 7', col = 'white', lty=1, cex = 2, lwd = 3, bty='y', bg='white')

dev.off()

recordSDSR = list(estim, time)

fileName = paste("recordSimulationResults/record-SDSR-", nameSet,".rdata", sep='')
save(recordSDSR, file = fileName)







