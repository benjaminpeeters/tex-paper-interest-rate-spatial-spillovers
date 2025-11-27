
source('start.r')

source("dataParameters.r")
load(file='dataFunctions.rdata')

load(file = "modifiedData/data.rdata")


pdf('medianQantile08.pdf',width=19, height=9)
#dev.new(width=19, height=9)

ncol = 1
nrow = 2

layout(matrix( c(1,1,2 ), ncol=1))

par( oma = c(2.5,.5,1,0) + 0.1, mar = c(0,5,0,0) + 0.1)
graph = TRUE
if(graph){
#	plot(time, Y[1,], type="l", col=1, ylim=c(-1,50))
#	lines(c(time[1]-10^10, time[length(time)]+10^10), c(0,0), lty=3, col="gray")
#	N = dim(Y)[1]
#	for(n in 2:N){lines(time, Y[n,] , col = n)}
	
	M = rep(NA, length(time))
	Q1 = rep(NA, length(time))
	Q3 = rep(NA, length(time))
	Qmin = rep(NA, length(time))
	Qmax = rep(NA, length(time))
	Sd = rep(NA, length(time))
	for(t in 1:length(time)){
		qq  = quantile(as.numeric(Y[,t]))
		M[t] = qq[3] # median
		Q1[t] = quantile(as.numeric(Y[,t]), probs=0.2) # qq[2]
		Q3[t] = quantile(as.numeric(Y[,t]), probs=0.8) # qq[4]
		Qmin[t] = min(as.numeric(Y[,t])) # qq[2]
		Qmax[t] = max(as.numeric(Y[,t])) # qq[4]
		Sd[t] = sd(as.numeric(Y[,t]))
	}
	plot(time, M, type="l", col=1, ylim=c(min(Q1),max(Q3)) , lwd=6, xlab='', ylab=expression(paste("interest rates, ", y[t])), cex.axis=2.5, cex.lab=2.5, xaxt='n')
#	lines(time, M, lwd=3)
	abline(h=seq(0,30,by=5), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
	lines(time, Q3, lwd=5, col='red', lty=5)
	lines(time, Q1, lwd=5, col='red', lty=5)
		legend('topright', legend = c('median', 'quantiles 0.2-0.8'), col=c('black', 'red'), lty=c(1,5), lwd=5, cex=2.5)
#	lines(time, Qmin, lwd=3, col='red', type='l')
#	lines(time, Qmax, lwd=3, col='red', type='l')
	
	
	plot(time, Sd, type="l", col=1, lwd=6, xlab='', ylab=expression(paste("Standard variation of ", y[t])), cex.axis=2.5, cex.lab=2.5)
	abline(h=seq(0,30,by=5), v=time[c(37, 97, 157, 217, 277, 337, 397, 457)], col="gray", lty=3)
#	lines(time, M+Sd, lwd=3, col='green')
#	lines(time, M-Sd, lwd=3, col='green')

}


dev.off()
#Ys = (Y-apply(Y,2,mean))/apply(Y,2,sd)

#plot( apply(Ys,2,sd) )
