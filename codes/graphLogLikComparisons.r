
source("start.r")

path = function(X){ return(paste("recordSimulationResults/record-",X,"-nOpt5.rdata", sep=''));}



resi <- function(RECORD)
{
	
	
	Y = RECORD[[13]]
	W = RECORD[[14]]
	lRho = RECORD[[2]]
	lVar = RECORD[[3]]
	lTrd = RECORD[[4]]
	
	Nc = nrow(Y); In = diag(Nc); Vecn = rep(1,Nc)
	
#	RECORD = list(lEstim, lRho, lVar, lTrd, lTime, no2, nOpt, set, scaleFactor, sensitiveness, knn, shadowRateBool, Y, W, kernel, time, loglik)
	
	
	no2 = RECORD[[6]]
	II = (no2+1):(dim(Y)[2] - no2)
	lII = length(II)
	RES <- matrix(rep(NA, lII*Nc), ncol=lII)
	for(i in (II-II[1]+1)){
		
		RES[,i] = Y[,i] - t(lRho[i]*t(W[[i]]%*%Y[,i])) - (In - lRho[i]*W[[i]])%*%(lTrd[i]*Vecn)
		
	}
	
	res = sum((RES)^2)/(ncol(RES)*nrow(RES))
	return(res)
	
}

#coreMatrix = c("Spatial", 'corePeri',
#		"USA", 'USA01', 
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		"baseStatic", "baseStatic01",
#		"baseWithoutJPNUK", "baseWithoutJPNUK01")


#coreMatrix = c("Spatial", 'corePeri', "USA", 'USA_2', "USA_3", "USA_4",
#		"4bigWithoutMutualInfluence",  
#		"baseStatic", "baseWithoutUK", "baseWithoutJPNUK",  "baseWithoutJPN")
#nameMatrix = coreMatrix


coreMatrix = c("Spatial", "USA_2", "4bigWithoutMutualInfluence", 'corePeri', "baseStatic")
nameMatrix = c("Spatial", "USA", "big 4", 'core-periphery', "base country")

coreMatrix = c("USA_2", 'USA01', "baseWithoutUK", 'baseStatic01',  "4bigWithoutMutualInfluence", 'corePeri', "Spatial")
nameMatrix = c("USA", "USA 01", "base country", 'base country 01', "big 4", 'core-periphery', "Spatial")

layout(matrix( c(1, 1, 2), ncol=1))

par(oma = c(0,4,4,0) + 0.1, mar = c(1,0,3,3) + 0.1)

ylim=c(-3.68,-3.34)
plot(c(0.5,length(coreMatrix)+0.5), c(0,0), ylim=ylim, col='gray', type="l", lwd=2, cex.axis=1.5, cex.main=2, 
     main="", ylab="", xlab="",xaxs="i",yaxs="i", xaxt="n")
#axis(1, at=1:10, labels=coreMatrix, las = 2, cex.axis = 0.5)

axis(1, at=1:length(coreMatrix), labels=FALSE)

text(x = 1:length(coreMatrix), y = ylim[1]-0.015, labels = nameMatrix, xpd = NA,
     srt = 20,## Rotate the labels by 35 degrees.
     adj=0.99, cex = 1.5)

setNames = c('setI','setII','setIII','setIV','setV','setVI','setVII')

mean = rep(0,length(coreMatrix))
N = rep(0,length(setNames))

values = matrix(rep(NA, 7*length(coreMatrix)), ncol=length(coreMatrix))

for(jset in 1:length(setNames)){
	cat('set - ', jset, '\n')
for(ma in 1:length(coreMatrix)){
	
	
	matrix = coreMatrix[ma]
	setName = setNames[jset]
	
	nameSimu = paste(setName,"-Matrix",matrix, sep='')
	
	load(file = path(nameSimu))
	Y = RECORD[[13]]
	loglik = RECORD[[17]]
	loglikN = loglik/ ( dim(Y)[1]*dim(Y)[2] )
	N[jset] = dim(Y)[1]
#	loglikN = resi(RECORD)
	
	mean[ma] = mean[ma] + loglikN
	
	values[jset,ma]=loglikN
	
	print(loglikN)
	lines(ma,loglikN, type='b', pch=jset, cex=1.5)
	
	
}}

for(ma in 1:length(coreMatrix)){
	
	mean[ma] = mean[ma]/7
	
	xx = c(ma-0.26, ma+0.26)
	yymean = c(mean[ma], mean[ma])
	lines(xx,yymean, type='l', lwd=3, col='green', cex=2)
	
	
	
	yymedian = c(median(values[,ma]), median(values[,ma]))
	lines(xx,yymedian, type='l', lwd=3, lty=3, col='blue', cex=2)
}

grid()






plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)

legend = c(paste('SET1 =',N[[1]],'countries'), 
			paste('SET2 =',N[[2]],'c.'), 
			paste('SET3 = SET2 + Asia =',N[[3]],'c.'),
			paste('SET4 = SET3 + East Eur. =',N[[4]],'c.'),
			paste('SET5 = SET4 + MENA + Lat. Am. =',N[[5]],'c.'),
			paste('SET6 = SET5 + 4c. =',N[[6]],'c.'),
			paste('SET7 = SET6 + 10c. = ',N[[7]],'c.'),
			paste('Mean'),
			paste('Median'))

legend = c('SET1', 'SET2', 'SET3', 'SET4', 'SET5', 'SET6', 'SET7', 'Mean', 'Median')

legend(-1., 1., legend = legend, col = c(rep('black',7), 'green', 'blue'), lty=c(rep(0,7),1,3), pch=c(1:7,NA,NA),
               ncol = 5, cex = 1.5, lwd = c(rep(1,7),3,3), bty='n')




# BOXPLOT
#boxplot(values, xaxt="n")

#axis(1, at=1:length(coreMatrix), labels=FALSE)

#text(x = 1:length(coreMatrix), y = min(values)-0.025, labels = coreMatrix, xpd = NA,
#     srt = 35,## Rotate the labels by 35 degrees.
#     adj=.99, cex = 1.2)




