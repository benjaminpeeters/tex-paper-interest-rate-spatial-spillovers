#!/usr/bin/env Rscript

########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th 
#
########################################################################

source('start.r')

pdf=FALSE


path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}
pathCHN = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-wCHN.rdata", sep=''));}
pathHKG = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5-wHKG.rdata", sep=''));}

##### load simulations #####

load(file = path("setIII"))

time = RECORD[[16]]
Y = RECORD[[13]]

rho1 = RECORD[[2]]
time1 = RECORD[[5]]
scale1 = RECORD[[9]]
sensi1 = RECORD[[10]]
n1 = length(RECORD[[8]])


load(file = pathCHN("setIII"))

rho2 = RECORD[[2]]
time2 = RECORD[[5]]
scale2 = RECORD[[9]]
sensi2 = RECORD[[10]]
n2 = length(RECORD[[8]])

load(file = pathHKG("setIII"))

rho3 = RECORD[[2]]
time3 = RECORD[[5]]
scale3 = RECORD[[9]]
sensi3 = RECORD[[10]]
n3 = length(RECORD[[8]])

load(file = path("setVI"))

rho4 = RECORD[[2]]
time4 = RECORD[[5]]
scale4 = RECORD[[9]]
sensi4 = RECORD[[10]]
n4 = length(RECORD[[8]])

load(file = pathCHN("setVI"))

rho5 = RECORD[[2]]
time5 = RECORD[[5]]
scale5 = RECORD[[9]]
sensi5 = RECORD[[10]]
n5 = length(RECORD[[8]])

load(file = pathHKG("setVI"))

rho6 = RECORD[[2]]
time6 = RECORD[[5]]
scale6 = RECORD[[9]]
sensi6 = RECORD[[10]]
n6 = length(RECORD[[8]])

# normalization

scale1 = scale1/scale1[1]
scale2 = scale1[length(time1) - length(time2) +1]* scale2/scale2[1]
scale3 = scale1[length(time1) - length(time3) +1]* scale3/scale3[1]
scale4 = scale1[length(time1) - length(time4) +1]* scale4/scale4[1]
scale5 = scale1[length(time1) - length(time5) +1]* scale5/scale5[1]
scale6 = scale1[length(time1) - length(time6) +1]* scale6/scale6[1]

sensi1 = sensi1/sensi1[1]
sensi2 = sensi1[length(time1) - length(time2) +1]* sensi2/sensi2[1]
sensi3 = sensi1[length(time1) - length(time3) +1]* sensi3/sensi3[1]
sensi4 = sensi1[length(time1) - length(time4) +1]* sensi4/sensi4[1]
sensi5 = sensi1[length(time1) - length(time5) +1]* sensi5/sensi5[1]
sensi6 = sensi1[length(time1) - length(time6) +1]* sensi6/sensi6[1]

##### GRAPH #####


# === rho

if(pdf){ pdf(pdfName); }else{  x11(height=10.5, width=17)}

#layout(matrix( c(1, 1, 2, 3), ncol=2))
#layout(matrix( c(1, 2), ncol=2))

layout(matrix( c(1, 1, 3, 3, 5, 2, 2, 4, 4, 5), ncol=2))

par(oma = c(0,4,4,0) + 0.1, mar = c(0,0,3,3) + 0.1)

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.35,0.8), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main=expression(paste("Spatial correlation: ", rho[t])), ylab="", xlab="",xaxs="i",yaxs="i")

lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.7,0.7), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.5,0.5), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.3,0.3), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.9,0.9), col='gray', lty=3)

lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)



lines(time1, rho1, col="green", lwd=3, lty=1)
lines(time2, rho2, col="red", lwd=3, lty=2)
lines(time3, rho3, col="blue", lwd=3, lty=3)
#lines(time4, rho4, col="purple", lwd=3, lty=4)
#lines(time5, rho5, col="orange", lwd=3, lty=5)
#lines(time6, rho6, col="black", lwd=3, lty=6)


# === scale factor
#plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.5,max(scale1)+0.2), col='gray', type="l", 
#		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
#lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)


#lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)



#lines(time1, scale1, col="green", lwd=4)
#lines(time2, scale2, col="red", lwd=2)
#lines(time3, scale3, col="blue", lwd=2)
#lines(time4, scale4, col="purple", lwd=2)

# === sensitiveness = rho_t/scale factor

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.25,max(sensi1)), col='gray', type="l", 
	lwd=2, cex.axis=2, cex.main=3, main=expression(paste("Sensitiveness: ",theta[t], " = ", rho[t]/s[t])), ylab="", xlab="",xaxs="i",yaxs="i")


#lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.8,1.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.6,1.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.4,1.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.2,1.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.8,2.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.6,2.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.4,2.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.2,2.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.8,3.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.6,3.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.4,3.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.2,3.2), col='gray', lty=3)



lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)


lines(time1, sensi1, col="green", lwd=3, lty=1)
lines(time2, sensi2, col="red", lwd=3, lty=2)
lines(time3, sensi3, col="blue", lwd=3, lty=3)
#lines(time4, sensi4, col="purple", lwd=3, lty=4)
#lines(time5, sensi5, col="orange", lwd=3, lty=5)
#lines(time6, sensi6, col="black", lwd=3, lty=6)




###########################################################################################################################


plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.35,0.8), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main="", ylab="", xlab="",xaxs="i",yaxs="i")

lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.7,0.7), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.5,0.5), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.3,0.3), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.9,0.9), col='gray', lty=3)

lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)



#lines(time1, rho1, col="green", lwd=3, lty=1)
#lines(time2, rho2, col="red", lwd=3, lty=2)
#lines(time3, rho3, col="blue", lwd=3, lty=3)
lines(time4, rho4, col="purple", lwd=3, lty=4)
lines(time5, rho5, col="orange", lwd=3, lty=5)
lines(time6, rho6, col="black", lwd=3, lty=6)




# === scale factor
#plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.5,max(scale1)+0.2), col='gray', type="l", 
#		lwd=2, cex.axis=2, cex.main=3, main=expression(paste("scale factor: ", s[t])), ylab="", xlab="",xaxs="i",yaxs="i")
#lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3)


#lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
#lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)



#lines(time1, scale1, col="green", lwd=4)
#lines(time2, scale2, col="red", lwd=2)
#lines(time3, scale3, col="blue", lwd=2)
#lines(time4, scale4, col="purple", lwd=2)

# === sensitiveness = rho_t/scale factor

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.25,max(sensi1)), col='gray', type="l", 
	lwd=2, cex.axis=2, cex.main=3, main="", ylab="", xlab="",xaxs="i",yaxs="i")


#lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=3, lwd=1)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(2,2), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.8,1.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.6,1.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.4,1.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(1.2,1.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(3,3), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.8,2.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.6,2.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.4,2.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(2.2,2.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(4,4), col='gray', lty=3, lwd=1)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.8,3.8), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.6,3.6), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.4,3.4), col='gray', lty=3)
#lines(c(time[1],time[dim(Y)[2]] ), c(3.2,3.2), col='gray', lty=3)



lines(c(as.POSIXct("1985-01-01"), as.POSIXct("1985-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-100,100), col='gray', lty=2, lwd=1)
lines(c(as.POSIXct("2020-01-01"), as.POSIXct("2020-01-01")), c(-100,100), col='gray', lty=2, lwd=1)


#lines(time1, sensi1, col="green", lwd=3, lty=1)
#lines(time2, sensi2, col="red", lwd=3, lty=2)
#lines(time3, sensi3, col="blue", lwd=3, lty=3)
lines(time4, sensi4, col="purple", lwd=3, lty=4)
lines(time5, sensi5, col="orange", lwd=3, lty=5)
lines(time6, sensi6, col="black", lwd=3, lty=6)





###########################################################################################################################

plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))

col = c('green', 'red', 'blue', 'purple', 'orange', 'black')
lty = 1:6

legend = c(paste('SET 4 - ',n1,'countries'), 
			paste('SET 4 with China - ',n2,'countries'), 
			paste('SET 4 with Hong Kong - ',n3,'countries'),
			paste('SET 6 - ',n4,'countries'),
			paste('SET 6 with China - ',n5,'countries'),
			paste('SET 6 with Hong Kong- ',n6,'countries'))

#legend("bottomright", legend = legend, col = col, lty=lty,
#               ncol = 1, cex = 2, lwd = 3)

legend(-0.6, 1.2, legend = legend, col = col, lty=lty,
               ncol = 2, cex = 2, lwd = 3, bty='n')

if(pdf){dev.off()}










