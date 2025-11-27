#!/usr/bin/env Rscript

########################################################################
#	
#	Codes for Paper 1
#	Content: spatial econometrics models on short-term interest rates
#	Author: Benjamin Peeters
#	Last update: april 1th 
#
########################################################################
source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions

source("dataParameters.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")


#L = dim(Ycredit)[2]
#Y = Ycredit[set,228:L]
#time = colnames(Y)

#wadd = wperi

#ratio = (mean(w)/mean(wadd))^1.3

#print(ratio)
#w = ratio*wadd 
#wmulti = w

#Y = INFLATION


if(pdf){ pdf(pdfName); }else{ x11(height=10.5, width=17); 
}


mat2df2 <- function(Y, INFLATION, IPP, UNEMPL)
{
	Nc = dim(Y)[1]
	Nt = dim(Y)[2]
	countries = rep(NA, (Nc*Nt))
	for(i in 1:(Nc*Nt)){
		if((i%%Nt)==0){ u = i%/%Nt }else{ u = i%/%Nt + 1}
		countries[i] = rownames(Y)[u]
	}
	df = data.frame(countries, rep(colnames(Y),Nc), as.vector(t(Y)), as.vector(t(INFLATION)), as.vector(t(IPP)),as.vector(t(UNEMPL)))
	colnames(df) = c("countries","time", "Y", "INFLATION", "IPP", "UNEMPL")
	return(df)
}

if(sum(filter !='no')>0){

	
	df = mat2df2(Y,INFLATION, IPP, UNEMPL)
	
	if((sum(filter=='inflation') + sum(filter=='ipp') ) == 2 ){
		Yf = plm(Y ~ INFLATION + IPP, data = df, index = c('countries', 'time'), model='pooling' )
		coeff = Yf$coefficients
		Y = Y - coeff[1] - coeff[2]*INFLATION - coeff[3]*IPP
	}else if((sum(filter=='inflation') + sum(filter=='unempl') ) == 2 ){
		Yf = plm(Y ~ INFLATION + UNEMPL, data = df, index = c('countries', 'time'), model='pooling' )
		coeff = Yf$coefficients
		Y = Y - coeff[1] - coeff[2]*INFLATION - coeff[3]*UNEMPL
	}else if(sum(filter=='inflation')){
		Yf = plm(Y ~ INFLATION, data = df, index = c('countries', 'time'), model='pooling' )
		coeff = Yf$coefficients
		Y = Y - coeff[1] - coeff[2]*INFLATION
	}else if(sum(filter=='ipp')){
		Yf = plm(Y ~ IPP, data = df, index = c('countries', 'time'), model='pooling' )
		coeff = Yf$coefficients
		Y = Y - coeff[1] - coeff[2]*IPP
	}else if(sum(filter=='unempl')){
		Yf = plm(Y ~ UNEMPL, data = df, index = c('countries', 'time'), model='pooling' )
		coeff = Yf$coefficients
		Y = Y - coeff[1] - coeff[2]*UNEMPL
	}
	
	print(summary(Yf))
}



#==========================================



N = dim(Y)[1]
Ys = Y
M = rep(NA, dim(Y)[2])
Sd = rep(NA, dim(Y)[2])
for(t in 1:(dim(Y)[2])){
	M[t] = mean(as.numeric(Y[,t])) 
	Sd[t] = sd(as.numeric(Y[,t])) 
	Ys[,t] = (Y[,t] - M[t]) /Sd[t]
	
}
Var = Sd^2

#plot(time, Sd, lwd=5, type="l", col="red") 

#plot(time, M, lwd=5, type="l", col="red", ylim=c( min(c(M,Var)), max(c(M,Var)) )) 
#lines(time, Var, lwd=5, type="l", col="green")

#==========================================

#~ # 2) global factor
#~ df = mat2df(Y,GF)
#~ # reg = plm(Y ~ GF - 1, data=df, model="pooling")
#~ # print(sum(abs( df$GF*reg$coefficients + reg$residuals - df$Y )))

#~ reg = lm(Y ~ GF , data=df)
#~ print(sum(abs( df$GF*reg$coefficients + reg$residuals - df$Y )))

#~ trendGF = df2mat( rep(GF, dim(Y)[1]))
#~ residuals = df2mat(reg$residuals)


#~ print(sum(abs(reg$coefficients*trendGF + residuals - Y)))

#~ Y = residuals

#~ # lines(time, reg$coefficients*GF, col="green", lwd=2)



#==========================================

if(!multiAlpha){layout(matrix( c(1,1,2,3), ncol=2))}


#plot(time, spatialMeasure(Y,w, type="aple"), ylim=c(0.1,0.9), type="l", lwd=2, cex=2 
#     main="Spatial correlation estimates", ylab="", xlab="",xaxs="i",yaxs="i")
#lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='gray', lty=2, lwd=2)

plot(c(time[1],time[dim(Y)[2]] ), c(0,0), ylim=c(0.,1), col='gray', type="l", lwd=2, cex.axis=2, cex.main=3, 
     main="Spatial correlation estimates", ylab="", xlab="",xaxs="i",yaxs="i")

lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='gray', lty=2, lwd=2)
lines(c(time[1],time[dim(Y)[2]] ), c(0.8,0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.8,-0.8), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.6,0.6), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.4,0.4), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(0.2,0.2), col='gray', lty=3)
lines(c(time[1],time[dim(Y)[2]] ), c(-0.2,-0.2), col='gray', lty=3)
lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(-1,1), col="gray", lty=3)
lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(-1,1), col="gray", lty=3)
lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(-1,1), col="gray", lty=3)
lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(-1,1), col="gray", lty=3)
lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(-1,1), col="gray", lty=3)
lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(-1,1), col="gray", lty=3)
#lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-1,1), col="gray")
#lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-1,1), col="gray")
#lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-1,1), col="gray")



#coonectivity measure
#mapply(w,sum,2)

#indexCore = c(4,5,6,15)
#indexInter = c(2,9,10)
#indexPeri = c(1,3,7,8,11,12,13,14,16,17,18,19)

#iCore = c(indexCore, indexInter)

#Mcore = apply(Ys[c(indexCore),],2,mean)
#Mperi = apply(Ys[c(indexPeri),],2,mean)
#Score = apply(Ys[c(indexCore),],2,sd)
#Speri = apply(Ys[c(indexPeri),],2,sd)

#plot(time, Mcore, type='l', col='red', lwd=5,ylim=c(-2.5,2))
#lines(time, Mcore+Score, col='red', lwd=1)
#lines(time, Mcore-Score, col='red', lwd=1)
#lines(time, Mperi, col='blue', lwd=5)
#lines(time, Mperi+Speri, col='blue', lwd=1)
#lines(time, Mperi-Speri, col='blue', lwd=1)


#Ycore = apply(Y[c(indexCore),],2,sd)
#Ycore = (max(Ycore) - Ycore)/(max(Ycore) - min(Ycore))
#lines(time,Ycore, col="red", lwd=2)

#mm = Mcore-Mperi
#mm = (max(mm) - mm)/(max(mm) - min(mm))
#lines(time,mm, col="blue", lwd=2)

#lines(time,(Ycore+mm)/2, col='orange', lwd=5)


nstep = length(time)/segments
static = list()
best = list(); 
RHOsteps = NULL; VARsteps = NULL; TRDsteps = NULL
ALPHAsteps = NULL
verbose = FALSE

I = 1:segments

if(multiAlpha){
	J = seq(0.0,1,by=0.05)
}else{J = alpha}

#wmulti= wperi*(mean(w)/mean(wperi))
#wus = wcore*(mean(w)/mean(wcore))

ratio = (mean(wmulti)/mean(wus))^1.4


#for(i in I){
#	best$lik = -100000
	
#	if(i!=segments){sY = floor((i-1)*nstep+1):floor(i*nstep)}
#	else{sY = floor((i-1)*nstep+1):length(time)}
	
#	for(alpha in J){
#		ww = alpha*wmulti + (1 - alpha)*wus
#		ww = (1+ (1-alpha)*ratio)*ww # normalisation
#		current = SRllstatic(Y[,sY],ww, verbose=verbose)
#		if(current$lik > best$lik){
#			best = current
#			alphaBest = alpha
#		}
#	}
#	cat(" - progress :", round(i/segments, digits=2)," // best alpha = ", alphaBest,"  \n",sep="\t")
#	static[[i]] = best
#	RHOsteps = c(RHOsteps, static[[i]]$RHO)
#	VARsteps = c(VARsteps, static[[i]]$VAR)
#	TRDsteps = c(TRDsteps, static[[i]]$TRD)
#	ALPHAsteps =  c(ALPHAsteps, alphaBest*rep(1, length(sY)))
#}

#lines(time, RHOsteps, col="orange", lwd=3)

if(multiAlpha){ lines(time, ALPHAsteps, col="red", lwd=4); }



#==========================================


#nstep = length(time)/segments
#RHOsteps = NULL;

#for(i in 1:segments){
#	if(i!=segments){sY = floor((i-1)*nstep+1):floor(i*nstep)}
#	else{sY = floor((i-1)*nstep+1):length(time)}
	
#	df2 = mat2df2(Y[,sY],INFLATION[,sY], IPP[,sY], UNEMPL[,sY])
##	df3 = df2[,1:3]
	
#	sar = spml(Y ~ time, data=df2,  index = c('countries', 'time'), lag=TRUE, spatial.error = 'none', listw=mat2listw(w), model='pooling')
	
##	sar = spml(Y ~ countries + time, data=df2,  index = c('countries', 'time'), lag=TRUE, spatial.error = 'none', listw=mat2listw(w), model='pooling')
	
#	print(summary(sar))
	
##	sargm = spgm(Y ~ INFLATION, data=df2,  index = c('countries', 'time'), lag=TRUE, spatial.error = FALSE, listw=mat2listw(w), model='within')
	
#	RHOsteps = c(RHOsteps, sar$arcoef*sY/sY)
#}

#lines(time, RHOsteps, col="purple", lwd=3)

#sararfemod <- spml(formula = fm, data = Produc, index = NULL, listw = usalw, lag = TRUE, spatial.error = "b", model = "within", effect = "individual", method = "eigen", na.action = na.fail, quiet = TRUE, zero.policy = NULL, interval = NULL, tol.solve = 1e-10, control = list(), legacy = FALSE, initval = 'zeros')

#==========================================


if(multiAlpha){
	nameLeg = c("APLE", "multiple static", "Alpha Opti")
	colLeg = c("black", "orange", "red")
}else{
#	nameLeg = c("APLE", "multiple static", "time-varying", "multiple SPML")
#	colLeg = c("black", "orange", "red", "purple")
	nameLeg = c("SDSR", "LKSR")
	colLeg = c("red", "green")
}
#legend(time[length(time)-80], -.15, lty=1, lwd = 2,
legend(time[10], .2, lty=1, lwd = 4,
	nameLeg, col=colLeg, bty="n", cex=2)


# x = eigen(w)
# wmin = min(Re(x$values))

# step = 0.001
# sample = seq(max(1/wmin,0)+step, 1-step, by=step)
# ll = multiloglik(Y, w, sample)
# rho = sample[ll==max(ll)]

# plot(sample, ll, type="l", xlab="rho", ylab="log-likelihood", 
#     xlim=c(0,1))
# points(rho, ll[ll==max(ll)], col='red')
# lines(c(1/wmin,1/wmin), c(min(ll),max(ll)), col='blue')
# lines(c(rhoT,rhoT),c(min(ll),max(ll)), col="green")

# cat(paste("N° countries: ", nrow(Y),"	Time periods:", ncol(Y),"\n"))
# cat(paste("1/wmin:",1/wmin,"\n"))
# cat(paste("rho estimated:", rho, "	true value:", rhoT,"\n"))

# -------- Time-varying Estimation ---------

sample = list(omegaRho = seq(.0,.0, by=.02), aRho = c(0.01, 0.05), 
					bRho = seq(0.75,0.95, by=0.1), f1Rho = hinv(0.5),
				omegaVar = seq(.0,.0, by=.02), aVar = c(0.01, 0.05), 
					bVar = seq(0.75,0.95, by=0.1), f1Var = log(15),
				omegaTrd = seq(0, 0, by=.0), aTrd = c(0.01, 0.05), 
					bTrd = seq(0.75, 0.95, by=0.1), f1Trd = mean(Y[,1:2]))
					# /!\ bVar < 1 /!\ sinon var -> 0 & loglik -> \infty

sample = list(	aRho = c(0, 0.01, 0.05, 0.1, 0.5),	bRho = seq(0.2,1, by=0.2),
				aVar = c(0.01, 0.05, 0.1, 0.3),	bVar = seq(0.25,0.95, by=0.25),
				aTrd = c(0.01, 0.05, 0.1, 0.3),	bTrd = seq(0.20,1, by=0.2))

#sample = list(	aRho = c(0.01, 0.03, 0.05),	bRho = seq(0.25,0.95, by=0.25),
#				aVar = 0,	bVar = 0,
#				aTrd = 0,	bTrd = 0)

#sample = list(omegaRho = 0.0042, aRho = 0.017, 
#					bRho = 0.9858, f1Rho = atanh(0.5),
#				omegaVar = -0.2072, aVar = 0.05, 
#					bVar = 0.9518, f1Var = log(15),
#				omegaTrd = -0.0058, aTrd = 1.1903, 
#					bTrd = 1.0003, f1Trd = mean(Y[,1:2]))

if(!multiAlpha){
	
#	nvalues = c(3,5,7,11,13)
#	CV		= rep(NA, length(nvalues))
#	CVLL	= rep(NA, length(nvalues))
	
#	iterN = 0
#	for(n in nvalues){
		
#		iterN = iterN+1
		kernel = c('uniform', 'epanechnikov')[2]
#		no2max = (nvalues[length(nvalues)]-1)/2
#		no2 = (n-1)/2
#		Ycv = Y[,(no2max-no2+1):(length(time)-no2max+no2)] # pour que l'évaluation de la CV soit sur le même échantillon
#		lCV = SRlocal(Y=Ycv, w=w, nstep=n, option="cross-validation", kernel=kernel)
		
#		CV[iterN]		= lCV$cv
#		CVLL[iterN]		= lCV$cvll
	
#	}
	
	nOpt =  5 #nvalues[which.max(CVLL)]
	lEstim = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel)
	lRho = lEstim$rho
	lVar = lEstim$var
	lTrd = lEstim$trd

	no2 = (nOpt-1)/2
	lTime = time[(no2+1):(length(time)-no2)]
	
	lines(lTime, lRho, col="green", lwd=4)
	
	
	lEstim = SRlocal2W(Y=Y, W1=W, W2=Wus, nstep=nOpt, option="estimation", kernel=kernel)
	
#	stop()
	
#	X = list()
#	for(t in 1:length(time)){
#		X[[t]] = as.matrix(INFLATION[,t])
#	}
	
	
#	lEstimInflation = SRlocal(Y=Y, W=W, X=X, nstep=nOpt, option="estimation", kernel=kernel)
#	lRhoInflation = lEstimInflation$rho
#	lines(lTime, lRhoInflation, col="orange", lwd=3)
#	grid()
	
#	beta = lEstimInflation$beta
#	plot(lTime, beta, type="l", col="orange", lwd=3)
#	lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-100000,1000000), col="gray")
#	lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-100000,1000000), col="gray")
#	lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-100000,1000000), col="gray")
#	grid()
	
#	plot(time, Y[1,], type='l', col=1, ylim=c(-6, 40))
#	lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(-100000,1000000), col="gray")
#	lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(-100000,1000000), col="gray")
#	lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(-100000,1000000), col="gray")
#	grid()
#	lines(time, Y[2,], col=2)
#	lines(time, Y[3,], col=3)
#	lines(time, Y[4,], col=4)
#	lines(time, Y[5,], col=5)
#	lines(time, Y[6,], col=6)
#	lines(time, Y[7,], col=7)
#	lines(time, Y[8,], col=8)
#	lines(time, Y[9,], col=9)
#	lines(time, Y[10,], col=10)
#	lines(time, Y[11,], col=11)
#	lines(time, Y[12,], col=12)
#	lines(time, Y[13,], col=13)
#	lines(time, Y[14,], col=14)
#	lines(time, Y[15,], col=15)
#	lines(time, Y[16,], col=16)
#	lines(time, Y[17,], col=17)
#	lines(time, Y[18,], col=18)
#	lines(time, Y[19,], col=19)
#	lines(time, Y[20,], col=20)
#	lines(time, Y[21,], col=21)
#	lines(time, Y[22,], col=22)
#	lines(time, Y[23,], col=23)
#	lines(time, Y[24,], col=24)
#	lines(time, Y[25,], col=25)
#	lines(time, Y[26,], col=26)
#	lines(time, Y[27,], col=27)
#	lines(time, Y[28,], col=28)
#	lines(time, Y[29,], col=29)
#	lines(time, Y[30,], col=30)
	
#	stop()
	estim = SRllTV(Y, w)
#	estim = SRllTVCond(Y, w)

	lines(time, estim$RHO, col="red", lwd=4)


	#~ graphTVSR(estim, time)
	#~ titlePdf = paste(readline(prompt="File name: ") ,'.pdf', sep="")
	#~ graphTVSR(estim, time, save=titlePdf)
	
	
	# sd graph
	MM = max(sqrt(estim$VAR),sqrt(estim$mResSq), sqrt(lVar))
	mm = min(sqrt(estim$VAR),sqrt(estim$mResSq), sqrt(lVar))
	plot(time,  sqrt(estim$mResSq), type="l", ylim=c(mm,MM), main="Standard Deviations", xlab="", ylab="",xaxs="i",yaxs="i", cex.axis=2, cex.main=3)
#	lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(mm,MM), col="gray")
#	lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(mm,MM), col="gray")
#	lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(mm,MM), col="gray")
#	lines(time, sqrt(VARsteps), col="orange")
	lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(mm,MM), col="gray", lty=3)
	lines(time, sqrt(estim$VAR), col="red", lwd=3)
	lines(lTime, sqrt(lVar), col="green", lwd=3)
	
	
	# Common factor graph
	MM = max(estim$TRD,M,lTrd)
	mm = min(estim$TRD,M,lTrd)
	plot(time, M, type="l", ylim=c(mm,MM), main="Common factor", xlab="", ylab="", xaxs="i",yaxs="i", cex.axis=2, cex.main=3)
	lines(c(as.POSIXct("1990-01-01"), as.POSIXct("1990-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("1995-01-01"), as.POSIXct("1995-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2000-01-01"), as.POSIXct("2000-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2005-01-01"), as.POSIXct("2005-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2010-01-01"), as.POSIXct("2010-01-01")), c(mm,MM), col="gray", lty=3)
	lines(c(as.POSIXct("2015-01-01"), as.POSIXct("2015-01-01")), c(mm,MM), col="gray", lty=3)
#	lines(c(as.POSIXct("2008-09-15"), as.POSIXct("2008-09-15")), c(mm,MM), col="gray")
#	lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(mm,MM), col="gray")
#	lines(c(as.POSIXct("1994-12-20"), as.POSIXct("1994-12-20")), c(mm,MM), col="gray")
#	lines(time, TRDsteps, col="orange")
	lines(time, estim$TRD, col="red", lwd=3)
	lines(lTime, lTrd, col="green", lwd=3)

}

if(pdf){dev.off()}

