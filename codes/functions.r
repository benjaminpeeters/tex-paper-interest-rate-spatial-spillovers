########################################################################
#	
#	Codes for Paper 1
#	Content: Creation of spatial regression functions
#	Author: Benjamin Peeters
#	Last update: april 11th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

# Notations:
# 	Y = output matrix (# countries x # time periods)
#	y = output for 1 period (# countries x 1)
#	W = tensor composed of interactions matrices (# countries x # countries x # time periods)
#	w = interaction matrix for a certain time period (# countries x # countries)
#	rho (= h(ft) = spatial dependence parameter (scalar)
#	RHO = h(Ft) = time-varying spatial dependence parameter (# time periods x 1)
#	ft = time-varying parameter (scalar)
#	Ft = vector of all time-varying parameter (# time periods x 1)

source("SSIM.r")


pause = function(){
    if (interactive()){
        invisible(readline(prompt = "Press <Enter> to continue..."))
    }else{
        cat("Press <Enter> to continue...")
        invisible(readLines(file("stdin"), 1))
    }
}

loglik <- function(Y, w, rho, density= "normal")
{
	# /!\ Here Y can be the matrix Y or the vector y
	wy = w%*%Y
	d= Y-rho*wy
	detIrhoW =  det(diag(nrow(w)) - rho*w)
	Nt = ncol(as.matrix(Y))
	if(density == "normal"){
		loglik = Nt*log( detIrhoW)  +
					- Nt*0.5*dim(Y)[1]*log(2*pi) +
					- 0 +
		 			- 0.5*sum(d*d) 
	}else if(density == "student"){
		loglik = 0
	}else{
		loglik = 0
	}
	return(loglik)

}

Z <- function(rho, w)
{
	Z = solve(diag(nrow(w)) - rho*w)
}

multiloglik <- function(Y, W, sample)
{	
	multiloglik = rep(NA, length(sample))
	for(i in 1:length(sample)){
		multiloglik[i] = loglik(Y,W, sample[i])
	}
	return(multiloglik)	
}

h <- function(ft, deriv=FALSE)
{	
	# /!\ Here Ft can be both Ft or ft
	if (deriv==FALSE){
		h = tanh(ft)
	}else if(deriv==TRUE){
		# if h(ft) = gamma * tanh(ft) with gamma \in (0,1)
		# then h'(ft) = gamma * (1 - tanh²(ft))
		h = (1 - tanh(ft)^2)
	}
	return(h)
}

hinv <- function(rho)
{
	ft = atanh(rho)
}


score <- function(y, w, ft, omegaVar=1, density="normal")
{
	var = exp(omegaVar)
	
	d = y - h(ft)*(w%*%y)
	part1 = t(y)%*%t(w)%*%d/var
	part2 = sum(diag(Z(h(ft),w)%*%w))
	# part2 = sum(diag( solve(  solve(w)%*%( diag(nrow(w)) - h(ft)*w  )) ))
	# part2 = sum(diag(solve( solve(w) - h(ft)*diag(nrow(w)) )))
	# part2 = tryCatch(
	#		{return(sum(diag(Z(h(ft),w)%*%w)))},
	#		error = function(err) {
	#			#print("Singularity error")	
	#			return(100000000)		
	#		} )
	score = (part1 - part2)*h(ft, deriv=TRUE)
	return(score)
}

fgeneration <- function(Y, w, omega, A, B, f1=0.5, omegaVar=1)
{
	Ft <- matrix(
		data = rep(NA, ncol(Y)),
		nrow = ncol(Y), ncol = 1)
	Ft[1] = f1
	for(t in 2:ncol(Y)){
		Ft[t] = omega + A*score(Y[,t-1], w, Ft[t-1], omegaVar) + B*Ft[t-1] 
	}
	return(Ft)
}


# in progress...

Fgeneration <- function(Y, w, lambda="N", 
				omegaRho, ARho, BRho,  
				omegaSigma=0, ASigma=0, BSigma=0, 
				omegaBeta=0, ABeta=0, BBeta=0, 
				fRho1=0.5, fSigma1 = 0, fBeta1 = omegaBeta)
{
	Nt = ncol(Y)
	fRho <- rep(NA, Nt)
	fSigma <- rep(NA, Nt)
	fBeta <- rep(NA, Nt)
	
	fRho[1] = fRho1
	fSigma[1] = fSigma1
	fBeta[1] = fBeta1
	
	for(t in 2:Nt){
		invSigma[t-1] = solve(diag(exp( fSigma[t-1] ), dim(Y)[1]))
		scoreRho = scoreRho(Y[,t-1], w, hRho(fRho[t-1]), invSigma[t-1], X[,t-1], hBeta(fBeta[t-1]))
		scoreOmega = scoreOmega(...)
		scoreBeta = scoreBeta(....)
		
		
		fRho[t] 	= omegaRho 		+ ARho*scoreRho 		+ BRho*fRho[t-1]
		fSigma[t] 	= omegaSigma	+ ASigma*scoreSigma		+ BSigma*fSigma[t-1]
		fBeta[t]	= omegaBeta		+ ABeta*scoreBeta		+ BBeta*fBeta[t-1]
	}
	
	Ft <- data.frame(fRho, fSigma, fBeta)
	
	return(Ft)
}


loglikf <- function(Y, w, omega=0, A=0.01, B=0.8, f1=0.5, omegaVar=0, density= "normal")
{
	# /!\ Here Y must be the matrix Y 
	Ft = fgeneration(Y, w, omega, A, B, f1, omegaVar)
	RHO = h(Ft)
	var = exp(omegaVar)
	Nt = ncol(Y)
	d = Y - t(RHO[1:Nt]*t(w%*%Y)) 
	
	I = diag(nrow(w))
	loglikf = 0

	if(density == "normal"){

		for(t in 1:Nt){
			loglikf = loglikf +
					+ log(det(I - RHO[t]*w)) +
					- 0.5*dim(Y)[1]*log(2*pi) +
					- 0.5*log(det(  var*diag(dim(Y)[1])  )) +
					- 0.5*t(d[,t])%*%d[,t]/var
		}
	}else if(density == "student"){
		loglikf = 0
	}else{
		loglikf = 0
	}
	return(loglikf)

}

loglikTVRhoVar <- function(Y, w,	omegaRho=0, aRho=0.01, bRho=0.8, f1Rho=hinv(0.4), 
									omegaVar=0, aVar=0.01, bVar=0.8, f1Var=log(1), 
							density= "normal", result="loglik", lag="FALSE")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y)
	
	In = diag(nrow(Y))
	
	RHO <- rep(NA, Nt); RHO[1] = h(f1Rho)
	VAR <- rep(NA, Nt); VAR[1] = exp(f1Var)
	
	if(density == "normal"){
		
		if(lag){
			t=2; RHO[t] = RHO[t-1]; VAR[t] = VAR[t-1]
			beta = 0.9; 
			d = Y[,t] - beta*Y[,t-1] - t(RHO[t]*t(w%*%Y[,t])) 
		}else{
			t=1
			d = Y[,t] - t(RHO[t]*t(w%*%Y[,t])) 
		}
		
		loglik = log(det(In - RHO[t]*w)) - 0.5*nrow(Y)*log(VAR[t]) - 0.5*sum(d^2)/VAR[t]
		
		if(lag){ti=3}else{ti=2}
		for(t in ti:Nt){ 
			
			# VAR
			fVart_1 = log( VAR[t-1] )
			
			sVart_1 = -0.5 + 0.5*sum(d^2)/VAR[t-1]
			
			VAR[t] = exp(omegaVar + aVar*sVart_1 + bVar*fVart_1 )
			
			# RHO
			
			fRhot_1 = hinv(RHO[t-1])
			
			Z = solve(In - RHO[t-1]*w)
			sRhot_1 = ( t(Y[,t-1])%*%t(w)%*%d/VAR[t-1] - sum(diag(Z%*%w)) )*h(fRhot_1, deriv=TRUE)
			
			RHO[t] = h( omegaRho + aRho*sRhot_1 + bRho*fRhot_1 )
			
			# loglik 
			if(lag){
				d = Y[,t] - beta*Y[,t-1] - t(RHO[t]*t(w%*%Y[,t]))
			}else{
				d = Y[,t] - t(RHO[t]*t(w%*%Y[,t]))
			}
			loglik = loglik + log(det(In - RHO[t]*w)) - 0.5*nrow(Y)*log(VAR[t]) - 0.5*sum(d^2)/VAR[t]
			
		}
		
		loglik = loglik - 0.5*nrow(Y)*Nt*log(2*pi)
		
	}else if(density == "student"){
		loglik = 0
	}else{
		loglik = 0
	}
	
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR))
	}

}

K <- function(x,c=0,bw=1)
{
	x = (c-x)/bw
	epa = 0.75*(1-x^2)
	epa[epa<0]=0
	return(epa)
}

loglikTVRhoVarTrd <- function(Y, w,	omegaRho=0, aRho=0.01, bRho=0.8, f1Rho=atanh(0.4), 
									omegaVar=0, aVar=0.01, bVar=0.8, f1Var=log(1), 
									omegaTrd=0, aTrd=0.01, bTrd=0.8, f1Trd=0,
							density= "normal", result="loglik")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO <- rep(NA, Nt); RHO[1] = h(f1Rho)
	VAR <- rep(NA, Nt); VAR[1] = exp(f1Var)
	TRD <- rep(NA, Nt); TRD[1] = f1Trd
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	
	if(density == "normal"){
		
		t=1
		
		RES[,t] = Y[,t] - t(RHO[t]*t(w%*%Y[,t])) - (In - RHO[t]*w)%*%(TRD[t]*Vecn)
		
		# loglik = log(det(In - RHO[t]*w)) - 0.5*log(det(VAR[t]*In)) - 0.5*sum(d^2)/VAR[t]
		loglik = 0 # afin de ne pas compter la première période dans l'évaluation de la loglik
		
		for(t in 2:Nt){ 
			
			# VAR
			fVart_1 = log( VAR[t-1] )
			
			sVart_1 = -0.5 + 0.5*sum(RES[,t-1]^2)/VAR[t-1]
			
			VAR[t] = exp(omegaVar + aVar*sVart_1 + bVar*fVart_1 )
			
			# TRD	
			sTrdt_1 = t( (In - RHO[t-1]*w)%*%Vecn)%*%RES[,t-1]/VAR[t-1]
			
			TRD[t] = omegaTrd + aTrd*sTrdt_1 + bTrd*TRD[t-1]
			
			# RHO
			
			fRhot_1 = hinv(RHO[t-1])
			
			Z = solve(In - RHO[t-1]*w)
			sRhot_1 = ( (t(Y[,t-1])%*%t(w) - t( (In - RHO[t-1]*w)%*%(TRD[t-1]*Vecn) ) )%*%RES[,t-1]/VAR[t-1] +
					- sum(diag(Z%*%w)) )*h(fRhot_1, deriv=TRUE)
			
			RHO[t] = h( omegaRho + aRho*sRhot_1 + bRho*fRhot_1 )
			
			# loglik 
			RES[,t] = Y[,t] - t(RHO[t]*t(w%*%Y[,t])) - (In - RHO[t]*w)%*%(TRD[t]*Vecn)
			if(t>=4){ # afin de ne pas compter les 3 premieres périodes
				loglik = loglik + log(det(In - RHO[t]*w)) - 0.5*nrow(Y)*log(VAR[t]) - 0.5*sum(RES[,t]^2)/VAR[t]
			}
			
		}
		
		loglik = loglik - 0.5*nrow(Y)*Nt*log(2*pi)
		
	}else if(density == "student"){
		loglik = 0
	}else{
		loglik = 0
	}
	
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES))
	}

}

testLikelyhoodFunctions <- function(Y, w, f1=0.5){
	rho1 = h(f1) # if f1= 0.694, rho ~= 0.6
	test1 = loglik(Y, w, rho=rho1)

	test2 = loglikf(Y, w, omega=f1, A=0, B=0, f1=f1)
	
	print("values should be equal if methods are correct!")
	return(c(test1,test2))
}	

imax<- function(ar){
	return( arrayInd(which.max(ar), .dim=dim(ar)) )
}

SRllTV <- function(Y, w, verbose = TRUE, model="trend", optim=TRUE)
{		
	
	
	showResults <- function(){
		eval(
		if(verbose){
			cat(" ------------------------------------------------------------- \n")
			cat(" -------------------------- RESULTS -------------------------- \n")
			cat(" ------------------------------------------------------------- \n >")
			if(exists("omegaRho")){ cat(" omegaRho: ", round(omegaRho, digits=4), " // ")}
			if(exists("aRho")){ cat(" aRho: ", round(aRho, digits=4), " // ")}
			if(exists("bRho")){ cat(" bRho: ", round(bRho, digits=4))}
			cat("\n >")
			if(exists("f1Rho")){ cat(" f1Rho: ", round(f1Rho, digits=4), " ( rho1 = ", round(h(f1Rho), digits=4),") \n >")}
			if(exists("omegaVar")){ cat(" omegaVar: ", round(omegaVar, digits=4), " // ") }
			if(exists("aVar")){ cat(" aVar: ", round(aVar, digits=4), " // ") }
			if(exists("bVar")){ cat(" bVar: ", round(bVar, digits=4)) }
			cat("\n >")
			if(exists("f1Var")){ cat(" f1Var: ", round(f1Var, digits=4), " ( sd1 = ", round(sqrt(exp(f1Var)), digits=4),") \n >") }
			if(exists("omegaTrd")){ cat(" omegaTrd: ", round(omegaTrd, digits=4), " // ") }
			if(exists("aTrd")){ cat(" aTrd: ", round(aTrd, digits=4), " // ") }
			if(exists("bTrd")){ cat(" bTrd: ", round(bTrd, digits=4)) }
			cat("\n >")
			if(exists("f1Trd")){ cat(" f1Trd: ", round(f1Trd, digits=4), "\n >") }
			if(exists("lik")){ cat(" LOG-LIKELIHOOD: ", round(lik, digits=4), "\n") }
			cat(" ------------------------------------------------------------- \n")
		},
		parent.frame())
	}
	
	showSample <- function(){
		eval(
		if(verbose){
			cat(" >>>>>>>>>>>>>>>>>>>>>>> \n")
			cat(" f1Rho in [", round(sample$f1Rho, digits=4),"] \n",sep="\t")
			cat(" omegaRho in [", round(sample$omegaRho, digits=4), "] \n",sep="\t")
			cat(" aRho in [", round(sample$aRho, digits=4),"] \n",sep="\t")
			cat(" bRho in [", round(sample$bRho, digits=4),"] \n",sep="\t")
			cat(" f1Var in [", round(sample$f1Var, digits=4),"] \n",sep="\t")
			cat(" omegaVar in [", round(sample$omegaVar, digits=4),"] \n",sep="\t")
			cat(" aVar in [", round(sample$aVar, digits=4),"] \n",sep="\t")
			cat(" bVar in [", round(sample$bVar, digits=4),"] \n",sep="\t")
			cat(" f1Trd in [", round(sample$f1Trd, digits=4),"] \n",sep="\t")
			cat(" omegaTrd in [", round(sample$omegaTrd, digits=4),"] \n",sep="\t")
			cat(" aTrd in [", round(sample$aTrd, digits=4),"] \n",sep="\t")
			cat(" bTrd in [", round(sample$bTrd, digits=4),"] \n",sep="\t")
			cat(" >>>>>>>>>>>>>>>>>>>>>>> \n")
		},
		parent.frame())
	}
	
	step <- function(TITLE){
		eval(
			if(verbose){
				cat("###############################################################\n")
				cat("###############################################################\n")
				cat(" ")
				cat(TITLE)
				cat(" \n")
				cat("###############################################################\n")
				cat("###############################################################\n")
			},
		parent.frame())
	}
	
	funOptim <- function(X){
		funOptim= 1e+5
		tryCatch({
			funOptim = - loglikTVRhoVarTrd(Y, w, 
				omegaRho=X[1], 	aRho=X[2], 	bRho=X[3], 	f1Rho=X[4],
				omegaVar=X[5], 	aVar=X[6], 	bVar=X[7], 	f1Var=X[8],
				omegaTrd=X[9], 	aTrd=X[10],	bTrd=X[11],	f1Trd=X[12])
		}, error = function(err) {})
		return(funOptim)
	}
	
	mc.cores = detectCores() -1
	
	# ======================================================================
	# ======================================================================
	# ====================== CORE FUNCTIONS ================================
	# ======================================================================
	# ======================================================================
	
	
	if(verbose){
		cat("###############################################################\n")
		cat("N° countries: ", nrow(Y),"	Time periods:", ncol(Y),"\n")
	}
	
	step("Estimation - Time-constant parameters (omega and f1)")
	
	# ----------------------------------------------------------------------
	# --------------------- BASIC ESTIMATIONS ------------------------------
	# ----------------------------------------------------------------------
	
	n = 5
	f1Trd=mean(Y[,1:n])
	f1Var= 2*log(sd(Y[,1:n])) # log(sd(Y[,1:n]-mean(Y[,1:n]))^2)
	
	
	# --------------------------------
	# beginning optimization 1
	
	sampleOmegaRho = hinv(seq(0,1, by=0.1))
	omegaTrd = mean(Y)
	omegaVar = log(sd(Y-mean(Y))^2)
	
	SUBfunOptim <- function(X){ 
		funOptim(c(X[1],0,0,X[1],omegaVar,0,0,omegaVar, omegaTrd,0,0,omegaTrd ))
	}
	
	par = as.list(as.data.frame(t(sampleOmegaRho)))
	multiloglikf = - pbmcmapply(FUN=SUBfunOptim, par, mc.cores = mc.cores)
	
	im = which.max(multiloglikf)
	omegaRho = sampleOmegaRho[im]
	lik = multiloglikf[im]
	
	showResults()
	
	# end optimization 1
	# --------------------------------
	# beginning optimization 2
		
	SUBfunOptim <- function(X){ 
		funOptim(c(X[1],0,0,X[1],X[2],0,0,X[2],X[3],0,0,X[3]))
	}
	
	tryCatch({	
		par = c(omegaRho, omegaVar, omegaTrd)
		
		opt = nlm(f=SUBfunOptim, p=par, gradtol = 1e-10)
		
	}, error = function(err){ print("Error in 'optim' function.") })

	if(exists("opt")){ # optim converges
		omegaRho = opt$estimate[1]; f1Rho = omegaRho
		omegaVar = opt$estimate[2]; 
		omegaTrd = opt$estimate[3];
		lik = - opt$minimum

		showResults()
		
	}
	
	# end optimization 2
	# --------------------------------
	# beginning optimization with standardized input
	
	step("Estimation trend")
	
	
	SUBfunOptim <- function(X){ 
		funOptim(c(omegaRho,0,0,omegaRho,X[1],0,X[2],f1Var,X[3],0,X[4],f1Trd))
	}
	
	tryCatch({	
		par = c(0, 0.9, 0, 0.9)
		opt = nlm(f=SUBfunOptim, p=par, gradtol = 1e-10, print.level=1)
	}, error = function(err){ print("Error in 'optim' function.") })

	# -------------------------------
	if(exists("opt")){ 
		omegaVar = opt$estimate[1]; 
		bVar = opt$estimate[2]; 
		omegaTrd = opt$estimate[3]; 
		bTrd = opt$estimate[4]; 
		lik = - opt$minimum
		showResults()
	}
	
	step("Estimation trend-variance")
	
	
	SUBfunOptim <- function(X){ 
		funOptim(c(omegaRho,0,0,omegaRho,X[1],X[2],X[3],f1Var,X[4],X[5],X[6],f1Trd))
	}
	
	tryCatch({	
		par = c(omegaVar, 0.02, bVar, omegaTrd, 0.02, bTrd)
		opt = nlm(f=SUBfunOptim, p=par, gradtol = 1e-16, print.level=1)
	}, error = function(err){ print("Error in 'optim' function.") })

	# -------------------------------
	if(exists("opt")){ 
		omegaVar = opt$estimate[1]; aVar = opt$estimate[2]; bVar = opt$estimate[3]
		omegaTrd = opt$estimate[4]; aTrd = opt$estimate[5]; bTrd = opt$estimate[6]
		lik = - opt$minimum
		showResults()
	}
	
	# ending optimization with standardized input
	# --------------------------------
	# beginning time-varying optimization
	
	conc = 2; 
	mult = c(0.5, 1, 1.5)
	
	bound <- function(a){
		if(a<0){
			a = c(0, a)
		}else{
			ainit = a; 
			a = a*mult; 
			a = a[(a>=0)&(a<1)] 
			if(ainit>=1){a = c(a,ainit)}
		}
		return(a) 
	}
	
	static = SRllstatic(Y[,seq(1:10)],w, verbose=FALSE)
	
	f1Rho = static$RHO[1]
	
	sample$omegaRho =  c(-0.05, -0.01, 0.0, 0.01, 0.05, 0.1, 0.3, 0.5, 0.7) #  bound(omegaRho)
#	sample$omegaRho = c(0.5*sample$omegaRho[1], sample$omegaRho, 1.3*sample$omegaRho[length(sample$omegaRho)])
	sample$f1Rho = f1Rho; f1Rho = sample$f1Rho
	
	sample$aRho = c(0.0, 0.01, 0.05, 0.1, 0.5, 0.8) # bound(aVar)
	sample$bRho =  c(0.2, 0.4, 0.6, 0.8, 0.95) # bound(bVar)
	
	sample$omegaVar = omegaVar # bound(omegaVar)
	sample$aVar = aVar # bound(aVar)
	sample$bVar = bVar # bound(bVar)
	sample$f1Var = f1Var
	
	sample$omegaTrd = omegaTrd
	sample$aTrd = aTrd # bound(aTrd)
	sample$bTrd = bTrd # bound(bTrd)
	sample$f1Trd = f1Trd
	
	step("Estimation - Time-varying parameters (Omega, A and B)")
	
	showSample()
	
	# --------------------------------
	# beginning optimization 1
	
	
	NSOR = length(sample$omegaRho); NSAR = length(sample$aRho)
	NSBR = length(sample$bRho); 	NSFR = length(sample$f1Rho)
	NSOV = length(sample$omegaVar); NSAV = length(sample$aVar)
	NSBV = length(sample$bVar); 	NSFV = length(sample$f1Var)
	NSOT = length(sample$omegaTrd); NSAT = length(sample$aTrd)
	NSBT = length(sample$bTrd); 	NSFT = length(sample$f1Trd)
	tot = NSOR*NSAR*NSBR*NSFR*NSOV*NSAV*NSBV*NSFV*NSOT*NSAT*NSBT*NSFT;
	Np= length(sample)
	
	par <- array(data = rep(NA, tot*Np), dim = c(tot,Np)) 
	i = 0
	for(iF1R in 1:NSFR){for(iOR in 1:NSOR){for(iAR in 1:NSAR){for(iBR in 1:NSBR){
	for(iF1V in 1:NSFV){for(iOV in 1:NSOV){for(iAV in 1:NSAV){for(iBV in 1:NSBV){
	for(iF1T in 1:NSFT){for(iOT in 1:NSOT){for(iAT in 1:NSAT){for(iBT in 1:NSBT){
		i=i+1
		par[i,1] = sample$omegaRho[iOR]; 	par[i,2] = sample$aRho[iAR]
		par[i,3] = sample$bRho[iBR]; 		par[i,4] = sample$f1Rho[iF1R] 
		par[i,5] = sample$omegaVar[iOV]; 	par[i,6] = sample$aVar[iAV]
		par[i,7] = sample$bVar[iBV]; 		par[i,8] = sample$f1Var[iF1V]
		par[i,9] = sample$omegaTrd[iOT]; 	par[i,10] = sample$aTrd[iAT]
		par[i,11] = sample$bTrd[iBT]; 		par[i,12] = sample$f1Trd[iF1T]
	}}}}  }}}}	}}}}
	
	mc.cores = detectCores() -1
	
	
	newpar = as.list(as.data.frame(t(par)))
	multiloglikf = - pbmcmapply(FUN=funOptim, newpar, mc.cores=mc.cores)
	
	optBEST = list()
	optBEST$minimum = 1000000000000
	for(j in 1:8){	
	
		im = which.max(multiloglikf)
		omegaRho = par[im, 1]; 	aRho = par[im, 2]; 	bRho = par[im, 3]; 	f1Rho = par[im, 4] 
		omegaVar = par[im, 5]; 	aVar = par[im, 6]; 	bVar = par[im, 7]; 	f1Var = par[im, 8] 
		omegaTrd = par[im, 9]; 	aTrd = par[im, 10];	bTrd = par[im, 11];	f1Trd = par[im, 12] 
		lik = multiloglikf[im]
		
		showResults()
		
		multiloglikf[im] = multiloglikf[im]  - 10000
		for(ii in 1:length(multiloglikf)){
			if( (par[ii,2] <= 2.1*aRho) & (par[ii,3] <= 2.1*bRho) &
				(par[ii,2] >= 0.49*aRho) & (par[ii,3] >= 0.49*bRho)  ){
				multiloglikf[ii] = multiloglikf[ii]*1.01
			}
		}
	
		# end optimization 1
		# --------------------------------
		# beginning optimization 2
		
		SUBfunOptim <- function(X){ 
			funOptim(c(X[1],X[2],X[3],f1Rho,X[4],X[5],X[6],f1Var,X[7],X[8],X[9],f1Trd))
		}
		
	#		tryCatch({	
		parOpt = c(omegaRho, aRho, bRho, omegaVar, aVar, bVar, omegaTrd, aTrd, bTrd)
	#			opt = optim(par=par, fn=funOptim, method="Nelder-Mead", control=list(reltol=1e-5, trace=2) )
	#					method="L-BFGS-B", lower=rep(0,9), upper = c(0.2,0.3,1.4,0.2,0.3,0.99,0.5,0.5,1), control=list(factr=1e7))
	
	#			opt = optim(par=par, fn=funOptim, control=list(trace=2, REPORT=5) )	
	
		tryCatch({	
			opt = nlm(f=SUBfunOptim, p=parOpt, gradtol = 1e-8, steptol = 1e-10, print.level=1, iterlim=400)
		}, error = function(err){ print("Error in 'optim' function."); opt$minimum = (optBEST$minimum + 10) })
		
	#			see nlminb
	#	par = opt$estimate
	#	opt = optim(par=par, fn=SUBfunOptim, control=list(trace=2, REPORT=5, maxit=1000) )	
	#	par = opt$par
		
	#	SUBfunOptim <- function(X){ 
	#		funOptim(c(X[1],X[2],X[3],X[4],par[4],par[5],par[6],f1Var,par[7],par[8],par[9],f1Trd))
	#	}
		
	#	parS = c(par[1:3], f1Rho)
	#	opt = nlm(f=SUBfunOptim, p=par, gradtol = 1e-16, steptol = 1e-16, print.level=1, iterlim=10)
		
	#			opt = optim(par=par, fn=funOptim, method="SANN", control=list(reltol=1e-5, trace=2, REPORT=5) )	
		
	#			opt = optim(par=par, fn=funOptim, method="SANN", control=list(trace=2, REPORT=5) )	
		
	#			see nmkb
	#			see Deoptim
		
	#			parallel = list(cl = makeCluster(1), forward=FALSE, loginfo=TRUE)
	#			optimParallel( par=par, # c(omegaRho, aRho, bRho, omegaVar, aVar, bVar, omegaTrd, aTrd, bTrd),
	#					fn=funOptim, method="L-BFGS-B", 
	#					lower=rep(0,9), upper = c(0.2,0.3,1.4,0.2,0.3,0.99,0.5,0.5,1),
	#					parallel = parallel)
		
	#		}, error = function(err){ print("Error in 'optim' function. Keep gridsearch result.") })
		cat(" opt$minimum = ", round(opt$minimum, digits=4)," \n",sep="\t")
		if(opt$minimum < optBEST$minimum){optBEST = opt}
		
		
	
	}
	opt = optBEST; par = parOpt
	# -------------------------------
	if(exists("opt")){
		optimMethod=2
		if(optimMethod==1){
			omegaRho = opt$par[1]; aRho = opt$par[2]; bRho = opt$par[3];
			omegaVar = opt$par[4]; aVar = opt$par[5]; bVar = opt$par[6];
			omegaTrd = opt$par[7]; aTrd = opt$par[8]; bTrd = opt$par[9];
			lik = - opt$value
		}else if(optimMethod==2){
			omegaRho = opt$estimate[1]; aRho = opt$estimate[2]; bRho = opt$estimate[3]; 
#			f1Rho = opt$estimate[4];
			omegaVar = opt$estimate[4]; aVar = opt$estimate[5]; bVar = opt$estimate[6];
			omegaTrd = opt$estimate[7]; aTrd = opt$estimate[8]; bTrd = opt$estimate[9];
#			omegaVar = par[4]; aVar = par[5]; bVar = par[6];
#			omegaTrd = par[7]; aTrd = par[8]; bTrd = par[9];
			lik = - opt$minimum
		}
		
		showResults()
		
	}
	
	# end optimization 2
	# --------------------------------
	# beginning results calculation
	
	list = loglikTVRhoVarTrd(Y, w, omegaRho, aRho, bRho, f1Rho, 
									omegaVar, aVar, bVar, f1Var, 
									omegaTrd, aTrd, bTrd, f1Trd, result="estimators")
	
	RHO = list[[1]]; VAR = list[[2]]; TRD = list[[3]]; RES = list[[4]]
	
#	res = Y - t(RHO[1:length(RHO)]*t(w%*%Y)) 

	meanResSq = rep(NA, length(RHO))
	for(t in 1:length(RHO)){ meanResSq[t] = mean(RES[,t]^2); }
	
	# end results calculation
	# --------------------------------
	# registration
	
	estimation = list(RHO=RHO, VAR=VAR, TRD=TRD,
						omegaRho=omegaRho,	aRho=aRho, bRho=bRho, f1Rho=f1Rho, 
						omegaVar=omegaVar, 	aVar=aVar, bVar=bVar, f1Var=f1Var, 
						omegaTrd=omegaTrd, 	aTrd=aTrd, bTrd=bTrd, f1Trd=f1Trd,
						lik=lik, RES=RES, mResSq = meanResSq)
	
	return(estimation)
}


loglikTVRhoCond <- function(Y, w,	omegaRho=0, aRho=0.01, bRho=0.8, f1Rho=atanh(0.4),
							density= "normal", result="loglik")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO <- rep(NA, Nt); RHO[1] = h(f1Rho)
	VAR <- rep(NA, Nt); 
	TRD <- rep(NA, Nt); 
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	
	if(density == "normal"){
		
		
		t=1
		
		n = sum( t(In - RHO[t]*w)%*%(In - RHO[t]*w)%*%Y[,t] )
		d = sum( t(In - RHO[t]*w)%*%(In - RHO[t]*w) )
		TRD[t] = n/d
		
		RES[,t] = Y[,t] - t(RHO[t]*t(w%*%Y[,t])) - (In - RHO[t]*w)%*%(TRD[t]*Vecn)
		
		VAR[t] = mean((RES[,t])^2)
		
		# loglik = log(det(In - RHO[t]*w)) - 0.5*log(det(VAR[t]*In)) - 0.5*sum(d^2)/VAR[t]
		loglik = 0 # afin de ne pas compter la première période dans l'évaluation de la loglik
		
		for(t in 2:Nt){ 
			
			# RHO
			
			fRhot_1 = hinv(RHO[t-1])
			
			Z = solve(In - RHO[t-1]*w)
			sRhot_1 = ( (t(Y[,t-1])%*%t(w) - t( (In - RHO[t-1]*w)%*%(TRD[t-1]*Vecn) ) )%*%RES[,t-1]/VAR[t-1] +
					- sum(diag(Z%*%w)) )*h(fRhot_1, deriv=TRUE)
			
			RHO[t] = h( omegaRho + aRho*sRhot_1 + bRho*fRhot_1 )
			
			
			# TRD	
			
			n = sum( t(In - RHO[t]*w)%*%(In - RHO[t]*w)%*%Y[,t] )
			d = sum( t(In - RHO[t]*w)%*%(In - RHO[t]*w) )
			TRD[t] = n/d
			
			# RESIDUALS
			
			RES[,t] = Y[,t] - t(RHO[t]*t(w%*%Y[,t])) - (In - RHO[t]*w)%*%(TRD[t]*Vecn)
			
			# VAR
			VAR[t] = mean((RES[,t])^2)
			
			# loglik 
			if(t>=1){ # afin de ne pas compter les 3 premieres périodes
				loglik = loglik + log(det(In - RHO[t]*w)) - 0.5*nrow(Y)*log(VAR[t]) - 0.5*sum(RES[,t]^2)/VAR[t]
			}
			
		}
		
		loglik = loglik - 0.5*nrow(Y)*Nt*log(2*pi)
		
	}else if(density == "student"){
		loglik = 0
	}else{
		loglik = 0
	}
	
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES))
	}

}


SRllTVCond <- function(Y, w, verbose = TRUE, model="trend", optim=TRUE)
{		
	
	
	showResults <- function(){
		eval(
		if(verbose){
			cat(" ------------------------------------------------------------- \n")
			cat(" -------------------------- RESULTS -------------------------- \n")
			cat(" ------------------------------------------------------------- \n >")
			if(exists("omegaRho")){ cat(" omegaRho: ", round(omegaRho, digits=4), " // ")}
			if(exists("aRho")){ cat(" aRho: ", round(aRho, digits=4), " // ")}
			if(exists("bRho")){ cat(" bRho: ", round(bRho, digits=4))}
			if(exists("f1Rho")){ cat(" f1Rho: ", round(f1Rho, digits=4), "\n >") }
			if(exists("lik")){ cat(" LOG-LIKELIHOOD: ", round(lik, digits=4), "\n") }
			cat(" ------------------------------------------------------------- \n")
		},
		parent.frame())
	}
	
	showSample <- function(){
		eval(
		if(verbose){
			cat(" >>>>>>>>>>>>>>>>>>>>>>> \n")
			cat(" f1Rho in [", round(sample$f1Rho, digits=4),"] \n",sep="\t")
			cat(" omegaRho in [", round(sample$omegaRho, digits=4), "] \n",sep="\t")
			cat(" aRho in [", round(sample$aRho, digits=4),"] \n",sep="\t")
			cat(" bRho in [", round(sample$bRho, digits=4),"] \n",sep="\t")
			cat(" >>>>>>>>>>>>>>>>>>>>>>> \n")
		},
		parent.frame())
	}
	
	step <- function(TITLE){
		eval(
			if(verbose){
				cat("###############################################################\n")
				cat(" ")
				cat(TITLE)
				cat(" \n")
				cat("###############################################################\n")
			},
		parent.frame())
	}
	
	
	mc.cores = detectCores() -1
	
	funOptim <- function(X){
		funOptim= 1e+5
		tryCatch({
			funOptim = - loglikTVRhoCond(Y, w, 
				omegaRho=X[1], 	aRho=X[2], 	bRho=X[3], 	f1Rho=X[4])
		}, error = function(err) {})
		return(funOptim)
	}
	
	
	
	# ======================================================================
	# ======================================================================
	# ====================== CORE FUNCTIONS ================================
	# ======================================================================
	# ======================================================================
	
	
	if(verbose){
		cat("###############################################################\n")
		cat("N° countries: ", nrow(Y),"	Time periods:", ncol(Y),"\n")
	}
	
	step("Estimation - Time-constant parameters (omega and f1)")
	
	# ----------------------------------------------------------------------
	# --------------------- BASIC ESTIMATIONS ------------------------------
	# ----------------------------------------------------------------------
	
	n = 10
	estim = SRllstatic(Y[,1:n], w, kernel='uniform', option='estimation', verbose = FALSE)
	f1Rho = estim$RHO
	
	
	# --------------------------------
	# beginning optimization 1
	
#	sampleOmegaRho = hinv(seq(0,0.96, by=0.05))
	
#	SUBfunOptim <- function(X){ 
#		funOptim(c(X[1],0,0,X[1]))
#	}
	
#	par = as.list(as.data.frame(t(sampleOmegaRho)))
#	multiloglikf = - mcmapply(FUN=SUBfunOptim, par, mc.cores = mc.cores)
	
#	im = which.max(multiloglikf)
#	omegaRho = sampleOmegaRho[im]
#	lik = multiloglikf[im]
	
#	showResults()
	
	# end optimization 1
	# --------------------------------
	# beginning optimization 2
	sample=list()
	sample$omegaRho =  c(-0.05, 0.0, 0.05, 0.1, 0.3, 0.5, 0.7) 
	sample$f1Rho = f1Rho*c(0.9, 1, 1.1) 
	sample$aRho = c(0.0, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 0.8) # bound(aVar)
	sample$bRho =  c(0.2, 0.4, 0.6, 0.7, 0.8, 0.9, 0.95) # bound(bVar)
	
	step("Estimation - Time-varying parameters (Omega, A and B)")
	
	showSample()
	
	
	NSOR = length(sample$omegaRho); NSAR = length(sample$aRho)
	NSBR = length(sample$bRho); 	NSFR = length(sample$f1Rho)
	tot = NSOR*NSAR*NSBR*NSFR;
	Np= length(sample)
	
	par <- array(data = rep(NA, tot*Np), dim = c(tot,Np)) 
	i = 0
	for(iF1R in 1:NSFR){for(iOR in 1:NSOR){for(iAR in 1:NSAR){for(iBR in 1:NSBR){
		i=i+1
		par[i,1] = sample$omegaRho[iOR]; 	par[i,2] = sample$aRho[iAR]
		par[i,3] = sample$bRho[iBR]; 		par[i,4] = sample$f1Rho[iF1R] 
	}}}} 
	
	mc.cores = detectCores() -1
	
	newpar = as.list(as.data.frame(t(par)))
	multiloglikf = - pbmcmapply(FUN=funOptim, newpar, mc.cores=mc.cores)
	
	im = which.max(multiloglikf)
	omegaRho = par[im, 1]; 	aRho = par[im, 2]; 	bRho = par[im, 3]; 	f1Rho = par[im, 4] 
	lik = multiloglikf[im]
	
	showResults()
	# end optimization 2
	# --------------------------------
	# beginning optimization 3
	
	SUBfunOptim <- function(X){ 
		funOptim(c(X[1],X[2],X[3],f1Rho))
	}
	
	tryCatch({	
		par = c(omegaRho, aRho, bRho)
		opt = nlm(f=SUBfunOptim, p=par, gradtol = 1e-10, print.level=1)
		
	}, error = function(err){ print("Error in 'optim' function.") })

	if(exists("opt")){ # optim converges
		omegaRho = opt$estimate[1];
		aRho = opt$estimate[2];
		bRho = opt$estimate[3];
#		f1Rho = opt$estimate[4];
		lik = - opt$minimum
		showResults()
	}
	
	# end optimization 2
	# --------------------------------
	# beginning results calculation
	

	
	list = loglikTVRhoCond(Y, w, omegaRho, aRho, bRho, f1Rho, result="estimators")
	
	RHO = list[[1]]; VAR = list[[2]]; TRD = list[[3]]; RES = list[[4]]
	
#	res = Y - t(RHO[1:length(RHO)]*t(w%*%Y)) 

	meanResSq = rep(NA, length(RHO))
	for(t in 1:length(RHO)){ meanResSq[t] = mean(RES[,t]^2); }
	
	# end results calculation
	# --------------------------------
	# registration
	
	estimation = list(RHO=RHO, VAR=VAR, TRD=TRD,
						omegaRho=omegaRho,	aRho=aRho, bRho=bRho, f1Rho=f1Rho,
						lik=lik, RES=RES, mResSq = meanResSq)
	
	return(estimation)
}



loglikStatic <- function(Y, w,	omegaRho=0, omegaVar=0, omegaTrd=0,
							density= "normal", df=NULL, result="loglik", kernel="epanechnikov")
{
	if(!is.null(df)){density='student'}
	
	# /!\ Here Y must be the matrix Y 
	Y = as.matrix(Y)
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO = h(omegaRho)
	VAR = exp(omegaVar)
	TRD = omegaTrd
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	loglik =0
	
	if(kernel=="uniform"){
		KK = 1
	}else if(kernel=="epanechnikov"){
		KK = K(seq(1,Nt,by=1), c=((Nt-1)/2 +1), bw = Nt/2) 
		KK = KK/mean(KK)
	}
	
	if(density == "normal"){
		
		for(t in 1:Nt){ 
			RES[,t] = Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)
			loglik = loglik - KK[t]*0.5*sum(RES[,t]^2)/VAR 
		}
		
		loglik = loglik  + Nt*(log(det(In - RHO*w)) - 0.5*nrow(Y)*log(VAR) - 0.5*nrow(Y)*log(2*pi))
		loglik = loglik/Nt
		
	}else if(density == "student"){
		
		for(t in 1:Nt){ 
			RES[,t] = Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)
		}
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*log(det(In - RHO*W[[t]])) - KK[t]*(df+Nc)*0.5*log(1+ sum(RES[,t]^2)/(VAR*df)) 
		}
		
		loglik = loglik + Nt*(- 0.5*Nc*log(VAR) - 0.5*Nc*log(df*pi) + log(gamma((df+Nc)/2)/gamma(df/2)) )
		loglik = loglik/Nt
		
	}else{
		stop("Unspecified distribution");
	}
	
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES))
	}

}


loglikStaticCond <- function(Y, w, omegaRho=0,
							density= "normal", df=NULL, result="loglik", kernel="uniform", option="estimation")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO = h(omegaRho)
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	loglik =0
	
	if(kernel=="uniform"){
		KK = rep(1,Nt)
	}else if(kernel=="epanechnikov"){
		KK = K(seq(1,Nt,by=1), c=((Nt-1)/2 +1), bw = Nt/2) 
		KK = KK/mean(KK)
	}
	
	if(option=="cross-validation"){
		
		if(Nt %% 2 == 0){ stop("nstep is not a odd number");}
		if(Nt < 3){ stop("nstep is too small");}
		
		no2 = (Nt-1)/2
		
		KK[no2+1] = 0;
		KK = KK/mean(KK)
		
	}
	
	
	
		
	n=0; d=0;
	for(j in 1:Nt){
		n = n + sum( t(In - RHO*w)%*%(In - RHO*w)%*%Y[,j] )*KK[j]
	}
	d = Nt*sum( t(In - RHO*w)%*%(In - RHO*w) )
	TRD = n/d
	
	for(t in 1:Nt){ 
		RES[,t] = Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)
	}
	
	VAR=0
	for(t in 1:Nt){
		VAR = VAR + KK[t]*mean((RES[,t])^2)
	}
	VAR = VAR/Nt
		
	if(density == "normal"){
			
		for(t in 1:Nt){ 
			loglik = loglik - KK[t]*0.5*sum(RES[,t]^2)/VAR 
		}
		
		loglik = loglik  + Nt*(log(det(In - RHO*w)) - 0.5*nrow(Y)*log(VAR) - 0.5*nrow(Y)*log(2*pi))
		loglik = loglik/Nt
		
	}else if(density == "student"){
		
		VAR_APPROX = VAR/1000000
		VAR_NEW = VAR
		
		ii=0
		
		while(abs(VAR_APPROX-VAR_NEW)/VAR_NEW > 0.001){
			ii=ii+1
			VAR_APPROX = VAR_NEW
			VAR=0
			for(t in 1:Nt){
				VAR = VAR + KK[t]*(sum((RES[,t])^2)/(1+ (sum((RES[,t])^2)/(df*VAR_APPROX))))
			}
			VAR_NEW = ((df+Nc)/df) * VAR/(Nc*Nt)
		}
		VAR=VAR_NEW
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik - KK[t]*(df+Nc)*0.5*log(1+ sum(RES[,t]^2)/(VAR*df)) 
		}
		
		loglik = loglik + Nt*(log(det(In - RHO*w)) - 0.5*Nc*log(VAR) - 0.5*Nc*log(df*pi) + log(gamma((df+Nc)/2)/gamma(df/2)) )
		loglik = loglik/Nt
		
		
	}else{
		stop("Unspecified distribution");
	}
		
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES))
	}
	
}

loglikStaticCondtvW <- function(Y, W, omegaRho=0,
							density= "normal", df=NULL, result="loglik", kernel="uniform", option="estimation")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO = h(omegaRho)
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	loglik =0
	
	if(kernel=="uniform"){
		KK = rep(1,Nt)
	}else if(kernel=="epanechnikov"){
		KK = K(seq(1,Nt,by=1), c=((Nt-1)/2 +1), bw = Nt/2) 
		KK = KK/mean(KK)
	}
	
	if(option=="cross-validation"){
		
		if(Nt %% 2 == 0){ stop("nstep is not a odd number");}
		if(Nt < 3){ stop("nstep is too small");}
		
		no2 = (Nt-1)/2
		
		KK[no2+1] = 0;
		KK = KK/mean(KK)
		
	}
	
	
	#=======
		
	n=0; d=0;
	for(j in 1:Nt){
		n = n + sum( t(In - RHO*W[[j]])%*%(In - RHO*W[[j]])%*%Y[,j] )*KK[j]
		d = d + sum( t(In - RHO*W[[j]])%*%(In - RHO*W[[j]]) )
	}
	TRD = n/d
	
	for(t in 1:Nt){ 
		RES[,t] = Y[,t] - t(RHO*t(W[[t]]%*%Y[,t])) - (In - RHO*W[[t]])%*%(TRD*Vecn)
	}
	
	VAR=0
	for(t in 1:Nt){
		VAR = VAR + KK[t]*mean((RES[,t])^2)
	}
	VAR = VAR/Nt
			
	if(density == "normal"){
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*log(det(In - RHO*W[[t]])) - KK[t]*0.5*sum(RES[,t]^2)/VAR 
		}
		
		loglik = loglik + Nt*(- 0.5*Nc*log(VAR) - 0.5*Nc*log(2*pi))
		loglik = loglik/Nt
		
	}else if(density == "student"){
		
		VAR_APPROX = VAR/1000000
		VAR_NEW = VAR
		
		ii=0
		
		while(abs(VAR_APPROX-VAR_NEW)/VAR_NEW > 0.001){
			ii=ii+1
			VAR_APPROX = VAR_NEW
			VAR = 0
			for(t in 1:Nt){
				VAR = VAR + KK[t]*(sum((RES[,t])^2)/(1+ (sum((RES[,t])^2)/(df*VAR_APPROX))))
			}
			VAR_NEW = ((df+Nc)/df) * VAR/(Nc*Nt)
		}
		VAR = VAR_NEW
		
		# LOG-LIK
		loglik = 0
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*log(det(In - RHO*W[[t]])) - KK[t]*(df+Nc)*0.5*log(1+ sum(RES[,t]^2)/(VAR*df)) 
		}
		
		loglik = loglik + Nt*(- 0.5*Nc*log(VAR) - 0.5*Nc*log(df*pi) + log(gamma((df+Nc)/2)/gamma(df/2)) )
		loglik = loglik/Nt
		
	}else{
		stop("Unspecified distribution");
	}
		
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES))
	}
	
}

loglikStaticCondX <- function(Y, w, X, omegaRho=0,
							density= "normal", df=NULL, result="loglik", kernel="uniform", option="estimation")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO = h(omegaRho)
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	loglik =0
	
	if(kernel=="uniform"){
		KK = rep(1,Nt)
	}else if(kernel=="epanechnikov"){
		KK = K(seq(1,Nt,by=1), c=((Nt-1)/2 +1), bw = Nt/2) 
		KK = KK/mean(KK)
	}
	
	if(option=="cross-validation"){
		
		if(Nt %% 2 == 0){ stop("nstep is not an odd number");}
		if(Nt < 3){ stop("nstep is too small");}
		
		no2 = (Nt-1)/2
		
		KK[no2+1] = 0;
		KK = KK/mean(KK)
		
	}
	
	
#	if(density == "normal"){
		
		# TRD & BETA
#		invXX = list()
#		for(t in 1:Nt){
#			invXX[[t]] = solve(t(X[[t]])%*%X[[t]])
#		}
#		d = Nt*sum( t(In - RHO*w)%*%(In - RHO*w) )
		
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
		
#		n=0; 
#		for(j in 1:Nt){
#			n = n + sum( t(In - RHO*w)%*%((In - RHO*w)%*%Y[,j] - X[[j]]%*%BETA ) )*KK[j]
#		}
#		TRD = n/d
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}

#		n=0; 
#		for(j in 1:Nt){
#			n = n + sum( t(In - RHO*w)%*%((In - RHO*w)%*%Y[,j] - X[[j]]%*%BETA ) )*KK[j]
#		}
#		TRD = n/d
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}
		
		
#		n=0; 
#		for(j in 1:Nt){
#			n = n + sum( t(In - RHO*w)%*%((In - RHO*w)%*%Y[,j] - X[[j]]%*%BETA ) )*KK[j]
#		}
#		TRD = n/d
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
			 #KK[t]*( solve(t(X[[t]])%*%X[[t]])%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}
		
#		n=0; 
#		for(j in 1:Nt){
#			n = n + sum( t(In - RHO*w)%*%((In - RHO*w)%*%Y[,j] - X[[j]]%*%BETA ) )*KK[j]
#		}
#		TRD = n/d
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
			 #KK[t]*( solve(t(X[[t]])%*%X[[t]])%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}


#		BETAold = BETA; TRDold = TRD
		
#		n=0; 
#		for(j in 1:Nt){
#			n = n + sum( t(In - RHO*w)%*%((In - RHO*w)%*%Y[,j] - X[[j]]%*%BETA ) )*KK[j]
#		}
#		TRD = n/d
		
#		BETA= matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
			 #KK[t]*( solve(t(X[[t]])%*%X[[t]])%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}

	# ===========
	
	a1 = Nt*sum( t(In - RHO*w)%*%(In - RHO*w) )
	a2 = 0
	a3 = 0; intera3 = 0
	a4 = 0; intera4 = 0
#		print("here0")
	for(j in 1:Nt){
		invXX = solve(t(X[[j]])%*%X[[j]])
		a2 = a2 + KK[j]*sum( t(In - RHO*w)%*%(In - RHO*w)%*%Y[,j] )
		intera3 = intera3 + KK[j]*invXX%*%t(X[[j]])%*%(In-RHO*w)%*%Y[,j] /Nt
		intera4 = intera4 + KK[j]*invXX%*%t(X[[j]])%*%(In-RHO*w)%*%Vecn/Nt
	}
	
#		print("here1")
	for(j in 1:Nt){
		a3 = a3 + KK[j]*sum( t(In - RHO*w)%*%X[[j]]%*%intera3 )
		a4 = a4 + KK[j]*sum( t(In - RHO*w)%*%X[[j]]%*%intera4 )
	}
	TRD = (a2-a3)/(a1-a4)
#		print(TRD)
#		print("here2")
	BETA = intera3 - TRD*intera4
#		print(BETA)
	
	
#		BETA = matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}
#		print("here3")
	
	# RESIDUALS
	for(t in 1:Nt){ 
		RES[,t] = Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn) - X[[t]]%*%BETA
	}
	
	# VAR
	VAR=0
	for(t in 1:Nt){
		VAR = VAR + KK[t]*mean((RES[,t])^2)
	}
	VAR = VAR/Nt
		
	if(density == "normal"){
	
		# LOG-LIK
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*(log(det(In - RHO*w)) - 0.5*sum(RES[,t]^2)/VAR - 0.5*Nc*log(2*pi*VAR) )
		}
		loglik = loglik/Nt
		
	}else if(density == "student"){
		
		VAR_APPROX = VAR/1000000
		VAR_NEW = VAR
		
		ii=0
		
		while(abs(VAR_APPROX-VAR_NEW)/VAR_NEW > 0.001){
			ii=ii+1
			VAR_APPROX = VAR_NEW
			VAR=0
			for(t in 1:Nt){
				VAR = VAR + KK[t]*(sum((RES[,t])^2)/(1+ (sum((RES[,t])^2)/(df*VAR_APPROX))))
			}
			VAR_NEW = ((df+Nc)/df) * VAR/(Nc*Nt)
		}
		VAR=VAR_NEW
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik - KK[t]*(df+Nc)*0.5*log(1+ sum(RES[,t]^2)/(VAR*df)) 
		}
		
		loglik = loglik + Nt*(log(det(In - RHO*w)) - 0.5*Nc*log(VAR) - 0.5*Nc*log(df*pi) + log(gamma((df+Nc)/2)/gamma(df/2)) )
		loglik = loglik/Nt
		
	}else{
		stop("Unspecified distribution");
	}
		
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES, BETA=BETA))
	}
	
}


loglikStaticCondXtvW <- function(Y, W, X, omegaRho=0,
							density= "normal", df=NULL,  result="loglik", kernel="uniform", option="estimation")
{
	# /!\ Here Y must be the matrix Y 
	Nt = ncol(Y); Nc = nrow(Y)
	
	In = diag(Nc); Vecn = rep(1,Nc)
	
	RHO = h(omegaRho)
	
	RES <- matrix(rep(NA, Nt*Nc), ncol=Nt)
	
	
	if(kernel=="uniform"){
		KK = rep(1,Nt)
	}else if(kernel=="epanechnikov"){
		KK = K(seq(1,Nt,by=1), c=((Nt-1)/2 +1), bw = Nt/2)
		KK = KK/mean(KK)
	}
	
	if(option=="cross-validation"){
		
		if(Nt %% 2 == 0){ stop("nstep is not an odd number");}
		if(Nt < 3){ stop("nstep is too small");}
		
		no2 = (Nt-1)/2
		
		KK[no2+1] = 0;
		KK = KK/mean(KK)
		
	}
	
	
	
	# ===========
	
	a1 = 0
	a2 = 0
	a3 = 0; intera3 = 0
	a4 = 0; intera4 = 0
#		print("here0")
	for(j in 1:Nt){
		a1 = a1 + sum( t(In - RHO*W[[j]])%*%(In - RHO*W[[j]]) )
		invXX = solve(t(X[[j]])%*%X[[j]])
		a2 = a2 + KK[j]*sum( t(In - RHO*W[[j]])%*%(In - RHO*W[[j]])%*%Y[,j] )
		intera3 = intera3 + KK[j]*invXX%*%t(X[[j]])%*%(In-RHO*W[[j]])%*%Y[,j] /Nt
		intera4 = intera4 + KK[j]*invXX%*%t(X[[j]])%*%(In-RHO*W[[j]])%*%Vecn/Nt
	}
	
#		print("here1")
	for(j in 1:Nt){
		a3 = a3 + KK[j]*sum( t(In - RHO*W[[j]])%*%X[[j]]%*%intera3 )
		a4 = a4 + KK[j]*sum( t(In - RHO*W[[j]])%*%X[[j]]%*%intera4 )
	}
	TRD = (a2-a3)/(a1-a4)
#		print(TRD)
#		print("here2")
	BETA = intera3 - TRD*intera4
#		print(BETA)
	
	
#		BETA = matrix(rep(0,dim(X[[1]])[2]), nrow=dim(X[[1]])[2])
#		for(t in 1:Nt){ 
#			BETA = BETA + KK[t]*(invXX[[t]]%*%t(X[[t]])%*%( Y[,t] - t(RHO*t(w%*%Y[,t])) - (In - RHO*w)%*%(TRD*Vecn)) )/Nt
#		}
#		print("here3")
	
	# RESIDUALS
	for(t in 1:Nt){ 
		RES[,t] = Y[,t] - t(RHO*t(W[[t]]%*%Y[,t])) - (In - RHO*W[[t]])%*%(TRD*Vecn) - X[[t]]%*%BETA
	}
	
	# VAR
	VAR=0
	for(t in 1:Nt){
		VAR = VAR + KK[t]*mean((RES[,t])^2)
	}
	VAR = VAR/Nt
		
	if(density == "normal"){
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*(log(det(In - RHO*W[[t]])) - 0.5*sum(RES[,t]^2)/VAR - 0.5*Nc*log(2*pi*VAR)) 
		}
		loglik = loglik/Nt
		
	}else if(density == "student"){
		
		VAR_APPROX = VAR/1000000
		VAR_NEW = VAR
		
		ii=0
		
		while(abs(VAR_APPROX-VAR_NEW)/VAR_NEW > 0.001){
			ii=ii+1
			VAR_APPROX = VAR_NEW
			VAR=0
			for(t in 1:Nt){
				VAR = VAR + KK[t]*(sum((RES[,t])^2)/(1+ (sum((RES[,t])^2)/(df*VAR_APPROX))))
			}
			VAR_NEW = ((df+Nc)/df) * VAR/(Nc*Nt)
		}
		VAR=VAR_NEW
		
		# LOG-LIK
		loglik =0
		for(t in 1:Nt){ 
			loglik = loglik + KK[t]*log(det(In - RHO*W[[t]])) - KK[t]*(df+Nc)*0.5*log(1+ sum(RES[,t]^2)/(VAR*df)) 
		}
		
		loglik = loglik + Nt*(- 0.5*Nc*log(VAR) - 0.5*Nc*log(df*pi) + log(gamma((df+Nc)/2)/gamma(df/2)) )
		loglik = loglik/Nt
		
	}else{
		stop("Unspecified distribution");
	}
	
	# output
	if(result=="loglik"){
		return(loglik)
	}else if(result=="estimators"){
		return(list(RHO=RHO, VAR=VAR, TRD=TRD, RES=RES, BETA=BETA))
	}
	
}



loglikStaticAll <- function(Y,W,X=NULL, omegaRho=0, density= "normal", df=NULL,  kernel="uniform", option="estimation", result="loglik"){
	
	if(!is.null(df)){density='student'}
	
	Y = as.matrix(Y)
	if(is.list(W)){
		w1=W[[1]];w2=W[[2]]
		if(is.matrix(w1) & dim(w1)[1]==dim(w1)[2] & dim(Y)[1]==dim(w1)[2] & dim(w2)[1]==dim(w2)[2] & dim(Y)[1]==dim(w2)[2] ){
			
			if(is.list(X)){
				if(is.matrix(X[[1]]) & dim(Y)[1]==dim(X[[1]])[1]){
					loglikStaticCondXtvW(Y,W,X, omegaRho=omegaRho, kernel=kernel, density=density, df=df, option=option, result=result)
				}else{stop("Error in definition of X variables: elements of X are not matrices or of not good dimensions");}
			}else if(is.null(X)){
				loglikStaticCondtvW(Y,W, omegaRho=omegaRho, kernel=kernel, density=density, df=df, option=option, result=result)
			}else{ stop("Error in definition of X variables: X is not a list of matrices");}
			
		}else{stop("Error in definition of W matrices: W is a list but elements are not matrices or of not good dimensions");}
	}else if(is.matrix(W) & dim(W)[1]==dim(W)[2] & dim(Y)[1]==dim(W)[2] ){
		if(is.list(X)){
			if(is.matrix(X[[1]]) & dim(Y)[1]==dim(X[[1]])[1]){
				loglikStaticCondX(Y,w=W,X, omegaRho=omegaRho, kernel=kernel, density=density, df=df, option=option, result=result)
			}else{stop("Error in definition of X variables: elements of X are not matrices or of not good dimensions");}
		}else  if(is.null(X)){
			loglikStaticCond(Y,w=W, omegaRho=omegaRho, kernel=kernel, density=density, df=df, option=option, result=result)
		}else{ stop("Error in definition of X variables: X is not a list of matrices");}
		
	}else{ stop("Error in definition of W matrices: W is not a list of matrices neither a matrix of good dimensions");}
	
}


loglikStaticAll2W <- function(Y,W1,W2,X=NULL, omegaRho=0, gamma=1, df=NULL, kernel="uniform", option="estimation", result="loglik"){
	
	if(is.list(W1) & is.list(W2)){
		w1a=W1[[1]];w1b=W1[[2]]
		w2a=W2[[1]];w2b=W2[[2]]
		if(is.matrix(w1a) & dim(w1a)[1]==dim(w1a)[2] & dim(Y)[1]==dim(w1a)[2] & dim(w1b)[1]==dim(w1b)[2] & dim(Y)[1]==dim(w1b)[2] & is.matrix(w2a) & dim(w2a)[1]==dim(w2a)[2] & dim(Y)[1]==dim(w2a)[2] & dim(w2b)[1]==dim(w2b)[2] & dim(Y)[1]==dim(w2b)[2] ){
			
			Wgamma = W1
			for(i in 1: length(W)){
				Wgamma[[i]] = gamma*W1[[i]] + (1-gamma)*W2[[i]]
			}
			loglikStaticAll(Y=Y,W=Wgamma,X=X, omegaRho=omegaRho, df=df, kernel=kernel, option=option, result=result)
			
		}else{stop("Error in definition of W1 or W2 matrices: W1 or W2 is a list but elements are not matrices or of not good dimensions");}
	
	}else{ stop("Error in definition of W1 or W2 matrices: W1 or W2 are not a list of matrices");}
	
	
	
}


SRllstatic <- function(Y, w, X=NULL, df=NULL, kernel='uniform', option='estimation', verbose = TRUE){		
	
	showResults <- function(){
		eval(
		if(verbose){
			cat(" ------------------------------------------------------------- \n")
			cat(" -------------------------- RESULTS -------------------------- \n")
			cat(" ------------------------------------------------------------- \n >")
			if(exists("omegaRho")){ cat(" omegaRho: ", round(omegaRho, digits=4), " // ")}
			if(exists("aRho")){ cat(" aRho: ", round(aRho, digits=4), " // ")}
			if(exists("bRho")){ cat(" bRho: ", round(bRho, digits=4))}
			cat("\n >")
			if(exists("f1Rho")){ cat(" f1Rho: ", round(f1Rho, digits=4), " ( rho1 = ", round(h(f1Rho), digits=4),") \n >")}
			if(exists("omegaVar")){ cat(" omegaVar: ", round(omegaVar, digits=4), " // ") }
			if(exists("aVar")){ cat(" aVar: ", round(aVar, digits=4), " // ") }
			if(exists("bVar")){ cat(" bVar: ", round(bVar, digits=4)) }
			cat("\n >")
			if(exists("f1Var")){ cat(" f1Var: ", round(f1Var, digits=4), " ( sd1 = ", round(sqrt(exp(f1Var)), digits=4),") \n >") }
			if(exists("omegaTrd")){ cat(" omegaTrd: ", round(omegaTrd, digits=4), " // ") }
			if(exists("aTrd")){ cat(" aTrd: ", round(aTrd, digits=4), " // ") }
			if(exists("bTrd")){ cat(" bTrd: ", round(bTrd, digits=4)) }
			cat("\n >")
			if(exists("f1Trd")){ cat(" f1Trd: ", round(f1Trd, digits=4), "\n >") }
			if(exists("lik")){ cat(" LOG-LIKELIHOOD: ", round(lik, digits=4), "\n") }
			cat(" ------------------------------------------------------------- \n")
		},
		parent.frame())
	}
	
	mc.cores = detectCores()-1
	
	funOptim <- function(omegaRho){
		funOptim= 1e+5
		tryCatch({
			funOptim = - loglikStaticAll(Y=Y, W=w, X=X, omegaRho=omegaRho, df=df, option=option, kernel=kernel)
		}, error = function(err) {})
		return(funOptim)
	}
	
	 
	
	# ======================================================================
	# ======================================================================
	# ====================== CORE FUNCTIONS ================================
	# ======================================================================
	# ======================================================================
	
	if(verbose){
		cat("###############################################################\n")
		cat("N° countries: ", nrow(Y),"	Time periods:", ncol(Y),"\n")
	}
	
	# ----------------------------------------------------------------------
	# --------------------- BASIC ESTIMATIONS ------------------------------
	# ----------------------------------------------------------------------
	
	# --------------------------------
	# beginning optimization 1
	
	sampleOmegaRho = hinv(seq(0.05,0.95, by=0.01))
#	sampleOmegaRho = 0 # modification !!!!!!!
	
	par = as.list(as.data.frame(t(sampleOmegaRho)))
	multiloglikf = - mcmapply(FUN=funOptim, par, mc.cores = mc.cores)
	
	im = which.max(multiloglikf)
	omegaRho = sampleOmegaRho[im]
	lik = multiloglikf[im]
	
	showResults()
	
	# end optimization 1
	# --------------------------------
	# beginning optimization 2
	
	tryCatch({	
		if(verbose){print.level=1; trace=2; REPORT=5;}
		else{print.level=0; trace=0; REPORT=0;}
		
		opt = nlm(f=funOptim, p=omegaRho, gradtol = 1e-8, steptol = 1e-10, print.level=print.level, iterlim=400)
# modification !!!!!
		
	}, error = function(err){ }) #print("Error in 'optim' function"); })
	
	if(exists("opt")){ # optim converges
		omegaRho = opt$estimate[1];
		lik = - opt$minimum
		showResults()
	}
	# modification !!!!!
	
	# end optimization 2
	# --------------------------------
	# beginning results calculation
	
	list = loglikStaticAll(Y=Y, W=w, X=X, omegaRho=omegaRho, kernel=kernel, df=df, option=option, result="estimators")
	
	RHO = list[[1]]; VAR = list[[2]]; TRD = list[[3]]; RES = list[[4]]; 
	if(!is.null(X)){BETA = list[[5]]}else{BETA=NULL}
	
	meanResSq = rep(NA, length(RHO))
	for(t in 1:length(RHO)){ meanResSq[t] = mean(RES[,t]^2); }
	
	# end results calculation
	# --------------------------------
	# registration
	
	estimation = list(RHO=RHO, VAR=VAR, TRD=TRD, BETA=BETA,
						lik=lik, RES=RES, mResSq = meanResSq)
	
	return(estimation)
}


SRlocal <- function(Y, W, X=NULL, nstep, df=NULL, option="estimation", kernel="uniform", verbose = TRUE)
{
	
	if(nstep %% 2 == 0){ stop("nstep is not a odd number");}
	if(nstep < 3){ stop("nstep is too small");}
	if(!is.null(X)){
		if(length(X)!=dim(Y)[2]){stop("length(X)!=dim(Y)[2]");}
		if(dim(X[[1]])[1]!=dim(Y)[1]){stop("dim(X[[1]])[1]!=dim(Y)[1]");}
		Nk = dim(X[[1]])[2]; NNk = 1:Nk
	}else{Nk = 0; NNk = NULL}
	
	no2 = (nstep-1)/2
	II = (no2+1):(dim(Y)[2] - no2)
	lII = length(II)
	
	mc.cores = detectCores() -1
	
	if(option=="estimation"){
		if(verbose){cat(" ## (LKSR) LOCAL KERNEL-WEIGHTED SPATIAL REGRESSION ## \n",sep="\t");}
		
		estimStatic <- function(i){
			sY = (i-no2):(i+no2)
			if(is.list(W) & is.matrix(W[[1]])){w = W[sY]}else if(is.matrix(W)){w=W}
			if(is.null(X)){x=X}else if(is.list(X) & is.matrix(X[[1]])){x=X[sY]}
			return(SRllstatic(Y=Y[,sY], w=w, X=x, df=df, kernel=kernel, option=option, verbose=FALSE))
		}
		
		estim = mcmapply(FUN=estimStatic, II, mc.cores=mc.cores)
		
		Nc = nrow(Y); In = diag(Nc); Vecn = rep(1,Nc)
		
		rhoLocal = rep(NA, lII)
		varLocal = rep(NA, lII)
		trdLocal = rep(NA, lII)
		betaLocal = matrix(rep(NA, Nk*lII), nrow=Nk)
		loglikSubSample = rep(NA, lII)
		loglikPoint 	= rep(NA, lII)
		RES <- matrix(rep(NA, lII*Nc), ncol=lII)
		AA =  matrix(rep(NA, lII*Nc), ncol=lII)
		AB =  matrix(rep(NA, lII*Nc), ncol=lII)
		BB =  matrix(rep(NA, lII*Nc), ncol=lII)
		Yss =Y[,II]
		Wss = W[II]
		for(i in (II-II[1]+1)){
			rhoLocal[i] = estim[,i]$RHO[1]
			varLocal[i] = estim[,i]$VAR[1]
			trdLocal[i] = estim[,i]$TRD[1]
			loglikSubSample[i] =  estim[,i]$lik
			
			for(j in NNk){betaLocal[j,i] = estim[,i]$BETA[j]}
			AB[,i] = Wss[[i]]%*%Yss[,i]
			AA[,i] = t(rhoLocal[i]*t(Wss[[i]]%*%Yss[,i]))
			BB[,i] = (In - rhoLocal[i]*Wss[[i]])%*%(trdLocal[i]*Vecn)
			RES[,i] = Yss[,i] - t(rhoLocal[i]*t(Wss[[i]]%*%Yss[,i])) - (In - rhoLocal[i]*Wss[[i]])%*%(trdLocal[i]*Vecn) # - X[[t]]%*%BETA
#			loglikPoint[i] = log(det(In -rhoLocal[i]*Wss[[i]])) - 0.5*sum(RES[,i]^2)/varLocal[i] - 0.5*Nc*log(varLocal[i]) - 0.5*Nc*log(2*pi) 
			omegaRho = hinv(rhoLocal[i])
			omegaVar = log(varLocal[i])
#			loglikPoint[i] = loglikStaticAll(Yss[,i], W[[i]], omegaRho= omegaRho, kernel=kernel, df=df, result="loglik")
			
			loglikPoint[i] = loglikStatic(Yss[,i], W[[i]], omegaRho= omegaRho, omegaVar=omegaVar, omegaTrd=trdLocal[i], kernel=kernel, df=df, result="loglik")
			
		}
		estim = list(rho=rhoLocal, var=varLocal, trd=trdLocal, time=II, beta=betaLocal,
				loglikSubSample=loglikSubSample, loglikPoint=loglikPoint, RES=RES, Wss=Wss, AA = AA, Yss=Yss, BB = BB, AB=AB)
		
		return(estim)
		
		
	}else if(option=="cross-validation"){
		
		if(verbose){cat(" ## CROSS-VALIDATION LKS REGRESSION ## \n",sep="\t");}
	
		
		CVfun <- function(i){
			In = diag(nrow(Y)); Vecn = rep(1,nrow(Y))
			sY = (i-no2):(i+no2)
			Ytraining = Y[,sY]; 
			if(is.list(W) & is.matrix(W[[1]])){w = W[sY]}else if(is.matrix(W)){w=W}
			if(is.null(X)){x=X}else if(is.list(X) & is.matrix(X[[1]])){x=X[[sY]]}
			
			
			estimTraining = SRllstatic(Y=Ytraining, w=w, X=x, df=df, kernel=kernel, option=option, verbose=FALSE)
			
			Ytest = Ytraining[,(no2+1)]
			if(is.list(W) & is.matrix(W[[1]])){w = W[[(no2+1)]]}else if(is.matrix(W)){w=W}
#			if(is.null(X)){
#				residualTest = Ytest - t( estimTraining$RHO[1]*t(w%*%Ytest)) - (In - estimTraining$RHO[1]*w)%*%(estimTraining$TRD[1]*Vecn)
#			}else{
#				residualTest = Ytest - t( estimTraining$RHO[1]*t(w%*%Ytest)) - (In - estimTraining$RHO[1]*w)%*%(estimTraining$TRD[1]*Vecn) - X[[(no2+1)]]%*%estimTraining$BETA
#			}
			
#			RES[,t] = Y[,t] - t(RHO*t(W[[t]]%*%Y[,t])) - (In - RHO*W[[t]])%*%(TRD*Vecn) - X[[t]]%*%BETA
			
			#ll = loglikStaticAll(Y=Ytest, w, omegaRho= hinv(estimTraining$RHO[1]), kernel=kernel, result="estimators") mauvais car estime mal VAR et TRD
			ll = loglikStatic(Y=as.matrix(Ytest), w, omegaRho= hinv(estimTraining$RHO[1]), 
				omegaVar = log(estimTraining$VAR[1]), omegaTrd = estimTraining$TRD[1], 
				kernel=kernel, df=df, result="estimators")
			
			cv = mean( ll$RES^2 )
#			cvll = log(det(In - estimTraining$RHO[1]*w)) - 0.5*nrow(Y)*log(estimTraining$VAR[1]) - 0.5*sum((residualTest)^2)/estimTraining$VAR[1]

			ll = loglikStatic(Y=as.matrix(Ytest), w, omegaRho= hinv(estimTraining$RHO[1]), 
				omegaVar = log(estimTraining$VAR[1]), omegaTrd = estimTraining$TRD[1], 
				kernel=kernel, df=df, result="loglik")
				
			cvll  =  ll #  loglikStaticAll(Y=Ytest, w, omegaRho= hinv(estimTraining$RHO[1]), kernel=kernel)
			
			return(list(cv=cv, cvll=cvll))
#			return(cv=cv)
		}
		
		CVestim = mcmapply(FUN=CVfun, II, mc.cores=mc.cores)
		
		cv=rep(NA,lII); cvll=rep(NA,lII);
		
		for(i in (II-II[1]+1)){
			cv[i] = CVestim[,i]$cv
			cvll[i] = CVestim[,i]$cvll
		}
#		q_cv = quantile(cv)
#		q_cvll = quantile(cvll)
#		cv_tronc = cv[cv>=q_cv[2]&cv<=q_cv[4]]
#		cvll_tronc = cvll[cvll>=q_cvll[2]&cvll<=q_cvll[4]]
#		qualityMean = list(cv=mean(cv_tronc),	cvll=mean(cvll_tronc))
#		qualityMedian = list(cv=median(cv_tronc),	cvll=median(cvll_tronc))
		
		qualityMean = list(cv=mean(cv),	cvll=mean(cvll))
		qualityMedian = list(cv=median(cv),	cvll=median(cvll))
		
		
		if(verbose){
			cat(" MEAN \n")
			cat("  - cv   = ", qualityMean$cv," \n",sep="")
			cat("  - cvll = ", qualityMean$cvll," \n",sep="")
			cat(" \n")
			cat(" MEDIAN \n")
			cat("  - cv   = ", qualityMedian$cv," \n",sep="")
			cat("  - cvll = ", qualityMedian$cvll," \n",sep="")
			cat(" \n")
		}
		
		
		return(qualityMean)
	
	}
	
}



#SRllstatic2W(Y=Y[,sY], w1=w1, w2=w2, X=x, kernel=kernel, option=option, verbose=FALSE))

SRllstatic2W <- function(Y, w1, w2, X=NULL, muGam=0, gamOld=0, df=NULL, kernel='uniform', option='estimation', verbose = TRUE){		
	
	sampleGamma = seq(0.,1, by=0.01)
	
	loglik = rep(NA, length(sampleGamma))
	for(iGA in 1:length(sampleGamma))
	{
		gamma = sampleGamma[iGA]
		Wgamma = w1
		for(iW in 1:length(w1)){
			Wgamma[[iW]] = gamma*w1[[iW]] + (1-gamma)*w2[[iW]]
		}
		estim = SRllstatic(Y, w=Wgamma, X=X, df=df, kernel=kernel, option=option, verbose = FALSE)
		loglik[iGA] = estim$lik - muGam*(gamma - gamOld)^2
	}
	
	im = which.max(loglik)
	gamma = sampleGamma[im]
	
	for(iW in 1:length(w1)){
		Wgamma[[iW]] = gamma*w1[[iW]] + (1-gamma)*w2[[iW]]
	}
	estim = SRllstatic(Y, w=Wgamma, X=X, df=df, kernel=kernel, option=option, verbose = verbose)
	
	estimation = list(GAM=gamma, RHO=estim$RHO, VAR=estim$VAR, TRD=estim$TRD, BETA=estim$BETA,
						lik=estim$lik, RES=estim$RES, mResSq = estim$meanResSq)
	
	return(estimation)
}






SRllstatic2W_2 <- function(Y, w1, w2, X=NULL,  kernel='uniform', option='estimation', verbose = TRUE){		
	
	showResults <- function(){
		eval(
		if(verbose){
			cat(" ------------------------------------------------------------- \n")
			cat(" -------------------------- RESULTS -------------------------- \n")
			cat(" ------------------------------------------------------------- \n >")
			if(exists("omegaRho")){ cat(" omegaRho: ", round(omegaRho, digits=4), " // ")}
			if(exists("aRho")){ cat(" aRho: ", round(aRho, digits=4), " // ")}
			if(exists("bRho")){ cat(" bRho: ", round(bRho, digits=4))}
			cat("\n >")
			if(exists("f1Rho")){ cat(" f1Rho: ", round(f1Rho, digits=4), " ( rho1 = ", round(h(f1Rho), digits=4),") \n >")}
			if(exists("omegaVar")){ cat(" omegaVar: ", round(omegaVar, digits=4), " // ") }
			if(exists("aVar")){ cat(" aVar: ", round(aVar, digits=4), " // ") }
			if(exists("bVar")){ cat(" bVar: ", round(bVar, digits=4)) }
			cat("\n >")
			if(exists("f1Var")){ cat(" f1Var: ", round(f1Var, digits=4), " ( sd1 = ", round(sqrt(exp(f1Var)), digits=4),") \n >") }
			if(exists("omegaTrd")){ cat(" omegaTrd: ", round(omegaTrd, digits=4), " // ") }
			if(exists("aTrd")){ cat(" aTrd: ", round(aTrd, digits=4), " // ") }
			if(exists("bTrd")){ cat(" bTrd: ", round(bTrd, digits=4)) }
			cat("\n >")
			if(exists("f1Trd")){ cat(" f1Trd: ", round(f1Trd, digits=4), "\n >") }
			if(exists("lik")){ cat(" LOG-LIKELIHOOD: ", round(lik, digits=4), "\n") }
			cat(" ------------------------------------------------------------- \n")
		},
		parent.frame())
	}
	
	mc.cores = detectCores()-1
	
	funOptim <- function(omegaRho_gamma){
		funOptim= 1e+5
		tryCatch({
			funOptim = - loglikStaticAll2W(Y=Y, W1=w1, W2=w2, X=X, omegaRho=omegaRho_gamma[1], 
			gamma=omegaRho_gamma[2], option=option, kernel=kernel, df=df)
		}, error = function(err) {})
		return(funOptim)
	}
	
	 
	
	# ======================================================================
	# ======================================================================
	# ====================== CORE FUNCTIONS ================================
	# ======================================================================
	# ======================================================================
	
	if(verbose){
		cat("###############################################################\n")
		cat("N° countries: ", nrow(Y),"	Time periods:", ncol(Y),"\n")
	}
	
	# ----------------------------------------------------------------------
	# --------------------- BASIC ESTIMATIONS ------------------------------
	# ----------------------------------------------------------------------
	
	# --------------------------------
	# beginning optimization 1
	sample = list()
	sample$omegaRho = hinv(seq(0.05,0.95, by=0.05))
	sample$gamma = seq(0.0,1, by=0.02)
#	sampleOmegaRho = 0 # modification !!!!!!!
	
	NSOR = length(sample$omegaRho)
	NSGA = length(sample$gamma)
	tot = NSOR*NSGA
	Np= length(sample)
	
	par <- array(data = rep(NA, tot*Np), dim = c(tot,Np)) 
	i = 0
	for(iOR in 1:NSOR){for(iGA in 1:NSGA){
		i=i+1
		par[i,1] = sample$omegaRho[iOR]; 	par[i,2] = sample$gamma[iGA]
	}}
	mc.cores = detectCores() -1
	
	newpar = as.list(as.data.frame(t(par)))
	multiloglikf = - mcmapply(FUN=funOptim, newpar, mc.cores = mc.cores)
#	- pbmcmapply(FUN=funOptim, newpar, mc.cores=mc.cores)
	
	im = which.max(multiloglikf)
	omegaRho = par[im, 1];
	gamma = par[im, 2];
	lik = multiloglikf[im]
	
	showResults()
	
	
	
	# end optimization 1
	# --------------------------------
	# beginning optimization 2
	
	tryCatch({	
		if(verbose){print.level=1; trace=2; REPORT=5;}
		else{print.level=0; trace=0; REPORT=0;}
		
		opt = nlm(f=funOptim, p=c(omegaRho, gamma), gradtol = 1e-8, steptol = 1e-10, print.level=print.level, iterlim=400)
# modification !!!!!
		
	}, error = function(err){ }) #print("Error in 'optim' function"); })
	
	if(exists("opt")){ # optim converges
		omegaRho = opt$estimate[1];
		gamma = opt$estimate[2];
		lik = - opt$minimum
		showResults()
	}
	# modification !!!!!
	
	# end optimization 2
	# --------------------------------
	# beginning results calculation
	
	list = loglikStaticAll2W(Y=Y, W1=w1, W2=w2, X=X, omegaRho=omegaRho, gamma=gamma, df=df, kernel=kernel, option=option, result="estimators")
	
	RHO = list[[1]]; VAR = list[[2]]; TRD = list[[3]]; RES = list[[4]]; 
	if(!is.null(X)){BETA = list[[5]]}else{BETA=NULL}
	
	meanResSq = rep(NA, length(RHO))
	for(t in 1:length(RHO)){ meanResSq[t] = mean(RES[,t]^2); }
	
	# end results calculation
	# --------------------------------
	# registration
	
	estimation = list(GAM=gamma, RHO=RHO, VAR=VAR, TRD=TRD, BETA=BETA, 
						lik=lik, RES=RES, mResSq = meanResSq)
	
	return(estimation)
}


#lEstim = SRlocal2W(Y=Y, W1=W, W2=Wus, nstep=nOpt, option="estimation", kernel=kernel)

SRlocal2W <- function(Y, W1, W2, X=NULL, nstep=11, muGam=0, df=NULL, option="estimation", kernel="uniform", verbose = TRUE)
{
	
	if(nstep %% 2 == 0){ stop("nstep is not a odd number");}
	if(nstep < 3){ stop("nstep is too small");}
	if(!is.null(X)){
		if(length(X)!=dim(Y)[2]){stop("length(X)!=dim(Y)[2]");}
		if(dim(X[[1]])[1]!=dim(Y)[1]){stop("dim(X[[1]])[1]!=dim(Y)[1]");}
		Nk = dim(X[[1]])[2]; NNk = 1:Nk
	}else{Nk = 0; NNk = NULL}
	
	no2 = (nstep-1)/2
	II = (no2+1):(dim(Y)[2] - no2)
	lII = length(II)
	
	mc.cores = detectCores() -1
	
	if(option=="estimation"){
		if(verbose){cat(" ## (LKSR) LOCAL KERNEL-WEIGHTED SPATIAL REGRESSION ## \n",sep="\t");}
		
		
		
		if(muGam==0){
			estimStatic <- function(i){
				sY = (i-no2):(i+no2)
				if(is.list(W1) & is.matrix(W1[[1]])){w1 = W1[sY]}else if(is.matrix(W1)){w1=W1}
				if(is.list(W2) & is.matrix(W2[[1]])){w2 = W2[sY]}else if(is.matrix(W2)){w2=W2}
				if(is.null(X)){x=X}else if(is.list(X) & is.matrix(X[[1]])){x=X[sY]}
				return(SRllstatic2W(Y=Y[,sY], w1=w1, w2=w2, X=x, df=df, # muGam=muGam, gamOld=gamOld, 
					kernel=kernel, option=option, verbose=FALSE))
			}
			
			estim = mcmapply(FUN=estimStatic, II, mc.cores=mc.cores)
		}else{
			gamOld=0.5
			estimStatic <- function(i){
				sY = (i-no2):(i+no2)
				if(is.list(W1) & is.matrix(W1[[1]])){w1 = W1[sY]}else if(is.matrix(W1)){w1=W1}
				if(is.list(W2) & is.matrix(W2[[1]])){w2 = W2[sY]}else if(is.matrix(W2)){w2=W2}
				if(is.null(X)){x=X}else if(is.list(X) & is.matrix(X[[1]])){x=X[sY]}
				return(SRllstatic2W(Y=Y[,sY], w1=w1, w2=w2, X=x,  muGam=muGam, gamOld=gamOld, df=df, 
					kernel=kernel, option=option, verbose=FALSE))
			}
			
			estim = mcmapply(FUN=estimStatic, II[1], mc.cores=mc.cores)
			estim = cbind(estim, matrix(NA,8,lII-1))
			gamOld = as.numeric(estim[1,1])
			for(i in 2:lII){
				estim[,i] = estimStatic(II[i])
				gamOld = as.numeric(estim[1,i])
			}
			
		}
		
		Nc = nrow(Y); In = diag(Nc); Vecn = rep(1,Nc)
		
		rhoLocal = rep(NA, lII)
		varLocal = rep(NA, lII)
		trdLocal = rep(NA, lII)
		gamLocal = rep(NA, lII)
		betaLocal = matrix(rep(NA, Nk*lII), nrow=Nk)
		loglikSubSample = rep(NA, lII)
		loglikPoint 	= rep(NA, lII)
		RES <- matrix(rep(NA, lII*Nc), ncol=lII)
		Wgam = W1
		Yss =Y[,II]
		for(i in (II-II[1]+1)){
			rhoLocal[i] = estim[,i]$RHO[1]
			varLocal[i] = estim[,i]$VAR[1]
			trdLocal[i] = estim[,i]$TRD[1]
			gamLocal[i] = estim[,i]$GAM[1]
			loglikSubSample[i] =  estim[,i]$lik
			
			for(j in NNk){betaLocal[j,i] = estim[,i]$BETA[j]}
			
			Wgam[[i]] =  gamLocal[i]*W1[[i]] + (1-gamLocal[i])*W2[[i]]
			RES[,i] = Yss[,i] - t(rhoLocal[i]*t(Wgam[[i]]%*%Yss[,i])) - (In - rhoLocal[i]*Wgam[[i]])%*%(trdLocal[i]*Vecn) # - X[[t]]%*%BETA
			loglikPoint[i] = log(det(In -rhoLocal[i]*Wgam[[i]])) - 0.5*sum(RES[,i]^2)/varLocal[i] - 0.5*Nc*log(varLocal[i]) - 0.5*Nc*log(2*pi) 
			
		}
		estim = list(rho=rhoLocal, var=varLocal, trd=trdLocal, time=II, beta=betaLocal,
				gam = gamLocal, Wgam = Wgam, residuals = RES,
				loglikSubSample=loglikSubSample, loglikPoint=loglikPoint)
		
		return(estim)
		
	}else if(option=="cross-validation"){
		
		if(verbose){cat(" ## CROSS-VALIDATION LKS REGRESSION ## \n",sep="\t");}
	
		
		CVfun <- function(i){
			In = diag(nrow(Y)); Vecn = rep(1,nrow(Y))
			sY = (i-no2):(i+no2)
			Ytraining = Y[,sY]; 
			if(is.list(W1) & is.matrix(W1[[1]])){w1 = W1[sY]}else if(is.matrix(W1)){w1=W1}
			if(is.list(W2) & is.matrix(W2[[1]])){w2 = W2[sY]}else if(is.matrix(W2)){w2=W2}
			if(is.null(X)){x=X}else if(is.list(X) & is.matrix(X[[1]])){x=X[[sY]]}
			
			
			estimTraining = SRllstatic2W(Y=Ytraining, w1=w1, w2=w2, X=x, muGam=muGam, gamOld=gamOld, df=df, kernel=kernel, option=option, verbose=FALSE)
			
			Ytest = Ytraining[,(no2+1)]
			if(is.list(W1) & is.matrix(W1[[1]])){w1 = W1[[(no2+1)]]}else if(is.matrix(W1)){w1=W1}
			if(is.list(W2) & is.matrix(W2[[1]])){w2 = W2[[(no2+1)]]}else if(is.matrix(W2)){w2=W2}
			w = estimTraining$GAM[1]*w1 + (1-estimTraining$GAM[1])*w2
			if(is.null(X)){
				residualTest = Ytest - t( estimTraining$RHO[1]*t(w%*%Ytest)) - (In - estimTraining$RHO[1]*w)%*%(estimTraining$TRD[1]*Vecn)
			}else{
				residualTest = Ytest - t( estimTraining$RHO[1]*t(w%*%Ytest)) - (In - estimTraining$RHO[1]*w)%*%(estimTraining$TRD[1]*Vecn) - X[[(no2+1)]]%*%estimTraining$BETA
			}
			
			cv = sum( residualTest^2 )
			cvll = log(det(In - estimTraining$RHO[1]*w)) - 0.5*nrow(Y)*log(estimTraining$VAR[1]) - 0.5*sum((residualTest)^2)/estimTraining$VAR[1]
			
			return(list(cv=cv, cvll=cvll))
#			return(cv=cv)
		}
		
		CVestim = mcmapply(FUN=CVfun, II, mc.cores=mc.cores)
		
		cv=rep(NA,lII); cvll=rep(NA,lII);
		
		for(i in (II-II[1]+1)){
			cv[i] = CVestim[,i]$cv
			cvll[i] = CVestim[,i]$cvll
		}
		quality = list(cv=median(cv),	cvll=median(cvll))
		
		if(verbose){
			cat(" CV = ", quality$cv," \n",sep="")
			cat(" CVLL = ", quality$cvll," \n",sep="")
		}
		
		return(quality)

#		return(mean(CVestim))
	
	}
	
}



graphTVSR <- function(estim, Time = NA, firstValue = F, RHOT = NA, save = F){
	l = length(estim$RHO)
	if (sum(is.na(Time))) { basicX = T; Time = seq(1:l)
		} else { basicX = F}
	
	if( !firstValue ) {
		estim$RHO = estim$RHO[2:l]; RHOT = RHOT[2:l]
		if( basicX ){ Time = Time[1:(l-1)]; }else{ Time = Time[2:l]; }
		l = l-1
	}
	
	if(save==T) { pdf("img.pdf")}
	else if(is.character(save)) { pdf(save)}

	layout(matrix(c(1,2,3), ncol=1, byrow=T), heights = c(5,1.,0.6))
	par(mai=c(0.2,0.7,0.2,0.7))
		
	plot(Time, estim$RHO, col="red", type = "l", las=1, 
	     ylab = c(""), xlab = c(""), cex.lab= 2 ,cex.axis=2, ylim=c(-1,1) )
	grid(nx=NA, ny=NULL)

	if(!basicX){
		if( as.integer(Time[l]) > 1196463600 ){ 
			lines(c(as.POSIXct("2007-09-15"), as.POSIXct("2007-09-15")), c(0,1), col="blue") 
			# faillite de LB
		}
		if( as.integer(Time[l]) > 936136800 ){
			lines(c(as.POSIXct("1999-01-01"), as.POSIXct("1999-01-01")), c(0,1), col="blue") 
		}
	}
	
	if (!sum(is.na(Time))){
		lines(Time, RHOT, col="green") 
	}
	
	par(mai=c(0,0,0,0))
	plot.new()
	legend(x="center", ncol=4,
	       legend = rownames(Y), cex=1.3)
	
	par(mai=c(0,0,0,0))
	plot.new()
	legend(x="center", ncol=5, cex=1.6,
	       legend = c(paste("omega =", estim$omega), 
			  paste("A =", estim$A),
			  paste("B =",estim$B), 
			  paste("f1 =",estim$f1),
			  paste("lik =",round(estim$lik, digits=1))))

	if(save==T | is.character(save) ){ dev.off() } 

}

gTVSR <- function(estim, Time = NA, firstValue = F, RHOT = NA){
	graphTVSR(estim, Time, firstValue, RHOT)
	titlePdf = paste(readline(prompt="File name: ") ,'.pdf', sep="")
	graphTVSR(estim, Time, firstValue, RHOT, save=titlePdf)
}

spatialMeasure <- function(Y, w, type="moran"){
	# Sub-functions
	GearyIndex <- function(y,w)
	{
		y = as.matrix(y)
		i = as.matrix(rep(1,length(y)))
		N = (length(y)-1)* sum(sum(w*(y%*%t(i) - i%*%t(y))^2))
		D = 2*sum(sum(w))*t(y-mean(y))%*%(y-mean(y))
		return(as.double(N/D))
	}
	
	MoranIndex <- function(y, w)
	{
		z = as.matrix(y - mean(y))
		sumSpatial = t(z)%*%w%*%z/sum(sum(w))
		sum = t(z)%*%z/length(z)
		I = sumSpatial/sum
		return(as.double(I))
	}
	
	GetisIndex <- function(y, w)
	{
		z = as.matrix(y)
		sumSpatial = t(z)%*%w%*%z
		sum = t(z)%*%z
		I = sumSpatial/sum
		return(as.double(I))
	}
	
	LagSarLM <- function(y,wl)
	{
		y = as.data.frame(y)
		sar = lagsarlm(y ~ 1, data=y, wl)
		return(sar$rho)
	}

	# General Code

	T = dim(Y)[2]
	I = rep(0,T)
	if(type=="moran"){
		for(t in 1:T){
#			I[t] = MoranIndex(Y[,t],w)	
			I[t] = Moran.I(Y[,t],w)$observed	
		}
	}else if(type=="moran p.value"){
		for(t in 1:T){
			I[t] = Moran.I(Y[,t],w)$p.value	
		}
	}else if(type=="geary"){
		for(t in 1:T){
			I[t] = 1- GearyIndex(Y[,t],w)	
		}
	}else if(type=="getis"){
		for(t in 1:T){
			I[t] = GetisIndex(Y[,t],w)	
		}
	}else if(type=="lagsarlm"){
		wl = mat2listw(w)
		for(t in 1:T){
			I[t] = LagSarLM(Y[,t],wl)	
		}
	}else if(type=="aple"){
		wl = mat2listw(w)
		for(t in 1:T){
			I[t] = aple(as.vector(Y[,t]-mean(Y[,t])), wl)
		}
	}
	return(I)
	
}

graphSpatialCorr <- function(Y, w, time, RHOT=NA) {
	a = "moran"
	b = "aple"
	plot(time, RHOT, col="black", ylim=c(-1,1), type="l", lwd=2, lty=2)
	lines(c(time[1],time[dim(Y)[2]] ), c(0,0), col='green', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(1,1), col='green', lty=3)
	lines(c(time[1],time[dim(Y)[2]] ), c(-1,-1), col='green', lty=3)
	lines(time, spatialMeasure(Y,w, type=a), col="blue", lwd=3)
	lines(time, spatialMeasure(Y,w, type=b), col="red", lwd=3)
	legend(x="bottomright", lty=c(1,1), lwd=2, col=c("blue","red"),
	       legend = c(a,b))
}

kLargestW <- function(w,k){
	largest <- function(w1){
		T = tail(sort(w1),k)
		w1[] = 0
		w1[names(T)] = T
		return(w1)
	}
	return(t(apply(w, 1, largest)))
}




subMatrix = function(W, nameW){
	
	coreMatrix = nameW
	
	center = c("AUS", 'CAN', "DNK", "GBR", "USA", "EUR", "NZL", "NOR", "CHE", "SWE", "JPN")
	
	peri = c("BLZ", "ECU", "IND", "PHL", "ZAF", "HUN", "MEX", "DZA", "SGP", "COL", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "GMB", "TUN", "JOR", "MRT", "MYS", "PAK", "ISL", "IDN", "ISR",  "KOR", "POL", "RUS", "THA", "TUR", "UKR", "BLR", "KAZ", "BOL", "LAO", "EGY", "KEN", "CHL", "SAU", "PER", "UZB", "AZE", "MAR", "YEM", "LBN", "SLV", "HRV", "ETH", "HTI", "MDG", "CHN", "ARG", "BRA", "KOR")
	
	
	countries = c("ALB", "DZA", "ARG", "ARM", "AUS", "AZE", "BGD", "BLR", "BLZ", "BOL", "BRA", "CAN", "CHL", "COL", "HRV", "CZE", "DNK", "ECU", "EGY", "SLV", "ETH", "GMB", "GHA", "GUY", "HTI", "HUN", "ISL", "IND", "IDN", "IRN", "ISR", "JAM", "JPN", "JOR", "KAZ", "KEN", "KOR", "KGZ", "LAO", "LBN", "MKD", "MYS", "MRT", "MEX", "MDA", "MAR", "NPL", "NZL", "NOR", "PAK", "PER", "PHL", "POL", "RUS", "SAU", "SRB", "SLE", "SGP", "ZAF", "SWE", "CHE", "THA", "TUN", "TUR", "UKR", "GBR", "USA", "UZB", "VNM", "YEM", "EUR", "MWI", "MDG", "KWT", "VEN", "CHN", "PRK")
	
	
	FXbase = c("USA", "EUR", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "EUR", "EUR", "EUR", "USA", "USA", "USA", "USA", "GBR", "USA", "USA", "USA", "EUR", "EUR", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "USA", "EUR", "USA", "USA", "USA", "USA", "EUR", "IND", "AUS", "EUR", "USA", "USA", "USA", "EUR", "USA", "USA", "EUR", "USA", "MYS", "USA", "EUR", "EUR", "USA", "EUR", "USA", "USA", "EUR", NA, "USA", "USA", "USA", NA, "USA", "EUR", "USA", "USA", "USA", NA)
	
	
	base = cbind(countries, FXbase)
	
	
	Wall = W
	Wcore = W
	colN = colnames(W[[1]])
	
	if(coreMatrix=="USA"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA'] = 0
			Wcore[[i]][colN=='USA',] = 0
	#		Wcore[[i]][colN=='USA' | colN=='JPN' | colN=='EUR' | colN=='GBR',] = 0
		}
		
		
	}else if(coreMatrix=="USA_2"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA'] = 0
			Wcore[[i]][colN=='USA',] = 0
	#		Wcore[[i]][colN=='USA' | colN=='JPN' | colN=='EUR' | colN=='GBR',] = 0
			Wcore[[i]][colN=='EUR',] = 0
		}
		
	}else if(coreMatrix=="USA_3"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA'] = 0
			Wcore[[i]][colN=='USA',] = 0
	#		Wcore[[i]][colN=='USA' | colN=='JPN' | colN=='EUR' | colN=='GBR',] = 0
			Wcore[[i]][colN=='EUR',] = 0
			Wcore[[i]][colN=='GBR',] = 0
		}
	
	}else if(coreMatrix=="USA_4"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA'] = 0
			Wcore[[i]][colN=='USA',] = 0
	#		Wcore[[i]][colN=='USA' | colN=='JPN' | colN=='EUR' | colN=='GBR',] = 0
			Wcore[[i]][colN=='EUR',] = 0
			Wcore[[i]][colN=='GBR',] = 0
			Wcore[[i]][colN=='JPN',] = 0
		}
		
	}else if(coreMatrix=="USA01"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA'] = 0
			Wcore[[i]][colN=='USA',] = 0
			Wcore[[i]][Wcore[[i]]!=0] = 1
		}
		Wcore[[i]][,colN!='USA' & colN!='JPN' & colN!='EUR' & colN!='GBR'] = 0
		
	}else if(coreMatrix=="4bigMutualInfluence"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA' & colN!='JPN' & colN!='EUR' & colN!='GBR'] = 0
		}
		
	}else if(coreMatrix=="4bigWithoutMutualInfluence"){
		
		for(i in 1:length(W)){
			Wcore[[i]][,colN!='USA' & colN!='JPN' & colN!='EUR' & colN!='GBR'] = 0
			Wcore[[i]][colN=='USA' | colN=='JPN' | colN=='EUR' | colN=='GBR',] = 0
		}
		
		
	}else if(coreMatrix=="baseStatic"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*WbinBase
		}
	
	}else if(coreMatrix=="baseWithoutUK"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		WbinBase["GBR", ] = 0
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*WbinBase
		}
		
	}else if(coreMatrix=="baseWithoutJPN"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		WbinBase["JPN", ] = 0
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*WbinBase
		}
	
	}else if(coreMatrix=="baseWithoutJPNUK"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		WbinBase["GBR", ] = 0
		WbinBase["JPN", ] = 0
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*WbinBase
		}
		
	}else if(coreMatrix=="baseWithoutJPNUK01"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		WbinBase["GBR", ] = 0
		WbinBase["JPN", ] = 0
		
		for(i in 1:length(W)){
			Wcore[[i]] = WbinBase
		}
	
	}else if(coreMatrix=="baseStatic01"){
		
		WbinBase = W[[1]]*0
		for(j in 1:dim(Y)[1]){
				if(!is.na(base[j,2])){
					WbinBase[colN==base[j,1],colN==base[j,2]] = 1
				}
		}
		
		for(i in 1:length(W)){
			Wcore[[i]] = WbinBase
		}
	
	}else if(coreMatrix=="baseDynamic"){
		
		
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*0
			for(j in 1:length(set)){
				if(base )
				Wcore[[i]][colN==base[j,1],colN==base[j,2]] = Wall[[i]][colN==base[j,1],colN==base[j,2]]
			}
		}
	
	
	}else if(coreMatrix=="corePeri"){
		
		center = intersect(colN, center)
		peri = intersect(colN, peri)
		
		for(i in 1:length(W)){
			Wcore[[i]] = Wcore[[i]]*0
			for(j in 1:length(set)){
				Wcore[[i]][peri,center] = Wall[[i]][peri,center]
			}
		}
	}
	
	
	for(i in 1:length(W)){
		ratio = (mean(Wall[[i]])/mean(Wcore[[i]]))
		Wcore[[i]] = Wcore[[i]]*ratio
	}
	
	return(Wcore)
	
}


save.image(file='functions.rdata')
