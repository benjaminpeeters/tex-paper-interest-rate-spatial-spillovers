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

# =======================

imax=8
for(i in 1:imax)
{
	
	nOpt = 1+2*i
	
	#---- CROSS-VALIDATION TEST
	samePointEstimation = TRUE
	
	if(samePointEstimation){
		nOptREF = 31 #1+2*(imax+1)
		no2 = (nOpt-1)/2
		no2REF = (nOptREF-1)/2
		Yn = Y[,(no2REF-no2+1):(length(time)-no2REF+no2)]
	}
	lEstim = SRlocal(Y=Yn, W=W, nstep=nOpt, option="cross-validation", kernel=kernel)
	
}



