source("functions.r")
rm(list=ls(all.names=TRUE))
gc()

load(file = "functions.rdata")

#### PARAMETERS ####

N = 50

nbIter = 50

k=3
kGenerate = k
kEstimate = k

rho = 0.7

intercept=0

model = "lagsarlm"

### START ###

rhoHat = rep(NA, nbIter)

for( j in 1:nbIter) {
	
	#### MATRICES ####
	w = matrix(runif(N*N, min=0, max=1), 
		nrow=N, ncol=N,
		dimnames = list(1:N, 1:N))
	diag(w) = 0
#~ 	w[w<=0.97]=0
	
	w = kLargestW(w,kGenerate)
	
#~ 	w = 0.5*(w+t(w))
	
	# Row-standardizing 
	wSumRow = apply(w, 1, sum) 
	w = w/wSumRow
		# Argument MARGIN=1: The function FUN=sum is applied over rows

	#### RESIDUALS ####
	e <- matrix(
		data =  rnorm(n=N, mean=0, sd=1),  # rpois(n=N, lambda=1),
		nrow = N, ncol = 1, byrow = TRUE,
	    dimnames = list(1:N, "e"))
	
	#### OUTPUTS ####
	z = solve(diag(N) - rho*w)
	y = z%*%(intercept + e)
	colnames(y)= "y"
	
	w = kLargestW(w,kEstimate)
	
#~ 	sar = lagsarlm(y ~ 1, data=as.data.frame(y), mat2listw(w))
#~ 	rhoHat[j] = sar$rho
#~ 	rhoHat[j] = spatialMeasure(y,w, type="moran")
	
	rhoHat[j] = aple(as.vector(y-mean(y)), mat2listw(w))
	
	
}

# hist(rhoHat, xlim=c(-1,1), freq=FALSE, breaks=8)
#~ plot(density(rhoHat), xlim=c(-1,1))

hist(rhoHat, xlim=c(-1,1), probability=TRUE, col="gray", border="white")
lines(c(rho,rho), c(0,100), col="green", lwd=4)
lines(c(mean(rhoHat),mean(rhoHat)), c(0,100), col="red", lwd=2, lty=2)
lines(density(rhoHat), col="red")

#######################################

