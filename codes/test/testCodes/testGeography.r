


#
# Moran's I
# https://en.wikipedia.org/wiki/Moran's_I
#
#
# Weights matrix.
#
ind <- expand.grid(i=1:length(x), j=1:length(y))
f <- function(i, j) {
  u <- min(3, sum(abs(ind[i, ] - ind[j, ])))
  c(0, 1, sqrt(1/2), 0)[u+1]
}
#
# Moran's I.
#
moran <- function(x, weights) {
  n <- length(x)
  z <- as.vector((x - mean(x)) / sd(x))
  as.vector(z %*% weights %*% (z * sqrt(n / (n-1))))
}
#
# Permutation test (including a plot).
#
ppt <- function(z, w, N=1e4, ...) {
  stat <- moran(z, w)
  sim <- replicate(N, moran(sample(z, length(z)), w))
  p.value <- mean((all <- c(stat, sim)) >= stat)
  # hist(sim, sub=paste("p =", round(p.value, 4)), xlim=range(all), ...)
  # abline(v = stat, col="#903030", lty=3, lwd=2)
  return(p.value)
}
#
# Simulated observations.
#
# Data locations.
#
x <- 1:8 # x-coordinates of points
y <- 1:5 # y-coordinates of points


w <- matrix(0.0, nrow(ind), nrow(ind))
for (i in 1:nrow(ind)) for (j in 1:nrow(ind)) w[i,j] <- f(i,j)
w <- w / sum(w)

set.seed(13)
par(mfrow=c(1,3))

# Induce autocorrelation via an underlying trend.
z1 <- matrix(rexp(length(x)*length(y), outer(x,y^2)), length(x))
image(log(z1), main="Autocorrelated Data")
I1 = moran(z1,w)
# pvalue1 = ppt(z1, w)

y1 = as.matrix(c(z1))
I11 = spatialMeasure(y1,w, type="moran")

# Generate data independently of location.
z2 <- matrix(rnorm(length(x)*length(y), 0, 1/2), length(x))
image(z2, main="Uncorrelated Data")
I2 = moran(z2,w)
# pvalue2 = ppt(z2, w)

y2 = as.matrix(c(z2))
I22 = spatialMeasure(y2,w, type="moran")


# Generate data with fixed rho
rho = 0.8

y3 = solve(diag(length(x)*length(y)) - rho*w)%*%(1+rnorm(length(x)*length(y), 0, .01))
z3 <- matrix(y3, length(x))

image(z3, main="Rho fixed Data")
I3 = moran(z3,w)
# pvalue3 = ppt(z3, w)

I33 = spatialMeasure(y3,w, type="lagsarlm")
