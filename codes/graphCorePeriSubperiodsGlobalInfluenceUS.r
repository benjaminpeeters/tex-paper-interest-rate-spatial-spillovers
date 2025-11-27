source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions
load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")

nn = 3 #3/6/8/9 #c(1,3,5,7,8)[1]
#coreMatrix = c("USA_4", 'USA01', 
#		"baseStatic", "baseStatic01",
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		'corePeri', "baseWithoutJPNUK")[nn]

nOpt=5

coreMatrix = c("USA", 'USA01', "USA_2", "USA_3", "USA_4",
		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
		'corePeri', 
		"baseStatic", "baseStatic01",
		"baseWithoutJPNUK", "baseWithoutUK", "baseWithoutJPN")[nn]

pdf=FALSE
titlePDF = 'USvsMultiSubperiodsGraph.pdf'


CHN = FALSE
LT = TRUE
MT = TRUE

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)

#=====================


#setCountriesAll = c('SET1', "SET3-woARG-woBRA", "SET3.5-woARG-woBRA", "SET4-woBRA-woCHN-woUKR", "SET5-woCHN", "SET6-woCHN", "SET5-wCHN", "SET6-wCHN")

setCountriesAll =  c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")

matrixBase = c('', '-01spatialMatrix')[1]

NBR_PERIODS = 7

title = c("USA \n W = alpha W_USA ", "USA binaire \n W = alpha W_USA01 ", 
	"base country (mainly US or ECB) \n W = alpha W_base ","base country  binaire \n W = alpha W_base01 ",
	"4 big without mutual influences \n W = alpha W_4bigWout", "4 big with mutual influences \n W = alpha W_4bigW", 
	"core-peri (without MI) \n W = alpha W_core ", "base country (with no base country for UK and JPN) \n W = alpha W_base ")[nn]

title = paste("matrice Spatial vs ", title, "+ (1-alpha) W_spatial ", sep='')

title = bquote(gamma ~ "over time, with" ~  W[t] == gamma * W[t]^{US} + (1-gamma) * W[t]^{multi})# TeX("k_t")

kernel = c('uniform', 'epanechnikov')[2]


if(CHN){chn = c(7,8)}else{chn=NULL}
if(LT){lt= c(1,2)}else{lt=NULL}
if(MT){mt= c(3,4)}else{mt=NULL}
curves = c(lt, mt, 5,6,7, chn)

N = length(curves) 

emptyList = vector(mode = "list", length = N)
ESTIM = emptyList 
TIME = emptyList 
GAMMA = emptyList 
loglikSample = emptyList 
US_WEIGHT = emptyList 
VARPHI = emptyList 
RHO = emptyList 
ESTIM = emptyList 
Wgamma = emptyList 

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

for(i in 1:NBR_PERIODS){ # 
	
	setCountries = setCountriesAll[curves[i]]
	
	load(file = paste("resultsGammaOverTime/subperiodGamma-",setCountries,'-Matrix',coreMatrix,matrixBase,"-by0.01-nbrPer",NBR_PERIODS,".rdata",sep=''))
	GAMMA[[i]] = GG
	TIME[[i]] = TT
	loglikSample[[i]] = LOGLIK
	
	load(file = path(setCountries))
	W = RECORD[[14]]
	Y = RECORD[[13]]
	Wcore = subMatrix(W, coreMatrix)
	
	wus = rep(NA,length(W))
	wcoreus = rep(NA,length(Wcore))
	wall = rep(NA,length(Wcore))
	for(j in 1:length(W)){
		wus[j] = sum(W[[j]][,"USA"])
		wcoreus[j] = sum(Wcore[[j]][,"USA"])
		wall[j] = sum(W[[j]]) # = wcoreus[j]
	}
	
	VARPHI[[i]] = wus/wall
	
	US_WEIGHT[[i]] = GG[2:(length(GG)-1)]*wcoreus + (1-GG[2:(length(GG)-1)])*wus 
	US_WEIGHT[[i]] = US_WEIGHT[[i]]/wall
	
	
	
	Wgamma[[i]] = Wcore 
	for(t in 1:length(Wcore)){
		Wgamma[[i]][[t]] = GG[t]*Wcore[[t]] + (1-GG[t])*W[[t]]
	}
	
	
	ESTIM[[i]] = SRlocal(Y=Y, W=Wgamma[[i]], nstep=nOpt, option="estimation", kernel=kernel, verbose=FALSE)
	
	if(i==7){
		ESTIM[[i]] = SRlocal(Y=Y, W=W, nstep=nOpt, option="estimation", kernel=kernel, verbose=FALSE)
	}
	
	RHO[[i]] = ESTIM[[i]]$rho
	
	plot(TIME[[i]][ESTIM[[i]]$time], RHO[[i]], ylim=c(0.03,0.97), col='green', type='l', lwd=2, xlab='', ylab='')
	grid()
	
	cat('================= iter = ', i , '=================\n' )
	
}

COEFF = emptyList
MU = emptyList
for(i in 1:N){
	COEFF[[i]] = ( VARPHI[[i]]  + GAMMA[[i]]*(1 - VARPHI[[i]] ) ) 
	MU[[i]] = RHO[[i]]*COEFF[[i]][1:length(RHO[[i]])]
	if(i==1){e = MU[[1]][96]} 
	MU[[i]] = MU[[i]] #/e
}




#=====================



tSubperiod = list( c('01-1982', '07-1987'), c('07-1987','02-1993') , c('02-1993', '09-1998'), 
		c('09-1998','04-2004'), c('04-2004','11-2010'), c('11-2010','06-2015'), 
		c('06-2015','02-2021'))
		
tSubThreshold = as.POSIXct(c('1982-01-01', '1987-07-01','1993-02-01', '1998-09-01','2004-04-01','2009-11-01','2015-06-01','2021-02-01'))

if(pdf){pdf(titlePDF)}

#ncol = 2
#nrow = 2
#par(mfrow=c(nrow,ncol)) 

x11(height=10.5, width=17)
layout(matrix( c(1, 1, 3, 3, 5, 2, 2, 4, 4, 5), ncol=2))
par(oma = c(0,4,4,0) + 0.1, mar = c(2,0,3,3) + 0.1)


#layout(matrix( c(1, 1, 3, 3, 5, 2, 2, 4, 4, 5), ncol=2))
#par(oma = c(0,4,4,0) + 0.1, mar = c(0,0,3,3) + 0.1)

# GAMMA

plot(TIME[[1]], GAMMA[[1]], type='l', col=col[1], ylim=c(0.0,0.5), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, 
#	main=bquote('(a)' ~ gamma), 
	main = expression(paste("Singularity of the US: ", gamma[t])),
	ylab = '', xlab = '', cex.axis=2, cex.lab=2, cex.main=2.4)
for(i in 2:N){ 
	lines(TIME[[i]], GAMMA[[i]], col=col[i], lty=lty[i], lwd=2)}
#grid()
for(t in 1:8){
	lines(c(tSubThreshold[t],tSubThreshold[t]), c(-10^10, 10^10), col='gray',lty=2)
	}

#legend("bottomright", setCountriesAll[curves[1:N]], lty=lty, cex=1.6, lwd=2, col=col[1:N], box.lty=1, bg='white')

# RHO

plot(TIME[[1]][ESTIM[[1]]$time], RHO[[1]], type='l', col=col[1], ylim=c(0.1,0.8), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, 
#	main=bquote('(b)' ~ rho), 
	main = expression(paste("Spatial correlation: ", rho[t])),
	ylab = '', xlab = "", cex.axis=2, cex.lab=2, cex.main=2.4)
for(i in 2:N){ 
	lines(TIME[[i]][ESTIM[[i]]$time], RHO[[i]], col=col[i], lty=lty[i], lwd=2)}
#grid()
for(t in 1:8){
	lines(c(tSubThreshold[t],tSubThreshold[t]), c(-10^10, 10^10), col='gray',lty=2)
	}

#legend("bottomright", setCountriesAll[curves[1:N]], lty=lty, cex=1.6, lwd=2, col=col[1:N], box.lty=1, bg='white')



# MU

plot(TIME[[1]][ESTIM[[1]]$time], MU[[1]], type='l', col=col[1], ylim=c(0,.34), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, 
#	main=bquote('(c)' ~ mu), 
	main = expression(paste("Influence of the US: ", mu[t])),
	ylab = '', xlab = "", cex.axis=2, cex.lab=2, cex.main=2.4)
for(i in 2:N){ 
	lines(TIME[[i]][ESTIM[[i]]$time], MU[[i]], col=col[i], lty=lty[i], lwd=2)
}
for(t in 1:8){
	lines(c(tSubThreshold[t],tSubThreshold[t]), c(-10^10, 10^10), col='gray', lty=2)
	}

# mu/rho

plot(TIME[[1]], COEFF[[1]], type='l', col=col[1], ylim=c(0.15,0.55), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, 
#	main=bquote('(d)' ~ mu/rho == phi + gamma *'(' * 1-phi * ')'),
	main = expression(paste("Share of US spillovers: ", mu[t]/rho[t])),
	ylab = '', xlab = "", cex.axis=2, cex.lab=2, cex.main=2.4)
for(i in 2:N){ 
	if(i < 7){lines(TIME[[i]], COEFF[[i]], col=col[i], lty=lty[i], lwd=2)
	}else if(i == 7){
		lines(TIME[[i]], COEFF[[i]][1:length(TIME[[i]])], col=col[i], lty=lty[i], lwd=2)
		}
	}
for(t in 1:8){
	lines(c(tSubThreshold[t],tSubThreshold[t]), c(-10^10, 10^10), col='gray', lty=2)
	}


#plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))
#legend = setCountriesAll[curves[1:N]]
#legend(-1., 2.5, legend = legend, col = col, lty=lty,
#               ncol = 4, cex = 2, lwd = 3, bty='n')



plot(NULL ,xaxt='n',yaxt='n',bty='n',ylab='',xlab='', xlim=c(-1,1), ylim=c(-1,1))

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)

legend = c(paste('SET1 = 29 countries'), 
			paste('SET2 = SET1 + COL+TUN+ISL+PHL+HUN = 34 c.'), 
			paste('SET3 = SET2 + add. Asia = 40 c.'),
			paste('SET4 = SET3 + add. East Europe = 47 c.'),
			paste('SET5 = SET4 + add. MENA + add. Lat. Am. = 62 c.'),
			paste('SET6 = SET5 + HRV+HTI+MDG+VNM = 66 c.'),
			paste('SET7 = SET6 + 10c. = 75 c.'))

legend(-0.75, 1.2, legend = legend, col = col, lty=lty,
               ncol = 2, cex = 2, lwd = 3, bty='n')



if(pdf){dev.off()}












plot(VARPHI[[1]], type='l', col=col[1], ylim=c(0.15,0.55), lwd=2, main=bquote('(e)' ~ phi), ylab = '', xlab = "", cex.axis=2, cex.lab=2, cex.main=2.4)
for(i in 2:N){ 
	if(i < 10){lines(VARPHI[[i]], col=col[i], lty=lty[i], lwd=2)
	}else if(i == 7){
#		lines(TIME[[i]], COEFF[[i]][1:length(TIME[[i]])], col=col[i], lty=lty[i], lwd=2)
		}
	}
for(t in 1:8){
	lines(c(tSubThreshold[t],tSubThreshold[t]), c(-10^10, 10^10), col='gray', lty=2)
	}




for(i in 1:N){
	cat(paste(' - VARPHI in [', min(VARPHI[[i]]),' , ' , max(VARPHI[[i]]), ' \n', sep=''))
	
	}

