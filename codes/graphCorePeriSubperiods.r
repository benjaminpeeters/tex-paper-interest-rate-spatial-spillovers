



source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions

#source("dataParameters.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")

nn = 3 #3/6/8/9 #c(1,3,5,7,8)[1]
#coreMatrix = c("USA_4", 'USA01', 
#		"baseStatic", "baseStatic01",
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		'corePeri', "baseWithoutJPNUK")[nn]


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
RHO = emptyList 

path = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

for(i in 1:NBR_PERIODS){ # 
	
	setCountries = setCountriesAll[curves[i]]
	
	load(file = paste("resultsGammaOverTime/subperiodGamma-",setCountries,'-Matrix',coreMatrix,matrixBase,"-by0.01-nbrPer",NBR_PERIODS,".rdata",sep=''))
	GAMMA[[i]] = GG
	TIME[[i]] = TT
	loglikSample[[i]] = LOGLIK
	
#	load(file = path(setCountries))
#	W = RECORD[[14]]
#	Wcore = subMatrix(W, coreMatrix)
	
#	wus = rep(NA,length(W))
#	wcoreus = rep(NA,length(Wcore))
#	for(j in 1:length(W)){
#		wus[j] = sum(W[[j]][,"USA"])
#		wcoreus[j] = sum(Wcore[[j]][,"USA"])
#	}
	
#	US_WEIGHT[[i]] = GG[2:(length(GG)-1)]*wcoreus + (1-GG[2:(length(GG)-1)])*wus 
	
}

#=====================

nbr_img = NBR_PERIODS + 2
ncol = 3 #ceiling(nbr_img/3)
nrow = 2

tSubperiod = list( c('01-1982', '07-1987'), c('07-1987','02-1993') , c('02-1993', '09-1998'), 
		c('09-1998','04-2004'), c('04-2004','11-2009'), c('11-2009','06-2015'), 
		c('06-2015','02-2021'))

if(pdf){pdf(titlePDF)}

par(mfrow=c(ncol,nrow)) 

plot(TIME[[1]], GAMMA[[1]], type='l', col=col[1], ylim=c(0,0.4), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, main=title, ylab = bquote(gamma), xlab = "", cex.axis=1.5, cex.lab=1.5, cex.main=2)
for(i in 2:N){ 
	if(i==3){TT = length(TIME[[i]]); lines(TIME[[i]][13:TT], GAMMA[[i]][13:TT], col=col[i], lty=lty[i], lwd=2)
		}else{lines(TIME[[i]], GAMMA[[i]], col=col[i], lty=lty[i], lwd=2)}
	}
grid()
legend("topleft", setCountriesAll[curves[1:N]], lty=lty, lwd=2, col=col[1:N], box.lty=0)

for(i in 3:N){
	
	LL = c(loglikSample[[1]][[i]],loglikSample[[2]][[i]],loglikSample[[3]][[i]],loglikSample[[4]][[i]],loglikSample[[5]][[i]],loglikSample[[6]][[i]],loglikSample[[7]][[i]])
	MIN = min(LL)
	MAX = max(LL)
	tSub = tSubperiod[[i]]
	plot(gammaGrid,loglikSample[[1]][[i]], ylim=c(MIN, MAX), type='l', col=col[1],lwd=2, xlab=bquote(gamma), ylab='Log-likelihood/N', main=paste('[',tSub[1],';', tSub[2],']',sep=''),
	cex.axis=1.5, cex.lab=1.5, cex.main=2)
	if(!is.null(loglikSample[[1]][[i]])){
		d = gammaGrid[which.max(loglikSample[[1]][[i]])]
		lines(c(d,d),c(-1e9,1e9), col=col[1], lwd=1)
	}
		
	grid()
	for(j in 2:N){ 
		lines(gammaGrid,loglikSample[[j]][[i]], col=col[j], lwd=2, lty=lty[j]) 
		if(!is.null(loglikSample[[j]][[i]])){
			d = gammaGrid[which.max(loglikSample[[j]][[i]])]
			lines(c(d,d),c(-1e9,1e9), col=col[j], lty=lty[j], lwd=1)
		}
	}
}

if(pdf){dev.off()}

#plot(TIME[[1]], RHO[[1]], type='l', col=1, ylim=c(0,1), lwd=2, 
#	main = "Estimates of rho \n Y = rho W Y + e", ylab = "rho", xlab = "")
#for(i in 2:N){ lines(TIME[[i]], RHO[[i]], col=i, lwd=2) }
#grid()

#plot(0,0, col='white', main='', ylab = "", xlab = "")
#legend("topleft", setCountriesAll[curves[1:N]], lty=1, lwd=2, col=1:N, box.lty=0)






