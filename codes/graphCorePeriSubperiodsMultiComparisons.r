



source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions

#source("dataParameters.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")

NN = c(3,12,6,8) #3/6/8/9 #c(1,3,5,7,8)[1]
#coreMatrix = c("USA_4", 'USA01', 
#		"baseStatic", "baseStatic01",
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		'corePeri', "baseWithoutJPNUK")[nn]


ncol = 2 #ceiling(nbr_img/3)
nrow = 2
par(mfrow=c(ncol,nrow), oma = c(0,4,4,0) + 0.1, mar = c(2,0,3,3) + 0.1)

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)


for(iii in 1:length(NN)){

nn = NN[iii]

coreMatrix = c("USA", 'USA01', "USA_2", "USA_3", "USA_4",
		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
		'corePeri', 
		"baseStatic", "baseStatic01",
		"baseWithoutJPNUK", "baseWithoutUK", "baseWithoutJPN")[nn]

if(coreMatrix == "USA_2"){
	title = bquote(gamma ~ "over time, with" ~  W[t] == gamma * W[t]^{US} + (1-gamma) * W[t]^{multi})
}else if(coreMatrix == "4bigWithoutMutualInfluence"){
	title = bquote(gamma ~ "over time, with" ~  W[t] == gamma * W[t]^{big4} + (1-gamma) * W[t]^{multi})
}else if(coreMatrix == "corePeri"){
	title = bquote(gamma ~ "over time, with" ~  W[t] == gamma * W[t]^{core} + (1-gamma) * W[t]^{multi})
}else if(coreMatrix == "baseStatic"){
	title = bquote(gamma ~ "over time, with" ~  W[t] == gamma * W[t]^{BC} + (1-gamma) * W[t]^{multi})
}


CHN = FALSE
LT = TRUE
MT = TRUE

#=====================


#setCountriesAll = c('SET1', "SET3-woARG-woBRA", "SET3.5-woARG-woBRA", "SET4-woBRA-woCHN-woUKR", "SET5-woCHN", "SET6-woCHN", "SET5-wCHN", "SET6-wCHN")

setCountriesAll =  c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")

matrixBase = c('', '-01spatialMatrix')[1]

NBR_PERIODS = 7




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

tSubperiod = list( c('01-1982', '07-1987'), c('07-1987','02-1993') , c('02-1993', '09-1998'), 
		c('09-1998','04-2004'), c('04-2004','11-2009'), c('11-2009','06-2015'), 
		c('06-2015','02-2021'))


legend = c('SET1', 'SET2', "SET3", "SET4", "SET5", "SET6", "SET7")

plot(TIME[[1]], GAMMA[[1]], type='l', col=col[1], ylim=c(0,0.8), xlim=c(TIME[[1]][5],TIME[[1]][470]), lwd=2, main=title, ylab = bquote(gamma), xlab = "", cex.axis=1.5, cex.lab=1.5, cex.main=2)
for(i in 2:N){ 
	if(iii==1){
	legend("topleft", legend, lty=lty, lwd=2, col=col[1:N], box.lty=0, cex=1.4 )} # bg='white'
	if(i==3){TT = length(TIME[[i]]); lines(TIME[[i]][13:TT], GAMMA[[i]][13:TT], col=col[i], lty=lty[i], lwd=2)
		}else{lines(TIME[[i]], GAMMA[[i]], col=col[i], lwd=2, lty=lty[i])}
	}
grid()


}

