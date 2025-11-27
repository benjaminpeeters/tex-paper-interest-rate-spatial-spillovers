



source("start.r")
rm(list=ls(all.names=TRUE))
gc()

# Load data and spatial functions

#source("dataParameters.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")

nn = 9 #c(1,3,5,7,8)[1]
#coreMatrix = c("USA_4", 'USA01', 
#		"baseStatic", "baseStatic01",
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		'corePeri', "baseWithoutJPNUK")[nn]


coreMatrix = c("USA", 'USA01', "USA_2", "USA_3", "USA_4",
		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
		'corePeri', 
		"baseStatic", "baseStatic01",
		"baseWithoutJPNUK", "baseWithoutUK", "baseWithoutJPN")[nn]


CHN = FALSE
LT = TRUE
MT = TRUE

col = c('green', 'red', 'blue', 'purple', 'orange', 'black', 'magenta')
lty = c(1:6,2)

#=====================


#setCountriesAll = c('SET1', "SET3-woARG-woBRA", "SET3.5-woARG-woBRA", "SET4-woBRA-woCHN-woUKR", "SET5-woCHN", "SET6-woCHN", "SET5-wCHN", "SET6-wCHN")

setCountriesAll =  c('setI', "setII", "setIII", "setIV", "setV", "setVI", "setVII")

matrixBase = c('', '-01spatialMatrix')[1]


title = c("USA \n W = alpha W_USA ", "USA binaire \n W = alpha W_USA01 ", 
	"base country (mainly US or ECB) \n W = alpha W_base ","base country  binaire \n W = alpha W_base01 ",
	"4 big without mutual influences \n W = alpha W_4bigWout", "4 big with mutual influences \n W = alpha W_4bigW", 
	"core-peri (without MI) \n W = alpha W_core ", "base country (with no base country for UK and JPN) \n W = alpha W_base ")[nn]

title = paste("matrice Spatial vs ", title, "+ (1-alpha) W_spatial ", sep='')

kernel = c('uniform', 'epanechnikov')[2]


if(CHN){chn = c(7,8)}else{chn=NULL}
if(LT){lt= c(1,2)}else{lt=NULL}
if(MT){mt= c(3,4)}else{mt=NULL}
curves = c(lt, mt, 5,6,7,chn)

N = length(curves) 

emptyList = vector(mode = "list", length = N)
ESTIM = emptyList 
TIME = emptyList 
GAMMA = emptyList 
RHO = emptyList 


for(i in 1:N){
	
	setCountries = setCountriesAll[curves[i]]
#	load(file = paste("resultsGammaOverTime/",setCountries,'-Matrix',coreMatrix,matrixBase,".rdata",sep=''))
#	ESTIM[[i]] = lEstim
#	TIME[[i]] = lTime
#	GAMMA[[i]] = lEstim$gam # lGamma
#	RHO[[i]] = lEstim$rho
	
#	NQ = dim(lEstim$residuals)
#	cat("loglikN = ", sum(lEstim$loglikPoint)/(NQ[1]*NQ[2]), '\n')
	
	
	load(file = paste("resultsGammaOverTime/subperiodGamma-",setCountries,'-Matrix',coreMatrix,matrixBase,"-by0.01-nbrPer7.rdata",sep=''))
	GAMMA[[i]] = GG
	TIME[[i]] = TT
	
	
}

#=====================


#par(mfrow=c(1,2)) 

plot(TIME[[1]], GAMMA[[1]], type='l', col=col[1], ylim=c(0,1), lwd=2, main=title, ylab = "alpha", xlab = "")
for(i in 2:N){ lines(TIME[[i]], GAMMA[[i]], col=col[i], lty=lty[i], lwd=2) }
grid()



#plot(TIME[[1]], RHO[[1]], type='l', col=1, ylim=c(0,1), lwd=2, 
#	main = "Estimates of rho \n Y = rho W Y + e", ylab = "rho", xlab = "")
#for(i in 2:N){ lines(TIME[[i]], RHO[[i]], col=i, lwd=2) }
#grid()

legend("topleft", setCountriesAll[curves[1:N]], lty=lty, lwd=2, col=col)






