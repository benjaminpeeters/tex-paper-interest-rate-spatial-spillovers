


setName = 'setI'

###########################################################################
# LOG-LIKELIHOOD -- gamma = 0 -- multipolar


path_m = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixSpatial-nOpt5.rdata", sep=''));}

load(file = path_m(setName))

loglik_m = sum(RECORD[[1]]$loglikPoint)

DIM_m = dim(RECORD[[13]])

loglikPoint_m = sum(RECORD[[1]]$loglikPoint)/(DIM_m[1]*DIM_m[2])


###########################################################################
# LOG-LIKELIHOOD -- gamma = 1 -- US

#record-setI-MatrixUSA01-nOpt5.rdata
#record-setI-MatrixUSA_3-nOpt5.rdata
#record-setI-MatrixUSA-nOpt5.rdata    
#record-setI-MatrixUSA_2-nOpt5.rdata
#record-setI-MatrixUSA_4-nOpt5.rdata  

path_us = function(X){ return(paste("recordSimulationResults/record-",X,"-MatrixUSA-nOpt5.rdata", sep=''));}

load(file = path_us(setName))

loglik_us = sum(RECORD[[1]]$loglikPoint)

DIM_us = dim(RECORD[[13]])

loglikPoint_us = sum(RECORD[[1]]$loglikPoint)/(DIM_us[1]*DIM_us[2])



###########################################################################
# chi-square

ch95 = qchisq(0.95, 1)
ch98 = qchisq(0.99, 1)

ch_empiric = -2*(loglik_us - loglik_m)

pvalue = pchisq(ch_empiric, 1, lower.tail = FALSE)


cat(paste0(' -- P-VALUE = ',pvalue, '\n'))
