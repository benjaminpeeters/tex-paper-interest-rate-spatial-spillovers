library(ape)
library(spdep)
library(lattice)
library(progress)
library(parallel)
library(optimParallel)
library(pbmcapply)
library(plm)
library(splm)
library(latex2exp)
library(segmented)


rm(list=ls(all.names=TRUE))
gc()


source("functions.r")
source("dataFunctions.r")


source("dataParameters.r")
source("dataAdjustment.r")

load(file = "modifiedData/data.rdata")
load(file = "dataFunctions.rdata")
load(file = "functions.rdata")




#http://comtrade.un.org/api/get/bulk/{type}/{freq}/{ps}/{r}/{px}?{token=}

#current design:

#comtrade.un.org/api/get/bulk/C/A/2012/ALL/S1?token=RDwDrmXIvVpFiTSq7I0DsgnIhTwWoceKFDJsnnXpxJJacWBsrJ2XVSgtEQdXorn4sloOT4yJ0CWKuK2oNhyGKsRmLPeI7mo/Zwkwzacvj3LH4HwLRbNh9WNwYVvIqAnUINw/eKBb0rw3iHQpmM7rlnDY7SuL/GSdPH9VcUJb1mE=


#test:

#comtrade.un.org/api/get/bulk/C/A/2013/152/S1?token=RDwDrmXIvVpFiTSq7I0DsgnIhTwWoceKFDJsnnXpxJJacWBsrJ2XVSgtEQdXorn4sloOT4yJ0CWKuK2oNhyGKsRmLPeI7mo/Zwkwzacvj3LH4HwLRbNh9WNwYVvIqAnUINw/eKBb0rw3iHQpmM7rlnDY7SuL/GSdPH9VcUJb1mE=
