########################################################################
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

options(mc.cores = 7)

###################################
########### LIBRARIES #############
###################################

#library(tools)
#library(openxlsx)
#library(reshape)
#library(reshape2)
#library(ggplot2)
#library(psych)
#library(smooth)
#library(bbemkr)
#library(plm) # pgmm
#library(stringr)
#library(Amelia)
#library(mi)
#library(parallel)
#library(doParallel)
#library(corrplot)

#---- 
#library(splm)
#library(pdynmc)
#library(frmpd)


##############################################
########### LOADING BePe Package #############
##############################################
# on github: https://github.com/benjaminpeeters/BePe

library(devtools)
install_github("benjaminpeeters/TVSR", upgrade= 'always', quiet=FALSE, force=TRUE)
library(TVSR)

data(set1, package = "TVSR")
data(dbMonetaryPolicyInterestRates, package = "TVSR")


