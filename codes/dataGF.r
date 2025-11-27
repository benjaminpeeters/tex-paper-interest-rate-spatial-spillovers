########################################################################
#	
#	Codes for Paper 1
#	Content: generate consolidated output data (short term interest rate)
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

#### PARAMETERS ####

source("dataParameters.r")
load(file='dataFunctions.rdata')

#####################################
########### IMPORT DATA #############
#####################################

mirandaAgrippino = read.csv('input/MirandaAgrippino&Rey2015+GlobalFactorData.csv', header= FALSE, skip=3, sep="\t")
header_mA = scan('input/MirandaAgrippino&Rey2015+GlobalFactorData.csv', nlines=3, what=character(), sep="\t")
#~ colnames(mirandaAgrippino)  = header_mA[29:length(header_mA)]
#~ rownames(mirandaAgrippino) = time[348:803]
GF = mirandaAgrippino[,2]
GF = GF[1:(length(GF)-24)]
#~ GF = as.numeric(levels(GF))[GF]
GF = as.numeric(as.character(GF))
names(GF) = time[348:(803-24)]

plot(as.POSIXct(names(GF)), GF, type="l")


#### SAVE ####

save(GF, file = "modifiedData/GF.rdata")



