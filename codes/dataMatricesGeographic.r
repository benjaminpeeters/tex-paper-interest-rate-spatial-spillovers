########################################################################
#	
#	Codes for Paper 1
#	Content: generate spatial matrices
#	Author: Benjamin Peeters
#	Last update: april 1th
#
########################################################################
rm(list=ls(all.names=TRUE))
gc()

#### PARAMETERS ####
source("dataParameters.r")
load(file='dataFunctions.rdata')

n = dim(countryCode)[1]

#####################################
####### GEOGRAPHICAL MATRIX #########
#####################################

# Useful functions

rad2deg = function(rad){ (rad*180)/pi }
deg2rad = function(deg){ (deg*pi/180) }

geoDist <- function(p1,p2){

	# les données doivent être en radian
	lat1 = deg2rad(p1[1]); long1 = deg2rad(p1[2])
	lat2 = deg2rad(p2[1]); long2 = deg2rad(p2[2])
	
	geoDist = acos(sin(lat1)*sin(lat2) + cos(lat1)*cos(lat2)*cos(long1 - long2))*6371
	return(geoDist)
}

# data (from https://simplemaps.com/data/world-cities)
position = read.csv('inputs/matrices/worldcities.csv', header = TRUE, sep=",")
position = position[position$capital=="primary",] # considère la position de la capitale
position = position[,c(7, 3, 4)] # utilisation uniquement de l'ISO3 et des latitudes-longitudes 
# centroïdes lorsque plusieurs capitales
pos = data.frame(lat = rep(NA, dim(countryCode)[1]), long = rep(NA, dim(countryCode)[1]), row.names = countryCode[,2])
for(i in 1:dim(countryCode)[1]){
	pos[i,1] = mean(position[position$iso3==row.names(pos)[i],2])
	pos[i,2] = mean(position[position$iso3==row.names(pos)[i],3])
}
pos[248,] = pos[row.names(pos)=="DEU",] # la position de la zone euro = Allemagne
# rm: amélioration => calcul centroïde avec la population

# build of the matrix

w <- matrix(
	data = rep(NA, n*n),
	nrow = n, ncol = n, byrow = TRUE, 
	dimnames = list(countryCode[,2], countryCode[,2]))
	
for(i in 1:(n-1)){ 
	print(i/(n-1))
	for(j in (i+1):n){
		w[i,j] = as.numeric((1/geoDist(pos[i,], pos[j,])))
       	w[j,i] = w[i,j]
}}
diag(w) = 0


#### SAVE ####

save(w, file = "modifiedData/spatialMatrix.rdata")



