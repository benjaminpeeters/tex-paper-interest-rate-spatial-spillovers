

###########################################
##### General Parameters ##################
###########################################



# Time period: from february 1946 to april 2018

#stringTime = format(seq(as.POSIXct("1946-02-01"), as.POSIXct("2021-04-01"), "month"), "%Y-%m-%d")

time = seq(as.POSIXct("1946-02-01"), as.POSIXct("2021-04-01"), "month")
stringTime = format(time, "%Y-%m-%d")
# reverse: as.POSIXct(stringTime, format="%Y-%m-%d")


# Encoding norm for countries: "ISO 3166-1 alpha-3"
# link: http://www.trucsweb.com/tutoriels/internet/iso_3166/

countryCode = read.csv('inputs/country-code-en.csv', header = TRUE)
countryCode = countryCode[,c(1,3,2)]
countryCode[,1] = as.character(countryCode[,1])
countryCode[,2] = as.character(countryCode[,2])
countryCode[,3] = as.character(countryCode[,3])
countryCode[153,3]="NA"


countryCode[nrow(countryCode) + 1,] = list("Euro area","EUR", "EU")

###########################################
##### Specific Parameters #################
###########################################

database = 'consolidated' # 'OECD'  # 'BIS'

shadowRateBool = TRUE

credit = FALSE

matrixType =  c('geographical','tradeNBER', 'comtrade', 'SaTotalWithoutReserve',
	'SaTotalWithReserve', 'SaFdiOnly', 'SaEquityDebt')[3]
kernel = c('uniform', 'epanechnikov')[2]




constantTrade = FALSE
logTrade = FALSE

matrixMethod = "knn"
knn = 'all' # 19

matrixNorm = c('row','eigenvalues')[2]


# unipolar (alpha = 0) vs multipolar (alpha = 1)
alpha = 1
multWfactor = 1
multiAlpha = FALSE

pdf = FALSE
pdfName = "SET1-benchmark-LKSR-2021-breaksLines.pdf"


upperBound = 250
filter = c('no', 'inflation', 'ipp', 'unempl')[c(1)]

chn = c(FALSE, "CHN", "HKG")[1]

segments = 10

#### set of countries (based on statistics - number of countries over time) ####

# super long-term
#set = c("AUS", "CAN", "DNK", "GBR", "USA", "ECU", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", 'JPN', "DZA", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "JOR", "MRT") 

# SET 1
set = c("AUS", "CAN", "GBR",  "DNK", "BLZ", "ECU", "NZL", "EUR", "NOR", "SWE", "IND", "ZAF", 'JPN', "MEX", "DZA", "BGD", "IRN", "GHA", "SLE", "GUY", "USA", "NPL", "GMB", "JOR", "MRT", "MYS", "CHE", "JAM") # 'ARG', "LBN"        


set = c("GBR",  "MYS", 'AUS', "JOR" ,"MEX",  "JAM", "ZAF" , "NZL",  "EUR","MRT", "CAN","ECU", "DZA", "BGD",  'JPN', "GUY", "SWE", "IRN",  'CHE', "NPL", "NOR", "GMB" , "USA",  "BLZ", "DNK", "SLE", "IND", "GHA")


# SET 1.9
set = c("AUS", "CAN", "DNK", "GBR", "USA", "BLZ", "ECU", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", 'JPN', "MEX", "DZA", "COL", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "GMB", "JOR", "MRT",  'LBN', 'MYS', "JAM" ) # 'ARG',

# SET 2
set = c("AUS", "CAN", "DNK", "GBR", "USA", "BLZ", "ECU", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", 'JPN', "MEX", "DZA", "COL", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "GMB", "JOR", "MRT", 'ARG', 'LBN', 'MYS', "JAM" )

# SET 3 / long-term (since 1987/8)
set = c("AUS", "CAN", "DNK", "GBR", "USA", "BLZ", "ECU", "EUR", "NZL", "NOR", "CHE", "SWE", "IND", "PHL", "ZAF", "HUN", 'JPN', "MEX", "DZA", "SGP", "COL", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "GMB", "TUN", "JOR", "MRT", 'MYS') # 'ARG', 'BRA'

# SET 3.5
#set = c(set, "PAK", 'ISL', 'IDN',  'KOR', "THA", "TUR", 'BRA') 

# SET 3.9
#set = c(set, "PAK", 'ISL', 'IDN', 'ISR', 'KOR', 'POL', "RUS", "THA", "TUR",  'BLR', 'KAZ', "BOL", "LAO", "EGY", "KEN", "ARG", "CHN", "HKG") # "UKR", 'BRA'  / "CHN", "HKG",

# SET 4 / since 1992
set = c(set, "PAK", 'ISL', 'IDN', 'ISR', 'KOR', 'POL', "RUS", "THA", "TUR", "UKR", 'BLR', 'KAZ', "BOL", "LAO", "EGY", "KEN") # 'BRA'  / "CHN", "HKG",


# SET 5 / since 1994/5/6
set = c(set, 'CHL',  "SAU",  "PER",  "UZB", 'AZE', "MAR", 'YEM', "LBN", "SLV", "HRV", "ETH", 'HTI', "MDG", "CHN", 'ARG', "BRA") #  / "CHN", "HKG"

# SET 6/ since 99/2000
#set = c("ALB", 'DZA', 'ARG', "ARM", 'AUS', 'AZE', 'BGD', 'BLR', 'BLZ', 'BOL', 'BRA', 'CAN', 'CHL', 'COL', "HRV", "CZE", "DNK", 'ECU', "EGY", "SLV", "ETH", "GMB", "GHA", "GUY", "HTI", "HUN", "ISL", "IND", "IDN", "IRN", "ISR", "JAM", "JPN", "JOR", "KAZ", "KEN", "KOR", "KGZ", "LAO", "LBN", 'MKD', "MYS", "MRT", "MEX", "MDA", "MAR", "NPL", "NZL", "NOR", "PAK", "PER", "PHL", "POL", "RUS", "SAU", "SRB", "SLE", "SGP", "ZAF", "SWE", "CHE", "THA", "TUN", "TUR", "UKR", "GBR", "USA", "UZB", "VNM", "YEM", "EUR", "MWI", "MDG", "KWT", "VEN")


# total possible
#set = c("AFG", "ALB", "DZA", "ARG", "ARM", "AUS", "AZE", "BHS", "BHR", "BGD", "BLR", "BLZ", "BOL", "BIH", "BWA", "BRA", "BRN", "BDI", "KHM", "CAN", "CYM", "CHL", "CHN", "HKG", "COL", "COD", "CRI", "HRV", "CUB", "CZE", "DNK", "DJI", "DOM", "ECU", "EGY", "SLV", "ERI", "ETH", "GMB", "GEO", "GHA", "GTM", "GIN", "GNB", "GUY", "HTI", "HND", "HUN", "ISL", "IND", "IDN", "IRN", "IRQ", "ISR", "JAM", "JPN", "JOR", "KAZ", "KEN", "KIR", "KOR", "KWT", "KGZ", "LAO", "LBN", "LBY", "MKD", "MDG", "MWI", "MYS", "MRT", "MEX", "MDA", "MNG", "MNE", "MAR", "MOZ", "MMR", "NPL", "NZL", "NIC", "NGA", "NOR", "OMN", "PAK", "PAN", "PRY", "PER", "PHL", "POL", "QAT", "ROU", "RUS", "RWA", "SAU", "SRB", "SLE", "SGP", "SOM", "ZAF", "LKA", "SWE", "CHE", "SYR", "TJK", "TZA", "THA", "TTO", "TUN", "TUR", "TKM",  "UGA", "UKR", "ARE", "GBR", "USA", "URY", "UZB", "VEN", "VNM", "YEM", "ZMB", "ZWE", "EUR")


#CFA :  set = c("NER", "BFA", "GNB", "CIV", "GAB", "MLI", "BEN", "SEN", "TGO", "CMR", "CAF", "TCD", 'COG', "GNQ")

#### set of countries (based on subgroups of countries - remark AG) ####

scandinavia = c("NOR", "SWE", "DNK")

core = c("AUS", "CAN", "GBR", "NZL", "EUR", "USA", "JPN", "CHE", scandinavia)
semi = c("IND",  "MEX", "MYS", "ZAF", "LBN")
peri = c("BLZ", "ECU",  "DZA", "BGD", "IRN", "GHA", "SLE", "GUY", "NPL", "JOR", "MRT", "GMB", "JAM")

asia = c("THA", "KOR", "SGP", "IDN", "PAK", "LAO") # PHL
eastEurope = c("POL", "RUS", "BLR", "KAZ" , "UKR",  "CZE", "UZB") # "HUN",
latin = c("CHL", "BOL", "PER", "ARG", "BRA", "SLV")
mena = c("SAU", "AZE", "MAR", "YEM", "ISR", "EGY", "KEN", "ETH", "TUR") # middle east and north africa

#CFA = c("BEN") # = "BFA", "CIV", "GNB", "MLI", "NER", "SEN", "TGO" -> only West
#West African
#	Benin, Burkina Faso, Guinea-Bissau, Ivory Coast, Mali, Niger, Senegal, Togo

#Central African
#	Cameroon, Central African Republic, Chad, Congo-Brazzaville, Equatorial Guinea, Gabon
#-> https://tradingeconomics.com/central-african-republic/interest-rate
#-> https://www.beac.int/economie-stats/statistiques-marche-monetaire/

# SET 1
setI = c(core, semi, peri)

# SET 2
addII = c("COL", "TUN", 'ISL', "PHL", "HUN")
setII = c(setI, addII)

# SET 3
setIII = c(setII, asia) 

# SET 4
setIV = c(setIII, eastEurope) 

# SET 5
addV = c(latin, mena)
setV = c(setIV, addV) 

# SET 6 
addVI = c("HRV", 'HTI', "MDG", "VNM")
setVI = c(setV, addVI)

# SET 7
addVII = c("ALB", "ARM", "KGZ", "KWT", "MDA", "MKD", "MWI", "SRB", "VEN") #, "PRK")
setVII = c(setVI, addVII) 


#addVIII = c("DOM", "FJI",  "PNG", "QAT", "STP",  "SUR", "TJK")
# "SVK", "SVN", "AUT" -> in Eurozone
#setVIII = c(setVII, addVIII)


SET = list(setI, setII, setIII, setIV, setV, setVI, setVII)

setFDI = c('ARG', 'AUS', 'BRA', "CAN", "IND", "JPN", "KOR", "MEX", "SGP", "GBR", "USA", "EUR")

#### TEST ####

for(i in 1:length(SET))
{
	set = SET[[i]]
	
	load(file = "modifiedData/shortTermInterestRate.rdata")
	
	
	Y = Y[set,]
	Y = Y[,colSums(is.na(Y)) == 0] 
	dim(Y)
	
	cat('SET ',i, ' -- N= ', dim(Y)[1],' --  start: ', colnames(Y)[1], '  -- stop: ', colnames(Y)[dim(Y)[2]], '\n', sep='')
	
	
#	for(n in 1:dim(Y)[1]){
#	for(t in 1:dim(Y)[2]){
#			if(Y[n,t] > 100){
#				cat('   - high IR / country: ', rownames(Y)[n], ' time: ', colnames(Y)[t] , 'value = ', Y[n,t] , "\n", sep='')
#				}
#	}}
	
}
cat(" -- data available for CHN & HKG after 1990-12 \n")

#load(file = "modifiedData/shortTermInterestRate.rdata")

set = setVII
nameSet = "setVII"

coreMatrix = c("Spatial", 'corePeri',
		"USA", 'USA01', 
		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
		"baseStatic", "baseStatic01",
		"baseWithoutJPNUK", "baseWithoutJPNUK01")[1]


#coreMatrix = c("USA", 'USA01', "USA_2", "USA_3", "USA_4",
#		"4bigWithoutMutualInfluence", "4bigMutualInfluence", 
#		'corePeri', 
#		"baseStatic", "baseStatic01",
#		"baseWithoutJPNUK", "baseWithoutUK", "baseWithoutJPN")[13]

nameMatrix = paste("Matrix", coreMatrix, sep='')

nOpt =  5 
nameN = "nOpt5"

if(chn=='CHN'){
	set = c(set, "CHN")
	nameCHN = "-wCHN"
}else if(chn=='HKG'){
	set = c(set, "HKG", "CHN")
	nameCHN = "-wHKG"
}else if(chn==FALSE){
	nameCHN = ""
}

nameSimu = paste(nameSet,'-',nameMatrix, '-',nameN, nameCHN, sep='')

#nameSimu = 'test'

#### if substitution with China: N' = N-1 ####

if(knn=='all'){
	knn = length(set)
	if(chn=="HKG"){knn=knn-1}
}
