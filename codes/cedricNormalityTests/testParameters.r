
set.seed(125)

tSize 	= 800 # number of temporal periods
rowSize	= 30 # number of countries

nOpt = 9

##########################################
########### GENERATION PROCESS ###########
##########################################

intercept = 0

# matrix
matrixBinary = FALSE
matricesDynamics = c("fixed", "dynamics")[1]

wTrueKNN = 10
wTrueMatrixNorm = c('row','eigenvalues')[2]

wObsKNN = wTrueKNN
wObsMatrixNorm = c('row','eigenvalues')[2]

##########################################
########### SPATIAL PARAMETERS ###########
##########################################

rhoShape = c("sin", 'slope', "ramp", "step", "constant")[3]

rhoMax = 0.9
rhoMin = 0.1


##########################################
############ NOISE PARAMETERS ############
##########################################

noiseType = c("normal", "uniform", 'student', 'empiricalDistribution')[4]
noiseSdShape = c("sinus-slope", "sinus", "slope-decreasing", "slope", "ramp", "step", "constant")[1]

# noise
noiseVarMax = 30
noiseVarMin = 1

##########################################
############ TREND PARAMETERS ############
##########################################

# choose of the common factor structures
# commonFactor := y*_t = y_t - cf_t & y*_t = rho_t w y*_t + eps_t
# spatialCommon := y_t = cf_t + rho_t w y_t + eps_t

trendStructure = c('commonFactor', 'spatialCommon')[1]

trendShape = c("step", "slope-increasing", "ramp", "constant")[2]

# noise
trendMax = 1
trendMin = 10

##########################################
######### REGRESSORS PARAMETERS ##########
##########################################

regBool = c(TRUE,FALSE)[2]


beta1Shape = c("step", "slope-increasing", "constant", "two-directions-down")[4]
beta2Shape = c("step", "slope-decreasing", "constant", "two-directions-up")[4]


beta1Max = 5
beta1Min = 1

beta2Max = 2
beta2Min = -2


