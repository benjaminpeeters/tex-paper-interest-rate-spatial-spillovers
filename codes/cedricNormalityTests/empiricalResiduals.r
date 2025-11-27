load('/home/ben/thesis/PAPERS/spatialSpilloversInterestRates/codes/recordSimulationResults/record-SET6-woCHN.rdata')
load('/home/ben/thesis/PAPERS/spatialSpilloversInterestRates/codes/recordSimulationResults/record-SET1.rdata')
load('/home/ben/thesis/PAPERS/spatialSpilloversInterestRates/codes/recordSimulationResults/record-SET3-woARG-woBRA.rdata')
#load('/home/ben/thesis/PAPERS/spatialSpilloversInterestRates/codes/recordSimulationResults/record-SET6-woCHN.rdata')



library('BePe')
library("ggpubr")
library(cowplot)
library(gridGraphics)
library(nortest)


Y = RECORD[[13]]
W = RECORD[[14]]

no2 = RECORD[[6]]
II = (no2+1):(dim(Y)[2] - no2)
lII = length(II)


Nc = nrow(Y); 
In = diag(Nc); 
Vecn = rep(1,Nc)


Yestim = Y*NA

RHO = RECORD[[2]]
VAR = RECORD[[3]]
TRD = RECORD[[4]]

tt = RECORD[[5]]
ones = rep(1, length(tt))

Yss =Y[,II]
Wss = W[II]
RES <- matrix(rep(NA, lII*Nc), ncol=lII)
for(i in (II-II[1]+1) ){ 
	
	Yestim[,i] = t(RHO[i]*t(Wss[[i]]%*%Yss[,i])) + (In - RHO[i]*Wss[[i]])%*%(TRD[i]*Vecn)
#	RES[,i] = Yss[,i] - t(RHO[i]*t(Wss[[i]]%*%Yss[,i])) - (In - RHO[i]*Wss[[i]])%*%(TRD[i]*Vecn)
	RES[,i] = Yss[,i]  - Yestim[,i]
}

colnames(RES) = colnames(Yss)
rownames(RES) = rownames(Yss)


REF = c('1990-01-01', '2000-06-01', '2010-06-01', '2020-01-01')

# FIGURE
#x11(height=12, width=16)
#par(mfrow = c(1, 2))


# EMPIRICAL DISTRIBUTIONS

res = long(RES)
select = res$time == REF[1] | res$time == REF[2] | res$time == REF[3] | res$time == REF[4]
res = res[select,]

for (i in 1:dim(res)[1]){
	res$time[i] = substr(res$time[i],1,4)
}




#res %>%
p_distr = ggplot(data=res, aes(x=values, fill=time)) +
  geom_density(alpha=0.2)+ 
  # scale_x_log10()+
  labs(x= "residuals (epsilon)",
       subtitle="Empirical distributions of residuals",
       caption=" ")

# resi = RES[,7]
# hist(resi,20)
# p2 <- recordPlot()

# ggdensity(resi, fill = "lightgray", add='median', rug=TRUE, label.rectangle=TRUE, xlab = 'epsilon(it)')
# ggdensity(resi2, fill = "lightgray", add='median', rug=TRUE, label.rectangle=TRUE, xlab = 'epsilon(it)')

# QQ-PLOTS

p_qq = ggqqplot(res, color = 'time', x = "values", title='QQ-plots of residuals')

# Kolmogorov-Smirnov (K-S) normality test

# ks.test(RES[,7], "pnorm")

pvalue_KS = RHO*NA
for(i in 1:length(pvalue_KS))
{
	pvalue_KS[i] = ks.test(RES[,i], 'pnorm')$p.value
}

plot(tt, pvalue_KS, type='l', ylim=c(0,0.3), ylab='p-values', xlab='', main="Kolmogorov-Smirnov (K-S) normality test")
lines(tt, 0.05*ones, col='red')

p_KS <- recordPlot()


# Anderson-Darling Test


pvalue_AD = RHO*NA
for(i in 1:length(pvalue_AD))
{
	pvalue_AD[i] = ad.test(RES[,i])$p.value
}

plot(tt, pvalue_AD, type='l', ylim=c(0,0.3), ylab='p-values', xlab='', main="Anderson-Darling Test")
lines(tt, 0.05*ones, col='red')

p_AD <- recordPlot()

# Shapiro-Wilk’s test

# shapiro.test(RES[,7])
pvalue_shapiro = RHO*NA
for(i in 1:length(pvalue_shapiro))
{
	pvalue_shapiro[i] = shapiro.test(RES[,i])$p.value
}



plot(tt, pvalue_shapiro, type='l', ylim=c(0,0.3), ylab='p-values', xlab='', main="Shapiro-Wilk's test")
lines(tt, 0.05*ones, col='red')


p_SW <- recordPlot()



#pdf('test.pdf', height=7, width=10)
## PLOT ALL TOGETHER
#plot_grid(p_distr, p_qq, p_AD, p_SW,
#          labels = 'AUTO',
#          hjust = 0, vjust = 1)
#dev.off()




### distribution of the residuals

VAR_mat <- t(matrix(rep(VAR, dim(RES)[1]), nrow=length(VAR)))

RES_norm = 10*(RES/VAR_mat)

res_tot = long(RES_norm)

#res %>%
p_distr = ggplot(data=res_tot, aes(x=values)) +
  geom_density(alpha=0.2)+ 
  # scale_x_log10()+
  labs(x= "residuals (epsilon)",
       subtitle="Empirical distributions of residuals",
       caption=" ")


library(EnvStats)

x=seq(-5,7, by=0.01)
plot(x,demp(x=x,obs=res_tot$values), type='l')

# demp(x=seq(1,4),obs=res_tot$values)

# remp(10,obs=res_tot)

empirical_residuals = res_tot$values 

save(empirical_residuals, file = 'residuals_normalized_for_empirical_distribution.rdata')
