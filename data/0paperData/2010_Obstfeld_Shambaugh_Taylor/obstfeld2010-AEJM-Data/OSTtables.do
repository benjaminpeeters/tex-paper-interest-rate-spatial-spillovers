** This do file runs all the tables in Obstfeld Shambaugh and Taylor AEJmacro
** open the datafile "OSTdatatoshare" and then run this file
** the outreg commands are "**" and not currently in use.  If you have installed outreg and want to generate the tables automatically, unstar them

* first run the core regressions so we can limit to same sample

sort ifs year
reg lnresgdp lpop lnimportsgdp evol lngdppercap if year > 1979   , cluster(ifs) 
gen samp1 = 0
replace samp1 = 1 if e(sample) == 1
reg lnresgdp newkopen2 peg lnm2gdp lntradegdp advanced if year > 1979  , cluster(ifs) 
gen samp2 = 0
replace samp2 = 1 if e(sample) == 1


** Table 1  HORSERACE

reg lnresgdp lpop lntradegdp evol lngdppercap if year > 1979  & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg lpop lntradegdp evol lngdppercap using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle("OLD no FE ") replace

reg lnresgdp newkopen2 lpop lntradegdp evol lngdppercap if year > 1979  & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg newkopen2 lpop lntradegdp evol lngdppercap using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle(" no FE ") append

reg lnresgdp peg softpeg lpop lntradegdp evol lngdppercap if year > 1979  & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg peg softpeg lpop lntradegdp evol lngdppercap using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle(" no FE ") append

reg lnresgdp lnm2gdp lpop lntradegdp evol lngdppercap if year > 1979   & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg lnm2gdp lpop lntradegdp evol lngdppercap using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle(" no FE ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap if year > 1979 & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle("horserace ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979  & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle("OURS no FE ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp advanced if year > 1979  & samp1 == 1 & samp2 == 1, cluster(ifs) 
*outreg newkopen2 peg softpeg  lnm2gdp advanced using OSTtab1 , se nolabel noparen bdec(3) 10pct  ctitle("OURS no FE ") append


**** Table 2  HORSERACE in emerging

reg lnresgdp lpop lntradegdp evol lngdppercap if year > 1979 & emerging == 1 & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg lpop lntradegdp evol lngdppercap using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM OLD no FE ") replace


reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap if year > 1979 & emerging == 1  & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM horserace ") append


reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979 & emerging == 1  & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM OURS no FE ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp advanced if year > 1979 & emerging == 1 & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg  lnm2gdp advanced using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM OURS no FE ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap lnstdtoutstandingdp if year > 1979 & emerging == 1  & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced lpop evol lngdppercap lnstdtoutstandingdp using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM horserace ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced lnstdtoutstandingdp if year > 1979 & emerging == 1  & samp1 == 1 & samp2 == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced lnstdtoutstandingdp using OSTtab2 , se nolabel noparen bdec(3) 10pct  ctitle("EM OURS no FE ") append







*** EM sample in detail (sources of identification in EM) TABLE 3  

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979  & emerging == 1 , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab3 , se nolabel noparen bdec(3) 10pct  ctitle("no FE ") replace 

areg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979  & emerging == 1 , cluster(ifs) a(ifs)
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab3 , se nolabel noparen bdec(3) 10pct  ctitle("CFE ") append 

areg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979  & emerging == 1 , cluster(ifs) a(year)
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab3 , se nolabel noparen bdec(3) 10pct  ctitle("YFE ") append 

tab year, gen(ydum)
areg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced ydum* if year > 1979  & emerging == 1 , cluster(ifs) a(ifs)
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab3 , se nolabel noparen bdec(3) 10pct  ctitle("Y & CFE ") append 

xtreg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if year > 1979  & emerging == 1 ,  be
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab3 , se nolabel noparen bdec(3) 10pct  ctitle("between") append 


**** table 4  SIN

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced sin1 lnforcurbngdp if year > 1979  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced sin1 lnforcurbngdp using OSTtab4 , se nolabel noparen bdec(3) 10pct  ctitle("no FE ") replace 


reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced sin1 lnforcurbngdp if emerging == 1 &  year > 1979  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced sin1 lnforcurbngdp using OSTtab4 , se nolabel noparen bdec(3) 10pct  ctitle("EM no FE ") append 


reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced FXAGG_no_FXR if year > 1979  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced FXAGG_no_FXR using OSTtab4 , se nolabel noparen bdec(3) 10pct  ctitle("no FE ") append 


reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced  FXAGG_no_FXR if emerging == 1 &  year > 1979  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced FXAGG_no_FXR using OSTtab4 , se nolabel noparen bdec(3) 10pct  ctitle("EM no FE ") append 



************** cross eras
*** table 5  different time periods

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if emerging == 1 & year > 1979 & year < 1990 , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("EM 1980s no FE ") replace 

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if emerging == 1 &  year > 1989 & year < 1998 , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("EM preAsia 90s no FE ") append 

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if emerging == 1 &  year > 1997  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("EM postAsia no FE ") append 

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if  year > 1979 & year < 1990 , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("full 1980s no FE ") append 

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if   year > 1989 & year < 1998 , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("full preAsia 90s no FE ") append 

reg lnresgdp newkopen2 peg softpeg lnm2gdp lntradegdp advanced if   year > 1997  , cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lntradegdp advanced using OSTtab5 , se nolabel noparen bdec(3) 10pct  ctitle("full postAsia no FE ") append 



**********  Table 6  endogeneity of money



reg lnresM0 lpop lntradegdp evol lngdppercap if samp2 == 1 & emerging == 1, cluster(ifs)
**outreg lpop lntradegdp evol lngdppercap using OSTtab6 , se nolabel noparen bdec(3) 10pct  ctitle("EM Trad - res/m0 dep var ") replace

reg lnresM0 lnm2tomoney peg softpeg newkopen2 advanced lntradegdp if samp2 == 1 & emerging == 1, cluster(ifs)
**outreg lnm2tomoney peg softpeg newkopen2 advanced lntradegdp using OSTtab6 , se nolabel noparen bdec(3) 10pct  ctitle("EM Fin - res/m0 dep var ") append

reg lnresM0 lnm2tomoney peg softpeg newkopen2 advanced if samp2 == 1 & emerging == 1, cluster(ifs)
**outreg lnm2tomoney peg softpeg newkopen2 advanced using OSTtab6 , se nolabel noparen bdec(3) 10pct  ctitle("EM Fin - res/m0 dep var ") append

reg lnresgdp newkopen2 peg softpeg lnm2gdp lnmoneygdp lntradegdp advanced if year > 1979  & samp1 == 1 & samp2 == 1 & emerging == 1, cluster(ifs) 
**outreg newkopen2 peg softpeg lnm2gdp lnmoneygdp lntradegdp advanced using OSTtab6 , se nolabel noparen bdec(3) 10pct  ctitle("EM Fin - res/gdp dep var ") append


