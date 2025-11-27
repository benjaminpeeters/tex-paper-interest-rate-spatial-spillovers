clear



* SAMPLE Creating sample for stats, and dropping outliers
*  NOTE: Include only observations where change in interest rate is between -900 & 900 basis points.
*  noAREAER = 1 if countries do not have Schindler-style capital control data
gen u19732011 = 0
replace u19732011 = 1 if year > 1972 & notsamp == 0 & downr < 9 & downr > -9 & downr ~= . & dbaser ~= . & kaopen ~= .
gen u19952011 = 0
replace u19952011 = 1 if year > 1994 & downr < 9 & downr > -9 & downr ~= . & dbaser ~= .
replace u19732011 = 0 if downr == .
replace u19952011 = 0 if downr == .
********************************************
*  CHINN - ITO CAPITAL CONTROL INDICATORS
********************************************
sum kaopen if downr ~= . & downr > -9 & downr < 9 & year > 1972 & notsamp == 0 & dbaser ~= .,detail
gen kaopenmean = r(mean)
gen kaopensd = r(sd)
/* STANDARDIZED CHINN ITO INDICATOR (mean = 0, sd = 1) */
/*  chito: LARGER VALUES REPRESENT MORE CLOSED (as, in gates/walls/open, 1 = closed & 0 = open) */
gen chito = (kaopenmean - kaopen)/kaopensd if u19732011 == 1
sum chito , detail
gen chitomedian = r(p50)
/* Create Chinn-Ito tri measures (Dummy Variables): Use median value of kaopen*/

/*  triCI LARGER VALUES REPRESENT MORE CLOSED (0 = Open, 1 = mid-range, 2 = closed, ~ larger values of chito mean more closed) */
gen triCI = .
replace triCI = 0 if chito < -0.59 & u19732011 == 1 & chito ~= .
replace triCI = 1 if chito < 0.9 & chito > -0.59 & u19732011 == 1 & chito ~= .
replace triCI = 2 if chito > 0.9 & chito ~=. & u19732011 == 1
label define CI3 0 "Open" 1 "Mid-Range" 2 "Closed"
label value triCI CI3
tab triCI if u19732011 == 1
*
********************************************
*  GATES / WALLS / OPEN CAPITAL CONTROL INDICATORS
********************************************
/* NOTE: Do not use direct investment categories since they reflect concerns like
   national security or intellectual property rather than macroeconomic management */

gen mmo = 0 if (mm_pabr ~= . | mm_siln ~= .)
replace mmo = 1 if (mm_pabr == 1 | mm_siln == 1)
gen mmi = 0 if (mm_plbn ~= . | mm_siar ~= .)
replace mmi = 1 if (mm_plbn == 1 | mm_siar == 1)
gen boo = 0 if (bo_pabr ~= . | bo_siln ~= .)
replace boo = 1 if (bo_pabr == 1 | bo_siln == 1)
gen boi = 0 if (bo_plbn ~= . | bo_siar ~= .)
replace boi = 1 if (bo_plbn == 1 | bo_siar == 1)
gen eqo = 0 if (eq_pabr ~= . | eq_siln ~= .)
replace eqo = 1 if (eq_pabr == 1 | eq_siln == 1)
gen eqi = 0 if (eq_plbn ~= . | eq_siar ~= .)
replace eqi = 1 if (eq_plbn == 1 | eq_siar == 1)
gen cio = 0 if (ci_pabr ~= . | ci_siln ~= .)
replace cio = 1 if (ci_pabr == 1 | ci_siln == 1)
gen cii = 0 if (ci_plbn ~= . | ci_siar ~= .)
replace cii = 1 if (ci_plbn == 1 | ci_siar == 1)
* Countries that start in 1999
gen c99 = 0
replace c99 = 1 if ifs == 439 | ifs == 582 | ifs == 612 | ifs == 911 | ifs == 926 | ifs == 939 | ifs == 946 | ifs == 960
*
*
************* GATES, WALLS, OPEN; 5 categories of assets, inflows and outflows  *****************
* RULES FOR ASSIGNING COUNTRIES TO CATEGORIES:
/*   WALL has average > 0.9, unless only open in 1 category throughout (e.g. Pakistan) */
/*   GATE, rather than WALL, has more than one category open for more than one year each category */
/*   GATE, rather than OPEN, has 2 or more categories closed in 2 more years each */
/*   OPEN has no more than one category closed (e.g. Italy, Yemen) or, if so, other categories only closed for 1 year (e.g. Bolivia) */
gen open = 0
gen wall = 0
gen gate = 0
/* 29 Open Countries */
replace open = 1 if ifs == 112 | ifs == 128 | ifs == 138 | ifs == 142 | ifs == 156 /* GBR, DNK, NLD, NOR, CAN */
replace open = 1 if ifs == 158 | ifs == 172 | ifs == 174 | ifs == 178 | ifs == 184 /* JPN, FIN, GRC, ESP, IRL */
replace open = 1 if ifs == 253 | ifs == 283 | ifs == 288 | ifs == 298 | ifs == 439 /* SLV, PAN, PRY, URY, JOR */
replace open = 1 if ifs == 532 | ifs == 754 | ifs == 939 | ifs == 258 | ifs == 293 /* HKG, ZMB, EST, GTM, PER */
replace open = 1 if ifs == 196 | ifs == 911 | ifs == 684 | ifs == 941 | ifs == 449 /* NZL, Armenia, Mauritius, Latvia, Oman */
replace open = 1 if ifs == 136 | ifs == 474 | ifs == 218 | ifs == 146              /* Italy, Yemen, Bolivia, Switzerland */
*
/* 15 Wall Countries */
replace wall = 1 if ifs == 564 | ifs == 662 | ifs == 742 | ifs == 534 | ifs == 926 /* Pakistan, Cote d'Ivoire, Togo, India, Ukraine */
replace wall = 1 if ifs == 199 | ifs == 566 | ifs == 578 | ifs == 738 | ifs == 582 /* S. Africa, Phil, Thai, Tanz, Viet */ 
replace wall = 1 if ifs == 686 | ifs == 524 | ifs == 548 | ifs == 734 | ifs == 744 /* Morocco, Sri Lanka, Malaysia, Swaziland, Tunisia */
*
/*  47 Gate Countries */
replace gate = 1 if ifs == 111 | ifs == 122 | ifs == 124 | ifs == 132 | ifs == 134 /* USA, Austria, Belgium, France, Germany */
replace gate = 1 if ifs == 144 | ifs == 176 | ifs == 181 | ifs == 182 | ifs == 186 /* Sweden, Iceland, Malta, Portugal, Turkey */
replace gate = 1 if ifs == 193 | ifs == 213 | ifs == 223 | ifs == 228 | ifs == 652 /* Australia, Argentina, Brazil, Chile, Ghana */
replace gate = 1 if ifs == 233 | ifs == 243 | ifs == 273 | ifs == 299 | ifs == 343 /* Colombia, Dominican Republic, Mexico, Venezuela, Jamaica */
replace gate = 1 if ifs == 419 | ifs == 423 | ifs == 436 | ifs == 443 | ifs == 446 /* Bahrain, Cyprus, Israel, Kuwait, Lebanon */
replace gate = 1 if ifs == 453 | ifs == 469 | ifs == 536 | ifs == 542 | ifs == 576 /* Qatar, Egypt, Indonesia, Korea, Singapore */
replace gate = 1 if ifs == 612 | ifs == 746 | ifs == 915 | ifs == 916 | ifs == 917 /* Algeria, Uganda, Georgia, Kazakhstan, Kyrgyz Rep. */
replace gate = 1 if ifs == 918 | ifs == 922 | ifs == 935 | ifs == 944 | ifs == 946 /* Bulgaria, Russia, Czech, Hungary, Lithuania */
replace gate = 1 if ifs == 960 | ifs == 961 | ifs == 964 | ifs == 968 | ifs == 664 /* Coratia, Slovenia, Poland, Romania, Kenya */
replace gate = 1 if ifs == 748 | ifs == 921                                        /* Burkina Faso, Moldova */
*
replace open = . if year < 1995
replace gate = . if year < 1995
replace wall = . if year < 1995
/*Statistics on Gates, Walls, Open */
#delimit ;
gen kyr = (mmo + mmi + boo + boi + eqo + eqi + cio + cii + fco + fci)/10 if year > 1996 ;
replace kyr = (mmo + mmi + eqo + eqi + cio + cii + fco + fci)/8 if year > 1994 & year < 1997 ;
label variable kyr "Average of Inflow & Outflow Controls each year" ;
gen flowcntrl = . ;
/* For Countries Starting in 1999 */ ; 
replace flowcntrl = (kyr+kyr[_n-1]+kyr[_n-2]+kyr[_n-3]+kyr[_n-4]+kyr[_n-5]+kyr[_n-6]
                    +kyr[_n-7]+kyr[_n-8]+kyr[_n-9]+kyr[_n-10]+kyr[_n-11]+kyr[_n-12])/13
	  if ifs == ifs[_n-13] & year == 2011 & c99 == 1;
/* For Countries Starting in 1995 */ ;
replace flowcntrl = (kyr+kyr[_n-1]+kyr[_n-2]+kyr[_n-3]+kyr[_n-4]+kyr[_n-5]+kyr[_n-6]
                    +kyr[_n-7]+kyr[_n-8]+kyr[_n-9]+kyr[_n-10]+kyr[_n-11]+kyr[_n-12]+
					kyr[_n-13]+kyr[_n-14]+kyr[_n-15]+kyr[_n-16])/17
	  if ifs == ifs[_n-16] & year == 2011 & c99 == 0;
label variable flowcntrl "Av'g of 10 asset control categories" ;
#delimit cr
*
************* GATES, WALLS, OPEN: Money Market Instruments & Bonds only  *****************
* RULES FOR ASSIGNING COUNTRIES TO CATEGORIES:
/* GATE has at least two consecutive years open in at least 1 category and at least two consecutive years closed in at least 1 category */
/* WALL has no more than one consecutive year open in any category */
/* OPEN has no instances of restrictions in two consecutive years  */
gen wallmb = wall
gen openmb = open
gen gatemb = gate
/*  Adjustments from 10 category classification */
replace openmb = 0 if ifs == 178 | ifs == 293  /* Ireland, Peru */
replace gatemb = 1 if ifs == 178 | ifs == 293 /* Ireland, Peru */
replace wallmb = 0 if ifs == 534 | ifs == 566 | ifs == 662 /* India, Philippines, Cote d'Ivoire  */
replace gatemb = 1 if ifs == 534 | ifs == 566 | ifs == 662   /* India, Philippines, Cote d'Ivoire  */
replace gatemb = 0 if ifs == 664 | ifs == 748 | ifs == 921 | ifs == 960 | ifs == 652 /* Kenya, Burkina Faso, Moldova, Croatia, Ghana */
replace wallmb = 1 if ifs == 664 | ifs == 748 | ifs == 921 | ifs == 960 | ifs == 652 /* Kenya, Burkina Faso, Moldova, Croatia, Ghana */
gen mby = (mmo + mmi + boo + boi)/4 if year > 1996 
replace mby = (mmo + mmi)/2 if year > 1994 & year < 1997 
gen mmbo = . 
/* For Countries Starting in 1999 */
#delimit ;
replace mmbo = (mby+mby[_n-1]+mby[_n-2]+mby[_n-3]+mby[_n-4]+mby[_n-5]+mby[_n-6]
                    +mby[_n-7]+mby[_n-8]+mby[_n-9]+mby[_n-10]+mby[_n-11]+mby[_n-12])/13
	  if ifs == ifs[_n-13] & year == 2011 & c99 == 1;
/* For Countries Starting in 1995 */
replace mmbo = (mby+mby[_n-1]+mby[_n-2]+mby[_n-3]+mby[_n-4]+mby[_n-5]+mby[_n-6]
                    +mby[_n-7]+mby[_n-8]+mby[_n-9]+mby[_n-10]+mby[_n-11]+mby[_n-12]+
					mby[_n-13]+mby[_n-14]+mby[_n-15]+mby[_n-16])/17
	  if ifs == ifs[_n-16] & year == 2011 & c99 == 0;
#delimit cr
label variable mmbo "Average for Bonds, MM of Inflow & Outflow Controls each year"
*
*** OPEN, LIMITED, COMPREHENSIVE GATES: 5 Asset Category
*
/* Categorical: Open and (any) closed Gates */
gen kcany = 0  /* kcany = any capital control for gate country */
replace kcany = 1 if gate == 1 & (mmo == 1 | mmi == 1 | boi == 1 | boo == 1 | eqi == 1 | eqo == 1 | fci == 1 | fco == 1 | cii == 1 | cio == 1)
label variable kcany "1 if GATE closed in any of (10) categories"
/* Quantitative: Limited and Comprehensive Gates */
/* kcq0 signifies Open Gates */
gen kcq0 = 0
replace kcq0 = 1 if gate == 1 & kyr == 0 
/* kcq1 signifies Limited Gates */
gen kcq1 = 0  
replace kcq1 = 1 if gate == 1 &  kyr > 0.000001 & kyr < 0.4999 
label variable kcq1 "1 if LIMITED GATE (av'g < 0.5)"
/* kcq2 signifies Comprehensive Gates */
gen kcq2 = 0 
replace kcq2 = 1 if gate == 1 & kyr > 0.49991 
label variable kcq2 "1 if COMPREHENSIVE GATE (av'g => 0.5)"
/*  create ogw that classifies Open (0), Gates (1), Walls (2) */
gen ogw = 0 if open == 1 & u19952011 == 1
replace ogw = 1 if gate == 1 & u19952011 == 1
replace ogw = 2 if wall == 1 & u19952011 == 1
label define gatewall 0 "Open" 1 "Gate" 2 "Wall"
label value ogw gatewall
label variable ogw "Open (0), Gate (1), or Wall (2)"
/*  create gatebigsmall that classifies Gates as Open (0), Limited (1), Comprehensive (2) */
gen gatebigsmall = 0 if gate == 1 & kcq0 == 1 & u19952011 == 1
replace gatebigsmall = 1 if kcq1 == 1 & u19952011 == 1
label variable gatebigsmall "Open Gate (0), Limited Gate (1), Comprehensive Gate(=>.5)(2)"
replace gatebigsmall = 2 if kcq2 == 1 & u19952011 == 1
label define gatecat 0 "Gate Open" 1 "Limited Gate" 2 "Comprehensive Gate"
label value gatebigsmall gatecat
*********************************************************************
** Gates for Money Market and Bonds
/* Categorical */
/* mbany = any capital control for money market instruments or bonds gate country */
gen mbany = 0  
replace mbany = 1 if gatemb == 1 & (mmo == 1 | mmi == 1 | boi == 1 | boo == 1)
label variable mbany "1 if MM/BO GATE closed in any (of 4) category"
/* Quantitative */
/* mbq0 signifies Open Money Market or Bond Gates */
gen mbq0 = 0
replace mbq0 = 1 if gatemb == 1 & mby == 0 /* mbq0 open MM/Bond gate */
/* mbq1 signifies Limited Money Market or Bond Gates */
gen mbq1 = 0  
replace mbq1 = 1 if gatemb == 1 & mby > 0.00001 & mby < 0.4999 /* mbq1 = Limited MM/Bond Gate */
label variable mbq1 "1 if GATE on MM or Bonds & average < 1/2"
/* mbq1 signifies Comprehensive Money Market or Bond Gates */
gen mbq2 = 0  
replace mbq2 = 1 if gatemb == 1 & mby > 0.49991
label variable mbq2 "1 if => 1/2 Gates closed on MM or Bonds"
/*  ogwmb classifies Money Market/Bond as Open (0), Gates (1), Walls (2) */
gen ogwmb = 0 if openmb == 1 & u19952011 == 1
replace ogwmb = 1 if gatemb == 1 & u19952011 == 1
replace ogwmb = 2 if wallmb == 1 & u19952011 == 1
label value ogwmb gatewall
label variable ogwmb "MM or Bonds: Open (0), Gate (1), or Wall (2)"
/*  gatebigsmall classifies Money Market/Bond Gates as Open (0), Limited (1), Comprehensive (2) */
gen gatebigsmallmb = 0 if gatemb == 1 & u19952011 == 1
replace gatebigsmallmb = 1 if mbq1 == 1 & mbq2 == 0 & u19952011 == 1
label variable gatebigsmallmb "MM or Bonds: Open Gate (0), Limited Gate (1), Comprehensive Gate(=>.5)(2)"
replace gatebigsmallmb = 2 if mbq2 == 1 & u19952011 == 1
label value gatebigsmallmb gatecat
*
***************************************************************************************
* PEG VARIABLES (1973 - 2011) 
*      PEG DURATION VARIABLES (1973 - 2011) - updated TRL.dta to TRLpeg.dta (June 19, 2013)
*      see do file d:\data\trilemma\do\pegduration.do
***************************************************************************************
gen pegcat = 0 if softpeg == 0 & peg == 0 
replace pegcat = 1 if softpeg == 1
replace pegcat = 2 if peg == 1
label define pcl 0 "Float" 1 "Soft Peg" 2 "Hard Peg"
label value pegcat pcl
label variable pegcat "Float (0), Soft Peg (1), Hard Peg (2)"
gen newpeg = 0
replace newpeg = 1 if peg == 1 & peg[_n-1] == 0 & code == code[_n-1]
gen baseswitch = 0
label variable newpeg "1 if 1st yr of peg"
replace baseswitch = 1 if base ~= base[_n-1] & code == code[_n-1]
*
replace u19952011 = . if (ogw == . | pegcat == .) 
*
gen dbaserpre96 = 0 if dbaser ~=.
replace dbaserpre96 = dbaser if year < 1996 
gen dbaserpst95 = 0 if dbaser ~=.
replace dbaserpst95 = dbaser if year > 1995
***************************************************************************************
* Inflation and Growth Variables
**************************************************************************************** 
gen dinfl = inflwdi - inflwdi[_n-1] if code == code[_n-1]
gen g_gdp = ln(rgdp) - ln(rgdp[_n-1])  if code == code[_n-1]
***************************************************************************************
* Other variables
**************************************************************************************** 
gen lownr = ownr[_n-1] if code == code[_n-1]
gen adv1 = adv
replace adv1 = 0 if adv == .
*
******************************************************
*  INTERACTION REGRESSION VARIABLES
******************************************************
*Single Variables
gen ri = dbaser
gen pi = peg
gen si = softpeg
** Interaction of Peg, R*
gen rxp = peg * dbaser
gen rxs = softpeg * dbaser
* Larger values imply greater restrictions on capital flows
*  FOR CHINN ITO
drop mi
gen mi = 1 if triCI == 1
replace mi = 0 if (triCI == 0 | triCI == 2)
gen ci = 1 if triCI == 2
replace ci = 0 if (triCI == 0 | triCI == 1)
** Interaction of K, R*, CHINN ITO
gen rxc = dbaser*ci
gen rxm = dbaser * mi
/** Interaction of K, R*, Peg, CHINN ITO - NOT USED
gen rxcxp = dbaser*ci * peg
gen rxmxp = dbaser * mi * peg
gen rxcxs = dbaser* ci * softpeg 
gen rxmxs = dbaser * mi * softpeg  */
*
* FOR GATES WALLS OPEN for 10 asset categories
gen wi = wall
gen go = 0
replace go = 1 if gatebigsmall == 0 /* Open Gate */
**
gen gi = kcany /* Any Gates that are closed */
gen gib = kcq2 /* Big Gates - c2 category for gates */
gen gis = kcq1 /* Small Gates - q1, but not q2 category for gates */
** Interaction of K, R*, Gates Walls Open
gen rxw = dbaser*wall
gen rxgo = dbaser * go /* Open Gate */
gen rxgi = dbaser * gi /* Any Closed Gate */
gen rxgs = dbaser * gis /* Small Gates, c1 but not c2 */
gen rxgb = dbaser * gib /* Big Gates, c2 category */
/** Interaction of K, R*, Peg, Gates Walls Open - For Table 6 */
gen rxwxp = dbaser * wall * peg
gen rxgoxp = dbaser * go * peg
gen rxgixp = dbaser * gi * peg 
gen rxgsxp = dbaser * gis * peg
gen rxgbxp = dbaser * gib * peg
gen rxwxs = dbaser * wall * softpeg
gen rxgxs = dbaser * gi * softpeg
gen rxgsxs = dbaser * gis * softpeg
gen rxgbxs = dbaser * gib * softpeg
* FOR GATES WALLS OPEN for Money Market & Bonds Only
gen wmbi = wallmb
gen gmbo = 0
replace gmbo = 1 if gatebigsmallmb == 0 /* Open Gate */
**
gen gmbi = mbany /* Any Gates that are closed */
gen gmbib = mbq2 /* Big Gates - c2 category for gates */
gen gmbis = mbq1 /* Small Gates - q1, but not q2 category for gates */
** Interaction of K, R*, Gates Walls Open
gen rxwmb = dbaser*wallmb
gen rxgmbo = dbaser * gmbo /* Open Gate */
gen rxgmbi = dbaser * gmbi /* Any Gates, c1 Category */
gen rxgmbs = dbaser * gmbis /* Small Gates, c1 but not c2 */
gen rxgmbb = dbaser * gmbib /* Big Gates, c2 category */
/** Interaction of K, R*, Peg, Gates Walls Open; 2 Asset (MM or Bonds) K controls */
gen rxwmbxp = dbaser * wallmb * peg
gen rxgmboxp = dbaser * gmbo * peg
gen rxgmbixp = dbaser * gmbi * peg 
gen rxgmbsxp = dbaser * gmbis * peg
gen rxgmbbxp = dbaser * gmbib * peg
gen rxwmbxs = dbaser * wallmb * softpeg
gen rxgmbxs = dbaser * gmbi * softpeg
gen rxgmbsxs = dbaser * gmbis * softpeg
gen rxgmbbxs = dbaser * gmbib * softpeg
*
**
***
***********************************************************************
** TABLE 1:  BASIC STATS
***********************************************************************
***
**
*  Table 1A: Peg Stats for two data sets
***  CHINN ITO, 1973 - 2011
tab pegcat if u19732011 == 1
*** GATES WALLS 1995 - 2011
tab pegcat if u19952011 == 1
* 
* Table 1B:  CHINN ITO STATISTICS
tab  triCI if u19732011 == 1
* Table 1B: GATES WALLS OPEN STATISTICS: 10 Asset Category
tab ogw  if u19952011 == 1
tab gatebigsmall  if u19952011 == 1
/* Not in Table, maybe include: Percentage of obs closed by GWO categories */
sum flowcntrl if wall == 1 & year == 2011 & u19952011 == 1
*list country code flowcntrl if flowcntrl ~= . & year == 2011 & wall == 1 & u19952011 == 1, noobs
sum flowcntrl if open == 1 & year == 2011 & u19952011 == 1
*list country code flowcntrl if flowcntrl ~= . & year == 2011 & open == 1 & u19952011 == 1, noobs
sum flowcntrl if gate == 1 & year == 2011 & u19952011 == 1
*
* Add to Table 1B: GATES WALLS OPEN STATISTICS: Money Market & Bonds Only
tab ogwmb if u19952011 == 1
tab gatebigsmallmb if u19952011 == 1
sum mmbo if year == 2011 & wallmb == 1 & u19952011 == 1
*list country code mmbo if mmbo ~= . & year == 2011 & wallmb == 1 & u19952011 == 1, noobs
sum mmbo if year == 2011 & openmb == 1 & u19952011 == 1
*list country code mmbo if mmbo ~= . & year == 2011 & openmb == 1 & u19952011 == 1, noobs
sum mmbo if year == 2011 & gatemb == 1 & u19952011 == 1
*list country code mmbo if mmbo ~= . & year == 2011 & gatemb == 1 & u19952011 == 1, noobs
*
* TABLE 1C: COMPARISON OF CHINN ITO AND GATES WALLS OPEN - TRINARY
tab ogw triCI if u19952011 == 1
tab gatebigsmall triCI if u19952011 == 1
***
*  REFERENCE COMPARISON
* Countries with Wall/Gate/Open but not in Chinn Ito
list country year triCI ogw gatebigsmall if ogw ~= . & triCI == . & u19952011 == 1
* This shows no countries with Chinn Ito but not in Wall/Gate/Open 
list country year triCI ogw gatebigsmall if ogw == . & triCI ~= . & u19952011 == 1
* 
*  CHINN ITO SWITCHERS
gen dtriCI = triCI - triCI[_n-1] if ifs == ifs[_n-1]
tab dtriCI if u19732011 == 1
*
**
*** 
***********************************************************************
* TABLE 2:  Conventional 2 x 2 RESULTS
* SUBSAMPLES  
* Chinn Ito Index, 1973 - 2011
***********************************************************************
***
**
*
* Not in Table: Full Sample, Chinn Ito  
reg downr dbaser if u19732011 == 1 , cluster(ifs) 
*
*Matrix 1,1: Open (binary Chinn-Ito indicator) Hard Pegs
reg downr dbaser if u19732011 == 1 & triCI == 0 & peg == 1 , cluster(ifs)
*Matrix 1,2: Open (binary Chinn-Ito indicator) Floats (i.e. not Hard Pegs)
reg downr dbaser if u19732011 == 1 & triCI == 0 & peg == 0 , cluster(ifs)
*Matrix 2,1: Closed (binary Chinn-Ito indicator) Hard Pegs
reg downr dbaser if u19732011 == 1 & triCI > 0 & peg == 1 & triCI ~= . , cluster(ifs)
*Matrix 2,2: Closed (binary Chinn-Ito indicator) Floats (i.e. not Hard Pegs)
reg downr dbaser if u19732011 == 1 & triCI > 0 & peg == 0 & triCI ~= ., cluster(ifs)
*
******************************************************
*  INTERACTION REGRESSION for Margins of Table 2
******************************************************
* Peg vs. Non-peg, Closed vs. 2 categories of open
reg downr  ri  pi ci rxp rxc if u19732011 == 1 , cluster(ifs)
* rxc = marginal effect open vs. closed 
* rxp = marginal effect of peg vs. float
*  Not for Table: Values by categories
* Matrix 1,1 dr/dr* for Open peg = ri + rxp
lincom ri + rxp
* Matrix 1,2 dr/dr* for Open non-Peg
lincom ri 
* Matrix 2,1 dr / dr* non-open peg 
lincom ri + rxp + rxc
* Matrix 2,2 dr/dr* for non-open non-peg
lincom ri + rxc
*
             /* APPENDIX TABLE A2 
             2x2 with Year Fixed Effects: 
			 Consider effect of Common Shocks */  
areg downr dbaser if u19732011 == 1 , cluster(ifs) a(year)
*
*Appendix Table 2  1,1: Open (binary Chinn-Ito indicator) Hard Pegs
areg downr dbaser if u19732011 == 1 & triCI == 0 & peg == 1 , cluster(ifs) a(year)
*Appendix Table 2  1,2: Open (binary Chinn-Ito indicator) Floats (i.e. not Hard Pegs)
areg downr dbaser if u19732011 == 1 & triCI == 0 & peg == 0 , cluster(ifs) a(year)
*Appendix Table 2  2,1: Closed (binary Chinn-Ito indicator) Hard Pegs
areg downr dbaser if u19732011 == 1 & triCI > 0 & peg == 1 & triCI ~= . , cluster(ifs) a(year)
*Appendix Table 2  2,2: Closed (binary Chinn-Ito indicator) Floats (i.e. not Hard Pegs)
areg downr dbaser if u19732011 == 1 & triCI > 0 & peg == 0 & triCI ~= ., cluster(ifs) a(year)
*  Marginal columns for Appendix Table A2
* Peg vs. Non-peg, Closed vs. 2 categories of open
areg downr  ri  pi ci rxp rxc if u19732011 == 1 , cluster(ifs) a(year)
* rxc = marginal effect open vs. closed 
* rxp = marginal effect of peg vs. float
*  Not for Table: Values by categories
* Matrix 1,1 dr/dr* for Open peg = ri + rxp
lincom ri + rxp
* Matrix 1,2 dr/dr* for Open non-Peg
lincom ri 
* Matrix 2,1 dr / dr* non-open peg 
lincom ri + rxp + rxc
* Matrix 2,2 dr/dr* for non-open non-peg
lincom ri + rxc
*
**
*** 
***********************************************************************
* TABLE 3: 3 x 3 RESULTS
* SUBSAMPLES  
* Chinn Ito Index, 1973 - 2011
***********************************************************************
***
**
*
*Matrix 1,1: Full Open (trinary Chinn-Ito indicator) Hard Pegs
reg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 2 , cluster(ifs)
*Matrix 1,2: Full Open (trinary Chinn-Ito indicator) Soft Pegs
reg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 1 , cluster(ifs)
*Matrix 1,3: Full Open (trinary Chinn-Ito indicator) Floats
reg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 0 , cluster(ifs)
*Matrix 2,1: Mid-Closed (trinary Chinn-Ito indicator) Hard Pegs
reg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 2 , cluster(ifs)
*Matrix 2,2: Mid-Closed (trinary Chinn-Ito indicator) Soft Pegs
reg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 1 , cluster(ifs)
*Matrix 2,3: Mid-Closed (trinary Chinn-Ito indicator) Floats
reg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 0 , cluster(ifs)
*Matrix 1,3: Full Closed (trinary Chinn-Ito indicator) Hard Pegs
reg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 2 , cluster(ifs)
*Matrix 2,3: Full Closed (trinary Chinn-Ito indicator) Soft Pegs
reg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 1 , cluster(ifs)
*Matrix 3,3: Full Closed (trinary Chinn-Ito indicator) Floats
reg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 0 , cluster(ifs)
*
******************************************************
*  INTERACTION REGRESSION for Margins of Table 3
******************************************************
* Table 3
* 3 x 3 RESULTS Chinn Ito
* Peg vs. Soft Peg vs. Float, 3 categories of open
reg downr ri  pi si ci mi rxs rxp rxc rxm if u19732011 == 1 , cluster(ifs)
* rxm = Mid-open vs. Open with any exchange rate regime
lincom rxm
* rxc = Closed vs. Open with any exchange rate regime
lincom rxc
*dr/dr* difference, Mid-open vs. Closed, any ERR
lincom rxm - rxc
* rxp = marginal effect of peg vs. soft peg on dr/dr* with any K account
lincom rxp - rxs
* rxp = marginal effect of peg vs. float on dr/dr* with any K account
lincom rxp
*dr/dr* difference, Soft peg vs. Float, any K
lincom rxs
/*  Not for table */
  * ri = dr/dr* for float with open K account
  * rxc = marginal effect walls on dr/dr* for any exchange rate regime
  *  rxs = marginal effect of soft peg vs. float on dr/dr* with any K acc't
  * rxp - rxs = Hard peg vs. soft peg with any K acc't.
  * dr/dr* for Open hard peg = ri + rxp
    lincom ri + rxp
  *dr / dr* for Open Soft peg
    lincom ri + rxs
  * dr/dr* for Mid-Open hard peg = ri + rxp
    lincom ri + rxp + rxm
  *dr / dr* for Mid-Open Soft peg
    lincom ri + rxs + rxm
  *dr / dr* for closed hard peg
    lincom ri + rxp + rxc
  *dr / dr* for closed soft peg
    lincom ri + rxs + rxc
  *dr/dr* for closed float
    lincom ri + rxc
  *dr/dr* for Mid-open float
    lincom ri + rxm
	*
             /* APPENDIX TABLE A3
             2x2 with Year Fixed Effects: 
			 Consider effect of Common Shocks */  
*   FOR APPENDIX TABLE A3
** 3x3 with YFE: Consider effect of Common Shocks by using Year Fixed Effects
*Appendix Table 3  1,1: Full Open (trinary Chinn-Ito indicator) Hard Pegs
areg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 2 , cluster(ifs) a(year)
*Appendix Table 3  1,2: Full Open (trinary Chinn-Ito indicator) Soft Pegs
areg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 1 , cluster(ifs) a(year)
*Appendix Table 3  1,3: Full Open (trinary Chinn-Ito indicator) Floats
areg downr dbaser if u19732011 == 1 & triCI == 0 & pegcat == 0 , cluster(ifs) a(year)
*Appendix Table 3  2,1: Mid-Closed (trinary Chinn-Ito indicator) Hard Pegs
areg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 2 , cluster(ifs) a(year)
*Appendix Table 3  2,2: Mid-Closed (trinary Chinn-Ito indicator) Soft Pegs
areg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 1 , cluster(ifs) a(year)
*Appendix Table 3  2,3: Mid-Closed (trinary Chinn-Ito indicator) Floats
areg downr dbaser if u19732011 == 1 & triCI == 1 & pegcat == 0 , cluster(ifs) a(year)
*Appendix Table 3  1,3: Full Closed (trinary Chinn-Ito indicator) Hard Pegs
areg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 2 , cluster(ifs) a(year)
*Appendix Table 3  2,3: Full Closed (trinary Chinn-Ito indicator) Soft Pegs
areg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 1 , cluster(ifs) a(year) 
*Appendix Table 3  3,3: Full Closed (trinary Chinn-Ito indicator) Floats
areg downr dbaser if u19732011 == 1 & triCI == 2 & pegcat == 0 , cluster(ifs) a(year)
    /*  
	    Margins of Table 3
                             */ 
* Peg vs. Soft Peg vs. Float, 3 categories of open
areg downr ri  pi si ci mi rxs rxp rxc rxm if u19732011 == 1 , cluster(ifs) a(year)
* rxm = Mid-open vs. Open with any exchange rate regime
lincom rxm
* rxc = Closed vs. Open with any exchange rate regime
lincom rxc
*dr/dr* difference, Mid-open vs. Closed, any ERR
lincom rxm - rxc
* rxp = marginal effect of peg vs. soft peg on dr/dr* with any K account
lincom rxp - rxs
* rxp = marginal effect of peg vs. float on dr/dr* with any K account
lincom rxp
*dr/dr* difference, Soft peg vs. Float, any K
lincom rxs
/*  Not for table */
  * ri = dr/dr* for float with open K account
  * rxc = marginal effect walls on dr/dr* for any exchange rate regime
  *  rxs = marginal effect of soft peg vs. float on dr/dr* with any K acc't
  * rxp - rxs = Hard peg vs. soft peg with any K acc't.
  * dr/dr* for Open hard peg = ri + rxp
    lincom ri + rxp
  *dr / dr* for Open Soft peg
    lincom ri + rxs
  * dr/dr* for Mid-Open hard peg = ri + rxp
    lincom ri + rxp + rxm
  *dr / dr* for Mid-Open Soft peg
    lincom ri + rxs + rxm
  *dr / dr* for closed hard peg
    lincom ri + rxp + rxc
  *dr / dr* for closed soft peg
    lincom ri + rxs + rxc
  *dr/dr* for closed float
    lincom ri + rxc
  *dr/dr* for Mid-open float
    lincom ri + rxm
*
**

******************************************************
* TABLE 4: SUBSAMPLES BY PEG CHARACTERISTICS
*  CHINN ITO, 1973 - 2011
*  NO SEPARATION BY CAPITAL CONTROL CATEGORIES
******************************************************
* VARIABLES: 
*   pdfull = Duration of Peg Spell (for all obs in that spell) 
*   pdongoing = Years in Current Peg Spell
******************************************************
***
**for last 2 columns of table 4

gen floatlengthcurrent = 0
replace floatlengthcurrent = 1 if peg == 0 & l.peg == 1 & year > 1972
replace floatlengthcurrent = 1 if peg == 0 & l.peg == . & year > 1972
replace floatlengthcurrent = 1 if peg == 0 & base ~=l.base & year > 1972
** note: there are no CU to peg transitions that don't switch base
replace floatlengthcurrent = 1 if peg == 0 & year == 1973
replace floatlengthcurrent = 1 + l.floatlengthcurrent if peg == 0 & l.peg == 0 & base == l.base & year > 1972
sum floatlengthcurrent


gen maxlengthfloat = 0
replace maxlengthfloat = floatlengthcurrent if peg == 0 & year == 2011
replace maxlengthfloat = floatlengthcurrent if peg == 0 & f.peg == 1 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972
replace maxlengthfloat = f.maxlengthfloat if peg == 0 & f.peg == 0 & year > 1972


**
*
*Column I: All Pegs, 1973 - 2011
reg downr dbaser if u19732011 == 1 & peg == 1, cluster(ifs)
*Column II: Long Pegs, 1973 - 2011
reg downr dbaser if u19732011 == 1 & pdfull > 4 & peg == 1, cluster(ifs)
*Column III: Short Pegs, 1973 - 2011
reg downr dbaser if u19732011 == 1 & pdfull < 5 & peg == 1, cluster(ifs)
* old Column IV: Very Short Pegs, 1973 - 2011
** reg downr dbaser if u19732011 == 1 & pdfull < 3 & peg == 1, cluster(ifs)
*Column IV: Later Years of Long Pegs, 1973 - 2011
reg downr dbaser if u19732011 == 1 & pdongoing > 4 & pdfull > 4 & peg == 1, cluster(ifs)
*Column V: Early Years of Pegs, 1973 - 2011
reg downr dbaser if u19732011 == 1 & pdongoing < 5 & peg == 1, cluster(ifs)
* old Column VII: Very Early Years of Pegs, 1973 - 2011
** reg downr dbaser if u19732011 == 1 & pdongoing < 3 & peg == 1, cluster(ifs)
* COlumn VI long non pegs
reg downr dbaser if u19732011 == 1 & peg == 0 & maxlengthfloat >4, cluster(ifs)
* COlumn VII short non pegs
reg downr dbaser if u19732011 == 1 & peg == 0 & maxlengthfloat < 5, cluster(ifs)
*
**
***
************************************************************************
* TABLE 5: GATES WALLS OPEN REGRESSIONS: 
*  Subsamples, with Peg Interaction
*  Table 5A: 10 Categories of Asset Controls  
*  Table 5B: Money Market or Bond Controls
************************************************************************
***
**
*
************************************************************************
* TABLE 5A: GATES WALLS OPEN REGRESSIONS: 10 Categories of Asset Controls
************************************************************************
* Full Open (Open/Gates/Walls)  
reg downr dbaser rxp pi if u19952011 == 1 & open == 1  , cluster(ifs)
lincom dbaser + rxp
* OPEN GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmall == 0 ,  cluster(ifs)
lincom dbaser + rxp
* ANY CLOSED GATES (kcq1 category)  
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmall > 0 & gatebigsmall ~= ., cluster(ifs)
lincom dbaser + rxp
* SMALL GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmall == 1  , cluster(ifs)
lincom dbaser + rxp
* BIG GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmall == 2  , cluster(ifs)
lincom dbaser + rxp
* WALLS  
reg downr dbaser rxp pi if u19952011 == 1 & wall == 1 , cluster(ifs)
lincom dbaser + rxp
*
*****************************************************************************
* TABLE 5B: GATES WALLS OPEN REGRESSIONS: MM or BOND CONTROLS ONLY
*****************************************************************************
* ADD TO TABLE 5, Open/Gates/Walls (CLOSED GATES, BIG OR SMALL), MM, BONDS ONLY
*
* Full Open (Open/Gates/Walls)  
reg downr dbaser rxp pi if u19952011 == 1 & openmb == 1  , cluster(ifs)
lincom dbaser + rxp
* OPEN GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmallmb == 0 ,  cluster(ifs)
lincom dbaser + rxp
* ANY CLOSED GATES (q1 category)  
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmallmb > 0 & gatebigsmallmb ~= ., cluster(ifs)
lincom dbaser + rxp
* SMALL GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmallmb == 1  , cluster(ifs)
lincom dbaser + rxp
* BIG GATES
reg downr dbaser rxp pi if u19952011 == 1 & gatebigsmallmb == 2  , cluster(ifs)
lincom dbaser + rxp
*WALLS  
reg downr dbaser rxp pi if u19952011 == 1 & wallmb == 1 , cluster(ifs)
lincom dbaser + rxp
*
**
*** 
******************************************************
* TABLE 6: INTERACTION REGRESSIONS: 
*  WALLS, GATES (any closed), OPEN
******************************************************
***
**
*
************************************************************************
* TABLE 6A: GATES WALLS OPEN REGRESSIONS: 10 Categories of Asset Controls
************************************************************************
*  3 x 3 OLS RESULTS  Walls, (any closed) Gates, Open 
* Peg vs. Float, Walls vs. Any Closed Gates vs. Open Gates vs. Open
reg downr  ri  pi go gis gib wi rxp rxw rxgo rxgs rxgb rxwxp rxgoxp rxgsxp rxgbxp  if u19952011 == 1  , cluster(ifs)
*********************************************************
*  DIAGONAL COMPARISONS: Peggers v. Non-Peggers for each Capital Control Category
*  Expected sign is positive (peg - nonpeg), coefficient largest & most sig. for open, smallest & leas sig. for walls
* * * * *
* Matrix 1,1 Open 
lincom rxp
* Matrix 2,2 Open Gates 
lincom rxp + rxgoxp 
* Matrix 3,3 Limited Gates 
lincom rxp + rxgsxp 
*Matrix 4,4 Comprehensive Gates 
lincom rxp + rxgbxp 
*Matrix 5,5  Walls
lincom rxp + rxwxp
*********************************************************
*  UPPER DIAGONAL COMPARISONS: For Peggers
* Expected sing is positive because more open - less open
* * * * *
* Matrix 1,2 Open vs. Open Gates
lincom -rxgo - rxgoxp
* Matrix 1,3 Open vs. Limited Gates
lincom -rxgs - rxgsxp
* Matrix 1,4 Open vs. Comprehensive Gates
lincom -rxgb - rxgbxp
* Matrix 1,5 Open vs. Walls
lincom - rxw - rxwxp
* Matrix 2,3 Open Gates vs. Limited Gates
lincom rxgo - rxgs + rxgoxp - rxgsxp
* Matrix 2,4 Open Gates vs. Comprehensive Gates
lincom rxgo - rxgb + rxgoxp - rxgbxp
* Matrix 2,5 Open Gates vs. Walls
lincom rxgo - rxw + rxgoxp - rxwxp
* Matrix 3,4 Limited Gates vs. Comprehensive Gates
lincom rxgs - rxgb + rxgsxp - rxgbxp
* Matrix 3,5 Limited Gates vs. Walls
lincom rxgs - rxw + rxgsxp - rxwxp
*Matrix 4,5 Comprehensive Gates vs. Walls
lincom rxgb - rxw + rxgbxp - rxwxp
*********************************************************
*  LOWER DIAGONAL COMPARISONS: For non-peggers (float or soft peg)
* Expected sing is positive because more open - less open
* * * * *
* Matrix 2,1 Open vs. Open Gates
lincom -rxgo
* Matrix 3,1 Open vs. Limited Gates
lincom -rxgs
* Matrix 4,1 Open vs. Comprehensive Gates
lincom -rxgb
* Matrix 5,1 Open vs. Walls
lincom -rxw
* Matrix 3,2 Open Gates vs. Limited Gates
lincom rxgo - rxgs
* Matrix 4,2 Open Gates vs. Comprehensive Gates
lincom rxgo - rxgb
* Matrix 5,2 Open Gates vs. Walls
lincom rxgo - rxw
* Matrix 4,3 Limited Gates vs. Comprehensive Gates
lincom rxgs - rxgb
* Matrix 5,3 Limited Gates vs. Walls
lincom rxgs - rxw
*Matrix 5,4 Comprehensive Gates vs. Walls
lincom rxgb - rxw
     /*  dr/dr*  NOT FOR TABLE: COEFFICIENTS */
     * HARD PEG: Open  
     lincom ri + rxp
     * HARD PEG: OPEN Gate  
     lincom ri + rxp + rxgo + rxgoxp
	  * HARD PEG: Limited Gate 
     lincom ri + rxp + rxgs + rxgsxp
     * HARD PEG: Comprehensive Gate  
     lincom ri + rxp + rxgb + rxgbxp
     * HARD PEG: Wall  
     lincom ri + rxp + rxw + rxwxp
     * FLOAT: Open  
     lincom ri
     * FLOAT: Open Gate  
     lincom ri + rxgo
	 * FLOAT: Limited Gate  
     lincom ri + rxgs
     * FLOAT: Comprehensive Gate  
     lincom ri + rxgb
     * FLOAT: Wall  
     lincom ri + rxw
**********************************************************************
************************************************************************
* NOT USED: TABLE 6B: GATES WALLS OPEN REGRESSIONS: 4 Categories of Asset Controls
************************************************************************
*  3 x 3 OLS RESULTS  Walls, (any closed) Gates, Open 
* Peg vs. Float, Walls vs. Any Closed Gates vs. Open Gates vs. Open
reg downr  ri  pi gmbo gmbis gmbib wmbi rxp rxwmb rxgo rxgmbs rxgmbb rxwmbxp rxgmboxp rxgmbsxp rxgmbbxp  if u19952011 == 1  , cluster(ifs)
*********************************************************
*  DIAGONAL COMPARISONS: Peggers v. Non-Peggers for each Capital Control Category
*  Expected sign is positive (peg - nonpeg), coefficient largest & most sig. for open, smallest & leas sig. for walls
* * * * *
* Matrix 1,1 Open 
lincom rxp
* Matrix 2,2 Open Gates 
lincom rxp + rxgmboxp 
* Matrix 3,3 Limited Gates 
lincom rxp + rxgmbsxp 
*Matrix 4,4 Comprehensive Gates 
lincom rxp + rxgmbbxp 
*Matrix 5,5  Walls
lincom rxp + rxwmbxp
*********************************************************
*  UPPER DIAGONAL COMPARISONS: For Peggers
* Expected sing is positive because more open - less open
* * * * *
* Matrix 1,2 Open vs. Open Gates
lincom -rxgmbo - rxgmboxp
* Matrix 1,3 Open vs. Limited Gates
lincom -rxgmbs - rxgmbsxp
* Matrix 1,4 Open vs. Comprehensive Gates
lincom -rxgmbb - rxgmbbxp
* Matrix 1,5 Open vs. Walls
lincom - rxwmb - rxwmbxp
* Matrix 2,3 Open Gates vs. Limited Gates
lincom rxgmbo - rxgmbs + rxgmboxp - rxgmbsxp
* Matrix 2,4 Open Gates vs. Comprehensive Gates
lincom rxgmbo - rxgmbb + rxgmboxp - rxgmbbxp
* Matrix 2,5 Open Gates vs. Walls
lincom rxgmbo - rxwmb + rxgmboxp - rxwmbxp
* Matrix 3,4 Limited Gates vs. Comprehensive Gates
lincom rxgmbs - rxgmbb + rxgmbsxp - rxgmbbxp
* Matrix 3,5 Limited Gates vs. Walls
lincom rxgmbs - rxwmb + rxgmbsxp - rxwmbxp
*Matrix 4,5 Comprehensive Gates vs. Walls
lincom rxgmbb - rxwmb + rxgmbbxp - rxwmbxp
*********************************************************
*  LOWER DIAGONAL COMPARISONS: For non-peggers (float or soft peg)
* Expected sing is positive because more open - less open
* * * * *
* Matrix 2,1 Open vs. Open Gates
lincom -rxgmbo
* Matrix 3,1 Open vs. Limited Gates
lincom -rxgmbs
* Matrix 4,1 Open vs. Comprehensive Gates
lincom -rxgmbb
* Matrix 5,1 Open vs. Walls
lincom -rxwmb
* Matrix 3,2 Open Gates vs. Limited Gates
lincom rxgmbo - rxgmbs
* Matrix 4,2 Open Gates vs. Comprehensive Gates
lincom rxgmbo - rxgmbb
* Matrix 5,2 Open Gates vs. Walls
lincom rxgmbo - rxwmb
* Matrix 4,3 Limited Gates vs. Comprehensive Gates
lincom rxgmbs - rxgmbb
* Matrix 5,3 Limited Gates vs. Walls
lincom rxgmbs - rxwmb
*Matrix 5,4 Comprehensive Gates vs. Walls
lincom rxgmbb - rxwmb
     /*  dr/dr*  NOT FOR TABLE: COEFFICIENTS */
     * HARD PEG: Open  
     lincom ri + rxp
     * HARD PEG: OPEN Gate  
     lincom ri + rxp + rxgmbo + rxgmboxp
	  * HARD PEG: Limited Gate 
     lincom ri + rxp + rxgmbs + rxgmbsxp
     * HARD PEG: Comprehensive Gate  
     lincom ri + rxp + rxgmbb + rxgmbbxp
     * HARD PEG: Wall  
     lincom ri + rxp + rxwmb + rxwmbxp
     * FLOAT: Open  
     lincom ri
     * FLOAT: Open Gate  
     lincom ri + rxgmbo
	 * FLOAT: Limited Gate  
     lincom ri + rxgmbs
     * FLOAT: Comprehensive Gate  
     lincom ri + rxgmbb
     * FLOAT: Wall  
     lincom ri + rxwmb
**********************************************************************
*
**********************************************************************
*  AUTONOMY FOR WHAT?  TABLE 7.  SUBSAMPLES
*  
*****************************
*** DROPPING EXTREME VALUES (cutting off 1% tails) FOR INFLATION, GDP GROWTH
** first done for lagged, but also a trim for current which is used in the later tables
* Inflation and Growth Variables
*gen dinfl = (inflwdi - inflwdi[_n-1])/100 if code == code[_n-1]
gen ldinfl = dinfl[_n-1] if code == code[_n-1]
*gen g_gdp = ln(rgdp) - ln(rgdp[_n-1])  if code == code[_n-1]
gen lggdp = g_gdp[_n-1] if code == code[_n-1]
*
gen trim19732011 = u19732011
gen trim19952011 = u19952011
sum ldinfl if u19732011 == 1, detail
replace trim19732011 = 0 if (ldinfl < r(p1) | ldinfl > r(p99))
sum lggdp if u19732011 == 1, detail
replace trim19732011 = 0 if (lggdp < r(p1) | lggdp > r(p99))
sum lggdp if trim19732011 == 1
sum ldinfl if u19952011 == 1, detail
replace trim19952011 = 0 if (ldinfl < r(p1) | ldinfl > r(p99))
sum lggdp if u19952011 == 1, detail
replace trim19952011 = 0 if (lggdp < r(p1) | lggdp > r(p99))
sum lggdp ldinfl if trim19952011 == 1, detail

gen trimc19732011 = u19732011
sum dinfl if u19732011 == 1, detail
replace trimc19732011 = 0 if (dinfl < r(p1) | dinfl > r(p99))
sum g_gdp if u19732011 == 1, detail
replace trimc19732011 = 0 if (g_gdp < r(p1) | g_gdp > r(p99))
sum g_gdp if trimc19732011 == 1




*\************** table 7

reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & adv1 == 1 & triCI <2 & pegcat == 2  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("peg adv lag") replace
test ldinfl lggdp 


reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & adv1 == 1 & triCI <2 & pegcat == 1  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("sftpeg adv lag") append
test ldinfl lggdp 

reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & adv1 == 1 & triCI <2 & pegcat == 0  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("flt adv lag") append
test ldinfl lggdp 

reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & eme == 1 & triCI <2 & pegcat == 2  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("peg eme lag") append
test ldinfl lggdp 


reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & eme == 1 & triCI <2 & pegcat == 1  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("sftpeg eme lag") append
test ldinfl lggdp 

reg downr dbaser  ldinfl lggdp if trim19732011 == 1 & eme == 1 & triCI <2 & pegcat == 0  & year > 1989 , cluster(ifs)
* outreg2 dbaser ldinfl lggdp using tabletable7check , se nolabel noparen bdec(3) 10pct  ctitle("flt eme lag") append
test ldinfl lggdp 

********************
**************
******************  Table 8, robustness checks


gen rsrvGDP = (resexclgold/GDPcurdol)
gen dr_rsrv = ri * rsrvGDP
*  DUMMY VARIBLE FOR Reserves/GDP in 75th or higher percentile\
sum rsrvGDP if u19732011 == 1, detail
gen vci75 = r(p75)
gen vcihigh = 0 if u19732011 == 1
replace vcihigh = 1 if rsrvGDP > vci75 & u19732011 == 1 
sum rsrvGDP if u19952011 == 1, detail
gen vg75 = r(p75)
gen vghigh = 0 if u19952011 == 1
replace vghigh = 1 if rsrvGDP > vg75 & u19952011 == 1 
gen rxvg = dbaser*vghigh
gen rxvci = dbaser*vcihigh
gen rxvcixm = ri*vcihigh*mi
gen rxvcixp = ri*vcihigh*pi
gen rxvgxp = ri*vghigh*pi
gen rxvgxg = ri * vghigh * gi
gen dr_vcihigh = ri * vcihigh
gen dr_vghigh = ri * vghigh
*
gen vcihighdbaser = vcihigh*dbaser
gen pegdbaser = peg*dbaser
gen adv1dbaser = adv1*dbaser
gen softpegdbaser = softpeg*dbaser

gen triCIopendum = 0 if triCI ~=.
gen triCImiddum = 0 if triCI ~=.
replace triCIopendum = 1 if triCI == 0
replace triCImiddum = 1 if triCI == 1
gen triCIopendumdbaser = triCIopendum*dbaser
gen triCImiddumdbaser = triCImiddum*dbaser

**** 

reg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  peg softpeg triCIopendum triCImiddum if u19732011 == 1 , cluster(ifs)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser peg softpeg triCIopendum triCImiddum using appendix4a2, se nolabel noparen bdec(3) 10pct  ctitle("full") replace
reg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser adv1dbaser vcihighdbaser peg softpeg triCIopendum triCImiddum adv1 vcihigh if u19732011 == 1 , cluster(ifs)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser adv1dbaser vcihighdbaser peg softpeg triCIopendum triCImiddum adv1 vcihigh using appendix4a2, se nolabel noparen bdec(3) 10pct  ctitle("full") append
reg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  dinfl g_gdp peg softpeg triCIopendum triCImiddum if trim19732011 == 1 , cluster(ifs)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser dinfl g_gdp peg softpeg triCIopendum triCImiddum using appendix4a2, se nolabel noparen bdec(3) 10pct  ctitle("full") append
reg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  ldinfl lggdp peg softpeg triCIopendum triCImiddum if trim19732011 == 1 , cluster(ifs)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser ldinfl lggdp peg softpeg triCIopendum triCImiddum using appendix4a2, se nolabel noparen bdec(3) 10pct  ctitle("full") append
areg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  peg softpeg triCIopendum triCImiddum  if u19732011 == 1 , cluster(ifs) a(year)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  peg softpeg triCIopendum triCImiddum using appendix4a2 , se nolabel noparen bdec(3) 10pct  ctitle("full YFE") append
areg downr dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser  ldinfl lggdp adv1dbaser vcihighdbaser peg softpeg triCIopendum adv1 vcihigh triCImiddum  if trim19732011 == 1 , cluster(ifs) a(year)
* outreg2 dbaser pegdbaser softpegdbaser triCIopendumdbaser triCImiddumdbaser ldinfl lggdp adv1dbaser vcihighdbaser peg softpeg triCIopendum triCImiddum adv1 vcihigh using appendix4a2, se nolabel noparen bdec(3) 10pct  ctitle("full YFE") append




























