*Data construction
*Construction of 'ihdsdistrict' data

clear
clear matrix
clear mata
set maxvar 12000


use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

sort HHBASE2 year

replace COTOTAL= COTOTAL*DEFLATOR if year==1
replace WKEARN = WKEARN*DEFLATOR if year==1
replace WSEARN = WSEARN*DEFLATOR if year==1
replace NF5 = NF5*DEFLATOR if year==1
replace WS10 = WS10*DEFLATOR if year==1
replace amount_borrowed= amount_borrowed*DEFLATOR if year==1
replace INCOME= INCOME*DEFLATOR if year==1

winsor2 INCOME, replace cut(5 95) trim
winsor2 WSEARN, cuts(1 99) s(_w1)
*winsor2 COTOTAL, replace cut(5 95)
*winsor2 cons1, replace cut(5 95)

winsor2 COTOTAL, cuts (1 99) s(_w1) 
  winsor2 COTOTAL, cuts (10 90) s(_w10) 
  winsor2 COTOTAL, cuts (5 95) s(_w5) 

winsor2 food_con, replace cut(5 95)
winsor2 NF5, replace cut(10 90)
winsor2 amount_borrowed, replace cut(5 95)
winsor2 WKHOURS, replace cut(1 99) trim
winsor2 WS10 , replace cut(10 90) trim
winsor2 interest_on_loan , replace cut(1 99) trim
winsor2 WKDAYS , replace cut(1 99) trim
winsor2 b_i, replace cut(10 90) 

 gen ln_ahce = ln(COTOTAL)
gen ln_fc = ln(food_con)
gen ln_wd = ln(WKDAYS)
gen ln_we = ln(WKEARN)
gen ln_wr = ln(WS10)
gen ln_bi = ln(NF5)
gen ln_ab = ln(amount_borrowed)
gen lnbi= ln(b_i)
gen linc= ln(INCOME)
gen ln_ho = ln(household_owestoothers)
gen lnb = ln(b_i)
gen lahce = l.ln_ahce
gen lfc = l.ln_fc

 *gen linc = l.ln_income*b_list_0609_legal
 gen lcons = l.ln_ahce*b_list_0609_legal
 gen lfcons = l.ln_fc*b_list_0609_legal
 *gen linr = l.DB2E*b_list_0609_legal
 gen ln_owe = ln(amount_borrowed)
 gen lowe = l.ln_owe*b_list_0609_legal
 gen low = l.ln_owe
 gen lfu2 = l.FU2*b_list_0609_legal
 gen lbank = l.bank*b_list_0609_legal
 gen lass = l.ASSETS2005*b_list_0609_legal
 gen la5 = l.ASSETS5*b_list_0609_legal
 gen li5 = l.INCOME5*b_list_0609_legal
 gen lc5 = l.COTOTAL*b_list_0609_legal
 gen lmv = l.CGMOTORV*b_list_0609_legal
 gen lp = l.POOR*b_list_0609_legal
 gen lwkh = l.WSHOURS*b_list_0609_legal
 gen ln_nf = ln(NF3)
 gen lnf = l.ln_nf*b_list_0609_legal
 gen lnf1 = l.ln_nf
 *gen ln_nf1 = l.ln_nf*b_list_0609_legal
 gen nhours = l.NFHOURS*b_list_0609_legal
 replace WKEARNPLUS = WKEARNPLUS*DEFLATOR if year==1
 replace NF3 = NF3*DEFLATOR if year==1
 winsor2 NF3, replace cut(5 95) 

** Bookmark 2

 egen discon = mean(COTOTAL), by (DISTRICT year)
 egen dpoor = mean(POOR), by (DISTRICT year)
 gen ldiscon= l.discon
 gen gdiscon = d.discon
  egen dincome = mean(INCOME), by (DISTRICT year)
 gen ldincome= l.dincome
  egen dassets = mean(ASSETS2005), by (DISTRICT year)
 gen ldassets= l.dassets
   egen dfood = mean(food_con), by (DISTRICT year)
 gen ldfood= l.dfood
   egen dbank = mean(bank), by (DISTRICT year)
 gen ldbank= l.dbank
 *gen ln_we = ln(WKEARN)
  egen dworke = mean(WSEARN), by (DISTRICT year)
  gen ldworke = l.WSEARN
  *drop dearn 
  egen dearn = mean(WKEARNPLUS), by (DISTRICT year)
  gen ldearn= l.dearn
  egen dbor = mean(amount_borrowed), by (DISTRICT year)
  gen lbor= l.dbor
 egen dnf3 = mean(NF3), by (DISTRICT year)
 gen ldnf3 = l.dnf3
 gen lint = l.interest_on_loan
  gen lpoor = l.POOR
  gen lwh = l.WKHOURS
  gen lwd = l.WKDAYS
  drop ln_we
  gen ln_we = ln(WKEARNPLUS)
  gen lnwe = l.ln_we*b_list_0609_legal
  gen lwe = l.ln_we

 
 bys b_list_0609_legal: sum discon dfood dearn dincome dbank dbor interest_on_loan dpoor if year==0
 bys b_list_0609_legal: sum discon dfood dearn dincome dbank dbor dpoor if year==1
 

*** Collapse at district level
 
/* 
ssc install unique
ssc install ineqdeco
ssc install poverty
ssc install povdeco
*Install inequal and rspread 
h egen_inequal
*Then install egen_inequal manually by clicking on install */

egen gini_reg = gini(COTOTAL), by(DISTRICT year) weight(WT2012)
egen theil = theil(COTOTAL), by(DISTRICT year) weight(WT2012)
egen theil3 = theil(COTOTAL_w10), by(DISTRICT year) weight(WT2012)
egen gini1 = gini(cons1), by(DISTRICT year) weight(WT2012)
egen gini_reg1 = gini(COTOTAL_w1), by(DISTRICT year) 
egen gini_reg2 = gini(COTOTAL_w5), by(DISTRICT year) weight(WT2012)
egen gini_regr = gini(COTOTAL_w5) if URBAN==0, by(DISTRICT year) weight(WT2012)
egen gini_regu = gini(COTOTAL_w5) if URBAN==1, by(DISTRICT year) weight(WT2012)
egen gini_reg3 = gini(COTOTAL_w10), by(DISTRICT year) weight(WT2012)

egen gini_earn = gini(WSEARN), by(DISTRICT year) weight(WT2012)

egen gini_school = gini(CO35_36), by(DISTRICT year) weight(WT2012)

egen gini_assets = gini(ASSETS2005), by(DISTRICT year) weight(WT2012)

egen inbank = gini(bank1), by(DISTRICT year) weight(WT2012)

gen ln_pop = ln(c_dispop)
gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)

recode WKNONAG (0=0) (1=0) (2=0) (3=1) (4=1)
recode WKSALARY (0=0) (1=0) (2=0) (3=1) (4=1)
recode WKANY (0=0) (1=0) (2=0) (3=1) (4=1)
recode WKANYPLUS (0=0) (1=0) (2=0) (3=1) (4=1)
recode WKAGLAB (0=0) (1=0) (2=0) (3=1) (4=1)


recode confidence_state (1=1) (2=0) (3=0)

recode confidence_politicians (1=1) (2=0) (3=0)

rename CI6 confidence_local
recode confidence_local (1=1) (2=0) (3=0)

recode confidence_in_banks (1=1) (2=0) (3=0)

sort HHBASE2 year
gen lgini = l.gini_reg
gen lgini1 = l.gini_reg1
gen lgini2 = l.gini_reg2
gen lginir= l.gini_regr
gen lginiu= l.gini_regu

gen lgini3 = l.gini_reg3
gen lginia = l.gini_assets
gen ltheil = l.theil
gen ltheil3 = l.theil3
gen lg1 = l.gini1
gen lng = l.WKNONAG
gen lws = l.WKSALARY
gen lwag = l.WKAGLAB
gen lwa = l.WKANY
gen din = d.gini_reg 
gen din1 = d.gini_reg1
gen din2 = d.gini_reg2
gen din3 = d.gini_reg3
gen lngini = ln(gini_reg)
gen lntheil = ln(theil)
gen lntheil3 = ln(theil3)
gen lngini3 = ln(gini_reg3)
gen lnginip = ln(gini1)



gen forwardcaste=1 if GROUPS6==2
replace forwardcaste=0 if forwardcaste==.


*Final model: adaptive

lasso linear INCOME i.religion forwardcaste HQFLOOR WATER FU1 HHEDUC HHLITERATE FM1 NF1 CG1 CG4 CGVEHICLE CG5 CG6 CG7 CG8 CGMOTORV CG9 CGTV CG10 CG11 CGCOOLING CG12 CG13 CG14 CG15 CG16 CG17 CG18 CG19 own_car CG22 CG23 CG24 CG26 CG28 CG29 AN1 if year==0, selection(adaptive)

predict pincome1
sum pincome1 if year==1
cvplot, minmax

* Variable generation

gen cons = COTOTAL/household_size

gen lnexp1=log( CO35_36)
winsor2 lnexp1, cuts (10 90) s(_w10)

gen property=1 if DB9A==1|DB9B==1
replace property=0 if property==.
replace property=. if DB9A==.
replace property=. if DB9B==.

winsor2 NF3, cuts (5 95) s(_w5)

gen ins=1 if IN15A==1|IN15B==1
replace ins=0 if ins==. & IN15A!=. & IN15B!=.

tab purpose_of_loan
gen unproductive=1 if purpose_of_loan==3| purpose_of_loan==6| purpose_of_loan==11
replace unproductive=0 if unproductive==. & purpose_of_loan!=.

gen productive=1 if purpose_of_loan==1| purpose_of_loan==2| purpose_of_loan==4| purpose_of_loan==5| purpose_of_loan==7| purpose_of_loan==10| purpose_of_loan==8
replace productive=0 if productive==. & purpose_of_loan!=.

sort HHBASE2 year

bys year: summ pincome1
replace pincome1= pincome1*DEFLATOR if year==1

 egen gini_p = gini(pincome1), by(DISTRICT year) weight(WT2012)

 
  collapse (mean) DB9D IN15A DB9C  gini_p  confidence_state  confidence_politicians confidence_local DB1A gini_assets gini_school gini_earn theil theil3 gini1 cons1 ln_pop ln_open5 gini_reg  gini_reg1 gini_reg2 gini_reg3 ln_we lnwe lwe POOR p2 ln_ahce ldassets COTOTAL MM10 COTOTAL_w1 MGYEAR1 MGYEAR5 MG1 COTOTAL_w5 COTOTAL_w10 bank1 lass ASSETS2005 food_con amount_borrowed bank WKEARN WKEARNPLUS NF3 c_dispop  lp lpoor lwag mof6_func_open_bnorrb_total_1997 b_ratio_dist_ex b_list_0609_legal ldiscon ldfood ldearn ldbank ldnf3  INCOME ldincome lbor mof6_func_open_bnorrb_total_2005 c_statepop interest_on_loan lint WSEARN WKHOURS lwh WKDAYS lwd HHEDUC com_poor lcons lahce lfcons lfc ln_fc ln_owe lowe low lnf ln_nf lnf1 WKNONAG WKSALARY WKANY WKANYPLUS WKAGLAB CO35_36 HHLITERATE DB9E inbank confidence_in_banks household_size  ln_c_income gini_regr gini_regu lginir lginiu INCREMIT, by (DISTRICT STATEID year)
 

 xtset DISTRICT year
gen lgini = l.gini_reg
gen lgini1 = l.gini_reg1
gen lgini2 = l.gini_reg2
gen lgini3 = l.gini_reg3
gen lginia = l.gini_assets
gen ltheil = l.theil
gen ltheil3 = l.theil3
gen lg1 = l.gini1
gen lng = l.WKNONAG
gen lws = l.WKSALARY
gen lwa = l.WKANY
gen din = d.gini_reg 
gen din1 = d.gini_reg1
gen din2 = d.gini_reg2
gen din3 = d.gini_reg3
gen dtheil = d.theil
gen dtheil3 = d.theil3
gen lngini = ln(gini_reg)
gen lntheil = ln(theil)
gen lntheil3 = ln(theil3)
gen lngini3 = ln(gini_reg3)
gen lnginip = ln(gini1)
gen lnge = l.gini_earn
gen ln_open97 = ln( mof6_func_open_bnorrb_total_1997)
gen lbank = l.bank
gen lnge1 = ln(gini_earn)
gen lwke= l.WKEARN
gen dge = d.gini_earn
gen ln_wk = ln(WKEARN)
winsor2 WKEARN, cuts (5 95) s(_w5)
winsor2 WKEARN, cuts (10 90) s(_w10)
  sort DISTRICT year
gen dng = d.WKNONAG
gen dag = d.WKAGLAB


==
 



*save "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", replace



**#Construction of ihdsbank_perm data

clear
clear mata
clear matrix
set maxvar 12000

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

*keep GROUPS6 INCOME religion HQFLOOR WATER FU1 HHEDUC HHLITERATE FM1 NF1 CG1 CG4 CGVEHICLE CG5 CG6 CG7 CG8 CGMOTORV CG9 CGTV CG10 CG11 CGCOOLING CG12 CG13 CG14 CG15 CG16 CG17 CG18 CG19 own_car CG22 CG23 CG24 CG26 CG28 CG29 AN1 year 


gen forwardcaste=1 if GROUPS6==2
replace forwardcaste=0 if forwardcaste==.


*Table A1
lasso linear INCOME i.religion forwardcaste HQFLOOR WATER FU1 HHEDUC HHLITERATE FM1 NF1 CG1 CG4 CGVEHICLE CG5 CG6 CG7 CG8 CGMOTORV CG9 CGTV CG10 CG11 CGCOOLING CG12 CG13 CG14 CG15 CG16 CG17 CG18 CG19 own_car CG22 CG23 CG24 CG26 CG28 CG29 AN1 if year==0, selection(adaptive)

predict pincome1
sum pincome1 if year==1

*Figure A2:
cvplot, minmax

*Variable generation
gen cons = COTOTAL/household_size

gen lnexp1=log( CO35_36)
winsor2 lnexp1, cuts (10 90) s(_w10)

gen property=1 if DB9A==1|DB9B==1
replace property=0 if property==.
replace property=. if DB9A==.
replace property=. if DB9B==.

winsor2 NF3, cuts (5 95) s(_w5)

gen ins=1 if IN15A==1|IN15B==1
replace ins=0 if ins==. & IN15A!=. & IN15B!=.

tab purpose_of_loan
gen unproductive=1 if purpose_of_loan==3| purpose_of_loan==6| purpose_of_loan==11
replace unproductive=0 if unproductive==. & purpose_of_loan!=.

gen productive=1 if purpose_of_loan==1| purpose_of_loan==2| purpose_of_loan==4| purpose_of_loan==5| purpose_of_loan==7| purpose_of_loan==10| purpose_of_loan==8
replace productive=0 if productive==. & purpose_of_loan!=.

sort HHBASE2 year
gen ddist=d.bank_invillage

bys year: summ pincome1
replace pincome1= pincome1*DEFLATOR if year==1

 egen gini_reg = gini(pincome1), by(DISTRICT year) weight(WT2012)
  winsor2 pincome1, cuts (10 90) s(_w10)
    winsor2 COTOTAL, cuts (10 90) s(_w10)

  egen gini_reg10 = gini(pincome1_w10), by(DISTRICT year) weight(WT2012)
 gen lng = ln(gini_reg)


** Middle Class Analysis

xtile INCOME3=INCOME, n(3)
replace INCOME3=. if year==0

gen lnpop = ln(c_dispop)
gen ln1997 = ln(mof6_func_open_bnorrb_total_1997)

replace WKEARNPLUS=WKEARNPLUS*DEFLATOR if year==1
gen ln_we = ln(WKEARNPLUS)
winsor2 ln_we, cuts(1 99) s(_w1)
gen ln_perm = ln(pincome1_w10)
gen ln_cons = ln(COTOTAL_w10)
gen ln_earn = ln( INCWS )

recode WKNONAG (0=0) (1=0) (2=1) (3=1) (4=1)
recode WKSALARY (0=0) (1=0) (2=1) (3=1) (4=1)
recode WKBUSINESS (0=0) (1=0) (2=1) (3=1) (4=1)


bys INCOME3: summ ln_perm if b_list_0609_legal==0 & year==1
bys INCOME3: summ ln_cons if b_list_0609_legal==0 & year==1



bys b_list_0609_legal: summ ln_perm if INCOME3==1 & year==0
bys INCOME3: summ ln_cons if b_list_0609_legal==0 & year==1


bys b_list_0609_legal: summ ln_perm if INCOME3==1 & year==0
bys INCOME3: summ ln_cons if b_list_0609_legal==0 & year==1


**************
*Figure 3
**************
	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==1, c(0)  covs(c_dispop ln1997) p(1)
	   
	   	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==2, c(0)  covs(c_dispop ln1997) p(1)
		   
		   	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==3, c(0)  covs(c_dispop ln1997) p(1)
   
	  	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==1, c(0)  covs(c_dispop ln1997) p(1)
	   
	   	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==2, c(0)  covs(c_dispop ln1997) p(1)
		   
		   	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==3, c(0)  covs(c_dispop ln1997) p(1)
 

 **************
*Figure A10

rdrobust ln_perm b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

estimate store s1


rdrobust ln_perm  b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
estimate store s2


rdrobust ln_perm  b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s3


rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s4

rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s5

rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s6


coefplot s1 s2 s3, bylabel("Per Inc", group(1)) || s4 s5 s6, bylabel("Cons", group(2)) ||, ///
        xline(0) ci(90) drop(_cons) yline(0) bycoefs byopts(yrescale) ///
        vertical group(1 2 = "Bank Presence and Household Well-being Outcomes", nogap) ylabel(0, add)

****************

*******************
*** Levels
*******************

rdrobust COTOTAL_w10 b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

estimate store s1


rdrobust COTOTAL_w10  b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
estimate store s2


rdrobust COTOTAL_w10  b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s3


rdrobust pincome1_w10 b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s4

rdrobust pincome1_w10 b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s5

rdrobust pincome1_w10 b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s6


rdrobust WKEARNPLUS b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s7

rdrobust WKEARNPLUS b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s8

rdrobust WKEARNPLUS b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

estimate store s9


coefplot s1 s2 s3, bylabel("Consumption", group(1)) || s4 s5 s6, bylabel("Predicted Income", group(2)) || s7 s8 s9, bylabel("Earnings", group(2)) ||, ///
        xline(0) ci(90) drop(_cons) yline(0) bycoefs byopts(yrescale) ///
        vertical group(1 2 3= "Bank Presence and Household Well-being Outcomes", nogap) ylabel(0, add)


******************************
*Collapse at district level

collapse (mean) gini_reg lng  pincome1 POOR ln_ahce  COTOTAL ASSETS2005 WKEARNPLUS NF3 c_dispop mof6_func_open_bnorrb_total_1997 b_ratio_dist_ex b_list_0609_legal INCOME  mof6_func_open_bnorrb_total_2005 c_statepop interest_on_loan HHEDUC com_poor c_2006_q1_inv gini_reg10 (max) REGION, by (DISTRICT STATEID year)
 
 
winsor2 pincome1, cuts (1 99) s(_w1)
winsor2 pincome1, cuts (10 90) s(_w10)

xtset DISTRICT year
gen lp = l.pincome1
gen lp2 = pincome1 - lp
gen dpw10 = d.pincome1_w10
gen lpw10 = l.pincome1_w10

gen llct = l.ln_ahce*b_list_0609_legal
gen ln_perm = ln(pincome1_w10)
gen llpm = l.ln_perm*b_list_0609_legal
gen lcp = l.com_poor
gen ldassets = l.ASSETS2005
gen lhe = l.HHEDUC
gen gperm =  (ln(pincome1_w10) - ln(L.pincome1_w10))

**** CONVERGENCE
sort DISTRICT year

summarize pincome1 if year == 0, detail
local median_income = r(p50)

gen D = .
replace D = (pincome1 > `median_income') if year == 0

bysort DISTRICT (year): replace D = D[_n-1] if year == 1 & D[_n-1] != .

label variable D "1 if initial income/consumption > median in year 0, 0 otherwise"

tab D year

gen gcons = .
bysort DISTRICT (year): replace gcons = ln_ahce[_n] - ln_ahce[_n-1] if year == 1


save "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final", replace
	

	
	
	
**# NSS
 use "C:\Users\sedaia\Downloads\nss_mof.dta", clear
 
 gen ln_pop = ln(c_dispop)
 
ssc install unique
winsor2 mpce30, cuts (5 95) s(_w5)
winsor2 mpce30, cuts (15 85) s(_w10)
egen gini_reg = gini(mpce30_w10), by(DISTRICT year)
egen gini_reg2 = gini(mpce30), by(DISTRICT year) 
 
egen theil = theil(mpce30_w10), by(DISTRICT year) 
gen lntheil = ln(theil)

tab a_region, gen (r)
collapse (mean) theil lntheil gini_reg2 mpce30 mpce30_w5 mpce30_w10 gini_reg b_ratio_dist_ex b_list_0609_legal mof6_func_open_bnorrb_total_2005 mof6_func_open_bnorrb_total_1997 c_dispop c_2006_q1 c_2006_q1_inv c_statepop hhsize r1 r2 r3 r4 r5 r6 , by (DISTRICT STATEID year)

gen ln_pop = ln(c_dispop)
gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)
gen ln_open97 = ln(mof6_func_open_bnorrb_total_1997)
xtset DISTRICT year

	
bys DISTRICT: gen nnyear=[_N]
keep if nnyear==3

xtset DISTRICT year
sort DISTRICT year

gen lmp3 = l.mpce30
gen lmp2 = l.mpce30_w5
gen lng = ln(gini_reg)
gen lmpc = ln(mpce30_w10)
gen lmpce = ln(mpce30)


