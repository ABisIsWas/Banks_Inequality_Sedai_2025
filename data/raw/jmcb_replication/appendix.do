*Appendix


**#Table A1:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

gen forwardcaste=1 if GROUPS6==2
replace forwardcaste=0 if forwardcaste==.

lasso linear INCOME i.religion forwardcaste HQFLOOR WATER FU1 HHEDUC HHLITERATE FM1 NF1 CG1 CG4 CGVEHICLE CG5 CG6 CG7 CG8 CGMOTORV CG9 CGTV CG10 CG11 CGCOOLING CG12 CG13 CG14 CG15 CG16 CG17 CG18 CG19 own_car CG22 CG23 CG24 CG26 CG28 CG29 AN1 if year==0, selection(adaptive)

predict pincome1
sum pincome1 if year==1

**#Figure A2:
cvplot, minmax

**#Figure A3 (private data):
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOF Data.dta", clear
  
rddensity b_ratio_dist, plot c(14870) plot_range(4000 35000) plotl_estype(line) hist_width(2000 2000) 

**# Table A2:
*NSS
use "C:\Users\sedaia\Downloads\nss_mof.dta", clear
 
***data construction***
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

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\nss_mof_dist.dta", clear
 
    bys b_list_0609_legal : tabstat  gini_reg mpce30_w10 if year==2004, statistics (n mean sd) col(statistics) save
	
	    bys b_list_0609_legal : tabstat  gini_reg mpce30_w10 if year==2009, statistics (n mean sd) col(statistics) save
		
		    bys b_list_0609_legal : tabstat  gini_reg mpce30_w10 if year==2011, statistics (n mean sd) col(statistics) save
  
*NFHS:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOFxNFHS4_dis.dta", clear

    bys b_list_0609_legal : tabstat  gini_reg v190, statistics (n mean sd) col(statistics) save

*2001 census 
	use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\census_2001.dta", clear
	
	bys b_list_0609_legal: summ mig_othdt_mt

*2011 census
	 	use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\census_2011.dta", clear
	
	bys b_list_0609_legal: summ mig_othdt_mt

	 
**# Table A3:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\nss_mof_dist.dta", clear

*Polynomial 1:
 rdrobust gini_reg b_ratio_dist_ex if year== 2004, fuzzy(b_list_0609_legal) covs ()p(1) vce(cluster DISTRICT) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
		
		  rdrobust lng b_ratio_dist_ex if year== 2004, fuzzy(b_list_0609_legal) covs ()p(1) vce(cluster DISTRICT) masspoints(off)
          outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust gini_reg b_ratio_dist_ex if year== 2009, fuzzy(b_list_0609_legal) covs () p(1) vce(cluster DISTRICT) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust gini_reg b_ratio_dist_ex if year== 2011, fuzzy(b_list_0609_legal) covs ()p(1) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust lng b_ratio_dist_ex if year== 2009, fuzzy(b_list_0609_legal) covs () p(1) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust lng b_ratio_dist_ex if year== 2011, fuzzy(b_list_0609_legal) covs () p(1) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 
		 
*Polynomial 2
		 rdrobust gini_reg b_ratio_dist_ex if year== 2004, fuzzy(b_list_0609_legal) covs () p(2) vce(cluster DISTRICT) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
		
		  rdrobust lng b_ratio_dist_ex if year== 2004, fuzzy(b_list_0609_legal) covs () p(2) vce(cluster DISTRICT) masspoints(off)
          outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust gini_reg b_ratio_dist_ex if year== 2009, fuzzy(b_list_0609_legal) covs (r1) p(2) vce(cluster DISTRICT) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust gini_reg b_ratio_dist_ex if year== 2011, fuzzy(b_list_0609_legal) covs () p(2) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust lng b_ratio_dist_ex if year== 2009, fuzzy(b_list_0609_legal) covs () p(2) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 rdrobust lng b_ratio_dist_ex if year== 2011, fuzzy(b_list_0609_legal) covs () p(2) vce(cluster DISTRICT) masspoints(off)
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


**# Figure A4

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOFxNFHS4_dis.dta", clear
 
 gen ln_banks= ln(banks2)
  
gen banks2_50 = (banks2 >= 50)
gen banks2_100 = (banks2 >= 100)
gen banks2_150= (banks2 >= 150)
gen banks2_200 = (banks2 >= 200)
gen banks2_250 = (banks2 >= 250)
gen banks2_300 = (banks2 >= 300)


reg gini_reg banks2_50 banks2_100 banks2_150 banks2_200 if b_list_0609_legal==0, robust
margins, dydx(banks2_*)

marginsplot, name(plotaaaa) saving(plot1, replace) nodraw

reg gini_reg banks2_50 banks2_100 banks2_150 banks2_200  if b_list_0609_legal==1, robust
margins, dydx(banks2_*)


marginsplot, name(plotbbbb) saving(plot2, replace) nodraw

graph combine plotaaaa plotbbbb, ycommon xcommon



**# Figure A5:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOFxNFHS4_dis.dta", clear
 
 gen ln_banks= ln(banks2)
  
gen banks2_50 = (banks2 >= 50)
gen banks2_100 = (banks2 >= 100)
gen banks2_150= (banks2 >= 150)
gen banks2_200 = (banks2 >= 200)
gen banks2_250 = (banks2 >= 250)
gen banks2_300 = (banks2 >= 300)

 qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.1)
 estimate store a
 
 qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.2)
 estimate store b
 
  qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.3)
 estimate store c
 
  qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.4)
 estimate store d
 
 qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.5)
 estimate store e
 
  qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.6)
 estimate store f
 
  qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.7)
 estimate store g
 
  qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.8)
 estimate store h
   qreg2 gini_reg banks2 if b_list_0609_legal==0, quantile(.9)
 estimate store i
 
    qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.1)
 estimate store j
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.2)
 estimate store k
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.3)
 estimate store l
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.4)
 estimate store m
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.5)
 estimate store n
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.6)
 estimate store o
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.7)
 estimate store p
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.8)
 estimate store q
 
   qreg2 gini_reg banks2 if b_list_0609_legal==1, quantile(.9)
 estimate store r
 
 
coefplot a b c d e f g h i, bylabel(Not Treated) || j k l m n o p q r, bylabel(Treated) ||, vertical yline(0) ci(95) connect(l) drop(_cons) 




**# Figure A6:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear


replace COTOTAL= COTOTAL*DEFLATOR if year==1
winsor2 COTOTAL, cuts (10 90) s(_w10) 

egen gini_reg3 = gini(COTOTAL_w10), by(DISTRICT year) weight(WT2012)
gen lngini3 = ln(gini_reg3)

  egen dincome = mean(INCOME), by (DISTRICT year)
  sort HHBASE2 year
  gen ldincome= l.dincome
  gen lgini3 = l.gini_reg3

  recode confidence_state (1=1) (2=0) (3=0)

recode confidence_politicians (1=1) (2=0) (3=0)

rename CI6 confidence_local
recode confidence_local (1=1) (2=0) (3=0)



   rdplot confidence_state b_ratio_dist_ex  if b_ratio_dist_ex>-5500 & b_ratio_dist_ex<5500 & year==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldincome) p(1)
   
   
   rdplot confidence_local b_ratio_dist_ex  if b_ratio_dist_ex>-5500 & b_ratio_dist_ex<5500 & year==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldincome) p(1)
   
      rdplot confidence_politicians b_ratio_dist_ex  if b_ratio_dist_ex>-6000 & b_ratio_dist_ex<6000 & year==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldincome) p(1)
	  

		 
		 
**# Table A4:
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

 rdrobust confidence_state b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
       rdrobust confidence_local b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off) 
	      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
	          rdrobust confidence_politicians b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
			     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
     rdrobust confidence_state b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
       rdrobust confidence_local b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off) 
	      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
rdrobust confidence_politicians b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
			     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		 
		 
		 
**# Table A5:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear
replace COTOTAL= COTOTAL*DEFLATOR if year==1
winsor2 COTOTAL, cuts (10 90) s(_w10) 

winsor2 COTOTAL, cuts (5 95) s(_w5)

egen gini_reg2 = gini(COTOTAL), by(DISTRICT year) weight(WT2012)

bys b_list_1016_legal : summ gini_reg2 if URBAN==1

bys b_list_1016_legal : summ gini_reg2 if URBAN==0

rdrobust gini_reg2 b_ratio_dist_ex  if URBAN==0, c(0)covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1) all
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace


rdrobust gini_reg2 b_ratio_dist_ex  if URBAN==1, c(0) covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   
   
   
**# Table A6:
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final", clear

 reg ln_ahce l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace  


   reg ln_ahce l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6549, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append 
    
reg ln_perm l.ln_perm b_list_0609_legal llpm i.REGION lcp gini_reg lhe ldassets, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append  


reg ln_perm l.ln_perm b_list_0609_legal llpm i.REGION lcp gini_reg lhe ldassets if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6549, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append  



**# Table A7:
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final", clear

egen TC= total(COTOTAL), by(year REGION)
egen CC = count(COTOTAL), by(year REGION)
gen CON_mean = (TC - cond(missing(COTOTAL), 0, COTOTAL)) / (CC- !missing(COTOTAL))
gen ln_cm = ln(CON_mean)

egen TC1= total(pincome1_w10), by(year REGION)
egen CC1 = count(pincome1_w10), by(year REGION)
gen INC_mean = (TC - cond(missing(pincome1_w10), 0, pincome1_w10)) / (CC- !missing(pincome1_w10))
gen ln_im = ln(INC_mean)

      ivreg2 gcons (l.ln_ahce=l.ln_cm) b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets, cluster(DISTRICT) first
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   ivreg2 gperm (l.ln_perm=l.ln_im) b_list_0609_legal llpm i.REGION lcp gini_reg lhe ldassets, cluster(DISTRICT) first
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   ivreg2 gcons (l.ln_ahce=l.ln_cm) b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6549, cluster(DISTRICT) first
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   ivreg2 gperm (l.ln_perm=l.ln_im) b_list_0609_legal llpm i.REGION lcp gini_reg lhe ldassets if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6549, cluster(DISTRICT) first
         outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   
**# Figure A9 and Table A8:

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOF_SHRUG.dta", clear
gen dlight13 = total_light_2013 -total_light_2005
gen dlight12 = total_light_2012 -total_light_2005
gen dlight11 = total_light_2011 -total_light_2005
gen dlight10 = total_light_2010 -total_light_2005
gen dlight9 = total_light_2009 -total_light_2005
gen dlight8 = total_light_2008 -total_light_2005
gen dlight7 = total_light_2007 -total_light_2005
gen dlight6 = total_light_2006 -total_light_2005
gen dlight5 = total_light_2005 -total_light_2005
gen dlight4 = total_light_2004 -total_light_2005
gen dlight3 = total_light_2003 -total_light_2005
gen dlight2 = total_light_2002 -total_light_2005
gen dlight1 = total_light_2001 -total_light_2005
gen dlight0 = total_light_2000 -total_light_2005

tab a_region, gen (r)

egen gin12 = gini(total_light_2012)
egen gin9 = gini(total_light_2009)
egen gin10 = gini(total_light_2010)
egen gin11 = gini(total_light_2011)
egen gin4 = gini(total_light_2004)
egen gin5 = gini(total_light_2005)

bys b_list_0609_legal: summ gin10 gin9 gin5 gin4


bys b_list_0609_legal: summ dlight12 dlight10 dlight8 dlight6 dlight4 dlight2 dlight0 



rdrobust dlight12 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_2001 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s13

rdrobust dlight11 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_2001 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s12

rdrobust dlight10 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s11

rdrobust dlight9 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s10

rdrobust dlight8 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s9

rdrobust dlight7 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s8

rdrobust dlight6 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s7

rdrobust dlight5 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s6

rdrobust dlight4 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s5

rdrobust dlight3 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s4	
					
rdrobust dlight2 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)	
estimates store s3
					
rdrobust dlight1 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)	
estimates store s2
					
rdrobust dlight0 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (mof6_func_open_bnorrb_total_1996 c_dispop r1 r2 r3 r4 r5 r6) p(1) vce(cluster DISTRICT) masspoints(off)
estimates store s1

coefplot  (s1, aseq(2000)\ s2, aseq(2001) \ s3, aseq(2002) \ s4, aseq(2003) \ s5, aseq(2004) \ s6, aseq(2005) \ s7, aseq(2006) \ s8, aseq(2007) \ s9, aseq(2008) \ s10, aseq(2009) \ s11, aseq(2010) \ s12, aseq(2011) \ s13, aseq(2012)), vertical yline(0) ci(90) connect(l)


**# Figure A10 and Table A9:

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

xtile INCOME3=INCOME, n(3)
replace INCOME3=. if year==0
gen lnpop = ln(c_dispop)
gen ln1997 = ln(mof6_func_open_bnorrb_total_1997)
gen forwardcaste=1 if GROUPS6==2
replace forwardcaste=0 if forwardcaste==.
lasso linear INCOME i.religion forwardcaste HQFLOOR WATER FU1 HHEDUC HHLITERATE FM1 NF1 CG1 CG4 CGVEHICLE CG5 CG6 CG7 CG8 CGMOTORV CG9 CGTV CG10 CG11 CGCOOLING CG12 CG13 CG14 CG15 CG16 CG17 CG18 CG19 own_car CG22 CG23 CG24 CG26 CG28 CG29 AN1 if year==0, selection(adaptive)
predict pincome1
replace pincome1= pincome1*DEFLATOR if year==1
winsor2 pincome1, cuts (10 90) s(_w10)
winsor2 COTOTAL, cuts (10 90) s(_w10)
gen ln_perm = ln(pincome1_w10)
gen ln_cons = ln(COTOTAL_w10)


rdrobust ln_perm b_ratio_dist_ex if year==1 & INCOME3==1, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)

estimate store s1


rdrobust ln_perm  b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
estimate store s2


rdrobust ln_perm  b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop ln1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)

estimate store s3


rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)

estimate store s4

rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)

estimate store s5

rdrobust ln_cons b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)

estimate store s6


coefplot s1 s2 s3, bylabel("Per Inc", group(1)) || s4 s5 s6, bylabel("Cons", group(2)) ||, xline(0) ci(90) drop(_cons) yline(0) bycoefs byopts(yrescale) vertical group(1 2 = "Bank Presence and Household Well-being Outcomes", nogap) ylabel(0, add)



**# Table A10:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

xtile INCOME3=INCOME, n(3)
replace INCOME3=. if year==0
gen lnpop = ln(c_dispop)
gen ln1997 = ln(mof6_func_open_bnorrb_total_1997)

	bys b_list_0609_legal: summ ln_ahce if URBAN==1 & INCOME3==1
	
	
		   	   rdrobust ln_ahce b_ratio_dist_ex  if SURVEY==2 & INCOME3==1 & URBAN==0, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1),
			    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
		   
		   	   rdrobust ln_ahce b_ratio_dist_ex  if  SURVEY==2 & INCOME3==2 & URBAN==0, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
	   	    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		   	   rdrobust ln_ahce b_ratio_dist_ex  if  SURVEY==2 & INCOME3==3 & URBAN==0, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
	   	    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	
		   	   rdrobust ln_ahce b_ratio_dist_ex  if  SURVEY==2 & INCOME3==1 & URBAN==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
			    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
		   
		   	   rdrobust ln_ahce b_ratio_dist_ex  if SURVEY==2 & INCOME3==2 & URBAN==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
	   	    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		   	   rdrobust ln_ahce b_ratio_dist_ex  if  SURVEY==2 & INCOME3==3 & URBAN==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
	    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		
		
**# Table A11:

tabulate INCOME3 URBAN
		
***********************
*ROBUSTNESS CHECKS
***********************
**# Polynomial 2 of consump ineq
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

rdrobust gini_reg3 b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(2) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust lngini b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 ) p(2) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(2) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   rdrobust lngini b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(2) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) p(2) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   


**# Table A13: Donut hole
**** Donut Hole Test

 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear
 
gen b_ratio_dist_ex1=b_ratio_dist_ex
replace b_ratio_dist_ex1=. if b_ratio_dist_ex<0 & b_ratio_dist_ex>-242
replace b_ratio_dist_ex1=. if b_ratio_dist_ex>0 & b_ratio_dist_ex<74
   
   rdrobust gini_reg3 b_ratio_dist_ex1 if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust lngini b_ratio_dist_ex1 if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 ) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust gini_reg3 b_ratio_dist_ex1 if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   rdrobust lngini b_ratio_dist_ex1 if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex1 if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   

**# Table A14: Placebo

 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

*Gini coeff consump
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) c(-3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace



rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) c(0) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*Difference Gini

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) c(-3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) c(0) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   
*Gini living standard
   clear
    use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Household Well Being\MOFxNFHS4_dis.dta", replace


	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(-3000) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
 
	 
	 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(-1000) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


		 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(0) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		 
			 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(1000) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			 
			 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(2500) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
 
 
 *Living standard
 
    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(-3000) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

	    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(-1000) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(0) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		
			    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(1000) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
			
				    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) c(2500) p(1) masspoints(off)
						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
						   
*District cons exp:
 
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

    rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) c(-3000) p(1) vce(cluster DISTRICT) masspoints(off)
						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
  rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
   						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) c(0) p(1) vce(cluster DISTRICT) masspoints(off)						
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
	 						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 
	   rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
							   
*District poverty:		   
							      			   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) c(-3000) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) c(-1000) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
											   
											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) c(0) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) c(1000) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) c(3000) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*Permanent Income

 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final.dta", clear
	
 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) c(-3000) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) c(-1000) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) c(0) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) c(1000) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) c(3000) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	
*Difference in Permanent Income

 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) c(-3000) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) c(-1000) vce(cluster DISTRICT) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	  rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) c(0) vce(cluster DISTRICT) masspoints(off)
	      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
	   rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) c(1000) vce(cluster DISTRICT) masspoints(off)
	       outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
	    rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) c(3000) vce(cluster DISTRICT) masspoints(off)
		    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			
*Agri emp 
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear
			
			
			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) p(1) vce(cluster DISTRICT) c(-3000) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) c(0) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	   
		   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
 *Non agri emp
   
   
rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) c(-3000) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) c(-1000) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) c(0) masspoints(off)
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


      rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) c(1000) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
  
	     rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) c(3000) masspoints(off)
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 *Earnings ineq:
	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) c(-3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) c(0) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 *Total work earnings
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) c(-3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) c(-1000) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) c(0) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) c(1000) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) c(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


   
   
 ******************************
 **# Table A15: Bandwidth multipliers
 
  
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear
	  
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) h(3229) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace


rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) h(4844) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) h(6459) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) h(8073) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) h(9688) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*** Difference Gini

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) h(3000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) h(4500) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) h(6013) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) h(7500) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) h(9000) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
*** Table 3
      clear
    use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Household Well Being\MOFxNFHS4_dis.dta", replace


	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(2312) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
 
	 
	 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(3468) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


		 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(4625) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		 
			 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(5781) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			 
			 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(6937) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
 
 
 *** Living standard
 
    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(2609) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

	    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(3914) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(5219) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		
			    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(6523) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
			
				    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) h(7828) p(1) masspoints(off)
						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
						   

   ** Table 4

     clear 
 
 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\ihdsdistrict.dta"	  

    rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) h(2225) p(1) vce(cluster DISTRICT) masspoints(off)
						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
  rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) h(3337) p(1) vce(cluster DISTRICT) masspoints(off)
   						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) h(4450) p(1) vce(cluster DISTRICT) masspoints(off)						
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) h(5562) p(1) vce(cluster DISTRICT) masspoints(off)
	 						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 
	   rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) h(6675) p(1) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
							   
							   ** Poor
							   
							      			   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) h(3043) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) h(4565) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
											   
											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) h(6087) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) h(7608) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) h(9130) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

**** Table 5

*** Table 5 Permanent Income

	clear
	use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\ihdsbank_perm.dta", replace


 ****** Permanent Income
	
 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) h(2702) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) h(4053) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) h(5404) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) h(6755) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) h(8106) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	
	*** Difference in Permanent Income

 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) h(2721) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) h(4081) vce(cluster DISTRICT) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	  rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) h(5442) vce(cluster DISTRICT) masspoints(off)
	      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
	   rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) h(6802) vce(cluster DISTRICT) masspoints(off)
	       outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
	    rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) h(8163) vce(cluster DISTRICT) masspoints(off)
		    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			***** Table 6 B Selector
			
			     clear 
 
 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\ihdsdistrict.dta"	  
			
			
			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) p(1) vce(cluster DISTRICT) c(2704) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) h(4056) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) h(5409) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) h(6761) p(1) vce(cluster DISTRICT) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	   
		   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) h(8113) p(1) vce(cluster DISTRICT) masspoints(off)
   
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   *** WKNONAG
   
rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) h(2687) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) h(4030) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) h(5374) masspoints(off)
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


      rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) h(6717) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
  
	     rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) h(8061) masspoints(off)
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 **************************************
	 ** Earnings
	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) h(2723) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   	   rdplot gini_earn b_ratio_dist_ex  if year==1 & b_ratio_dist_ex>-4700 & b_ratio_dist_ex<4700, c(0)  covs() p(1)

   	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) h(4084) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) h(5446) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) h(6807) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

			 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) h(8169) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


   
   ** WKEARN
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) h(2336) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) h(3504) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) h(4672) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) h(5840) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) h(7008) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


 
 
 *************************
 **# Table A16: Bandwidth selectors
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear
	  
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) bwselect(mserd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace


rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets)bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  

*** Difference Gini

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) bwselect(mserd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets)bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   ** Table 3

   clear
    use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Household Well Being\MOFxNFHS4_dis.dta", replace


	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(mserd) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
 
	 
	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(msetwo) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(cerrd) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		 
			 	 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(certwo) p(1) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
 
 
 *** Living standard
 
    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(mserd) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

	    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(msetwo) p(1) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(cerrd) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
		
			    rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) bwselect(certwo) p(1) masspoints(off)
		   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
			
   ** Table 4

     clear 
 
 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\ihdsdistrict.dta"	  

    rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) bwselect(mserd) p(1) vce(cluster DISTRICT) masspoints(off)
						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
  rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
   						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)						
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	 rdrobust COTOTAL_w10 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs ( c_dispop mof6_func_open_bnorrb_total_2005 ldiscon) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
	 						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 
							   
							   ** Poor
							   
							      			   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) bwselect(mserd) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) bwselect(msetwo) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
											   
											   rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) bwselect(cerrd) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust POOR b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lpoor) p(1) bwselect(certwo) vce(cluster DISTRICT) masspoints(off)
	  						   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*** 

	clear
	use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\ihdsbank_perm.dta", replace


 ****** Permanent Income
	
 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) bwselect(mserd) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) bwselect(msetwo) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) bwselect(cerrd) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	
	rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) bwselect(certwo) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	

	
	*** Difference in Permanent Income

 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) bwselect(mserd) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
	
	 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) bwselect(msetwo) vce(cluster DISTRICT) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


	  rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) bwselect(cerrd) vce(cluster DISTRICT) masspoints(off)
	      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
	   rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) bwselect(certwo) vce(cluster DISTRICT) masspoints(off)
	       outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
	   
	   			***** Table 6 B Selector
			
			     clear 
 
 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\ihdsdistrict.dta"	  
			
			
			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) p(1) vce(cluster DISTRICT) bwselect(mserd) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

			   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   		   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
	   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	   

   
   *** WKNONAG
   
rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) bwselect(mserd) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) bwselect(msetwo) masspoints(off)
        outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) bwselect(cerrd) masspoints(off)
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


      rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) bwselect(certwo) masspoints(off)
	     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
  


	 **************************************
	 ** Earnings
	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) bwselect(mserd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

   
   	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

		 	 rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append



   
   ** WKEARN
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) bwselect(mserd) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) bwselect(msetwo) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) bwselect(cerrd) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) bwselect(certwo) p(1) vce(cluster DISTRICT) masspoints(off)
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	  
	  
	  
********************
**# Table A17: Theil index
 use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

   rdrobust theil3 b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust lntheil3 b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 ) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust theil3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   rdrobust lntheil3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust dtheil3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   
**************************************
**MAP REPLICATION
**************************************

*Figure A1:

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Mapcodes\IHDS_DIST11codes_updated.dta", clear
replace DIST11=94 if DISTRICT==701
replace DIST11=608 if DISTRICT==3316
replace DIST11=621 if DISTRICT==3317

merge m:1 DIST11 STATEID using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\MOF_with_pc11codes.dta", generate (mergevar)
keep if mergevar==3
rename DISTRICT STDIST01
rename id idmof
merge m:1 pc01_d_id using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\district2001.dta", generate(mergevar1)
==
spmap ineq using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta" if mergevar==3 & mergevar1==3 & SURVEY==2, id(id) fcolor(Reds2) polygon (data ("C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta") ocolor(black)) legcount

spmap ineq using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta" if mergevar==3 & mergevar1==3 & SURVEY==1, id(id) fcolor(Reds2) polygon (data ("C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta") ocolor(black)) legcount


**# Figure A7:
*2011
clear
clear mata
set maxvar 12000
clear matrix

 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\nss_mof.dta", clear
 
 gen ln_pop = ln(c_dispop)
 
ssc install unique
winsor2 mpce30, cuts (5 95) s(_w5)
winsor2 mpce30, cuts (15 85) s(_w10)
egen gini_reg = gini(mpce30_w10), by(DISTRICT year)
egen gini_reg2 = gini(mpce30), by(DISTRICT year) 
winsor2 gini_reg2, cuts (1 99) s(_w1)

ssc install bimap, replace
ssc install spmap, replace
ssc install palettes, replace
ssc install colrspace, replace
ssc install schemepack, replace
set scheme white_tableau  



keep if year==2011
collapse (mean) gini_reg2_w1, by(DIST11)
sort DIST11

merge 1:1 DIST11 using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\MOF_with_pc11codes.dta", generate (mergevar)
rename DISTRICT STDIST01
rename id idmof
merge m:1 pc01_d_id using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\district2001_1.dta", generate(mergevar1)


rename mof6_func_open_bnorrb_total_2005 bank05



bimap b_list_0609_legal gini_reg2_w1 using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\map coordinates\coordinates.dta", ydiscrete palette(yellowblue) cut(equal)  biny(2) binx(3) texty("Underbanked District") textx("Gini Coefficient of Inequality")percent values ocolor() osize(none) note("Data: RBI MOF and NSS 2011")


*****2004

clear
clear mata
set maxvar 12000
clear matrix

 use "C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Data\nss_mof.dta", clear
 
 gen ln_pop = ln(c_dispop)
 
ssc install unique
winsor2 mpce30, cuts (5 95) s(_w5)
winsor2 mpce30, cuts (15 85) s(_w10)
egen gini_reg = gini(mpce30_w10), by(DISTRICT year)
egen gini_reg2 = gini(mpce30), by(DISTRICT year) 
winsor2 gini_reg2, cuts (1 99) s(_w1)


ssc install bimap, replace
ssc install spmap, replace
ssc install palettes, replace
ssc install colrspace, replace
ssc install schemepack, replace
set scheme white_tableau  


keep if year==2004
collapse (mean) gini_reg2_w1, by(DIST11)
sort DIST11

merge 1:1 DIST11 using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\MOF_with_pc11codes.dta", generate (mergevar)
rename DISTRICT STDIST01
rename id idmof
merge m:1 pc01_d_id using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Data\district2001_1.dta", generate(mergevar1)

rename mof6_func_open_bnorrb_total_2005 bank05


bimap b_list_0609_legal gini_reg2_w1 using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\map coordinates\coordinates.dta", ydiscrete palette(yellowblue) cut(equal)  biny(2) binx(3) texty("Underbanked District") textx("Gini Coefficient of Inequality")percent values ocolor() osize(none) note("Data: RBI MOF and NSS 2004")






**# Figure A8:
use "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Household Well Being\MOFxNFHS4 (1).dta" , clear
bys STATEID: egen ineqs=gini(v190), weight(v005)
bys DISTRICT: egen ineqd=gini(v190), weight(v005)


collapse (mean) ineqs ineqd b_list_0609_legal, by(DISTRICT STATEID)
save "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Mapcodes\NFHS_DISTcodes_updated.dta", replace


use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Mapcodes\NFHS_DISTcodes_updated.dta", clear

merge m:1 DISTRICT STATEID using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\MOF_with_pc11codes.dta", generate (mergevar)
keep if mergevar==3
rename DISTRICT STDIST01
rename id idmof
merge m:1 pc01_d_id using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\district2001.dta", generate(mergevar1)


spmap ineqd using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta" if mergevar==3 & mergevar1==3, id(id) fcolor(Reds2) polygon (data ("C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta") ocolor(black)) legcount

spmap ineqd using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta" if mergevar==3 & mergevar1==3 & b_list_0609_legal ==1, id(id) fcolor(Reds2) polygon (data ("C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Maps\coordinates.dta") ocolor(black)) legcount



