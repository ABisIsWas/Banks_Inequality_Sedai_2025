**Banks and Inequality: Evidence from a Nationwide Branch Expansion Policy

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

**#Table 1: part 1

bys b_list_0609_legal : tabstat gini_reg3 theil3 WKAGLAB WKNONAG gini_earn WKEARN_w5 ASSETS2005 POOR HHEDUC if year==0, statistics (n mean sd) col(statistics) save
  
bys b_list_0609_legal : tabstat gini_reg3 theil3 WKAGLAB WKNONAG gini_earn WKEARN_w5 ASSETS2005 POOR HHEDUC if year==1, statistics (n mean sd) col(statistics) save

*Table 1 part 2:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final.dta", clear

bys b_list_0609_legal : tabstat pincome1_w10 if year==0, statistics (n mean sd) col(statistics) save

bys b_list_0609_legal : tabstat gcons gperm pincome1_w10 if year==1, statistics (n mean sd) col(statistics) save
   
**#Table 2:
*Pre-policy
rdrobust gini_reg3 b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
   
rdrobust lngini b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 ) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*Post-policy
rdrobust gini_reg3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
   
   rdrobust lngini b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust din3 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lgini ldassets) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
   
**#Table 3: NFHS
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOFxNFHS4_dis.dta", clear
 
 rdrobust gini_reg b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) p(1) masspoints(off) all
     outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace
 
  rdrobust lng b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) p(1) masspoints(off) all
      outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


   rdrobust v190 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) p(1) masspoints(off) all
       outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

	   
**#Table 4:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final.dta", clear


reg gcons l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", replace

reg gperm l.ln_perm b_list_0609_legal llpm i.REGION lcp gini_reg ldassets lhe, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append


   reg gcons l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg ldassets lhe if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6459, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append

reg gperm l.ln_perm b_list_0609_legal llpm i.REGION ldassets lhe lcp gini_reg if b_ratio_dist_ex>-6459 & b_ratio_dist_ex<6459, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append

   
   
***********
**#Table 5: Above and Below Median
***********

reg gcons l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets if D==1, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", replace

 reg gperm l.ln_perm b_list_0609_legal llpm i.REGION ldassets lhe lcp gini_reg if D==1, cluster(DISTRICT)

   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append

   
reg gcons l.ln_ahce b_list_0609_legal llct i.REGION lcp gini_reg lhe ldassets if D==0, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append

   
reg gperm l.ln_perm b_list_0609_legal llpm i.REGION ldassets lhe lcp gini_reg if D==0, cluster(DISTRICT)
   outreg2 ln_cmid using"C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\\result1.doc", append
   
    
*********************   
**#Table 6
*********************

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\Mergedfile_ICRISAT.dta", clear

encode year, gen (y)
gen ln_pop = ln(c_dispop)
gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)
gen ln_open97 = ln(mof6_func_open_bnorrb_total_1997)
rename totalcurrentpricesmillionsinrs cgdp
winsor2 cgdp, cuts (1 99) s(_w1)
gen ln_gdp = ln(cgdp)
rename percapitacurrentprices1000inrs pgdp
winsor2 pgdp, cuts (1 99) s(_w1)
gen lpgdp = ln(pgdp_w1)


bys b_list_0609_legal: summ cgdp_w1 if y==1
bys b_list_0609_legal: summ cgdp_w1 if y==2
bys b_list_0609_legal: summ cgdp_w1 if y==3
bys b_list_0609_legal: summ cgdp_w1 if y==4
bys b_list_0609_legal: summ cgdp_w1 if y==5
bys b_list_0609_legal: summ cgdp_w1 if y==6
bys b_list_0609_legal: summ cgdp_w1 if y==7


rdrobust cgdp_w1 b_ratio_dist_ex if y==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", replace


rdrobust cgdp_w1 b_ratio_dist_ex if y==2, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append


rdrobust cgdp_w1 b_ratio_dist_ex if y==3, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append


rdrobust cgdp_w1 b_ratio_dist_ex if y==4, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append


rdrobust cgdp_w1 b_ratio_dist_ex if y==5, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append


rdrobust cgdp_w1 b_ratio_dist_ex if y==6, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append


rdrobust cgdp_w1 b_ratio_dist_ex if y==7, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append

****************************************


*********************
**#Table 7
*********************
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank_perm_final.dta", clear

 rdrobust pincome1_w10 b_ratio_dist_ex if year==0, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

 rdrobust pincome1_w10 b_ratio_dist_ex if year==1, covs(c_dispop mof6_func_open_bnorrb_total_1997) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

 rdrobust dpw10 b_ratio_dist_ex, covs(c_dispop mof6_func_open_bnorrb_total_1997 lpw10) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
    outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
	

**************************	
**#Table 8:
***************************
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

rdrobust WKAGLAB b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace


rdrobust WKNONAG b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   rdrobust WKAGLAB b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lwag) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust WKNONAG b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5 lng lwa) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   rdrobust dag b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust dng b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop ln_open5) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

   
*Migration variable

 *** Census 2001 and Census 2011
	  
	  	clear 
	use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\census_2011.dta"
	
** Census 2001, appended

	append using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\census_2001.dta"
	
	gen y=0
	
	replace y=1 if year==2011
	
	rename year yy
	rename y year
	
		xtset DISTRICT year
		
		
merge m:m DISTRICT using "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\dndma3.dta"

sort DISTRICT year
gen lmopt = l.mig_othdt_pt
gen lmopu = l.mig_othdt_pu

replace Drought=0 if Drought==.
rename Drought dr

gen ln_pop = ln(c_dispop)
gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)

bys b_list_0609_legal: summ mig_othdt_mt mig_othdt_mu mig_othdt_mr if year==0


bys b_list_0609_legal: summ mig_othdt_mt if year==1

rdrobust mig_othdt_mt b_ratio_dist_ex if year==0, fuzzy(b_list_0609_legal) covs () p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", replace


rdrobust mig_othdt_mt b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2001) p(1) vce(cluster DISTRICT) masspoints(off)
            outreg2 ln_cmid using "C:\Users\sedaia\Documents\My Papers\WIth Nandini Di\Banks and Natural Disasters\Results\logoutcomes.doc", append
			



***********************   
*Table 9:
***********************
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsdistrict.dta", clear

rdrobust gini_earn b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (c_dispop mof6_func_open_bnorrb_total_2005 lnge ldincome) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace


   
rdrobust lnge1 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge ldincome) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


rdrobust dge b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge ldincome) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WKEARN_w5 b_ratio_dist_ex if year==1, fuzzy(b_list_0609_legal) covs (ln_pop mof6_func_open_bnorrb_total_2005 lnge) p(1) vce(cluster DISTRICT) masspoints(off)
   outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

