*Figure 1:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\MOF Data.dta", clear

*Panel A:

rdplot b_list_0609_legal b_ratio_dist_ex if b_ratio_dist_ex>-10000 & b_ratio_dist_ex<10000, c(0) p(4) ylabel(Listed as Underbanked by RBI) xlabel(District Level Ratio)

*Panel B:
gen ln_open96 = ln(mof6_func_open_bnorrb_total_1996)
 winsor2 ln_open96 , replace cut(1 99) trim
 gen ln_open97 = ln(mof6_func_open_bnorrb_total_1997)
 winsor2 ln_open97 , replace cut(1 99) trim
 gen ln_open98 = ln(mof6_func_open_bnorrb_total_1998)
 winsor2 ln_open98 , replace cut(1 99) trim
  gen ln_open99 = ln(mof6_func_open_bnorrb_total_1999)
 winsor2 ln_open99 , replace cut(1 99) trim
  gen ln_open0 = ln(mof6_func_open_bnorrb_total_2000)
 winsor2 ln_open0 , replace cut(1 99) trim
  gen ln_open1 = ln(mof6_func_open_bnorrb_total_2001)
 winsor2 ln_open1 , replace cut(1 99) trim
  gen ln_open2 = ln(mof6_func_open_bnorrb_total_2002)
 winsor2 ln_open2 , replace cut(1 99) trim
  gen ln_open3 = ln(mof6_func_open_bnorrb_total_2003)
 winsor2 ln_open3 , replace cut(1 99) trim
 gen ln_open4 = ln(mof6_func_open_bnorrb_total_2004)
 winsor2 ln_open4 , replace cut(1 99) trim
  gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)
 winsor2 ln_open5 , replace cut(1 99) trim
  gen ln_open6 = ln(mof6_func_open_bnorrb_total_2006)
   winsor2 ln_open6 , replace cut(1 99) trim
  gen ln_open7 = ln(mof6_func_open_bnorrb_total_2007)
 winsor2 ln_open7 , replace cut(1 99) trim
  gen ln_open8 = ln(mof6_func_open_bnorrb_total_2008)
 winsor2 ln_open8 , replace cut(1 99) trim
  gen ln_open9 = ln(mof6_func_open_bnorrb_total_2009)
 winsor2 ln_open9 , replace cut(1 99) trim
  gen ln_open10 = ln(mof6_func_open_bnorrb_total_2010)
 winsor2 ln_open10 , replace cut(1 99) trim
  gen ln_open11 = ln(mof6_func_open_bnorrb_total_2011)
 winsor2 ln_open11 , replace cut(1 99) trim
  gen ln_open12 = ln(mof6_func_open_bnorrb_total_2012)
 winsor2 ln_open12 , replace cut(1 99) trim
   gen ln_open13 = ln(mof6_func_open_bnorrb_total_2013)
 winsor2 ln_open13 , replace cut(1 99) trim
   gen ln_open14 = ln(mof6_func_open_bnorrb_total_2014)
 winsor2 ln_open14 , replace cut(1 99) trim
   gen ln_open15 = ln(mof6_func_open_bnorrb_total_2015)
 winsor2 ln_open15 , replace cut(1 99) trim
   gen ln_open16 = ln(mof6_func_open_bnorrb_total_2016)
 winsor2 ln_open16 , replace cut(1 99) trim
** pop
gen ln_pop = ln(c_dispop)



*** treatment timeline
rdrobust ln_open97 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open96 c_2006_q1_inv)p(1) masspoints(off)
estimate store store0
rdrobust ln_open98 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97 c_2006_q1_inv)p(1) masspoints(off)
estimate store store1
rdrobust ln_open99 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97 c_2006_q1_inv)p(1) masspoints(off)
estimate store store2
rdrobust ln_open0 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97 c_2006_q1_inv) p(1) masspoints(off)
estimate store store3
rdrobust ln_open1 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97 c_2006_q1_inv) p(1) masspoints(off)
estimate store store4
rdrobust ln_open2 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97 c_2006_q1_inv) p(1) masspoints(off)
estimate store store5
rdrobust ln_open3 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97) p(1) masspoints(off)
estimate store store6
rdrobust ln_open4 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open96) p(1) masspoints(off)
estimate store store7
rdrobust ln_open5 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open96) p(1) vce(cluster DISTRICT) masspoints(off)
estimate store store8
rdrobust ln_open6 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_pop ln_open97) p(1) masspoints(off) vce(cluster DISTRICT)
estimate store store9
rdrobust ln_open7 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97 c_2006_q1_inv) p(1) masspoints(off)
estimate store store10
rdrobust ln_open8 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97 c_2006_q1_inv) p(1) masspoints(off)
estimate store store11
rdrobust ln_open9 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97 ) p(1) masspoints(off)
estimate store store12
rdrobust ln_open10 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store13
rdrobust ln_open11 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store14
rdrobust ln_open12 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store15
rdrobust ln_open13 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store16
rdrobust ln_open14 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store17
rdrobust ln_open15 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store18
rdrobust ln_open16 b_ratio_dist_ex, fuzzy(b_list_0609_legal) covs (ln_open97) p(1) masspoints(off)
estimate store store19



coefplot store0 store1 store2 store3 store4 store5 store6 store7 store8 store9 store10 store11 store12 store13 store14 store15, vertical yline(0) ci(90) connect(l)

coefplot  (store0, aseq(1997) \ store1, aseq(1998) \ store2, aseq(1999)\ store3, aseq(2000) \ store4, aseq(2001) \ store5, aseq(2002) \ store6, aseq(2003) \ store7, aseq(2004) \ store8, aseq(2005) \ store9, aseq(2006) \ store10, aseq(2007) \ store11, aseq(2008) \ store12, aseq(2009) \ store13, aseq(2010) \ store14, aseq(2011) \ store15, aseq(2012) ), vertical yline(0) ci(95) connect (l)


*******************************
*Figure 2:
********************************

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

replace COTOTAL= COTOTAL*DEFLATOR if year==1
winsor2 COTOTAL, cuts (10 90) s(_w10) 

egen gini_reg3 = gini(COTOTAL_w10), by(DISTRICT year) weight(WT2012)
gen lngini3 = ln(gini_reg3)

  egen dincome = mean(INCOME), by (DISTRICT year)
  sort HHBASE2 year
  gen ldincome= l.dincome
  
  gen lgini3=l.gini_reg3

*Figure 2 panel A and B:

rdplot gini_reg3 b_ratio_dist_ex  if b_ratio_dist_ex>-3500 & b_ratio_dist_ex<3500 & year==0, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)

rdplot gini_reg3 b_ratio_dist_ex  if b_ratio_dist_ex>-3500 & b_ratio_dist_ex<3500 & year==1, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005 lgini3 ldincome) p(1)


*Figure 2 panels C and D:
 use "C:\Users\sedaia\Downloads\nss_mof.dta", clear
 
gen ln_pop = ln(c_dispop)
 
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

*** RD Plots
rdplot gini_reg b_ratio_dist_ex  if b_ratio_dist_ex>-4500 & b_ratio_dist_ex<4500 & year==2004, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
		 
rdplot gini_reg b_ratio_dist_ex  if b_ratio_dist_ex>-4500 & b_ratio_dist_ex<4500 & year==2009, c(0)  covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)
	 


*Figure 2 panel E: NFHS
clear
clear matrix
clear mata
set maxvar 12000

use "C:\Users\sedaia\Downloads\MOFxNFHS4 (1).dta" 

gen urban=0
replace urban=1 if s190u!=.

gen land=0
replace land=1 if v745b>0
replace land=. if v745b==.

destring district, replace

gen mar=0
replace mar=1 if s116==1
replace mar=1 if s116==2

 *winsor2 v190, replace cut (5 95)
 winsor2 v190, cuts (1 99) s(_w5)
 
 egen gini_reg = gini(v190), by(DISTRICT) weight(v005)


gen lng = ln(gini_reg)
gen lng5 = ln(gini_reg5)
gen ln_pop = ln(c_dispop)
gen ln_open5 = ln(mof6_func_open_bnorrb_total_2005)

winsor2 c_dispop, replace cut (10 90)
winsor2 ln_pop, replace cut (10 90)
*winsor2 mof6_func_open_bnorrb_total_1996, replace cut (1 99)

rdplot gini_reg b_ratio_dist_ex  if b_ratio_dist_ex>-4700 & b_ratio_dist_ex<4700, c(0)  covs(mof6_func_open_bnorrb_total_1996 ln_pop c_2006_q1_inv) p(1)

				   
**# Figure 3:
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


	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==1, c(0)  covs(c_dispop ln1997) p(1)
	   
	   	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==2, c(0)  covs(c_dispop ln1997) p(1)
		   
		   	   rdplot ln_perm b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==3, c(0)  covs(c_dispop ln1997) p(1)
   
	  	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==1, c(0)  covs(c_dispop ln1997) p(1)
	   
	   	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==2, c(0)  covs(c_dispop ln1997) p(1)
		   
		   	   rdplot ln_cons b_ratio_dist_ex  if b_ratio_dist_ex>-4000 & b_ratio_dist_ex<4000 & SURVEY==2 & INCOME3==3, c(0)  covs(c_dispop ln1997) p(1)
			   
		
		
**#Figure 4:

use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

replace COTOTAL= COTOTAL*DEFLATOR if year==1
winsor2 COTOTAL, cuts (10 90) s(_w10) 

egen gini_reg3 = gini(COTOTAL_w10), by(DISTRICT year) weight(WT2012)
gen lngini3 = ln(gini_reg3)

  egen dincome = mean(INCOME), by (DISTRICT year)
  sort HHBASE2 year
  gen ldincome= l.dincome

xtile INCOME3=INCOME, n(3)
replace INCOME3=. if year==0

gen lnpop = ln(c_dispop)
gen ln1997 = ln(mof6_func_open_bnorrb_total_1997)

  
sort HHBASE2 year
gen lcp = l.com_poor

      
rdrobust ln_ahce b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", replace

rdrobust ln_ahce b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust ln_ahce b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*Bank savings   
rdrobust DB9E b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust DB9E b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust DB9E b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

*Credit from bank:
rdrobust DB1A b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust DB1A  b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust DB1A  b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append
      
*Annual work days on regular employment

rdrobust WSDAYS b_ratio_dist_ex if SURVEY==2 & INCOME3==1, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WSDAYS  b_ratio_dist_ex if SURVEY==2 & INCOME3==2, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
                outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append

rdrobust WSDAYS  b_ratio_dist_ex if SURVEY==2 & INCOME3==3, covs(c_dispop mof6_func_open_bnorrb_total_2005) fuzzy (b_list_0609_legal) p(1) vce(cluster DISTRICT) masspoints(off)
 outreg2 ln_cmid using"C:\Users\sedaia\Documents\My Papers\With Dr. Yasar\Results\result1.doc", append


*Python codes to generate fig 4:

/*
** Python codes to generate the figure for mechanisms (consumption, account openings, credit and employment) by income terciles:


import matplotlib.pyplot as plt
import numpy as np
from matplotlib.gridspec import GridSpec

# Data for plotting
income_groups = ["Low Income", "Middle Income", "High Income"]
updated_variable_titles = [
    "Log Annual Household Consumption",
    "Bank Savings (0/1)",
    "Credit from Bank (0/1)",
    "Annual Work Days on Regular Wage Employment"
]
rd_estimates = [
    [0.0800, 0.192, 0.0210],  # Log pc Cons.
    [0.0914, 0.189, 0.295],   # Bank Savings
    [-21.82, 29.22, 5.035],   # Work Days
    [0.0944, 0.0768, -0.0449] # Credit Bank
]
std_errors = [
    [0.155, 0.0843, 0.0812],  # Log pc Cons.
    [0.108, 0.0961, 0.0785],  # Bank Savings
    [16.74, 15.74, 17.29],    # Work Days
    [0.0915, 0.0569, 0.0775]  # Credit Bank
]

# Colors and markers for income levels
colors = ['skyblue', 'lightgreen', 'salmon']
markers = ['o', 's', '^']
variable_indices = [0, 1, 3]  # Indices of variables excluding Work Days

# Use a 90% confidence interval
z_score = 1.645  # z-score for 90% confidence interval

# Creating the figure layout
fig = plt.figure(figsize=(10, 12))
gs = GridSpec(4, 1, height_ratios=[1, 1, 1, 1.5], hspace=0.4)

# Create subplots for each variable (excluding Work Days)
for idx, var_idx in enumerate(variable_indices):
    ax = fig.add_subplot(gs[idx])

    for j, income in enumerate(income_groups):
        coef = rd_estimates[var_idx][j]
        std_err = std_errors[var_idx][j]
        ci_low, ci_high = coef - z_score * std_err, coef + z_score * std_err  # 90% CI

        # Plot each point with CI lines and marker
        ax.plot(coef, j, marker=markers[j], color=colors[j], label=income if idx == 0 else "")
        ax.hlines(j, ci_low, ci_high, color=colors[j], lw=2)

    # Customizing each subplot
    ax.set_yticks(np.arange(len(income_groups)))
    ax.set_yticklabels(income_groups)
    ax.set_title(updated_variable_titles[idx])
    ax.axvline(x=0, color='grey', linestyle='--')

# Separate plot for Work Days
ax_wd = fig.add_subplot(gs[3])
for j, income in enumerate(income_groups):
    coef = rd_estimates[2][j]  # Work Days data
    std_err = std_errors[2][j]
    ci_low, ci_high = coef - z_score * std_err, coef + z_score * std_err  # 90% CI

    # Plot each point with CI lines and marker
    ax_wd.plot(coef, j, marker=markers[j], color=colors[j], label=income if j == 0 else "")
    ax_wd.hlines(j, ci_low, ci_high, color=colors[j], lw=2)

# Customize Work Days subplot
ax_wd.set_yticks(np.arange(len(income_groups)))
ax_wd.set_yticklabels(income_groups)
ax_wd.set_title(updated_variable_titles[3])
ax_wd.axvline(x=0, color='grey', linestyle='--')

# Legend for income levels
fig.legend(handles=[plt.Line2D([0], [0], marker=markers[i], color='w', markerfacecolor=colors[i], markersize=8) for i in range(len(income_groups))],
           labels=income_groups, loc='upper right', title="Income Level")

# Set the x-axis label at the very bottom
plt.figtext(0.5, 0.02, "RD Estimates (90% Confidence Interval)", ha="center", fontsize=12)

# Show the figure with adjusted layout
plt.tight_layout(rect=[0, 0.04, 0.85, 0.95])
plt.show()
                  

*/



*Figure 5:
use "C:\Users\rikhi\OneDrive - IIT Kanpur\Banks and inequality\ihdsbank.dta", clear

replace COTOTAL= COTOTAL*DEFLATOR if year==1
winsor2 COTOTAL, cuts (10 90) s(_w10) 

winsor2 COTOTAL, cuts (5 95) s(_w5)

egen gini_reg2 = gini(COTOTAL), by(DISTRICT year) weight(WT2012)

*** RD Plots
rdplot gini_reg2 b_ratio_dist_ex  if URBAN==0 & b_ratio_dist_ex>-1500 & b_ratio_dist_ex<1500, c(0)covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)

rdplot gini_reg2 b_ratio_dist_ex  if URBAN==1 & b_ratio_dist_ex>-1500 & b_ratio_dist_ex<1500, c(0) covs(c_dispop mof6_func_open_bnorrb_total_2005) p(1)


