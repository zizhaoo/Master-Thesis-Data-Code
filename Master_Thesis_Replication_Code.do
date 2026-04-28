* ==========================================
* Master Thesis Replication Code
* Author: Zizhao Huang
* ==========================================

* Load the finalized, anonymized replication dataset
use "Master_Thesis_Replication_Data.dta", clear

* ==========================================
* 1. Descriptive statistics
* ==========================================
reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)
keep if e(sample)
eststo clear
estpost summarize GI GU TotalGI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE RD SA, detail
esttab . using "Table2_Descriptive_Statistics.rtf", replace ///
    cells("count(fmt(%9.0fc)) mean(fmt(%9.3f)) sd(fmt(%9.3f)) p50(fmt(%9.3f)) min(fmt(%9.3f)) max(fmt(%9.3f))") ///
    title("Table 2: Descriptive Statistics") ///
    nomtitle nonumber noobs

* ==========================================
* 2. Baseline Regression
* ==========================================
eststo clear
eststo m1: reghdfe GI Treat_Post, absorb(stkcd year) vce(r)
estadd local Controls "NO"  
estadd local FirmFE "YES"
estadd local YearFE "YES"

eststo m2: reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)
estadd local Controls "YES" 
estadd local FirmFE "YES"
estadd local YearFE "YES"

esttab m1 m2 using "Table3_Baseline_Regression.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    scalars("Controls Controls" "FirmFE Firm FE" "YearFE Year FE" "N Observations" "r2_a Adj. R-squared") ///
    compress nogap title("Table 3 Baseline regression results")

* ==========================================
* 3. Parallel trends
* ==========================================
capture drop relative_time
gen relative_time = year - 2014
forvalues i = 6(-1)1 {
    capture drop pre_`i'
    gen pre_`i' = (relative_time == -`i') * Treat
}
capture drop current
gen current = (relative_time == 0) * Treat
forvalues i = 1/6 {
    capture drop post_`i'
    gen post_`i' = (relative_time == `i') * Treat
}

eststo clear
reghdfe GI pre_6 pre_5 pre_4 pre_3 pre_2 pre_1 o.current post_1 post_2 post_3 post_4 post_5 post_6 Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)

graph set window fontface "Times New Roman"
coefplot, omitted ///
   keep(pre_* current post_*) ///
   order(pre_6 pre_5 pre_4 pre_3 pre_2 pre_1 current post_1 post_2 post_3 post_4 post_5 post_6) /// 
   coeflabels(pre_6 = "-6" pre_5 = "-5" pre_4 = "-4" pre_3 = "-3" pre_2 = "-2" pre_1 = "-1" ///
              current = "0" post_1 = "1" post_2 = "2" post_3 = "3" ///
              post_4 = "4" post_5 = "5" post_6 = "6") ///
   vertical ///
   yline(0, lcolor(gs8) lpattern(dash)) /// 
   xline(7, lcolor(black) lpattern(shortdash)) /// 
   ytitle("Dynamic Effect of Policy", size(medsmall) margin(r=2)) /// 
   xtitle("Years before/after Pilot ETS", size(medsmall) margin(t=3)) /// 
   ylabel(, labsize(small) angle(0)) /// 
   xlabel(, labsize(small)) /// 
   addplot(line @b @at, lcolor(ebblue) lwidth(medthick)) /// 
   ciopts(recast(rcap) lcolor(ebblue) lwidth(thin)) /// 
   msymbol(Oh) mcolor(ebblue) msize(medium) /// 
   scheme(s1mono) graphregion(color(white)) /// 
   legend(off) /// 
   levels(95) /// 
   title("The Dynamic Impact of Pilot ETS on Green Innovation", size(medium) margin(b=3))
graph export "Parallel_trend_chart.png", as(png) replace width(1200) height(800)

* ==========================================
* 4. Placebo test
* ==========================================
use "Master_Thesis_Replication_Data.dta", clear
graph set window fontface "Times New Roman"
save "placebo_main.dta", replace

reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)

local true_b = _b[Treat_Post]
local true_b_disp : display %5.3f `true_b'

preserve
keep if Treat == 1
duplicates drop stkcd, force
local treat_num = r(N)
restore

set seed 123456
mat b = J(500,1,0)
mat se = J(500,1,0)
mat p = J(500,1,0)

forvalues i = 1/500 {
    if mod(`i', 50) == 0 {
        di "Running simulation `i'..."
    }

    use "placebo_main.dta", clear
    keep stkcd
    duplicates drop stkcd, force

    sample `treat_num', count
    gen fake_Treat = 1
    save "placebo_fake_treat.dta", replace

    use "placebo_main.dta", clear
    merge m:1 stkcd using "placebo_fake_treat.dta"
    replace fake_Treat = 0 if _merge == 1
    drop _merge

    gen fake_DID = fake_Treat * Post

    qui reghdfe GI fake_DID Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)
    
    mat b[`i',1] = _b[fake_DID]
    mat se[`i',1] = _se[fake_DID]
    mat p[`i',1] = 2*ttail(e(df_r), abs(_b[fake_DID]/_se[fake_DID]))
}

clear
svmat b, names(coef)
svmat se, names(se)
svmat p, names(pvalue)
drop if pvalue1 == .

label var pvalue1 "P-value"
label var coef1 "Estimated Coefficient"

twoway (kdensity coef1, lcolor(ebblue) yaxis(2)) /// 
       (scatter pvalue1 coef1, msymbol(smcircle_hollow) mcolor(gs8) yaxis(1)), /// 
       ytitle("P-value", axis(1) margin(r=2)) /// 
       ytitle("Density", axis(2) margin(l=2)) /// 
       ylabel(0(0.2)1, axis(1) angle(0) format(%7.1f) labsize(small)) ///
       ylabel(, axis(2) angle(0) labsize(small)) ///
       xlabel(-0.1(0.05)0.2, format(%7.2f) labsize(small)) /// 
       xlabel(0.175, add custom labcolor(red) labsize(small) format(%4.3f)) ///
       xscale(range(-0.1 0.2)) ///
       xline(0.175, lcolor(red) lwidth(medium) lpattern(dash)) /// 
       xline(0, lcolor(black) lwidth(thin) lpattern(solid)) /// 
       yline(0.1, lcolor(black) lwidth(thin) lpattern(dash)) /// 
       xtitle("Estimated Coefficient", margin(t=2)) /// 
       legend(order(1 "Kernel Density" 2 "P-value") position(6) rows(1) region(lcolor(white))) ///
       scheme(s1mono) graphregion(color(white)) /// 

graph export "Placebo_Test_Final.png", as(png) replace width(1200) height(800)

capture erase "placebo_main.dta"
capture erase "placebo_fake_treat.dta"

* ==========================================
* 5. Alternative measure of green innovation
* ==========================================
use "Master_Thesis_Replication_Data.dta", clear
eststo clear

eststo model1: reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)
eststo model2: reghdfe GU Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)
eststo model3: reghdfe TotalGI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)

estadd local Controls "YES" : model1 model2 model3
estadd local Firm_FE "YES" : model1 model2 model3
estadd local Year_FE "YES" : model1 model2 model3

esttab model1 model2 model3 using "Table5_Robustness.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    mtitles("Green Invention" "Green Utility" "Total Green Patents") ///
    scalars("Controls Controls" "Firm_FE Firm FE" "Year_FE Year FE" "N Observations" "r2_a Adj. R-squared") ///
    compress nogap title("Table 5 Robustness Check: Alternative Dependent Variables")

* ==========================================
* 6. Adjusting the sample period
* ==========================================
eststo clear
eststo robust_time: reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE if year >= 2009 & year <= 2019, absorb(stkcd year) vce(r)

estadd local Controls "YES" : robust_time
estadd local Firm_FE "YES" : robust_time
estadd local Year_FE "YES" : robust_time

esttab robust_time using "Table6_TimeWindow.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    scalars("Controls Controls" "Firm_FE Firm FE" "Year_FE Year FE" "N Observations" "r2_a Adj. R-squared") ///
    compress nogap title("Table 6 Robustness Check: Adjusting the Time Window")

* ==========================================
* 7. Enterprise ownership heterogeneity
* ==========================================
eststo clear
eststo model_soe: qui reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow if SOE == 1, absorb(stkcd year) vce(r)
eststo model_nonsoe: qui reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow if SOE == 0, absorb(stkcd year) vce(r)

estadd local Control "YES" : model_soe model_nonsoe
estadd local Firm_FE "YES" : model_soe model_nonsoe
estadd local Year_FE "YES" : model_soe model_nonsoe

esttab model_soe model_nonsoe using "Table7_Heterogeneity_SOE.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    mtitles("SOEs" "non-SOEs") /// 
    scalars("Control Control" "Firm_FE Firm FE" "Year_FE Year FE" "N N" "r2_a R2") /// 
    compress nogap title("Table 7 Examination of heterogeneity of enterprise ownership")

* ==========================================
* 8. Firm size heterogeneity
* ==========================================
capture drop avg_size Large_Firm med_avg_size
bysort stkcd: egen avg_size = mean(Size) 
egen med_avg_size = median(avg_size)
gen Large_Firm = (avg_size >= med_avg_size)

eststo clear
eststo model_large: qui reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE if Large_Firm == 1, absorb(stkcd year) vce(r)
eststo model_small: qui reghdfe GI Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE if Large_Firm == 0, absorb(stkcd year) vce(r)

estadd local Control "YES" : model_large model_small
estadd local Firm_FE "YES" : model_large model_small
estadd local Year_FE "YES" : model_large model_small

esttab model_large model_small using "Table8_Heterogeneity_Size.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    mtitles("Large Firms" "Small Firms") /// 
    scalars("Control Control" "Firm_FE Firm FE" "Year_FE Year FE" "N N" "r2_a R2") ///
    compress nogap title("Table 8 Heterogeneity Analysis based on Firm Size")

* ==========================================
* 9. Mechanism analysis
* ==========================================
eststo clear
eststo Mech_RD: qui reghdfe RD Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)

estadd local Control "YES" : Mech_RD
estadd local Firm_FE "YES" : Mech_RD
estadd local Year_FE "YES" : Mech_RD

esttab Mech_RD using "Table10_Mechanism.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    mtitles("R&D Investment") /// 
    scalars("Control Control" "Firm_FE Firm FE" "Year_FE Year FE" "N N" "r2_a R2") ///
    compress nogap title("Table 10 Mechanism Analysis")
    
eststo clear
eststo Mech_FC: qui reghdfe SA Treat_Post Size Lev ROA FirmAge Growth Cashflow SOE, absorb(stkcd year) vce(r)

estadd local Control "YES" : Mech_FC
estadd local Firm_FE "YES" : Mech_FC
estadd local Year_FE "YES" : Mech_FC

esttab Mech_FC using "Table11_Mechanism_FC.rtf", replace ///
    b(%9.4f) se(%9.4f) star(* 0.1 ** 0.05 *** 0.01) ///
    keep(Treat_Post _cons) ///
    order(Treat_Post _cons) ///
    mtitles("Financing Constraints") /// 
    scalars("Control Control" "Firm_FE Firm FE" "Year_FE Year FE" "N N" "r2_a R2") ///
    compress nogap title("Table 11 Mechanism Analysis: Financing Constraints")
