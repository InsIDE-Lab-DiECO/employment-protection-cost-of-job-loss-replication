set emptycells drop
set matsize 11000


 use "$data/FS_working_sample", clear
sort wid year month

local controls "gender  rob cit  educ row  mob_reg  tojq sector firm_size_a15  mis_edu first_rearn  job_spell job_spell_perm  self_emp  haeduc mhaeduc  hfpexp flagsector mhunc mflowsep hnetjobflow hint_hir_perm  hben_low_lab_costs hben_soc_insur "

keep wid year  layoffs month eid quit age age  eachquit datevar nquit time_end first_real_earnings first_rearn d yob lw whfi year_end_date job_spell_appr  `controls' month_end_date year_st_date month_st_date



/*
Select each subsample one at a time to replicate Figure 3:
/// subsample for those laid off
keep if layoffs==1
/// subsample for those not laid off
keep if layoffs==0
*/

/*
Select each subsample one at a time to replicate Figure 4:
g quits=cond(whfi==3|whfi==4|whfi==5|whfi==21,1,0)
g quit_end=cond(time_end==0&quits==1,1,0)
bys wid: egen quit_wid=max(quit_end)
/// non-quitters
keep if quit_wid==0
/// quitters
keep if quit_wid==1
*/

/// Heterogeneity analysis
// Select each subsample one at a time to replicate Figures 6, 7, and 8
/*
/// by gender
*keep if gender==1
*keep if gender==0

/// by education degree
*keep if educ>20
*keep if educ<=20

/// by age
/// above median age
*keep if medage==1
/// below median age
*keep if medage==0

/// by geographical location
g south=cond(row==2|row==4|row==5|row==12|row==14|row==15|row==16,1,0)
/// southern regions
*keep if south==1
/// non-southern regions
*keep if south==0

/// by sector switchers
g sect_end=cond(time_end==0,sector,0)
bys wid: egen sect_wid=max(sect_end)
g movers=cond(time_end>0&sector!=sect_wid,1,0)
bys wid: egen sect_movers=max(movers)
/// stayers
*keep if sect_movers==0
/// movers
*keep if sect_movers==1

/// by hours arrangements
g part_time=cond(tot>=2&tot<=4,1,0)
/// full time
*keep if part_time==0
/// part time
*keep if part_time==1
*/


tempvar mysample1
g `mysample1'=cond(year_end_date>2009&(year_end_date<2013|year_end_date==2013&month<=6),1,0)
tab `mysample1'

tempvar mysample
bys wid: egen `mysample'=max(`mysample1')

tab `mysample'
keep if `mysample'==1


tempvar myd
g  `myd'=d if time_end==0

tempvar myevent
g  `myevent'=1 if time_end==0
egen n_events=count(`myevent'), by(wid)
tab n_events

bys wid n_events: egen myd=max(`myd')


tab time_end





egen wave=group(year month)
tab wave


/// untreated group:  job termination in waves 19-30
/// treated group: job termination in waves 43-54

g wave_endjob= wave if time_end==0
tab wave_endjob
bys wid: egen wave_endjob_copy = min(wave_endjob) // fill in the wave of ending a job within an wid
replace wave_endjob = wave_endjob_copy
drop wave_endjob_copy





keep if time_end>=-13&time_end<34

////Balanced event-study panel
bys wid: gen N = _N
tab N
keep if N == 47



keep if yob>=1968
* Generate counts for each cohort: treated group

foreach i of numlist 43/54 {
count if wave_endjob == `i'
global c_`i' = r(N)
}

 g w=first_real_earnings

keep lw job_spell wid time_end wave_endjob wave job_spell_perm w

* Generate calendar and event time and cohort dummies
xi i.wave 
tab time_end, gen(evt_time_)
tab wave_endjob, gen(wave_endjob_)

sum wave_endjob_*

replace lw=. if job_spell==0

*** change here to select the outcome
	local outcome "w"

	*****other outcomes
	*local outcome "job_spell_perm job_spell"
//Estimation
*/
foreach var of local outcome {

{
* Estimate two-way FE 

reghdfe `var' evt_time_2-evt_time_12 evt_time_14-evt_time_47 _Iwave_* if wave_endjob>=43&wave_endjob<=54,   absorb(wid)

// store results
mat b = e(b)
mat b = b[.,1..45]
mat V = vecdiag(e(V))
mat V = V[.,1..45]	
mat b2way_hrs = b', V'
matrix list b2way_hrs



* Interaction weighted (IW) estimator 

// Obtain variance by estimating the share of each cohort
preserve
estimates clear
	forval yy = 27(1)38 {
reg wave_endjob_`yy' evt_time_1-evt_time_47, nocons

	estimates store waveendjob_`yy'
}
suest waveendjob_27 waveendjob_28 waveendjob_29 waveendjob_30 waveendjob_31 waveendjob_32 waveendjob_33 waveendjob_34 waveendjob_35 waveendjob_36 waveendjob_37 waveendjob_38, vce(robust)

// Store the variance-covariance matrix (564×564), where each 47×47 block corresponds to a separate regression
matrix V = e(V)
//// To extract sub-matrices, install the user-written package "matselrc"
matselrc V Vcov, r(1/47,48/94,95/141,142/188,189/235,236/282,283/329,330/376,377/423,424/470,471/517,518/564) c(1/47,48/94,95/141,142/188,189/235,236/282,283/329,330/376,377/423,424/470,471/517,518/564)
restore


	

// Saturated specification as in equation (11) of Sun and Abraham (2021)
// Estimate a linear two-way FE specification saturated with interactions between relative time and cohort indicators
foreach vv of varlist evt_time_* {
	forval i = 43(1)54 {
		gen `vv'_`i' = `vv' * (wave_endjob == `i')
	}
}

global rhs_rel_year_i ""
foreach j of numlist 43/54 {
global rhs_rel_year_i  "$rhs_rel_year_i  evt_time_2_`j' evt_time_3_`j'  evt_time_4_`j' evt_time_5_`j' evt_time_6_`j' evt_time_7_`j' evt_time_8_`j' evt_time_9_`j' evt_time_10_`j' evt_time_11_`j' evt_time_12_`j'"
global rhs_rel_year_i  "$rhs_rel_year_i evt_time_14_`j' evt_time_15_`j' evt_time_16_`j'  evt_time_17_`j' evt_time_18_`j' evt_time_19_`j' evt_time_20_`j' evt_time_21_`j' evt_time_22_`j' evt_time_23_`j' evt_time_24_`j' evt_time_25_`j'  "
global rhs_rel_year_i  "$rhs_rel_year_i evt_time_26_`j' evt_time_27_`j' evt_time_28_`j'  evt_time_29_`j' evt_time_30_`j' evt_time_31_`j' evt_time_32_`j' evt_time_33_`j' evt_time_34_`j' evt_time_35_`j'   "
global rhs_rel_year_i  "$rhs_rel_year_i evt_time_36_`j' evt_time_37_`j' evt_time_38_`j'  evt_time_39_`j' evt_time_40_`j' evt_time_41_`j' evt_time_42_`j' evt_time_43_`j' evt_time_44_`j' evt_time_45_`j' evt_time_46_`j' evt_time_47_`j'   "

}

reghdfe `var' $rhs_rel_year_i _Iwave_* if wave_endjob>=43&wave_endjob<=54,   absorb(wid)
mat b = e(b)
mat V = vecdiag(e(V))

foreach n of numlist 43/54{
local h =(`n'-43)
local q =`h'*45
local m = 1 + `q'
local j = 11 + `q'
local z = 12 +  `q'
local w = 45 + `q'
mat b_`n' = (b[.,`m'..`j'],0,b[.,`z'..`w'])
mat V_`n' = (V[.,`m'..`j'],0,V[.,`z'..`w'])
}

// Take a weighted average of estimates from the saturated specification to form the IW estimator
// Variance estimates for the IW estimator follow from Proposition 6 in the appendix of Sun and Abraham (2021)
	mat biw_long = b // copy the coefficients from the saturated specification, to add to variance estimates later
	// c(1,...760) are coeff. on evt_time_2 from the saturated regression for cohorts 17...42
	matselrc biw_long tempb, c(1,46,91,136,181,226,272,317,362,407,452,497)	
	matselrc Vcov tempVcov, r(2,49,96,143,190,237,284,331,378,425,472,519) c(2,49,96,143,190,237,284,331,378,425,472,519)
	matrix temp = tempb*tempVcov*tempb'
	
	

	local all=($c_43+$c_44+$c_45+$c_46+$c_47+$c_48+$c_49+$c_50+$c_51+$c_52+$c_53+$c_54)
	di `all'
	 
	lincom $c_43/`all'*evt_time_2_43 + $c_44/`all'*evt_time_2_44+$c_45/`all'*evt_time_2_45 + $c_46/`all'*evt_time_2_46+$c_47/`all'*evt_time_2_47 + $c_48/`all'*evt_time_2_48+$c_49/`all'*evt_time_2_49 + $c_50/`all'*evt_time_2_50+$c_51/`all'*evt_time_2_51 + $c_52/`all'*evt_time_2_52+ $c_53/`all'*evt_time_2_53+ $c_54/`all'*evt_time_2_54
	
		matrix b = r(estimate)
	matrix V = (r(se)^2 + temp)


	// c(2,...365) are coeff. on evt_time_3 from the saturated regression for cohorts 19...30...so on so forth up to on evt_time_12
	foreach i of numlist 3 / 12 {
	local j = `i' - 1
	local z = `j' + 45
	local m = `z' + 45
	local x = `m' + 45
	local u = `x' + 45
	local y = `u' + 45
	local c = `y' + 45
	local d = `c' + 45
	local e = `d' + 45
	local f = `e' + 45
	local g = `f' + 45
	local h = `g' + 45
	matselrc biw_long tempb, c(`j',`z',`m',`x',`u',`y',`c',`d',`e',`f',`g',`h')
	local k = `i'
	local l = `k' + 47
	local o = `l' + 47
	local p = `o' + 47
	local v = `p' + 47
	local q = `v' + 47
	local s = `q' + 47
	local t = `s' + 47
	local a = `t' + 47
	local b = `a' + 47
	local r = `b' + 47
	local w = `r' + 47
	matselrc Vcov tempVcov, r(`k',`l',`o',`p',`v',`q',`s',`t',`a',`b',`r',`w') c(`k',`l',`o',`p',`v',`q',`s',`t',`a',`b',`r',`w')
	matrix temp = tempb*tempVcov*tempb'

	lincom $c_43/`all'*evt_time_`i'_43 + $c_44/`all'*evt_time_`i'_44+$c_45/`all'*evt_time_`i'_45 + $c_46/`all'*evt_time_`i'_46+$c_47/`all'*evt_time_`i'_47 + $c_48/`all'*evt_time_`i'_48+$c_49/`all'*evt_time_`i'_49 + $c_50/`all'*evt_time_`i'_50+$c_51/`all'*evt_time_`i'_51 + $c_52/`all'*evt_time_`i'_52+ $c_53/`all'*evt_time_`i'_53+ $c_54/`all'*evt_time_`i'_54
	matrix b = b \ r(estimate)
	matrix V = V \ (r(se)^2 + temp)
}

	// evt_time_13 is normalized to be zero
	matrix b = b \ 0
 	matrix V = V \ 0

	
	
		// c(12,...375) are coeff. on evt_time_14 from the saturated regression for cohorts 17...42...so on so forth up to on evt_time_35
		foreach i of numlist 14 / 47 { 
	local j = `i' - 2
	local z = `j' + 45
	local m = `z' + 45
	local x = `m' + 45
	local u = `x' + 45
	local y = `u' + 45
	local c = `y' + 45
	local d = `c' + 45
	local e = `d' + 45
	local f = `e' + 45
	local g = `f' + 45
	local h = `g' + 45
	matselrc biw_long tempb, c(`j',`z',`m',`x',`u',`y',`c',`d',`e',`f',`g',`h')
	local k = `i' 
	local l = `k' + 47
	local o = `l' + 47
	local p = `o' + 47
	local v = `p' + 47
	local q = `v' + 47
	local s = `q' + 47
	local t = `s' + 47
	local a = `t' + 47
	local b = `a' + 47
	local r = `b' + 47
	local w = `r' + 47
	di `w'
	matselrc Vcov tempVcov, r(`k',`l',`o',`p',`v',`q',`s',`t',`a',`b',`r',`w') c(`k',`l',`o',`p',`v',`q',`s',`t',`a',`b',`r',`w')
	matrix temp = tempb*tempVcov*tempb'

	lincom $c_43/`all'*evt_time_`i'_43 + $c_44/`all'*evt_time_`i'_44+$c_45/`all'*evt_time_`i'_45 + $c_46/`all'*evt_time_`i'_46+$c_47/`all'*evt_time_`i'_47 + $c_48/`all'*evt_time_`i'_48+$c_49/`all'*evt_time_`i'_49 + $c_50/`all'*evt_time_`i'_50+$c_51/`all'*evt_time_`i'_51 + $c_52/`all'*evt_time_`i'_52+ $c_53/`all'*evt_time_`i'_53+ $c_54/`all'*evt_time_`i'_54
	matrix b = b \ r(estimate)
	matrix V = V \ (r(se)^2 + temp)
}

	mat biw_hrs = b,V,b_43',V_43',b_44',V_44',b_45',V_45',b_46',V_46',b_47',V_47',b_48',V_48',b_49',V_49',b_50',V_50',b_51',V_51',b_52',V_52',b_53',V_53',b_54',V_54'

	
// Export results to an Excel spreadsheet
clear
global n_obs = 46
set obs $n_obs
gen y = _n-13 // generate relative year

* two-way FE estimates
mat b2way_hrs = b2way_hrs[1..11,.]\(0,0)\b2way_hrs[12..45,.] // fill in zeros for evt_time_13, which are normalized to zero
matrix list b2way_hrs
svmat b2way_hrs 

gen ci1_u = sqrt(b2way_hrs2)*1.96+b2way_hrs1
gen ci1_l = -sqrt(b2way_hrs2)*1.96+b2way_hrs1
gen sd1 = sqrt(b2way_hrs2)

* IW estimates
svmat biw_hrs

gen ci2_u = sqrt(biw_hrs2)*1.96+biw_hrs1
gen ci2_l = -sqrt(biw_hrs2)*1.96+biw_hrs1
gen sd2 = sqrt(biw_hrs2)
* CATTs estimates are biw_hrs17 - biw_hrs42
matrix list biw_hrs
foreach j of numlist 43/54 {
local z=`j'-39
local h =`z' + 1*(`j'-43)
gen sd`j'=sqrt(biw_hrs`h')
}
keep y b2way_hrs1 sd1 ci1_u ci1_l biw_hrs1 sd2 ci2_u ci2_l biw_hrs3 biw_hrs5 biw_hrs7 biw_hrs9 biw_hrs11 biw_hrs13 biw_hrs15 biw_hrs17 biw_hrs19 biw_hrs21 biw_hrs23 biw_hrs25 sd43 sd44 sd45 sd46 sd47 sd48 sd49 sd50 sd51 sd52 sd53 sd54


order y b2way_hrs1 sd1 ci1_u ci1_l biw_hrs1 sd2 ci2_u ci2_l biw_hrs3 biw_hrs5 biw_hrs7 biw_hrs9 biw_hrs11 biw_hrs13  biw_hrs15 biw_hrs17 biw_hrs19 biw_hrs21 biw_hrs23 biw_hrs25 sd43 sd44 sd45 sd46 sd47 sd48 sd49 sd50 sd51 sd52 sd53 sd54

export delimited using "$csv/IW_tr33m`var'.csv", replace


}
}
