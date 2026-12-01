// This file creates the dataset using data from CICO (updated to II_TRIM_2017)
// This version: November 2019

use "$data/mydata_y41", clear

tab educ

tempvar myeduc
sort wid
egen `myeduc'=max(educ), by(wid)
by wid: replace educ=`myeduc' if educ==0 & `myeduc'>0


set more off
// Reclassify the job spell in the month in which the episode ends only if it lasts more than 14 days

replace job_spell=1 if job_spell==0&month==month_end_date&year==year_end_date&day_end_date>=15
replace job_spell=0 if job_spell==1&month==month_st_date&year==year_st_date&job_exp==0
tempvar flagt0
bys wid start_date: g `flagt0'=end_date-start_date if end_date!=.
replace job_spell=0 if `flagt0'<15


******************************************************************************************************************************
//// SUMMARY OF THE DATA STRUCTURE:                                                                                          *
// individuals first observed as hired by a given firm                                                                       *
// no information on initial conditions (it is not known whether this is the first job)                                      *
// potential transitions depend on the type of job contract                                                                  *
// transitions from permanent to temporary contracts are likely to be uncommon                                               *
// permanent job: transition towards a permanent job contract                                                                *
//                transition towards unemployment (out of the labour force, self-employment, professional occupations)       *
// temporary job: transition towards a temporary job contract                                                                *
//                transition towards a permanent job contract                                                                *
//                transition towards unemployment (out of the labour force, self-employment, professional occupations)       *
// individuals first observed as leaving a given firm                                                                        *
// no information on initial conditions (it is not known whether the lost job was the first one)                             *
// potential transitions depend on the type of job contract                                                                  *
// unemployment: transition towards a temporary job contract                                                                 *
//               transition towards a permanent job contract                                                                 *
//               transition towards unemployment (out of the labour force, self-employment, professional occupations)        *
******************************************************************************************************************************
***************************************************************************
// POTENTIAL OUTCOMES AT INDIVIDUAL LEVEL (EMPLOYEE)                      *
//                                                                        *                      
***************************************************************************
**************************************************************************************
// transition  to a job episode                                                      *
// transition toward a permanent episode                                             *
// calculated for each month in a given year                                         *
// job spell is an absorbing state (value equal to 1) up to the end of the job spell *
**************************************************************************************

// The individual is considered to be working in a given month if the job spell lasts more than 15 days
// We assume that the individual does not have an open-ended contract (which is quite unlikely) signed before 2008/2009
// but is instead unemployed (or out of the labour force)
bys wid: replace ch_firm=1 if eid[_n]!=eid[_n-1]&job_spell[_n]==job_spell[_n-1]&job_spell==1
tab ch_firm

/// Either overlapping or continuous spells within the same firm
bys wid:replace ch_job_same_firm=1 if eid[_n]==eid[_n-1]&job_spell[_n]==job_spell[_n-1]&job_spell==1&dur_job_spell[_n-1]!=dur_job_spell[_n]
tab ch_job_same_firm


/// Flag for transition to another sector
/// Flag for transition in another region of work
/// Flag for transition in another region of residence 
/// Flag for transition in another firm
/// Flag for transition in another occupation

foreach j of varlist eid sector row tojq {
tempvar flag`j'a
bys wid start_date: egen `flag`j'a'=max(`j')
tempvar flag`j'b
bys wid: gen `flag`j'b'=cond(wid[_n]==wid[_n-1]&`flag`j'a'[_n]!=`flag`j'a'[_n-1],1,0)
tempvar flag`j'
bys wid start_date: egen `flag`j''=max(`flag`j'b')
tab `flag`j''
g flag`j'=`flag`j''
}
label var flagsector "flag for changing sector"
label def flagsector 0 "no" 1 "yes"
label values flagsector flagsector 
label var flageid "flag for changing firm"
label def flageid 0 "no" 1 "yes"
label values flageid flageid 
label var flagrow "flag for changing region of working"
label def flagerow 0 "no" 1 "yes"
label values flagrow flagrow
label var flagtojq "flag for changing occupation"
label def flagtojq 0 "no" 1 "yes"
label values flagtojq flagrowtojq



**************************************************************************************
// Transition  to another permanent job episode                                      *
// calculated for each month in a given year                                         *
// job spell is an absorbing state (value equal to 1) up to the end of the job spell *
**************************************************************************************
bys wid: replace perm_perm=1 if eid[_n]!=eid[_n-1]&job_spell_perm[_n]==job_spell_perm[_n-1]&job_spell_perm==1
tempvar flagt1
bys wid start_date: egen `flagt1'=max(perm_perm)
bys wid: replace perm_perm=`flagt1' if perm_perm!=`flagt1' & job_spell==1
tab perm_perm


**************************************************************************************
// Transition  to an apprenticeship labour contract                                  *
// calculated for each month in a given year                                         *
// job spell is an absorbing state (value equal to 1) up to the end of the job spell *
**************************************************************************************
replace job_spell_appr=0 if job_spell==0



**************************************************************************************
// Transition  to a temporary labour contract                                        *
// calculated for each month in a given year                                         *
// job spell is an absorbing state (value equal to 1) up to the end of the job spell *
**************************************************************************************
replace job_spell_temp=0 if job_spell==0



***************************************************************************************************************
// probability of separation                                                                                  *
// calculated for each month in a given year                                                                  *
// Non-employment is an absorbing state (value equal to 1) up to the beginning of a new job spell             *                                                               
***************************************************************************************************************
tempvar flagt9a
bys wid start_date: gen `flagt9a'=cond(prob_sep==.,1,0)
tempvar flagt10a
bys wid start_date: egen `flagt10a'=max(`flagt9a')
replace prob_sep=. if prob_sep!=.&`flagt10a'==1&month<month_st_date&year==year_st_date
tempvar flagt11a
bys wid: egen `flagt11a'=min(year_st_date)
replace prob_sep=. if prob_sep!=.&month<month_st_date&year==`flagt11a'

replace prob_sep=0 if job_spell==1&(year<year_end_date|year==year_end_date&month<month_end_date)


***************************************************************************
//  POTENTIAL COVARIATES: EMPLOYEE CHARACTERISTICS                      *
***************************************************************************
**************************************************************************
// Job experience in days specific to each job episode                   *
**************************************************************************
replace job_exp=(end_date-start_date) if month==month_st_date&month==month_end_date&year==year_st_date&year==year_end_date
replace job_exp=(30-day_st_date) if month==month_st_date&(month!=month_end_date|month==month_end_date&year!=year_end_date)&year==year_st_date&(month==4|month==6|month==9|month==11)
replace job_exp=(31-day_st_date) if month==month_st_date&(month!=month_end_date|month==month_end_date&year!=year_end_date)&year==year_st_date&(month==1|month==3|month==5|month==7|month==8|month==10|month==12)
replace job_exp=(28-day_st_date) if month==month_st_date&(month!=month_end_date|month==month_end_date&year!=year_end_date)&year==year_st_date&(month==2&year!=2012)
replace job_exp=(29-day_st_date) if month==month_st_date&(month!=month_end_date|month==month_end_date&year!=year_end_date)&year==year_st_date&(month==2&year==2012)


*********************************************************************************
// Monthly total stock of job experience (in days)                            *   
*********************************************************************************
tempvar flagt9
gen `flagt9'=start_date if month_st_date==6&day_st_date==1&year_st_date==2009
tempvar flagt10
bys month year: egen `flagt10'=max(`flagt9') 
tempvar flagt11
gen `flagt11'=`flagt10'-start_date if month==6&year==2009&job_spell==1
replace `flagt11'=0 if `flagt11'==.
tempvar flagt12
gen `flagt12'=job_exp+`flagt11' 
replace `flagt12'=job_exp if month_st_date==6 & year_st_date==2009 
sort wid year month 
by wid (year month): g stock_job_exp=sum(`flagt12')
label var stock_job_exp "Monthly total stock of job experience in days at the end of the month"
label values stock_job_exp stock_job_exp


*********************************************************************************
// Monthly stock of job experience for a given labour contract (in days)       *   
*********************************************************************************
sort wid start_date year month 
by wid start_date (year month): g js_stock_job_exp=sum(`flagt12')
label var js_stock_job_exp "Monthly job specific stock of experience in days at the end of the month"
label values js_stock_job_exp stock_job_exp


set more off
*********************************************************************************
// Monthly total stock of past job experience   (in days)                       *
// pre-determined (fixed) with respect to the current job spell                 *   
*********************************************************************************
tempvar flagt13
sort wid year month
gen `flagt13'=cond(start_date[_n]!=start_date[_n-1]&wid[_n]==wid[_n-1],1,0)
tempvar flagt14
by wid (year month): gen `flagt14'=sum(`flagt13')
tempvar flagt14a
g `flagt14a'=0 if `flagt14'==0
sort wid year month
replace `flagt14a'=stock_job_exp[_n-1] if `flagt14'[_n]>`flagt14'[_n-1]
sort wid start_date year month
tempvar flagt14b
by wid start_date (year month): egen `flagt14b'=max(`flagt14a')
g past_exp_stock=`flagt14b'
label var past_exp_stock "Stock of past job experience in days at the beginning of the new job spell"
label values past_exp_stock past_exp_stock

******************************************************************************************************************************************
// duration of no-employment spell in days at the end of the month                                                                       *
// unemployment spell specific to each job episode                                                                                       *
******************************************************************************************************************************************
replace no_emp=(30-job_exp) if month==month_st_date&(month==4|month==6|month==9|month==11)
replace no_emp=(31-job_exp) if month==month_st_date&(month==1|month==3|month==5|month==7|month==8|month==10|month==12)
replace no_emp=(28-job_exp) if month==month_st_date&(month==2&year!=2012)
replace no_emp=(29-job_exp) if month==month_st_date&(month==2&year==2012)

**********************************************************************************************************************************
// Monthly total stock of non-employment calculated at the beginning of the new job spell                                        *   
**********************************************************************************************************************************
tempvar flagt15
gen `flagt15'=`flagt10'-end_date if month==6&year==2009&job_spell==0
replace `flagt15'=0 if (`flagt15'==.|`flagt15'<0)
tempvar flagt16
gen `flagt16'=no_emp+`flagt15' 
sort wid year month 
by wid (year month): g stock_no_emp=sum(`flagt16')
label var stock_no_emp "Stock of no-employment spell in days at the end of the month"
label values stock_no_emp stock_no_emp



drop _*

***** Select relevant variables

 macro def X "gender  mis_edu first_rearn ben_low_lab_costs ben_soc_insur int_hir_perm month_flow_sep_emp month_netflows tot_mon_jobs past_exp_stock aver_educ_jspell firm_size_a15"
 macro def X1 "flagsector cit ror  sect tojq year_end_date day_end_date month_end_date day_st_date "

 keep wid month year age rob eid $X $X1 yob  job_spell job_spell_appr year_st_date y_unemp sector law92 job_spell_perm row whfi educ month_st_date self_emp geo_area
 keep if age>14

 tab yob

 sort wid month year
save "$data/mydata_younger41", replace
 
 




