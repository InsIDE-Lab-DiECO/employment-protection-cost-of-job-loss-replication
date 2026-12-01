// This version: March 2022


use "$data/alldata_march22", clear


/// Generate a monthly date variable starting from January 2009

g datevar=1 if month==1 &year==2009

foreach v of numlist 0/7 {
foreach n of numlist 0/11 {
local i =1
local z=`i'+`n'
local y=2009+`v'
replace datevar=`z' if year==`y'&month==`z'&`v'==0
replace datevar=`z'+12 if year==`y'&month==`z'&`v'==1
replace datevar=`z'+24 if year==`y'&month==`z'&`v'==2
replace datevar=`z'+36 if year==`y'&month==`z'&`v'==3
replace datevar=`z'+48 if year==`y'&month==`z'&`v'==4
replace datevar=`z'+60 if year==`y'&month==`z'&`v'==5
replace datevar=`z'+72 if year==`y'&month==`z'&`v'==6
replace datevar=`z'+84 if year==`y'&month==`z'&`v'==7
}
}

foreach n of numlist 0/5 {
local i =1
local z=`i'+`n'
local y=2017
replace datevar=`z'+96 if year==`y'&month==`z'
}


/// Retain only the first episode of job termination

g quit_epis=cond(month==month_end_date&year==year_end_date,1,0)

bys wid: egen nquit=total(quit_epis)
tab nquit

bys wid: generate eachquit = datevar if quit_epis==1

tempvar minquit
by wid: egen `minquit'=min(eachquit)

replace eachquit=`minquit' if eachquit==.
g time_end=datevar-eachquit
replace time_end=datevar-`minquit' if nquit>1


sum wid year month eid quit job_spell age  eachquit datevar nquit time_end first_rearn

replace first_rearn=0 if job_spell==0


table time_end d


local type "low_lab_costs soc_insur"
foreach l of local type {



tempvar aben_`l'
bys age: egen `aben_`l''=pctile(ben_`l'), p(25)
bys age month year: g hben_`l'=1 if ben_`l'>`aben_`l''
replace hben_`l'=0 if ben_`l'<=`aben_`l''
tab hben_`l'

label var hben_`l' "Cost reduction above the 25th percentile"
label def hben_`l' 0 "no" 1 "yes"
label values hben_`l' hben_`l' 

}

local type "perm"
foreach l of local type {


tempvar aint_hir_`l'
bys age: egen `aint_hir_`l''= pctile(int_hir_`l'), p(25)
bys age month year: g hint_hir_`l'=1 if int_hir_`l'>`aint_hir_`l''
replace hint_hir_`l'=0 if int_hir_`l'<=`aint_hir_`l''
tab hint_hir_`l'

label var hint_hir_`l' "Incentive distribution above the 25th percentile"
label def hint_hir_`l' 0 "no" 1 "yes"
label values hint_hir_`l' hint_hir_`l' 

tempvar mint_hir_`l'
bys age: egen `mint_hir_`l''= pctile(int_hir_`l'), p(75)
bys age month year: g mhint_hir_`l'=1 if int_hir_`l'>`mint_hir_`l''
replace mhint_hir_`l'=0 if int_hir_`l'<=`mint_hir_`l''
tab mhint_hir_`l'

label var mhint_hir_`l' "Incentive distribution above the 75th percentile"
label def mhint_hir_`l' 0 "no" 1 "yes"
label values mhint_hir_`l' mhint_hir_`l' 

}

tempvar flowsep
bys age rob: egen `flowsep'=pctile(month_flow_sep_emp), p(25)
bys age month year: g flowsep=1 if month_flow_sep_emp>`flowsep'
replace flowsep=0 if month_flow_sep_emp<=`flowsep'
tab flowsep

label var flowsep "Monthly separation flow above the 25th percentile"
label def flowsep 0 "no" 1 "yes"
label values flowsep flowsep

tempvar mflowsep
bys age rob: egen `mflowsep'=pctile(month_flow_sep_emp), p(75)
bys age month year: g mflowsep=1 if month_flow_sep_emp>`mflowsep'
replace mflowsep=0 if month_flow_sep_emp<=`mflowsep'
tab mflowsep

label var mflowsep "Monthly separation flow above the 75th percentile"
label def mflowsep 0 "no" 1 "yes"
label values mflowsep mflowsep



tempvar mnetjobflow
bys age rob: egen `mnetjobflow'=pctile(month_netflows), p(25)
bys age month year: g hnetjobflow=1 if month_netflows>`mnetjobflow'
replace hnetjobflow=0 if month_netflows<=`mnetjobflow'
tab hnetjobflow

label var hnetjobflow "Monthly net job flow above the 25th percentile"
label def hnetjobflow 0 "no" 1 "yes"
label values hnetjobflow hnetjobflow


 tempvar munc
bys age: egen `munc'=pctile(tot_mon_jobs), p(25)
bys age: g mhunc=1 if tot_mon_jobs>`munc'
replace mhunc=0 if tot_mon_jobs<=`munc'
tab mhunc

label var mhunc "Number of monthly job spells above the 25th percentile"
label def mhunc 0 "no" 1 "yes"
label values mhunc mhunc 



replace flagsector=0 if flagsector==.
g mob_reg=(row!=rob)
replace mob_reg=0 if mob_reg==.
tab mob_reg


replace past_exp_stock=0 if past_exp_stock==.
g flagzeroexp=(past_exp_stock==0)
label var flagzeroexp "Zero past experience"
label def flagzeroexp 0 "No" 1 "yes"
label values flagzeroexp flagzeroexp 

replace first_rearn=0 if first_rearn==.
g flagwagemis=(first_rearn==0)
label var flagwagemis "Missing first earnings"
label def flagwagemis 0 "No" 1 "yes"
label values flagwagemis flagwagemis 



tempvar aeduc
bys age: egen `aeduc'=pctile(aver_educ_jspell), p(25)
bys age: g haeduc=1 if educ>`aeduc'
replace haeduc=0 if educ<=`aeduc'
tab haeduc

label def haeduc 0 "lower than or equal to the 25th percentile" 1 "above the 25th percentile"
label values haeduc haeduc 


tempvar maeduc
bys age: egen `maeduc'=pctile(aver_educ_jspell), p(75)
bys age: g mhaeduc=1 if educ>`maeduc'
replace mhaeduc=0 if educ<=`maeduc'
tab mhaeduc

label def mhaeduc 0 "lower than or equal to the 75th percentile" 1 "above the 75th percentile"
label values mhaeduc mhaeduc

replace past_exp_stock=0 if flagzeroexp==1
sum wid past_exp*

 tempvar fapexp
bys age: egen `fapexp'=pctile(past_exp_stock), p(75)
bys age: g hfpexp=1 if past_exp_stock>`fapexp'
replace hfpexp=0 if past_exp_stock<=`fapexp'
tab hfpexp

label var hfpexp "Past experience above the 75th percentile"
label def hfpexp 0 "no" 1 "yes"
label values hfpexp hfpexp 



save "$data/alldata_march22", replace



