set emptycells drop
set matsize 11000
cap log close


global data "C:\Users\IDS79777052\Dropbox\FS_EPL_Cost_of_job_loss\data\"
global tables "C:\Users\IDS79777052\Dropbox\FS_EPL_Cost_of_job_loss\Replication files_0725-14408_FrancesconiSonedda\tables\"


 use "$data/FS_working_sample", clear
sort wid year month

drop tenure

gen first_of_month = mdy(month, 1, year)
gen end_prev_month = first_of_month - 1

gen stdate=mdy(month_st_date,day_st_date,year_st_date)

gen tenuredays = end_prev_month - stdate
replace tenuredays =0 if tenuredays<0


local controls "gender age tenuredays  educ first_rearn first_real_earnings job_spell job_spell_perm  self_emp   hfpexp   mflowsep hnetjobflow   hben_low_lab_costs "

keep wid year  layoffs month eid quit age  past_exp_stock firm_size_a15 ror row rob eachquit datevar nquit time_end first_rearn d yob lw whfi year_end_date job_spell_appr  `controls' month_end_date year_st_date month_st_date



replace gender=0 if gender==2
g less_secondary=cond(educ<=20,1,0)
g secondary=cond(educ>20 &educ<=40,1,0)
g higher_educ=cond(educ>40,1,0)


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


g quit_prob=cond(whfi==3|whfi==4|whfi==5,1,0)
g temp_job=cond(whfi==254,1,0)
g layoffs_prob=cond(whfi==1|whfi==14|whfi==13|whfi==11|whfi==19|whfi==20,1,0)



egen wave=group(year month)
tab wave


/// untreated group: those who end their job in waves 19-30
/// treated group: those who end their job in waves 43-54

g wave_endjob= wave if time_end==0
tab wave_endjob
bys wid: egen wave_endjob_copy = min(wave_endjob) // fill in the wave of ending a job within an wid
replace wave_endjob = wave_endjob_copy
drop wave_endjob_copy





keep if time_end>=-13&time_end<34

//// Balanced event 
bys wid: gen N = _N
tab N
keep if N == 47



keep if yob>=1968

g w=first_real_earnings


* Generate calendar and event time and cohort dummies
xi i.wave 
tab time_end, gen(evt_time_)
tab wave_endjob, gen(wave_endjob_)

sum wave_endjob_*
drop myd
g myd=0 if wave_endjob>=19&wave_endjob<=30
replace myd=1 if wave_endjob>=43&wave_endjob<=54
g myc=cond(myd==.,1,0)



local controls " age gender less_secondary secondary higher_educ hfpexp  mflowsep hnetjobflow hben_low_lab_costs tenuredays past_exp_stock firm_size_a15  quit_prob  temp_job  layoffs_prob  job_spell job_spell_perm  self_emp  w"

local if "if time_end>=-13&time_end<=33"
local ifpre "if time_end>=-13&time_end<0"

local if0 "if myd==0&time_end>=-13&time_end<=33"
local if1 "if myd==1&time_end>=-13&time_end<=33"
local if2 "if myc==1&time_end>=-13&time_end<=33"

local if0b "if myd==0&time_end<0&time_end>=-13"
local if1b "if myd==1&time_end<0&time_end>=-13"
local if2b "if myc==1&time_end<0&time_end>=-13"

sum `controls' `if0' 
sum `controls' `if1' 
sum `controls' `if2' 

foreach v of local controls {
estpost tabstat `v' `if0', statistics(sd)
mat sd`v'0=e(sd)
local sd_`v'0 = round(sd`v'0[1,1],0.0001)
	di `sd_`v'0'	
}

foreach v of local controls {
estpost tabstat `v' `if1', statistics(sd)
mat sd`v'1=e(sd)
local sd_`v'1 = round(sd`v'1[1,1],0.0001)
	di `sd_`v'1'	
}

foreach v of local controls {
estpost tabstat `v' `if2', statistics(sd)
mat sd`v'2=e(sd)
local sd_`v'2 = round(sd`v'2[1,1],0.0001)
	di `sd_`v'2'	
}

foreach v of local controls {
estpost tabstat `v' if myc==0&time_end>=-13&time_end<=33, statistics(sd)
mat sd`v'3=e(sd)
local sd_`v'3 = round(sd`v'3[1,1],0.0001)
	di `sd_`v'3'	
}



foreach v of local controls {
estpost tabstat `v' `if0b', statistics(sd)
mat sd`v'0b=e(sd)
local sd_`v'0b = round(sd`v'0b[1,1],0.0001)
	di `sd_`v'0b'	
}

foreach v of local controls {
estpost tabstat `v' `if1b', statistics(sd)
mat sd`v'1b=e(sd)
local sd_`v'1b = round(sd`v'1b[1,1],0.0001)
	di `sd_`v'1b'	
}

foreach v of local controls {
estpost tabstat `v' `if2b', statistics(sd)
mat sd`v'2b=e(sd)
local sd_`v'2b = round(sd`v'2b[1,1],0.0001)
	di `sd_`v'2b'	
}

foreach v of local controls {
estpost tabstat `v' if myc==0&time_end>=-13&time_end<0, statistics(sd)
mat sd`v'3b=e(sd)
local sd_`v'3b = round(sd`v'3b[1,1],0.0001)
	di `sd_`v'3b'	
}


foreach v of local controls {
estpost ttest `v' `if', by(myd)

mat b =e(b)
local l1_`v' = round(b[1,1],0.0001)
	di `l1_`v''	
	
mat mu1=e(mu_1)	
local mu0_`v'=round(mu1[1,1],0.0001)
mat mu2=e(mu_2)	
local mu1_`v'=round(mu2[1,1],0.0001)

mat v=e(se)  
	local l2_`v' = round(v[1,1],0.0001)
	di `l2_`v''	
	local t_`v' =`l1_`v''/`l2_`v''
	di `t_`v''
mat d=e(df_t)	
	local mydf_`v'=d[1,1]
di `mydf_`v''	
	local mypvalue_`v'=2*ttail(`mydf_`v'',abs(`t_`v''))
	di `mypvalue_`v''

if `mypvalue_`v''>0.1   {
local star_`v' ""
}
else if `mypvalue_`v''<=0.1 & `mypvalue_`v''>0.05 {
local star_`v' "$^{*}$"
}
   else if `mypvalue_`v''<=0.05 & `mypvalue_`v''>0.01 {
local star_`v' "$^{**}$"
}

 else  {
local star_`v' "$^{***}$"
}
*/



}

foreach v of local controls {
estpost ttest `v' `ifpre', by(myd)

mat b =e(b)
local l1_`v'p = round(b[1,1],0.0001)
	di `l1_`v'p'	
	
mat mu1=e(mu_1)	
local mu0_`v'p=round(mu1[1,1],0.0001)
mat mu2=e(mu_2)	
local mu1_`v'p=round(mu2[1,1],0.0001)

mat v=e(se)  
	local l2_`v'p = round(v[1,1],0.0001)
	di `l2_`v'p'	
	local t_`v'p =`l1_`v'p'/`l2_`v'p'
	di `t_`v'p'
mat d=e(df_t)	
	local mydf_`v'p=d[1,1]
di `mydf_`v'p'	
	local mypvalue_`v'p=2*ttail(`mydf_`v'',abs(`t_`v''))
	di `mypvalue_`v'p'

if `mypvalue_`v'p'>0.1   {
local star_`v'p ""
}
else if `mypvalue_`v'p'<=0.1 & `mypvalue_`v'p'>0.05 {
local star_`v'p "$^{*}$"
}
   else if `mypvalue_`v'p'<=0.05 & `mypvalue_`v'p'>0.01 {
local star_`v'p "$^{**}$"
}

 else  {
local star_`v'p "$^{***}$"
}
*/



}



foreach v of local controls {
estpost ttest `v' `if', by(myc)

mat b =e(b)
local l1_`v'c = round(b[1,1],0.0001)
	di `l1_`v'c'	
	
mat mu1=e(mu_1)	
local mu0_`v'c=round(mu1[1,1],0.0001)
mat mu2=e(mu_2)	
local mu1_`v'c=round(mu2[1,1],0.0001)

mat v=e(se)  
	local l2_`v'c = round(v[1,1],0.0001)
	di `l2_`v'c'	
	local t_`v'c =`l1_`v'c'/`l2_`v'c'
	di `t_`v'c'
mat d=e(df_t)	
	local mydf_`v'c=d[1,1]
di `mydf_`v'c'	
	local mypvalue_`v'c=2*ttail(`mydf_`v'c',abs(`t_`v'c'))
	di `mypvalue_`v'c'

if `mypvalue_`v'c'>0.1   {
local star_`v'c ""
}
else if `mypvalue_`v'c'<=0.1 & `mypvalue_`v'c'>0.05 {
local star_`v'c "$^{*}$"
}
   else if `mypvalue_`v'c'<=0.05 & `mypvalue_`v'c'>0.01 {
local star_`v'c "$^{**}$"
}

 else  {
local star_`v'c "$^{***}$"
}
*/



}

foreach v of local controls {
estpost ttest `v' `ifpre', by(myc)

mat b =e(b)
local l1_`v'pc = round(b[1,1],0.0001)
	di `l1_`v'pc'	
	
mat mu1=e(mu_1)	
local mu0_`v'pc=round(mu1[1,1],0.0001)
mat mu2=e(mu_2)	
local mu1_`v'pc=round(mu2[1,1],0.0001)

mat v=e(se)  
	local l2_`v'pc = round(v[1,1],0.0001)
	di `l2_`v'pc'	
	local t_`v'pc =`l1_`v'pc'/`l2_`v'pc'
	di `t_`v'pc'
mat d=e(df_t)	
	local mydf_`v'pc=d[1,1]
di `mydf_`v'pc'	
	local mypvalue_`v'pc=2*ttail(`mydf_`v'c',abs(`t_`v'c'))
	di `mypvalue_`v'pc'

if `mypvalue_`v'pc'>0.1   {
local star_`v'pc ""
}
else if `mypvalue_`v'pc'<=0.1 & `mypvalue_`v'pc'>0.05 {
local star_`v'pc "$^{*}$"
}
   else if `mypvalue_`v'pc'<=0.05 & `mypvalue_`v'pc'>0.01 {
local star_`v'pc "$^{**}$"
}

 else  {
local star_`v'pc "$^{***}$"
}
*/



}



label var age "Age"
label var gender "Male"
label var less_secondary "Below high school"
label var secondary "High school"
label var higher_educ "Post-secondary"
label var hfpexp "Work experience (top quartile)"
label var mflowsep "Separations (top three quartiles)"
label var hnetjobflow "Net Job Flows (top three quartiles)"
label var hben_low_lab_costs "Costs (top three quartiles)"
label var layoffs_prob "Being Laid off"
label var job_spell "Being in employment"
label var job_spell_perm "Being in open-ended contract"
label var self_emp "Being in self employment"
label var w "Hiring earnings"
label var tenuredays "Tenure in days"
label var past_exp_stock "Lagged (1 month) Experience"
label var firm_size_a15 "Firm size above 15"
label var quit_prob "Quitting"
label var temp_job "Ending Temp Job" 


tokenize `controls'
/*	Table	- LaTeX format*/
local opt1 `"prehead("\begin{tabular}{lcccccc} \hline \hline & \multicolumn{3}{c}{\bf Overall} & \multicolumn{3}{c}{\bf Before dismissal} \\ \cline{2-7} & Mean Untreated & Mean Treated & Diff & Mean Untreated & Mean Treated & Diff \\ & (Std. Dev.) & (Std. Dev.) & (Std. Err.) & (Std. Dev.) & (Std. Dev.) & (Std. Err.) \\ \hline")"'


	
local opt3 "postfoot(\hline \hline "\end{tabular}")"

estout using "$tables\Table1.tex",  cells(none) eqlabels(none) mlabels(none) collabels(none) replace `opt1' 	

foreach var of local controls {
	local lab `: var label `var''
	label var `var' "`lab'"
local myest "`lab'& \num{`mu0_`var''} & \num{`mu1_`var''} & \num{`l1_`var''}`star_`var'' & \num{`mu0_`var'p'} & \num{`mu1_`var'p'} & \num{`l1_`var'p'}`star_`var'p'\\ "
local myse " & \num{`sd_`var'0'} & \num{`sd_`var'1'} & \num{`l2_`var''}& \num{`sd_`var'0b'} & \num{`sd_`var'1b'}& \num{`l2_`var'p'}\\ "
estout  using "$tables\Table1.tex", prehead(`myest') cells(none) append  eqlabels(none) mlabels(none) collabels(none)
estout  using "$tables\Table1.tex", prehead( `myse') cells(none)  append  eqlabels(none) mlabels(none) collabels(none)	 
}				
estout using "$tables\Table1.tex" , cells(none) eqlabels(none) mlabels(none) collabels(none) append `opt3'  








