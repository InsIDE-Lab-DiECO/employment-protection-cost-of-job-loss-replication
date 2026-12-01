/// This version: March 2022

use "$data/alldata_march22", clear

drop _*

//// Exclude retirees
g retiree=cond(whfi==9&time_end==0,1,0)
bys wid: egen ret=max(retiree)

tab ret
by wid: gen tenure=(year_end_date-year_st_date)
table age tenure if tenure>=30&age>=50&ret==1
drop if tenure>=30&age>=50&ret==1

g layoffs=cond((whfi==1|whfi==14|whfi==13|whfi==11|whfi==19|whfi==20)&time_end==0,1,0)

bys wid: egen mlayoffs=max(layoffs)
replace layoffs=mlayoffs 
tab layoffs, nol



g unemp_prob_fired=cond(time_end>=0&job_spell==0&layoffs==1,1,0)
tab unemp_prob_fired

g unemp_prob=cond(time_end>=0&job_spell==0,1,0)
tab unemp_prob


egen mymerge=group(wid eid year_st_date month_st_date day_st_date year_end_date)

merge  m:m  mymerge using $data/merge_earnings

tab _merge

drop _merge

sum unemp*
save "$data/FS_working_sample", replace


use "$data/FS_working_sample", clear

merge m:m year_st_date using "$data/istat_cpi"
tab _merge

drop _merge


sum first_earn first_rearn wid
tab year_st_date if first_earn!=.&first_rearn==.
tab year_st_date if first_earn==.&first_rearn==.


//// CPI base year: 2013

g oldCPI=.
replace oldCPI=1.087 if year_st_date==2009
replace oldCPI=1.070 if year_st_date==2010
replace oldCPI=1.042 if year_st_date==2011
replace oldCPI=1.011 if year_st_date==2012
replace oldCPI=1.000 if year_st_date==2013
replace oldCPI=0.998 if year_st_date==2014
replace oldCPI=0.999 if year_st_date==2015
replace oldCPI=0.998001 if year_st_date==2016								
replace oldCPI=1.009977 if year_st_date==2017								

g myearn=first_rearn*oldCPI

g first_earnings=first_earn
replace first_earnings=myearn if first_earn==.
g first_real_earnings=first_earnings/cpi

tab year_st_date if first_real_earnings==. & time_end<=21&time_end>-14&job_spell!=0

/// In Italy, CCNL agreements set minimum hourly wages

bys year_st_date sector tojq: egen minCCNL=min(first_real_earnings) if first_real_earnings>0
by year_st_date sector tojq: replace first_real_earnings=minCCNL if first_real_earnings==.
bys year_st_date sector: egen minCCNLsec=min(first_real_earnings) if first_real_earnings>0
by year_st_date sector: replace first_real_earnings=minCCNLsec if first_real_earnings==.

tempvar misearn
bys wid eid start_date: egen `misearn'=max(first_real_earnings)
by wid eid start_date: replace first_real_earnings=`misearn' if first_real_earnings==.

replace first_real_earnings=0 if job_spell==0
replace first_real_earnings=0 if time_end==0


g lw=ln(1+ first_real_earnings)
sum lw, d

/// Define event and estimation windows
bys wid: gen event_window=1 if time_end>=-1 & time_end<=33
egen count_event_obs=count(event_window), by(wid)
bys wid: gen estimation_window=1 if time_end<-2 & time_end>=-17
egen count_est_obs=count(estimation_window), by(wid)
replace event_window=0 if event_window==.
replace estimation_window=0 if estimation_window==.

foreach n of numlist 0/1 {
tab event_window if d==`n'
tab estimation_window if d==`n'
tab count_event_obs if d==`n'
tab count_est_obs if d==`n'
}


drop if count_event_obs < 33
drop if count_est_obs < 14
tempvar mysample1
g `mysample1'=cond(year_end_date>2009&(year_end_date<2013|year_end_date==2013&month<=6),1,0)
tab `mysample1'

tempvar mysample
bys wid: egen `mysample'=max(`mysample1')

tab `mysample'
keep if `mysample'==1
tab year





drop _*

save "$data/FS_working_sample", replace



