
use "$data/RETR_0917_TRIMII",clear

*****************************************
// RECODE DATES AND SECTOR (2-digit)
*****************************************
generate start_date=date(rapporto_datainizio,"YMD") 
generate month_st_date=month(start_date) 
generate day_st_date=day(start_date) 
generate year_st_date=year(start_date) 

generate end_date=date(dtcessazione,"YMD") 
generate month_end_date=month(end_date) 
generate day_end_date=day(end_date) 
generate year_end_date=year(end_date) 

gen sect=real(substr(codsettore,1,2))

gen tojq=real(substr(codqualificaprofessionale,1,2))


*****************************************
// RENAME VARIABLES
*****************************************
rename cfdatore_crip eid
rename cflavoratore_crip wid
rename annonascita yob
rename codgenere gender
rename regione_nascita rob
rename codcittadinanza cit
rename codtitolostudio educ
rename codregionedomicilio ror
rename codregionelavoro row
rename codtipoorario tot
rename codccnl tnlc
rename codagevolazione tob
rename idsociolavoratore moc
rename codmotivocessazioneco whfi
replace whfi=99 if whfi==.
rename tipodip_inps inps_tow
rename retrmese_inps first_earn

rename codqualificaprofessionale job_occup
egen mymerge=group(wid eid year_st_date month_st_date day_st_date year_end_date)

keep wid eid  sect start_date end_date year_st_date month_st_date day_st_date year_end_date mymerge tnlc job_occup tot







save "$data/merge_ccnljoccup", replace

use "$data/alldata_march22", clear

drop _*
by wid: gen tenure=(year_end_date-year_st_date)
table age tenure if tenure>=30&age>=50&ret==1
drop if tenure>=30&age>=50&ret==1


egen mymerge=group(wid eid year_st_date month_st_date day_st_date year_end_date)

merge  m:m  mymerge using $data/merge_ccnljoccup

tab _merge
keep if _merge==3
drop _merge

/// Number of collective agreements within the same firm
bys eid year month tnlc: gen nccnl=_N
bys eid year month: egen nmccnl=max(nccnl)
bys eid year month: gen nwccnl=_N
bys eid year month job_occup: gen njocc=_N
bys eid year month: egen nmjocc=max(njocc)

bys age job_occup: egen p33=pctile(educ), p(33.333)
bys age job_occup: egen p66=pctile(educ), p(66.666)
bys age job_occup: egen p75=pctile(educ), p(75)
bys age job_occup: egen p25=pctile(educ), p(25)

bys age: egen p33a=pctile(nccnl), p(33.333)
bys age: egen p66a=pctile(nccnl), p(66.666)
bys age: egen p75a=pctile(nccnl), p(75)
bys age: egen p25a=pctile(nccnl), p(25)


bys age: egen p33b=pctile(nwccnl), p(33.333)
bys age: egen p66b=pctile(nwccnl), p(66.666)
bys age: egen p75b=pctile(nwccnl), p(75)
bys age: egen p25b=pctile(nwccnl), p(25)


bys age: egen p33c=pctile(nmjocc), p(33.333)
bys age: egen p66c=pctile(nmjocc), p(66.666)
bys age: egen p75c=pctile(nmjocc), p(75)
bys age: egen p25c=pctile(nmjocc), p(25)


bys year: egen p50a=pctile(age), p(50)


g edu_joccl33=(educ<p33)
g edu_jocch66=(educ>p66)
g edu_jocch75=(educ>p75)
g edu_jocch25=(educ>p25)

g nmccnl33=(nccnl<p33a)
g nmccnl66=(nccnl>p66a)
g nmccnl75=(nccnl>p75a)
g nmccnl25=(nccnl>p25a)


g nwccnl33=(nwccnl<p33b)
g nwccnl66=(nwccnl>p66b)
g nwccnl75=(nwccnl>p75b)
g nwccnl25=(nwccnl>p25b)


g nmjocc33=(nmjocc<p33c)
g nmjocc66=(nmjocc>p66c)
g nmjocc75=(nmjocc>p75c)
g nmjocc25=(nmjocc>p25c)


g medage=(age>=p50a)

keep wid eid year month medage tot nccnl nmccnl nwccnl tnlc njocc nmjocc job_occup edu_joccl33 edu_jocch66 edu_jocch75 edu_jocch25 nmccnl33 nmccnl66 nmccnl75 nmccnl25 nwccnl33 nwccnl66 nwccnl75 nwccnl25 nmjocc33 nmjocc66 nmjocc75 nmjocc25




save "$data/merge_ccnljoccup", replace

use "$data/FS_working_sample", clear


merge  m:m  wid year month using $data/merge_ccnljoccup

tab _merge
keep if _merge==3

save "$data/FS_working_samplejq", replace
