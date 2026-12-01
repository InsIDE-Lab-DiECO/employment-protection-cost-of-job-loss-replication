// This version: March 2022

//// Append datasets
use "$data/mydata_younger41", clear
append using "$data/mydata_older40", force
save "$data/alldata_march22", replace


/// Define affected cohorts

//// March 2015: Jobs Act reform; data are centred on ±33 months around June 2012 (Fornero reform)
tab age

gen coh=yob 

/// If all cohorts must be observed at all ages:
/// The age interval 15–17 implies comparing cohorts born in 1993–1997
recode coh (1993/1994=1)(1995=2) (1996=3) (1997=4) (1998/1999=5) if age==15
replace coh=2 if yob==1996&year==2012&month<=6 & age==15
recode coh (1992/1993=1)(1994=2) (1995=3) (1996=4) (1997/1998=5) if age==16
replace coh=2 if yob==1995&year==2012&month<=6 & age==16
recode coh (1991/1992=1)(1993=2) (1994=3) (1995=4) (1996/1997=5) if age==17
replace coh=2 if yob==1994&year==2012&month<=6 & age==17

drop if age<15


/// If all cohorts must be observed at all ages:
/// The age interval 18–20 implies comparing cohorts born in 1990–1994
recode coh (1990/1991=1)(1992=2) (1993=3) (1994=4) (1995/1996=5) if age==18
replace coh=2 if yob==1993&year==2012&month<=6 & age==18
recode coh (1989/1990=1)(1991=2) (1992=3) (1993=4) (1994/1995=5) if age==19
replace coh=2 if yob==1992&year==2012&month<=6 & age==19
recode coh (1988/1989=1)(1990=2) (1991=3) (1992=4) (1993/1994=5) if age==20
replace coh=2 if yob==1991&year==2012&month<=6 & age==20

/// If all cohorts must be observed at all ages:
/// The age interval 21–23 implies comparing cohorts born in 1987–1991
recode coh (1987/1988=1)(1989=2) (1990=3) (1991=4) (1992/1993=5) if age==21
replace coh=2 if yob==1990&year==2012&month<=6 & age==21
recode coh (1986/1987=1)(1988=2) (1989=3) (1990=4) (1991/1992=5) if age==22
replace coh=2 if yob==1989&year==2012&month<=6 & age==22
recode coh (1985/1986=1)(1987=2) (1988=3) (1989=4) (1990/1991=5) if age==23
replace coh=2 if yob==1988&year==2012&month<=6 & age==23

/// If all cohorts must be observed at all ages:
/// The age interval 24–26 implies comparing cohorts born in 1984–1988
recode coh (1984/1985=1)(1986=2) (1987=3) (1988=4) (1989/1990=5) if age==24
replace coh=2 if yob==1987&year==2012&month<=6 & age==24
recode coh (1983/1984=1)(1985=2) (1986=3) (1987=4) (1988/1989=5) if age==25
replace coh=2 if yob==1986&year==2012&month<=6 & age==25
recode coh (1982/1983=1)(1984=2) (1985=3) (1986=4) (1987/1988=5) if age==26
replace coh=2 if yob==1985&year==2012&month<=6 & age==26

/// If all cohorts must be observed at all ages:
/// The age interval 27–29 implies comparing cohorts born in 1981–1985
recode coh (1981/1982=1)(1983=2) (1984=3) (1985=4) (1986/1987=5) if age==27
replace coh=2 if yob==1984&year==2012&month<=6 & age==27
recode coh (1980/1981=1)(1982=2) (1983=3) (1984=4) (1985/1986=5) if age==28
replace coh=2 if yob==1983&year==2012&month<=6 & age==28
recode coh (1979/1980=1)(1981=2) (1982=3) (1983=4) (1984/1985=5) if age==29
replace coh=2 if yob==1982&year==2012&month<=6 & age==29

/// If all cohorts must be observed at all ages:
/// The age interval 30–32 implies comparing cohorts born in 1978–1982
recode coh (1978/1979=1)(1980=2) (1981=3) (1982=4) (1983/1984=5) if age==30
replace coh=2 if yob==1981&year==2012&month<=6 & age==30
recode coh (1977/1978=1)(1979=2) (1980=3) (1981=4) (1982/1983=5) if age==31
replace coh=2 if yob==1980&year==2012&month<=6 & age==31
recode coh (1976/1977=1)(1978=2) (1979=3) (1980=4) (1981/1982=5) if age==32
replace coh=2 if yob==1979&year==2012&month<=6 & age==32

/// If all cohorts must be observed at all ages:
/// The age interval 33–35 implies comparing cohorts born in 1975–1979
recode coh (1975/1976=1)(1977=2) (1978=3) (1979=4) (1980/1981=5) if age==33
replace coh=2 if yob==1978&year==2012&month<=6 & age==33
recode coh (1974/1975=1)(1976=2) (1977=3) (1978=4) (1979/1980=5) if age==34
replace coh=2 if yob==1977&year==2012&month<=6 & age==34
recode coh (1973/1974=1)(1975=2) (1976=3) (1977=4) (1978/1979=5) if age==35
replace coh=2 if yob==1976&year==2012&month<=6 & age==35

/// If all cohorts must be observed at all ages:
/// The age interval 36–38 implies comparing cohorts born in 1972–1976
recode coh (1972/1973=1)(1974=2) (1975=3) (1976=4) (1977/1978=5) if age==36
replace coh=2 if yob==1975&year==2012&month<=6 & age==36
recode coh (1971/1972=1)(1973=2) (1974=3) (1975=4) (1976/1977=5) if age==37
replace coh=2 if yob==1974&year==2012&month<=6 & age==37
recode coh (1970/1971=1)(1972=2) (1973=3) (1974=4) (1975/1976=5) if age==38
replace coh=2 if yob==1973&year==2012&month<=6 & age==38

/// If all cohorts must be observed at all ages:
/// The age interval 39–41 implies comparing cohorts born in 1969–1973
recode coh (1969/1970=1)(1971=2) (1972=3) (1973=4) (1974/1975=5) if age==39
replace coh=2 if yob==1972&year==2012&month<=6 & age==39
recode coh (1968/1969=1)(1970=2) (1971=3) (1972=4) (1973/1974=5) if age==40
replace coh=2 if yob==1971&year==2012&month<=6 & age==40
recode coh (1967/1968=1)(1969=2) (1970=3) (1971=4) (1972/1973=5) if age==41
replace coh=2 if yob==1970&year==2012&month<=6 & age==41

/// If all cohorts must be observed at all ages:
/// The age interval 42–44 implies comparing cohorts born in 1966–1970
recode coh (1966/1967=1)(1968=2) (1969=3) (1970=4) (1971/1972=5) if age==42
replace coh=2 if yob==1969&year==2012&month<=6 & age==42
recode coh (1965/1966=1)(1967=2) (1968=3) (1969=4) (1970/1971=5) if age==43
replace coh=2 if yob==1968&year==2012&month<=6 & age==43
recode coh (1964/1965=1)(1966=2) (1967=3) (1968=4) (1969/1970=5) if age==44
replace coh=2 if yob==1967&year==2012&month<=6 & age==44

/// If all cohorts must be observed at all ages:
/// The age interval 45–47 implies comparing cohorts born in 1963–1967
recode coh (1963/1964=1)(1965=2) (1966=3) (1967=4) (1968/1969=5) if age==45
replace coh=2 if yob==1966&year==2012&month<=6 & age==45
recode coh (1962/1963=1)(1964=2) (1965=3) (1966=4) (1967/1968=5) if age==46
replace coh=2 if yob==1965&year==2012&month<=6 & age==46
recode coh (1961/1962=1)(1963=2) (1964=3) (1965=4) (1966/1967=5) if age==47
replace coh=2 if yob==1964&year==2012&month<=6 & age==47

/// If all cohorts must be observed at all ages:
/// The age interval 48–50 implies comparing cohorts born in 1960–1964
recode coh (1960/1961=1)(1962=2) (1963=3) (1964=4) (1965/1966=5) if age==48
replace coh=2 if yob==1963&year==2012&month<=6 & age==48
recode coh (1959/1960=1)(1961=2) (1962=3) (1963=4) (1964/1965=5) if age==49
replace coh=2 if yob==1962&year==2012&month<=6 & age==49
recode coh (1958/1959=1)(1960=2) (1961=3) (1962=4) (1963/1964=5) if age==50
replace coh=2 if yob==1961&year==2012&month<=6 & age==50


/// If all cohorts must be observed at all ages:
/// The age interval 51–53 implies comparing cohorts born in 1957-1961
/// Minimum retirement age in 2009: 58 years, or 40 years of contributions
/// (55 = 40 + 15, where 15 is the potential age of labour market entry)
recode coh (1957/1958=1)(1959=2) (1960=3) (1961=4) (1962/1963=5) if age==51
replace coh=2 if yob==1960&year==2012&month<=6 & age==51
recode coh (1956/1957=1)(1958=2) (1959=3) (1960=4) (1961/1962=5) if age==52
replace coh=2 if yob==1959&year==2012&month<=6 & age==52
recode coh (1955/1956=1)(1957=2) (1958=3) (1959=4) (1960/1961=5) if age==53
replace coh=2 if yob==1958&year==2012&month<=6 & age==53
recode coh (1954/1955=1)(1956=2) (1957=3) (1958=4) (1959/1960=5) if age==54
replace coh=2 if yob==1957&year==2012&month<=6 & age==54

drop if age>53


replace coh = . if coh > 10
tab coh, nol

g d=coh
recode d (1/2=0) (3/5 = 1) 
label var d "Law n.92 Reform"
label def d 0 "Pre-reform cohorts" 1 "Post-reform cohorts"
label values d d 

table d yob
table age yob


tempvar mb_sample
g `mb_sample'=(month>=1&year==2009)
replace `mb_sample'=1 if (year==2010|year==2011|year==2012|year==2013|year==2014|year==2015|year==2016)
replace `mb_sample'=1 if year==2017&month<=6
tab d

tab d if `mb_sample'==1

sum wid if `mb_sample'==1
display r(N)

distinct wid if `mb_sample'==1
display r(ndistinct)

sum eid if `mb_sample'==1
display r(N)

distinct eid if `mb_sample'==1
display r(ndistinct)


///// Select the time window

keep if `mb_sample'==1
replace job_spell_perm=1 if job_spell_appr==1

save "$data/alldata_march22", replace
