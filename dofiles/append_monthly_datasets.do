// This file creates the dataset using data from CICO (version up to II_TRIM_2017)
// This version: November 2019

* PRELIMINARIES
clear all
macro drop _all
set more off


// Define the reference folders
global data "../data"
global do "../dofiles"
global log "../logfiles"
global tables "../tables"
global graphs "../graphs"

cd "$do"


// Append all data for individuals aged over 40
use "$data/mydata_2009o40", clear
foreach i of numlist 10(1)17{
append using "$data/mydata_20`i'o40"
}
save "$data/mydata_o40", replace


// Append all data for individuals aged under 41
use "$data/mydata_2009", clear

foreach i of numlist 10(1)17{
append using "$data/mydata_20`i'"
}
save "$data/mydata_y41", replace
