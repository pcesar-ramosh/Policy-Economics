* E52 Cesar Ramos Huarachi
clear all
cls

*****************
capture log close
*****************

cd "E:\William Collegue\Fall - First Semester\Econometrics 503 Ozier\Assignments Pdf\Takehome 4\Q2"

*******************************************
log using "PS3_Q2_Ramos.log", text replace
*******************************************

use "galton.dta", clear

* a

gen height_adj = 0
replace height_adj = height if female == 1
replace height_adj = 0.925*height if female !=1

label variable height "Height"
label variable height_adj "Adjusted height"

label define label_female 1 "Female" 0 "Male"
label values female label_female

*codebook female

* b  
gen midparent = 0.5*mother + 0.5*0.925*father

* c

reg midparent height_adj
reg height_adj midparent
dis  "is less than one: " round(_b[midparent], 0.0001)


*d 
quietly reg  height_adj midparent
predict p_height_adj

twoway (scatter height_adj midparent) (line p_height_adj midparent) (line midparent midparent)

**********
log close
**********
