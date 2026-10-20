clear all
cls
capture log close

cd "E:\William Collegue\Fall - First Semester\Econometrics 503 Ozier\Assignments Pdf\Takehome 4\Q3"

******************************************
log using "PS4_Q3_Ramos.log", text replace
******************************************

set seed 1793
set obs 800
generate x=rnormal()*3
generate q=rnormal()*16
generate y=4*x + q + 5
regress y x


* (a)

* byt the central limit theorem is the sample is extremely large the beta hat will converge to population beta

* (b) 
regress y x

global beta_1 = _b[x]
dis $beta_1

global beta_0 = _b[_cons]
dis $beta_0

* (c)
quietly regress y x
ereturn list

dis "r-squared: " e(r2)

/*
we expect to reduce error, and R squared will be reduced!
*/

* (d)

sum x
return list
global var_x =  r(Var)
sum y
global var_y =  r(Var)
quietly regress y x

*** var(_hat_y ) = var(b0 + b1*x + u)
*** var(_hat_y ) = b1^2 * var(x) 

scalar r2 = (_b[x]^2 * $var_x) / $var_y
dis r2
regress y x

ereturn list
global rss = e(rss) / e(df_r)
sum y
global sst = r(Var)

dis "R^2: " 1 - $rss / $sst 

* (e)
twoway (scatter y x, msize(tiny) mcolor(gs12)) /// 
		(lfit y x, lcolor(blue)), /// 
		legend(off) ///
		title("Scatter Plot y on x - PS4 Q3 Cesar Ramos")
		
graph export ps4_q3_ramos.png, as(png) width(3000) replace  
***********
log close
***********