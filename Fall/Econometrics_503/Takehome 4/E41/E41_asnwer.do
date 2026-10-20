* E41 Cesar Ramos
clear all
cls
cd "E:\William Collegue\Fall - First Semester\Econometrics 503 Ozier\Assignments Pdf\Takehome 4\E41"

use "Growth", clear

* (a)
*help scatter
label variable growth "Average annual growth rate (growth)"
label variable tradeshare "Average trade share (tradeshare)"

scatter growth tradeshare,  mcolor(blue) mfcolor(yellow) ///
		mlabel(country_name)   mlabsize(tiny)   
		
* It is not a clear relationship, apparently is a direct correlation, I mean, if a country have a high trade share, it has a high growt rate! We have an outlier! (Malta)

* (b) yes! Malta has a highe trade share 1.9926 and also a high groth rate 6.6528 (Average)
* Yes malt is a outlier!
quietly sum growth, detail
*return list
global p95growth = r(p95)
// tab growth if growth > $p95growth
list country_name growth if growth > $p95growth

quietly sum tradeshare, detail
global p95trade = r(p95)
// tab tradeshare if tradeshare > $p95trade
list country_name tradeshare if tradeshare > $p95trade

* wE CAN SEE also the box blot to identify the outlier

* c Run a regress 
*regres tradeshare growth
regres growth tradeshare
*regress, beta
ereturn list

global beta_0 =  _b[_cons]
global beta_1 =  _b[tradeshare]

scalar low_trade05 = $beta_0 + $beta_1 * 0.5
scalar high_trade10 = $beta_0 + $beta_1 * 1.0
dis "tradeshare 0.5 prediction is: " low_trade05 
dis "tradeshare 1.0 prediction is: " high_trade10

* d exlcude malta
reg growth tradeshare if country_name != "Malta"

ereturn list

global beta_0nomalta =  _b[_cons]
global beta_1nomalta =  _b[tradeshare]

scalar low_trade05 = $beta_0nomalta + $beta_1nomalta * 0.5
scalar high_trade10 = $beta_0nomalta + $beta_1nomalta * 1.0
dis "tradeshare 0.5 prediction is: " low_trade05 
dis "tradeshare 1.0 prediction is: " high_trade10

// sysuse lifeexp, clear
// scatter lexp gnppc


twoway (scatter growth tradeshare, mcolor(blue) mfcolor(yellow) mlabel(country_name) mlabsize(tiny)) ///
       (lfit growth tradeshare, lcolor(red) lwidth(medium)) ///
       (lfit growth tradeshare if country_name != "Malta", lcolor(black) lwidth(medium) lpattern(dash)), ///
       legend(order(1 "Countries" 2 "With Malta" 3 "Without Malta"))
