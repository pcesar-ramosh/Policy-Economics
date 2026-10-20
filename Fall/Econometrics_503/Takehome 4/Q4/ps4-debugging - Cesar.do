// YOUR NAME HERE

// PART 1: 
clear all
sysuse auto
summarize price
local avgprice=r(mean)
local minprice=r(min)
local maxprice=r(max)
display "The sample average price is " `avgprice'
// this next line should display the minimum and maximum prices,
// which are 3291 and 15906.  It only displays the maximum. 
// what is wrong?
*display "The minimum and maximum prices are " `minpirce' " and " `maxprice'
display "The minimum and maximum prices are " `minprice' " and " `maxprice'



// PART 2: 
clear all
sysuse auto
summarize price
return list
// this next line is intended to display
// the mean price plus two times the standard deviation of price, so a number around 12000.
// what is wrong?
*display r(mean)+2*r(standarddev)
display r(mean)+2*r(sd)



// PART 3: 
clear all
sysuse auto
summarize mpg
return list
global r_mean = r(mean)
// this next set of lines should create and tabulate
// an indicator for having above average miles-per-gallon.
// but it seems not to have any zeros.  why not?

*because, first you have to crate the values with 0, 
* conditiones to be less than average
gen aboveavg = 0
replace aboveavg = 1 if mpg > $r_mean
replace aboveavg = 0 if mpg <= $r_mean 
tab aboveavg
* Opcional!!!
gen aboveavg_op1 = cond(mpg > $r_mean, 1, 0)
tab aboveavg_op1 

// PART 4: 
clear all
set obs 100
// this next set of lines should create 100 draws of a random variable
// uniformly distributed between zero and one.
// but when this program is run several times, it does not produce the
// same result each time. why not?

***Because we need to add a random seed!!!
set seed 28101992
gen a=runiform()
summarize a



// PART 5: 
clear all
sysuse auto
summarize length
local avglength=r(mean)
// this next line should display two times the mean length,
// so a number a little less than 400.
// what is wrong?
*the '' was wrong, the good ones were `' to call a local variable
display 2*`avglength'
