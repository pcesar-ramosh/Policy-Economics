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
display "The minimum and maximum prices are " `minpirce' " and " `maxprice'



// PART 2: 
clear all
sysuse auto
summarize price
// this next line is intended to display
// the mean price plus two times the standard deviation of price, so a number around 12000.
// what is wrong?
display r(mean)+2*r(standarddev)



// PART 3: 
clear all
sysuse auto
summarize mpg
// this next set of lines should create and tabulate
// an indicator for having above average miles-per-gallon.
// but it seems not to have any zeros.  why not?
generate aboveavg=1 if mpg>r(mean)
tab aboveavg



// PART 4: 
clear all
set obs 100
// this next set of lines should create 100 draws of a random variable
// uniformly distributed between zero and one.
// but when this program is run several times, it does not produce the
// same result each time. why not?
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
display 2*'avglength'
