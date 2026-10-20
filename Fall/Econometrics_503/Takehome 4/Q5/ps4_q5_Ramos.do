cd "E:\William Collegue\Fall - First Semester\Econometrics 503 Ozier\Assignments Pdf\Takehome 4\Q5"

clear all
set seed 1793
set obs 800
generate x=rnormal()*3
generate q=rnormal()*16
generate y=4*x + q + 5
regress y x


gen w  = 2*x
regress y w 
twoway (scatter y x) (lfit y x) (scatter y w) (lfit y w), legend(order(2 "Line Y on X" 4 "Line Y on 2X"))   
corr y x, cov
matrix C = r(C)
scalar cov_yx = r(cov_12) 
scalar var_y  = C[1,1]
scalar var_x  = C[2,2]
*scalar var_w  = C[3,3]
sum y 
scalar y_mean =  r(mean)
scalar n_sample = r(N)
sum x 
scalar x_mean =  r(mean)
scalar beta1 = cov_yx / (var_x  )
scalar beta0 = y_mean - beta1 * x_mean
* New beta 1
scalar beta1_new = 2*cov_yx / (2^2 * var_x  )

* (a) What will happen to the slope ˆ β1?
*the slope change when we double each x the new slope becomes b2/2
* (b) What will happen to the intercept ˆ β0?
*the intercept does not change 

// (c) Write a short sequence of (no fewer than two and no more than sixteen) Stata
// commands, based on those in Question 3 above, that demonstrates one example
// confirming the pattern you predict. Paste the commands into GLOW.

