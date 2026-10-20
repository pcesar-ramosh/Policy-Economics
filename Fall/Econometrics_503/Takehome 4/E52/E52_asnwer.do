* E52 Cesar Ramos
clear all
cls
cd "E:\William Collegue\Fall - First Semester\Econometrics 503 Ozier\Assignments Pdf\Takehome 4\E52"

import excel "Growth.xlsx", sheet("growth") firstrow  clear


regress growth tradeshare

* Standar error RMSE / sqrt(Var(x)* (N-1) )
quietly sum tradeshare, detail
scalar var_trade = r(Var)
quietly reg growth tradeshare
scalar rmse =  e(rmse)
scalar N_sam = e(N)

dis rmse / sqrt(var_trade * (N_sam-1))

* Standar error
global se_trade = _se[tradeshare]
global t_calc = (_b[tradeshare] - 0) / $se_trade
dis round($t_calc, 0.01)

*critical t value two tails degres of freedom, and signficance level / 2
display invttail( e(N) , 0.05/2)

global t_95 = invttail(e(N), 0.05/2)
global t_90 = invttail(e(N), 0.10/2)
global t_99 = invttail(e(N), 0.01/2)
 

 dis $t_90 " " $t_95 " " $t_99
 
* p value of that hypothesis null	
display "P value: " 2*ttail( e(N), abs($t_calc))

display "P value 0.05: " 2*ttail( e(df_r), abs($t_95))
display "P value 0.10: " 2*ttail( e(df_r), abs($t_90))
display "P value 0.01: " 2*ttail( e(df_r), abs($t_99))

***********

quietly regress growth tradeshare
scalar b  = _b[tradeshare]
scalar se = _se[tradeshare]
scalar df = e(df_r)  // GDegree of freedom


*CI 95%
scalar t_95 = invttail(df, 0.05 / 2)
scalar ll_95 = b - (t_95 * se)
scalar ul_95 = b + (t_95 * se)
display "IC 95%: [" ll_95 " , " ul_95 "]"




***************

**next

* 1. Obtener medias y varianzas de X e Y
summarize tradeshare
scalar mean_x = r(mean)
scalar var_x  = r(Var)

summarize growth
scalar mean_y = r(mean)

* 2. Obtener la covarianza entre X e Y
correlate growth tradeshare, covariance
scalar cov_xy = r(cov_12)

* 3. CALCULAR BETA 1 (Pendiente)
scalar beta1 = cov_xy / var_x
display "Beta 1 calculado: " beta1

* 4. CALCULAR BETA 0 (Constante / Intercepto)
scalar beta0 = mean_y - (beta1 * mean_x)
display "Beta 0 calculado: " beta0
