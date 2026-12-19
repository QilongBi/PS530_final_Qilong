************************************************************************************************************* 
************************************************************************************************************* 
************************************** Replication Code for: ************************************************
***********LYING OR BELIEVING? MEASURING PREFERENCE FALSIFICATION FROM A POLITICAL PURGE IN CHINA ***********
************************************************************************************************************* 
************************************************************************************************************* 
** By: Junyan Jiang
** This Version: November 20, 2015

 **************** ************************************************************************
 ************************************** Preamble *****************************************
 ******************************************* *********************************************

use data_cgss06,clear
set more off
global control age female eth marriage  college  hukou party sector working  miliexp 
global sh "if provid=="31""
global bt "if inbetween==1"
di date("2006sep25","YMD")
g short=(date<date("2006nov1","YMD"))


/*
*****************Codes for reproducing the Entropy Balance Weights ************

capture drop ebal2
g ebal2=. 
forv i=1/6{
local t=`i'-1
ebalance chentreat age female eth reli marriage  college hukou party sector working negexp  mili attrition ///
  i.qs_reject i.qs_relia  $bt & _mi_m==`t', basewt(weight) gen(eb`t')
replace ebal2=eb`t' if _mi_m==`t'
}

************** Constructing the Synthetic Measures for Expressed and Actual Support **************

g supportcb=(comp+respgov+demo2)/3
pca  comp respgov demo2 $sh
predict support_fc

g actualcb= (legalcynic+ sat+ cadrebenefit)/3
pca legalcynic sat cadrebenefit $sh
predict actual_fc

local compo supportcb support_fc actualcb actual_fc
foreach i of local compo{
mi passive: egen z=std(`i')
replace `i'=z
drop z
}
g pfindex1=supportcb-actualcb
g pfindex2=support_fc-actual_fc
local pf pfindex1 pfindex2
foreach i of local pf{
mi passive: egen z=std(`i')
replace `i'=z
drop z
}

*/

*************************************************************************************************
*************************************************************************************************
*********************** Overall Pattern of Attitudinal Change (Table 2)**************************
*************************************************************************************************
*************************************************************************************************
********Expressed Support*********
eststo clear
set more off
local vlist comp  respgov demo2 supportcb support_fc
local wd=wordcount("`vlist'")
forv i=1/`wd'{
local dv: word `i' of `vlist'

//DID:national fe with covariates ebalanced
eststo m`i'_1: mi estimate, post: areg `dv'   chentreatxsh i.wc $control  i.date $bt [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"
if `i'>=4 {
eststo m`i'_2: mi estimate, post: areg `dv'   chentreatxsh i.wc $control  i.date $bt & short==1 [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"
}
}




esttab m* ///
 using out.doc, rtf b(3) se(3) label star(* 0.1 ** 0.05 *** 0.01) ///
keep ( chentreatxsh)  varlabel( chentreatxsh "Treatment x Shanghai" ) ///
eqlabel(none) mtitles("Compliance" "Gov't over Law" "Democracy" "Average" "1st PCA") ///
mgroup("Original Measures" "Synthetic Measures", pattern(1 0 0 1 0 1 0 )) ///
stats(fe  time cov  N , labels("District FE"  "Date FE"  "Demographics"  "Observations") fmt(0 0 0 0)) nonote replace



*******Actual Beliefs***********
eststo clear
set more off
local vlist sat  legalcynic cadrebenefit actualcb actual_fc
local wd=wordcount("`vlist'")
forv i=1/`wd'{
local dv: word `i' of `vlist'

//DID:national fe with covariates ebalanced
eststo m`i'_1: mi estimate, post: areg `dv'   chentreatxsh i.wc $control  i.date $bt [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"

if `i'>=4 {
eststo m`i'_2: mi estimate, post: areg `dv'   chentreatxsh i.wc $control  i.date $bt & short==1 [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"
}
}


esttab m* ///
 using out.doc, rtf b(3) se(3) label star(* 0.1 ** 0.05 *** 0.01) ///
keep ( chentreatxsh)  varlabel( chentreatxsh "Treatment x Shanghai" ) ///
eqlabel(none) mtitles("Happiness" "Judicial Ind'" "Corruption" "Average" "1st PCA") ///
mgroup("Original Measures" "Synthetic Measures", pattern(1 0 0 1 0 1 0 ) ) ///
stats(fe  time cov  N , labels("District FE"  "Date FE"  "Demographics"  "Observations") fmt(0 0 0 0)) nonote replace


****************************************************************************************** 
****************************************************************************************** 
*********************** Robustness and Alternative Explanations **************************
****************************************************************************************** 
****************************************************************************************** 



**************************************************************
************************************************************** 
****************Figure 4: Analysis of Residuals **************
************************************************************** 
**************************************************************


***************** Predicting Residuals *****************
capture drop spres acres
local dv support_fc
areg `dv'  chentreat   sh chentreatxsh i.wc $control  i.date $bt & _mi_m==0 [pw=ebal2], ab(local_num) robust cluster(qs2)
predict spres,residuals

local dv actual_fc
areg `dv'  chentreat  sh chentreatxsh i.wc $control  i.date $bt & _mi_m==0 [pw=ebal2], ab(local_num) robust cluster(qs2)
predict acres,res

****** Correlate Residuals between Expressed and Actual (Left Panel of Figure 4) *****
// control period
reg spres acres $sh & chentreat==0 & _mi_m==0
// treatment period
reg spres acres $sh & chentreat==1 & _mi_m==0

// Alternative estimation: Robust regression  
rreg spres acres $sh & chentreat==0 & _mi_m==0, tune(8)
rreg spres acres $sh & chentreat==1 & _mi_m==0, tune(8)

****** Correlate Residuals between Interviewer's Age(Right Panel of Figure 4) *****

reg spres qf16 $sh & chentreat==0 & _mi_m==0 
reg spres qf16 $sh & chentreat==1 & _mi_m==0 

// Alternative estimation: Robust regression to guard against outliers * 
rreg spres qf16 $sh & chentreat==0 & _mi_m==0, tune(8)
rreg spres qf16 $sh & chentreat==1 & _mi_m==0, tune(8)



*****************************************************************************************
*****************************************************************************************
******************** Figure 5: Testing cutoff dates (Placebo on timing) *****************
*****************************************************************************************
*****************************************************************************************
local varlist support_fc  actual_fc pfindex2 
foreach j of local varlist{
matrix T_`j'=J(61,4,99)
forv i=17056/17116{
local d=`i'-17055
g chen=(date>=`i')
mi estimate, post: areg `j'  i.chentreat##i.sh i.wc $control i.date $bt , ab(local_num) robust cluster(qs2)
matrix T_`j'[`d',1]=_b[1.chen#1.sh]
matrix T_`j'[`d',2]=_b[1.chen#1.sh]-1.65*_se[1.chen#1.sh]
matrix T_`j'[`d',3]=_b[1.chen#1.sh]+1.65*_se[1.chen#1.sh]
matrix T_`j'[`d',4]=`i'
drop chen
}
matrix colnames T_`j'=beta lb ub date2
svmat T_`j', names(col)
format date2 %tdMon_DD
outsheet beta lb ub date2 using timeeb`j'.csv, comma replace
drop  beta lb ub date2
}

***************************************************************************************** 
***************************************************************************************** 
*********************** Table 3: Use CGSS 2005 as the Placebo  **************************
*****************************************************************************************
*****************************************************************************************

preserve
do "Do placebo05.do"
restore

esttab m05*   ///
 using out.txt, rtf b(3) se(3) label star(* 0.1 ** 0.05 *** 0.01) ///
keep (chentreat chentreatxsh)   varlabel( chentreat "Treatment" chentreatxsh "Treatment x SH") ///
eqlabel(none) mtitle("Shanghai only" "Shanghai only" "Shanghai only" "Full Sample (DID)" "Full Sample (DID)" "Full Sample (DID)") ///
mgroup("CGSS05(placebo)" ) ///
stats(fe time cov  N, labels("District FE" "Date FE"  "Demographics"   "Observations") fmt(0 0 0 0)) nonote replace


***************************************************************************************************************
***************************************************************************************************************
*************** Table 4: Alternative Explanation: Increase in Support due to Belief of Higher Capacity *******
***************************************************************************************************************
***************************************************************************************************************

local vars   qe16_01 qe16_02 qe16_03 qe16_04 qe16_05 qe16_06 qe16_07 qe16_08 qe16_09 qe16_10
local wd=wordcount("`vars'")
forv i=1/`wd'{
local v: word `i' of `vars'
g nat_`i'=(`v'==1|`v'==3)
}
g natcap=(nat_1 + nat_2 + nat_3 + nat_4 + nat_5 + nat_6 + nat_7 + nat_8 + nat_9 + nat_10)

 
g futurefamily=qe12==1

eststo clear
eststo m1: mi estimate, post: areg natcap i.wc $control  i.date   chentreatxsh  $bt [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"

eststo m2: mi estimate, post: areg natcap i.wc $control  i.date   chentreatxsh  $bt & short==1 [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"

eststo m3: mi estimate, post: areg futurefamily i.wc $control  i.date   chentreatxsh  $bt   [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"

eststo m4: mi estimate, post: areg futurefamily i.wc $control  i.date   chentreatxsh  $bt  & short==1 [pw=ebal2], ab(local_num) robust cluster(qs2)
estadd local fe "Yes"
estadd local time "Yes"
estadd local cov "Yes"


esttab m* ///
 using out.doc, rtf b(3) se(3) label star(* 0.1 ** 0.05 *** 0.01) ///
keep ( chentreatxsh)  varlabel( chentreatxsh "Treatment x Shanghai" ) ///
eqlabel(none) mtitles("Full" "Short" "Full" "Short") ///
mgroup("\# of Sectors State can Run" "Life Better in 3 Years", pattern(1 0 1  0 )) ///
stats(fe  time cov  N , labels("District FE"  "Date FE"  "Demographics"  "Observations") fmt(0 0 0 0)) nonote replace




 
*****************************************************************************************
*****************************************************************************************
****************** Figure 6: Hetergenous Responses: Interactions ************************
*****************************************************************************************
*****************************************************************************************

g agecat=0 if age<=40
replace agecat=1 if age>40 & age<=50
replace agecat=2 if age>50 & age<=60
replace agecat=3 if age>60 & age!=.

eststo clear
mi fvset base 310107 local_num
mi fvset base 17068 date
set more off
local dep support_fc actual_fc pfindex2 
local cond party==0 party==1 privatesector==1 publicsector==1  ///
edulv==1 edulv==2 edulv==3 edulv==4 agecat==0 agecat==1 agecat==2 agecat==3 ///
wc==0 wc==1 wc==2  internet==0 internet==1  
local dl=wordcount("`dep'")
local cl=wordcount("`cond'")
mat D=J(`dl'*`cl', 4,99)
mat colnames D= b lb ub n 
forv i =1/`dl'{
forv j=1/`cl'{
local y: word `i' of `dep'
local IF: word `j' of `cond'
eststo m_`i'`j': mi estimate, post: areg `y' chentreatxsh i.wc i.date $control  $bt & `IF' [pw=ebal2], ab(localid) robust  
estadd local cov "Yes"
estadd local fe "Yes"
estadd local date "Yes"
mat D[(`i'-1)*`cl'+`j',1]=_b[chentreatxsh]
mat D[(`i'-1)*`cl'+`j',2]=_b[chentreatxsh]-1.644854*_se[chentreatxsh]
mat D[(`i'-1)*`cl'+`j',3]=_b[chentreatxsh]+1.644854*_se[chentreatxsh]
sum serial $sh & `IF' & _mi_m==0
mat D[(`i'-1)*`cl'+`j',4]=r(N)
}
}
svmat D, names(col)
outsheet b lb ub n using subgroup.csv,comma replace
drop b lb ub n

