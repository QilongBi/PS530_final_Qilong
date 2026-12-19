use data_05placebo, clear
g date=mdy( qh01_1a, qh01_1b,2005)
format  date %tdMon_DD
di date("sep252005", "MDY")

g chentreat=(date>16704)
g sh=(qs2a==31)
egen sat=std(qe03) //standardized happiness measure
g chentreat2=chentreat
g chentreatxsh=chentreat*sh

egen impacted=mean(chentreat), by(qs2a)
g inbetween=1 if impacted!=0&impacted!=1
keep if inbetween==1

**************
*Demographics*
**************

g age=2005-qa3_01
g female=(qa2_01==2)
g eth=(qa4_01>=2&qa4_01<=8)
g hukou=(qa5_01==1|qa5_01==2)
label var hukou "Household registration (1=urban)"
g working=(qa7_01==1|qa7_01==2|qa7_01==3|qa7_01==6|qa7_01==7)
g college=( qb03b>=20)
g party=(qb04a==1)
g sector=(qb09f<=3& qb09f>=1)



levelsof qs2a, local(pv)
g incpct5=.
recode qb12b (-9902 -9901=.)
foreach i of local pv{
xtile temp=qb12b if qs2a==`i', nq(5)
replace incpct5=temp if qs2a==`i'
drop temp
}
recode incpct (5=2) (4 3 2 =1) (1 = 0) (.=3),gen(wc)

g qs_reject=qh03
g qs_relia=qh08

ebalance chentreat age female eth   college hukou party sector working  ///
  i.qs_reject i.qs_relia  , basewt(weight) gen(eb2)
  
*set bases
fvset base 310107 qs2b 
fvset base 16704 date
fvset base 0 wc
global controlsat age female eth   college hukou party sector working i.wc

*FD 1: without any covariates
eststo m05_1: reg  sat chentreat if sh==1 [pw=weight],robust cluster(qs2)
estadd local cov "No"
estadd local fe "No"
estadd local time "-"
*FD 2: Location and demo
eststo m05_2: reg  sat chentreat i.qs2b if sh==1 [pw=weight],robust cluster(qs2)
estadd local cov "No"
estadd local fe "Yes"
estadd local time "-"
*FD 3: Location and demo
eststo m05_3: reg  sat chentreat $controlsat i.qs2b if sh==1 [pw=weight],robust cluster(qs2)
estadd local cov "Yes"
estadd local fe "Yes"
estadd local time "-"


*DID 1: location
eststo m05_4: reg  sat chentreat sh chentreatxsh i.qs2b  [pw=eb2],  robust cluster(qs2)
estadd local cov "No"
estadd local fe "Yes"
estadd local time "No"
*DID 2: location+date
eststo m05_5: reg  sat chentreat sh chentreatxsh  i.qs2b  $controlsat [pw=eb2],  robust cluster(qs2)
estadd local cov "No"
estadd local fe "Yes"
estadd local time "Yes"

*DID 3: location+date+demo
eststo m05_6: reg  sat chentreat sh chentreatxsh i.date i.qs2b $controlsat [pw=eb2],  robust cluster(qs2)
estadd local cov "Yes"
estadd local fe "Yes"
estadd local time "Yes"

