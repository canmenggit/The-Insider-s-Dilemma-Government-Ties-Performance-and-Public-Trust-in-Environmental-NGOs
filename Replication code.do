ssc install listcoef

import excel "Data.xlsx", sheet("Data") firstrow clear

gen V1=.
replace V1=1 if Treatment==1
gen V2=.
replace V2=1 if Treatment==2
gen V3=.
replace V3=1 if Treatment==3
gen V4=.
replace V4=1 if Treatment==4
gen m1=.
replace m1=-0.5 if V1==1 | V3==1 
replace m1=0.5 if V2==1 | V4==1 
gen m2=.
replace m2=-0.5 if V1==1 | V2==1 
replace m2=0.5 if V3==1 | V4==1 
gen m1_m2=m1*m2
recode m1 (0.5=1 "government connection") (-0.5=0 "none"), gen(GOV)
recode m2 (0.5=1 "Poor performance") (-0.5=0 "none"), gen(PER)
label variable GOV "government connection"
label variable PER "Poor performance"
label variable Q7 "Q1"
label variable Q8 "Q2"
label variable Q9 "Q3"
label variable Q10 "Q4"
label variable Q11 "Q5"
label variable Q12 "Q6"
label variable Q13 "Q7"
label variable Q14 "Q8"
label variable Q15 "Q9"
label variable Q16 "donation"

label variable Envimportance "environmental importance"
label variable ENGOrole "ENGO role"
label variable gender "gender" 
label variable education "education"
label variable Province "province"
label variable income "income"
label variable age "age"

egen nmiss=rowmiss(Q7 Q8 Q9 Q10)
tab nmiss
drop if nmiss!=0
drop nmiss

egen nmiss=rowmiss(Q11 Q12)
tab nmiss
drop if nmiss!=0
drop nmiss

egen nmiss=rowmiss(Q13 Q14 Q15)
tab nmiss
drop if nmiss!=0
drop nmiss

save NGOtrust, replace

***Statistics in Table 3***
*Avg. value of difference variables by treatment group
foreach y of varlist Envimportance ENGOrole gender age income education{
	tabstat `y', by(Treatment)	
}

*F statistics and corresponding P values of Chi-square tests for difference variables
foreach y of varlist Envimportance ENGOrole gender age income education{
	tabulate `y' Treatment, chi2	
}

***Table 4***
factor Q7 Q8 Q9 Q10, pcf
rotate
predict competence
factor Q11 Q12, pcf
rotate
predict benevolence
factor Q13 Q14 Q15, pcf
rotate
predict integrity

***Statistics in Table 5***
*Cronbach's alpha
alpha Q7 Q8 Q9 Q10, gen(COMPETE) 
alpha Q11 Q12, gen(BENEVO)
alpha Q13 Q14 Q15, gen(INTEGR)
*Mean and Standard Deviation
sum COMPETE BENEVO INTEGR
*correlation coefficients
pwcorr COMPETE BENEVO INTEGR, sig star(0.05)
save NGOtrustprocess, replace

***Statistics in Table 6***
pwcorr Q1 Q2 competence benevolence integrity, sig

***Statistics in Table 7***
//Competence
///Government connection
*F-statistic
anova competence GOV
*T-test
ttest competence, by(GOV)
///Poor government performance
*F-statistic
anova competence PER if GOV==1
*T-test
ttest competence if GOV==1, by(PER)

//Benevolence
///Government connection
*F-statistic
anova benevolence GOV
*T-test
ttest benevolence, by(GOV)
///Poor government performance
*F-statistic
anova benevolence PER if GOV==1
*T-test
ttest benevolence if GOV==1, by(PER)

//Integrity
///Government connection
*F-statistic
anova integrity GOV
*T-test
ttest integrity, by(GOV)
///Poor government performance
*F-statistic
anova integrity PER if GOV==1
*T-test
ttest integrity if GOV==1, by(PER)

//Donation
///Government connection
*F-statistic
anova Q16 GOV
*T-test
ttest Q16, by(GOV)
///Poor government performance
*F-statistic
anova Q16 PER if GOV==1
*T-test
ttest Q16 if GOV==1, by(PER)

***Statistics in Table 8***
anova competence i.GOV##i.PER
anova benevolence i.GOV##i.PER
anova integrity i.GOV##i.PER
anova Q16 i.GOV##i.PER

***Statistics in Table 9***
reg competence m1 m2 m1_m2
listcoef, std help ///this command produces y-standardized coefficients in column "bStdY"
reg benevolence m1 m2 m1_m2
listcoef, std help
reg integrity m1 m2 m1_m2
listcoef, std help
reg Q16 m1 m2 m1_m2
listcoef, std help

***Statistics in Table A1***
***national representative chi-square
///prepare the stats in sample for ttest
use NGOtrust, clear

tab Province
tabulate gender Province, col

clear
input str25 province long census_pop
"广东省" 126012510
"山东省" 101527453
"河南省" 99365519
"江苏省" 84748016
"四川省" 83674866
"河北省" 74610235
"湖南省" 66444864
"浙江省" 64567588
"安徽省" 61027171
"湖北省" 57752557
"广西壮族自治区" 50126804
"云南省" 47209277
"江西省" 45188635
"辽宁省" 42591407
"福建省" 41540086
"陕西省" 39528999
"贵州省" 38562148
"山西省" 34915616
"重庆市" 32054159
"黑龙江省" 31850088
"新疆维吾尔自治区" 25852345
"甘肃省" 25019831
"上海市" 24870895
"吉林省" 24073453
"内蒙古自治区" 24049155
"北京市" 21893095
"天津市" 13866009
"海南省" 10081232
"宁夏回族自治区" 7202654
"青海省" 5923957
"西藏自治区" 3648100
"other" 0
end

egen total_census = sum(census_pop)
gen census_pct = census_pop / total_census * 100

gen exp_pop=.
replace exp_pop=159 if province=="广东省"
replace exp_pop=139 if province=="山东省"
replace exp_pop=99 if province=="河南省"
replace exp_pop=106 if province=="江苏省"
replace exp_pop=55 if province=="四川省"
replace exp_pop=58 if province=="河北省"
replace exp_pop=44 if province=="湖南省"
replace exp_pop=66 if province=="浙江省"
replace exp_pop=29 if province=="安徽省"
replace exp_pop=54 if province=="湖北省"
replace exp_pop=74 if province=="广西壮族自治区"
replace exp_pop=8 if province=="云南省"
replace exp_pop=45 if province=="江西省"
replace exp_pop=53 if province=="辽宁省"
replace exp_pop=57 if province=="福建省"
replace exp_pop=27 if province=="陕西省"
replace exp_pop=35 if province=="贵州省"
replace exp_pop=45 if province=="山西省"
replace exp_pop=14 if province=="重庆市"
replace exp_pop=58 if province=="黑龙江省"
replace exp_pop=5 if province=="新疆维吾尔自治区"
replace exp_pop=11 if province=="甘肃省"
replace exp_pop=26 if province=="上海市"
replace exp_pop=27 if province=="吉林省"
replace exp_pop=6 if province=="内蒙古自治区"
replace exp_pop=54 if province=="北京市"
replace exp_pop=18 if province=="天津市"
replace exp_pop=11 if province=="海南省"
replace exp_pop=6 if province=="宁夏回族自治区"
replace exp_pop=2 if province=="青海省"
replace exp_pop=0 if province=="西藏自治区"
replace exp_pop=3 if province=="other"

egen total_exp = sum(exp_pop)
gen exp_pct = exp_pop / total_exp * 100

///t-test
ttest exp_pct == census_pct

***Statistics in Table A2***
use NGOtrustprocess, clear
anova COMPETE GOV##PER Q1 Q2
anova BENEVO GOV##PER Q1 Q2
anova INTEGR GOV##PER Q1 Q2
anova Q16 GOV##PER Q1 Q2

***Statistics in Table A3***
reg COMPETE m1 m2 m1_m2 Q1 Q2
listcoef, std help ///this command produces y-standardized coefficients in column "bStdY"
reg BENEVO m1 m2 m1_m2 Q1 Q2
listcoef, std help
reg INTEGR m1 m2 m1_m2 Q1 Q2
listcoef, std help
reg Q16 m1 m2 m1_m2 Q1 Q2
listcoef, std help

***Statistics in Table A4***
oprobit COMPETE m1 m2 m1_m2
oprobit BENEVO m1 m2 m1_m2
oprobit INTEGR m1 m2 m1_m2
oprobit Q16 m1 m2 m1_m2

