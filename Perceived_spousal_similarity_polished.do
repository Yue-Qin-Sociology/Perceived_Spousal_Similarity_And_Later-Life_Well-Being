********************************************************
* Perceived Spousal Similarity in Outlook on Life:
* Implications for Later-Life Well-Being
* Author: Yue Qin
* Date: November 25, 2023
* Data: Wisconsin Longitudinal Study (WLS)
********************************************************

set more off
set maxvar 30000

*-------------------------------------------------------
* PART 1: DATA PREPARATION
* Steps 1-2 prepare auxiliary datasets for merging
* with the main analytical dataset.
*-------------------------------------------------------

* STEP 1: Extract spousal survey participation indicator for selected siblings
* Source dataset: wls_r_14_01.dta (graduates only)
* Goal: Retrieve ba006re (whether sibling's spouse completed the 2004 phone
*       interview) and assign it to siblings for later merging.

use "wls_r_14_01.dta"

tab xsibstat, nol
* xsibstat indicates selected sibling status

keep if xsibstat==0
* Retain graduates who have a selected sibling

gen rt =2
tostring rt, replace
egen gsid = concat(idpriv rt)
* Create a unique respondent ID using idpriv and respondent type (rt).
* rt=2 is assigned here (sibling) because ba006re will be merged onto
* the sibling records in the main dataset, where it will correctly
* indicate whether the sibling's spouse participated in the 2004 survey.

save "sib.dta"


* STEP 2: Extract 2020 cognition measures
* Source dataset: wls_rl_14_02.dta
* Note: This step was necessary because this project began before the
* release of wls_rl_15_1.dta, which consolidated all 2020 cognition
* measures. Cognition scores are merged manually here.

use "wls_rl_14_02.dta"

gen rt = 1 if rtype == "g"
replace rt = 2 if rtype == "s"
tostring rt, replace
egen gsid = concat(idpriv rt)
* Create unique respondent ID for merging

save "cog.dta"


*-------------------------------------------------------
* PART 2: MERGE DATASETS AND CONSTRUCT MAIN SAMPLE
*-------------------------------------------------------

use "wls_rl_14_01.dta"

gen rt = 1 if rtype == "g"
replace rt = 2 if rtype == "s"
tostring rt, replace
egen gsid = concat(idpriv rt)
* Create unique respondent ID

* Merge sibling spousal participation indicator
merge 1:1 gsid using "sib.dta", keepusing(ba006re)
* ba006re: whether sibling's spouse completed the 2004 phone interview.
* After merging onto sibling records, this variable directly indicates
* spousal participation for selected siblings.

tab rtype if _merge ==3
* Confirm merge is limited to selected siblings
drop _merge

* Merge 2020 cognition data
merge 1:1 gsid using "cog.dta", keepusing(z_q1a956re z_q1a957re z_q1a951re)
drop if _merge ==2
drop _merge


*-------------------------------------------------------
* PART 3: OUTCOME VARIABLES (Later-Life Well-Being, 2020)
*-------------------------------------------------------

* Self-rated health (binary: good/excellent vs. poor/fair/good)
gen health20 = z_q1x001rer if z_q1x001rer >0
gen ghealth20 = z_q1x001rer if z_q1x001rer >0
recode ghealth20 (1 2 3 =0)(4 5=1)

* Functional limitations (count of limitations, dichotomized)
for var z_q1xch03re z_q1xch04re z_q1xch05re z_q1xch06re z_q1xch07re z_q1xch08re z_q1xch09re z_q1xch10re: replace X=. if X<0
for var z_q1xch03re z_q1xch04re z_q1xch05re z_q1xch06re z_q1xch07re z_q1xch08re z_q1xch09re z_q1xch10re: recode X (2=0)

egen limit = rowtotal(z_q1xch03re z_q1xch04re z_q1xch05re z_q1xch06re z_q1xch07re z_q1xch08re z_q1xch09re z_q1xch10re)
egen limitmiss = rowmiss(z_q1xch03re z_q1xch04re z_q1xch05re z_q1xch06re z_q1xch07re z_q1xch08re z_q1xch09re z_q1xch10re)
tab limitmiss
replace limit =. if limitmiss >0
tab limit
gen limit20_b = 1 if limit >0 & limit <.
replace limit20_b = 0 if limit ==0

* Loneliness (binary: any loneliness vs. none)
gen lonely20 = z_q1u008rer if z_q1u008rer >=0
gen lonely20_b = 0 if lonely20==0
replace lonely20_b =1 if lonely20>0 & lonely20 <.

* Depressive symptoms (binary and count measures)
gen depress20 = z_q1u024re if z_q1u024re>=0
replace depress20 = 0 if z_q1u002re==2

gen depress20_b = 0 if depress20==0
replace depress20_b =1 if depress20 >0 & depress20 <.

gen depress20_b2 = z_q1u002re if z_q1u002re>0
recode depress20_b2 (2=0)

* Cognitive functioning (continuous score)
gen cog20 = z_q1i915re

* Cognitive diagnosis (binary: no impairment vs. mild impairment/dementia)
gen cogdia=z_q1a957re
recode cogdia (1=0)(2 3=1)


*-------------------------------------------------------
* PART 4: ANALYTIC SAMPLE SELECTION
*-------------------------------------------------------

* Check gender composition of couples
* Focal respondents' gender (graduates and selected siblings)
gen female = 1 if z_sexrsp == 2
replace female = 0 if z_sexrsp == 1

* Spouses' gender
gen spgender = z_aa001re
recode spgender (1=0)(2=1)
tab spgender

* Identify same-gender couples
gen diffgender = spgender - female
tab diffgender
drop if diffgender ==0
* One same-gender couple (both female) is dropped to ensure a clean
* interpretation of heterosexual spousal relationships.

* Survey participation: check participation in the 2004 and 2020 waves

* Participation for graduates and their spouses
gen response=1 if ga006re<. & z_aa006re <. & rtype == "g"
replace response =2 if ga006re<. & z_aa006re >=. & rtype == "g"
replace response =3 if ga006re>=. & z_aa006re <. & rtype == "g"
replace response =4 if ga006re>=. & z_aa006re >=. & rtype == "g"

* Participation for siblings and their spouses
gen responses = 1 if ca006re <. & ba006re <. & rtype == "s"
replace responses = 2 if ca006re <. & ba006re >=. & rtype == "s"
replace responses = 3 if ca006re >=. & ba006re <. & rtype == "s"
replace responses = 4 if ca006re >=. & ba006re >=. & rtype == "s"

* Indicator: participated in the 2004 phone interview (both respondent and spouse)
gen in2004 = 1 if response ==1 | responses ==1

* Indicator: participated in the 2020 survey
gen in2020 = 1 if z_stat20 <5 | (z_q1i915re ==. & z_q1a957re <.) | (z_q1i915re <. & z_q1a957re ==.)

* Main analytic sample: participated in both 2004 and 2020 surveys
gen msample = 1 if in2004 ==1 & in2020==1
* N = 3,133

* Confirm all analytic sample members were married in 2004
tab z_gc001re if msample==1


*-------------------------------------------------------
* PART 5: INDEPENDENT VARIABLES
*-------------------------------------------------------

* Focal respondent's self-perceived spousal similarity in outlook on life (2004)
* Dichotomized: 1 = "very similar"; 0 = "not very/somewhat/quite similar"
gen gs = z_gc039re if z_gc039re >0
recode gs (1 2 3=0)(4=1)

* Spouse's perception of similarity in outlook on life (2004)
gen ss = z_ac039re if z_ac039re >0
recode ss (1 2 3=0)(4=1)

* Concordance/discordance in perceived similarity (4-category variable)
* 0 = both perceive similarity; 1 = both perceive dissimilarity
* 2 = focal perceives dissimilarity, spouse perceives similarity
* 3 = focal perceives similarity, spouse perceives dissimilarity
gen similar = 0 if gs==1 & ss==1
replace similar = 1 if gs==0 & ss==0
replace similar = 2 if gs==0 & ss==1
replace similar = 3 if gs==1 & ss==0
tab similar

* Stability check: self-perceived similarity in 1993
gen gs1993 = z_rc039re if z_rc039re >0
recode gs1993 (1 2 3=0)(4=1)

tab gs gs1993 if msample==1, chi2
* Significant association: perceptions are moderately stable over time
logit gs gs1993 if msample==1

* Stability check: self-perceived similarity in 2011
gen gs2011=z_hc039re if z_hc039re>0
recode gs2011 (1 2 3=0)(4=1)

tab gs gs2011 if msample==1, chi2
* Significant
logit gs2011 gs if msample==1

* Examine changes in focal respondents' evaluations between 2004 and 2011
gen changes = 0 if gs==1 & gs2011==1
replace changes=1 if gs==0 & gs2011==0
replace changes=2 if gs==0 & gs2011==1
replace changes=3 if gs==1 & gs2011==0
tab changes if msample==1
* Approximately 76% of respondents maintained the same evaluation.


*-------------------------------------------------------
* PART 6: CONTROL VARIABLES
*-------------------------------------------------------

* Age in 2020
replace z_brdxdy = . if z_brdxdy <0
replace z_brdxdy = 1900+z_brdxdy
gen age20 = 2020-z_brdxdy

* Educational attainment in 2004 (years)
gen edu = z_gb103red if z_gb103red >=0

* Early-life socioeconomic status: parental education in 1957
* Father's education: bmfaedu; Mother's education: bmmaedu
for var bmfaedu bmmaedu: replace X =. if X <0

* Assign parental education from graduate to their sibling (same family)
for var bmfaedu bmmaedu: replace X = X[_n+1] if idpriv == idpriv[_n+1] & rtype == "s"
for var bmfaedu bmmaedu: replace X = X[_n-1] if idpriv == idpriv[_n-1] & rtype == "s"

* Use the higher of father's or mother's education as parental SES indicator
egen pedu = rowmax(bmfaedu bmmaedu)
replace pedu=. if pedu <0

* Household income in 2004 (log-transformed; personal income available as z_gp250rec)
gen hhinc = z_gp260hec if z_gp260hec >=0
replace hhinc = hhinc / 100
gen loghhinc = log(hhinc+0.1)

* Number of children in 2004
gen childn = z_gd001kd if z_gd001kd >=0

* Childhood IQ
gen IQ = z_gwiiq_bm if z_gwiiq_bm >0

* Big Five personality traits (measured in 1993)
gen extraversion= z_rh001rec if z_rh001rec >0
gen openness = z_rh003rec if z_rh003rec >0
gen neuroticism=z_rh005rec if z_rh005rec >0
gen conscientious=z_rh007rec if z_rh007rec >0
gen agreeableness=z_rh009rec if z_rh009rec >0

* Duration of current marriage (years as of 2004)
* z_gc005re: century-month when current marriage began
gen marricm = (z_gc005re-1)/12 if z_gc005re >0
gen marricm2 = int(marricm)
gen marriyear = 1900+marricm2

* Verify marriage year plausibility
gen gap = marriyear - z_brdxdy
tab gap
list rtype z_brdxdy marriyear gap if gap >65 & gap <.
* Values appear plausible; one case with gap < 0 is set to missing
replace marriyear =. if gap <0

gen lengthmarri = z_ga016rey-marriyear if z_ga016rey >0

* Note: Rural childhood status is not controlled because it is unavailable
* for selected siblings. Rural status in 2004 has minimal variation
* (>95% of respondents lived in urban areas).

* Religious service attendance (binary: any vs. none)
gen religion = 0 if z_gl001re ==0
replace religion = 1 if z_gl001re >0 & z_gl001re <.


*-------------------------------------------------------
* PART 7: MARITAL QUALITY MEASURES (2004)
*-------------------------------------------------------

* Marital closeness (binary: very close vs. other)
gen gc = z_gc040re if z_gc040re >0
recode gc (1 2 3=0)(4=1)

* Time spent together (binary: almost every day vs. less frequent)
gen spent = z_ic002rer if z_ic002rer >0
recode spent (1 2 3 4 5=0)(6=1)

* Fairness of housework distribution (3 categories: fair, wife does more, husband does more)
gen houfair = z_ic003rer if z_ic003rer >0
recode houfair (3=1)(1 2=2)(4 5=3)

* Frequency of disagreements about housework, money, time, and sex (binary)
for var z_ic004rer z_ic005rer z_ic006rer z_ic007rer: gen _X = X
for var z_ic004rer z_ic005rer z_ic006rer z_ic007rer: replace X =. if X <0
for var z_ic004rer z_ic005rer z_ic006rer z_ic007rer: recode X (1 2 3=0)(4 5 6=1)
egen rowmiss1 = rowmiss(z_ic004rer z_ic005rer z_ic006rer z_ic007rer)
egen disagree = rowtotal(z_ic004rer z_ic005rer z_ic006rer z_ic007rer) if rowmiss1==0
recode disagree (0=0)(1 2 3 4=1)

* Satisfaction with marital characteristics (count of satisfied dimensions)
for var z_ic008rer z_ic009rer z_ic010rer z_ic011rer z_ic012rer z_ic013rer: gen _X = X
for var z_ic008rer z_ic009rer z_ic010rer z_ic011rer z_ic012rer z_ic013rer: replace X =. if X <0
for var z_ic008rer z_ic009rer z_ic010rer z_ic011rer z_ic012rer z_ic013rer: recode X (1 2 3=0)(4 5 6=1)
egen rowmiss2 = rowmiss(z_ic008rer z_ic009rer z_ic010rer z_ic011rer z_ic012rer z_ic013rer)
egen satisfy = rowtotal(z_ic008rer z_ic009rer z_ic010rer z_ic011rer z_ic012rer z_ic013rer) if rowmiss2==0

* Marital quality associations with spousal similarity (commented out; results significant)
//tab gs gc if msample==1, chi2
//tab gs spent if msample==1, chi2
//tab gs houfair if msample==1, chi2
//tab gs disagree if msample==1, chi2
//tab gs satisfy if msample==1, chi2
//logit gc gs if msample==1
//logit spent gs if msample==1
//mlogit houfair gs if msample==1
//logit disagree gs if msample==1
//logit satisfy gs if msample==1
* Spousal similarity is significantly associated with greater closeness,
* more time spent together, fairer housework distribution, fewer
* disagreements, and higher marital satisfaction.


*-------------------------------------------------------
* PART 8: MARITAL TRAJECTORIES (2004-2020)
*-------------------------------------------------------

* Marital status in 2011 and 2020
gen mtra11 = z_hc208re if z_hc208re >0
gen mtra20 = z_q1c308re if z_q1c308re >0

* Marital trajectory from 2011 to 2020
* 1 = remained in the same marriage through 2020
* 2 = divorced by 2011
* 3 = other dissolution (widowhood, remarriage, separation)
gen mtra1120 = 1 if mtra11 ==1 & mtra20 ==1
replace mtra1120 = 2 if mtra11 ==1 & mtra20 ==2
replace mtra1120 = 3 if mtra11 ==1 & mtra20 ==3
replace mtra1120 = 4 if mtra11 ==1 & mtra20 ==4
replace mtra1120 = 5 if mtra11 >1 & mtra11 <.

recode mtra1120 (5=2)(2 3 4=3)
* Note: Sample is not restricted by marital trajectory because
* post-baseline marital dissolution may serve as a mechanism linking
* spousal similarity to later-life health. Restricting on this variable
* would introduce selection bias.

* Stability of self-perceived similarity among those remaining married
tab gs gs2011 if msample ==1 & mtra11==1
dis 811 + 1360
dis 2171/2848
* 76.23% maintained the same evaluation among continuously married respondents

* Distribution of marital dissolution across waves
tab z_hc208re if z_hc208re >0 & msample ==1
tab z_q1c308re if z_q1c308re >0 & msample ==1

* Count of focal respondents in same marriage 1992-2011
count if z_gc108re ==1 & mtra11==1


*-------------------------------------------------------
* PART 9: SPOUSAL SIMILARITY IN OBJECTIVE CHARACTERISTICS
*-------------------------------------------------------

* Age difference between spouses
replace z_aa002rey = . if z_aa002rey <0
gen agediff = z_aa002rey - z_brdxdy

* Educational disparity between spouses
* Spouse's education in 2004 (two source variables merged)
gen sedu = z_gcb10sp if z_gcb10sp >=0
replace sedu = z_gca10sp if sedu ==. & z_gca10sp >=0 & z_gca10sp <.

* Recode focal respondent's and spouse's education into 5 categories
gen educ = 1 if edu < 12
replace educ = 2 if edu ==12
replace educ = 3 if edu > 12 & edu < 16
replace educ = 4 if edu ==16
replace educ = 5 if edu > 16 & edu <.

gen seduc = 1 if sedu < 12
replace seduc = 2 if sedu ==12
replace seduc = 2 if sedu ==32
replace seduc = 3 if sedu > 12 & sedu < 16
replace seduc = 3 if sedu ==40
replace seduc = 4 if sedu ==16
replace seduc = 4 if sedu ==45
replace seduc = 5 if sedu > 16 & sedu <=24
replace seduc = 5 if sedu ==50 | sedu ==55

gen edudis = educ - seduc

* Educational disparity (3 categories: equal, wife higher, husband higher)
gen edudis_c = 1 if edudis ==0
replace edudis_c = 2 if edudis <0
replace edudis_c = 3 if edudis > 0 & edudis <.

//mlogit similar i.edudis_c

* Cognitive disparity between spouses
* Note: unique respondent ID (gsid) was added to wls_pl_13_08.dta prior to merging
merge 1:1 gsid using "wls_pl_13_08.dta", keepusing(z_gi101re)
drop if _merge ==2
drop _merge

gen similar04 = z_gi101re if z_gi101re >=0
gen ssimilar04 = z_ai101re if z_ai101re >=0
* Note: Graduates' 2004 cognition score uses the 9-item WAIS similarities scale,
* while spouses' score uses the 6-item version. Both are rescaled to a common
* 0-1 metric for comparability before computing the disparity.
replace similar04 = similar04/12
replace ssimilar04 = ssimilar04/12
gen cogdis = similar04 - ssimilar04
sum cogdis if msample==1

* Depressive symptom disparity between spouses
gen sdepress04_b2 = z_au002re if z_au002re >0
recode sdepress04_b2 (2=0)

gen depress04 = z_gu024re if z_gu024re>=0
replace depress04 = 0 if z_gu002re==2

gen sdepress04 = z_au024re if z_au024re>=0
replace sdepress04 = 0 if z_au002re==2

gen sdepress04_b = 0 if sdepress04==0
replace sdepress04_b =1 if sdepress04 >0 & sdepress04 <.

gen depressdis = depress04 - sdepress04

* Focal respondent's outlook on life (psychological well-being subscales)
gen pgrowth = z_in019rec if z_in019rec>=0
gen purpose = z_in037rec if z_in037rec >=0
gen acceptance = z_in046rec if z_in046rec >=0
gen optimism = z_in070rec if z_in070rec >=0


*-------------------------------------------------------
* PART 10: DESCRIPTIVE STATISTICS
*-------------------------------------------------------

keep if msample==1
* N = 3,133

tab ghealth20
tab limit20_b
tab lonely20_b
tab depress20_b2
sum cog20
tab z_q1a957re
tab similar
tab gs
sum age20
tab female
sum edu
sum pedu
sum IQ
sum lengthmarri
sum childn
sum hhinc
tab religion
sum extraversion
sum openness
sum neuroticism
sum conscientious
sum agreeableness
sum agediff
tab edudis_c
sum cogdis
sum depressdis
sum pgrowth
sum purpose
sum acceptance
sum optimism
tab gc
tab spent
tab houfair
tab disagree
sum satisfy
tab mtra1120


*-------------------------------------------------------
* PART 11: MISSING DATA ASSESSMENT
*-------------------------------------------------------

* Variables with no missing values
* female age20 loghhinc childn gs

* Variables with missing values (percentage missing)
tab similar,m   // 0.80%
tab edu,m       // 0.54%
tab pedu,m      // 0.16%
tab IQ,m        // 4.25%
tab extraversion,m   // 7.85%
tab openness,m       // 6.64%
tab neuroticism,m    // 7.56%
tab conscientious,m  // 6.70%
tab agreeableness,m  // 6.80%
tab lengthmarri,m    // 0.35%
tab religion,m       // 6.83%
tab gc,m             // 0.06%
tab spent,m          // 8.30%
tab houfair,m        // 8.52%
tab disagree,m       // 10.82%
tab satisfy,m        // 9.32%
tab mtra1120,m       // 13.21%
tab agediff,m        // 0.64%
tab edudis_c,m       // 0.89%
tab cogdis,m         // 18.67%
tab depressdis,m     // 15.90%
tab pgrowth,m        // 7.44%
tab purpose,m        // 7.41%
tab acceptance,m     // 7.41%
tab optimism,m       // 7.44%


*-------------------------------------------------------
* PART 12: MULTIPLE IMPUTATION
*-------------------------------------------------------

mi set wide
mi register regular female age20 loghhinc childn gs
mi register imputed similar edu pedu IQ religion extraversion openness neuroticism conscientious agreeableness lengthmarri gc spent houfair disagree satisfy mtra1120 agediff edudis_c cogdis depressdis pgrowth purpose acceptance optimism

mi impute chained (regress) edu pedu IQ extraversion openness neuroticism conscientious agreeableness lengthmarri agediff cogdis depressdis pgrowth purpose acceptance optimism (logit) religion gc spent disagree satisfy (mlogit) similar houfair mtra1120 edudis_c, rseed(1) add(20) dots

* Bound imputed values to plausible ranges (top/bottom coding)
for var _1_edu - _20_edu: replace X = 21 if X >21

for var _1_IQ - _20_IQ: replace X=61 if X < 61
for var _1_IQ - _20_IQ: replace X=145 if X > 145

for var _1_extraversion - _20_agreeableness: replace X=2 if X < 2
for var _1_extraversion - _20_agreeableness: replace X=12 if X > 12

for var _1_lengthmarri - _20_lengthmarri: replace X=0 if X<0

for var _1_cogdis - _20_cogdis: replace X = -1 if X <-1
for var _1_depressdis - _20_depressdis: replace X=-7 if X < -7
for var _1_depressdis - _20_depressdis: replace X=7 if X >7

for var _1_pgrowth - _20_pgrowth: replace X= 30 if X >30
for var _1_purpose - _20_purpose: replace X=36 if X >36
for var _1_acceptance - _20_acceptance: replace X=30 if X>30
for var _1_optimism - _20_optimism: replace X=24 if X>24


*-------------------------------------------------------
* PART 13: MAIN REGRESSION ANALYSES
* Three model specifications for each outcome:
*   Model 1: Predictor only (no covariates)
*   Model 2: Predictor + all covariates except marital quality/trajectory
*   Model 3: Predictor + all covariates including marital quality/trajectory
* Predictors: gs (self-perceived similarity) and similar (concordance/discordance)
*-------------------------------------------------------

* --- MODEL 1: No covariates ---

eststo: mi estimate, dots post: logit ghealth20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar, cluster(idpriv)

eststo: mi estimate, dots post: logit limit20_b i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar, cluster(idpriv)

eststo: mi estimate, dots post: logit lonely20_b i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar, cluster(idpriv)

eststo: mi estimate, dots post: logit depress20_b2 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar, cluster(idpriv)

eststo: mi estimate, dots post: reg cog20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar, cluster(idpriv)

eststo: mi estimate, dots post: mlogit z_q1a957re i.gs, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar, cluster(idpriv)


* --- MODEL 2: All covariates except marital quality and trajectory ---

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)


* --- MODEL 3: All covariates including marital quality and trajectory ---

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)


*-------------------------------------------------------
* PART 14: ROBUSTNESS CHECK 1
* Original (non-dichotomized) coding of outcome variables
*-------------------------------------------------------

* Self-rated health (5-category ordinal; base category = 3)
eststo: mi estimate, dots post: mlogit health20 i.gs, b(3) cluster(idpriv)
eststo: mi estimate, dots post: mlogit health20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, b(3) cluster(idpriv)
eststo: mi estimate, dots post: mlogit health20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, b(3) cluster(idpriv)

eststo: mi estimate, dots post: mlogit health20 i.similar, b(3) cluster(idpriv)
eststo: mi estimate, dots post: mlogit health20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, b(3) cluster(idpriv)
eststo: mi estimate, dots post: mlogit health20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, b(3) cluster(idpriv)

* Functional limitations (count; negative binomial)
eststo: mi estimate, dots post: nbreg limit i.gs, cluster(idpriv)
eststo: mi estimate, dots post: nbreg limit i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg limit i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: nbreg limit i.similar,cluster(idpriv)
eststo: mi estimate, dots post: nbreg limit i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg limit i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

* Loneliness (count; negative binomial)
eststo: mi estimate, dots post: nbreg lonely20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: nbreg lonely20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg lonely20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: nbreg lonely20 i.similar, cluster(idpriv)
eststo: mi estimate, dots post: nbreg lonely20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg lonely20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

* Depressive symptoms (count; negative binomial)
eststo: mi estimate, dots post: nbreg depress20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: nbreg depress20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg depress20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)

eststo: mi estimate, dots post: nbreg depress20 i.similar,cluster(idpriv)
eststo: mi estimate, dots post: nbreg depress20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: nbreg depress20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)


*-------------------------------------------------------
* PART 15: ROBUSTNESS CHECK 2
* Lagged dependent variable approach
* Health outcomes in 1993 are used as lagged controls.
* Note: Restart from the main dataset before running this section.
*-------------------------------------------------------

* Health outcomes in 1993 (lagged dependent variables)

* Self-rated health in 1993
gen health93 = z_mx001rer if z_mx001rer >0
gen ghealth93 = health93
recode ghealth93 (1 2 3=0)(4 5=1)

* Functional limitations in 1993
gen limit93_b = 1 if z_rv002re ==1
replace limit93_b =0 if z_rv002re ==2

* Loneliness in 1993
gen lonely93 = z_mu008rer if z_mu008rer >=0
gen lonely93_b = lonely93
recode lonely93_b (1 2 3 4 5 6 7=1)

* Depressive symptoms in 1993
gen depress93_b2 = z_ru002re if z_ru002re>0
recode depress93_b2 (2=0)

gen depress93 = z_ru024rec if z_ru024rec >=0
replace depress93 = 0 if z_ru002re==2

gen depress93_b = 0 if depress93==0
replace depress93_b =1 if depress93 >0 & depress93 <.

* Cognitive functioning in 1993
gen cog93 = ri001re if ri001re >=0


* Multiple imputation including 1993 lagged health variables
mi set wide
mi register regular female age20 loghhinc childn gs
mi register imputed similar edu pedu IQ religion extraversion openness neuroticism conscientious agreeableness lengthmarri gc spent houfair disagree satisfy mtra1120 agediff edudis_c cogdis depressdis pgrowth purpose acceptance optimism cog93 ghealth93 depress93_b2 lonely93_b limit93_b

mi impute chained (regress) edu pedu IQ extraversion openness neuroticism conscientious agreeableness lengthmarri agediff cogdis depressdis pgrowth purpose acceptance optimism cog93 (logit) religion gc spent disagree satisfy ghealth93 depress93_b2 lonely93_b limit93_b (mlogit) similar houfair mtra1120 edudis_c, rseed(1) add(20) dots

* Bound imputed values to plausible ranges
for var _1_IQ - _20_IQ: replace X=61 if X < 61
for var _1_IQ - _20_IQ: replace X=145 if X > 145

for var _1_extraversion - _20_agreeableness: replace X=2 if X < 2
for var _1_extraversion - _20_agreeableness: replace X=12 if X > 12

for var _1_depressdis - _20_depressdis: replace X=-7 if X < -7
for var _1_depressdis - _20_depressdis: replace X=7 if X >7

for var _1_pgrowth - _20_pgrowth: replace X= 30 if X >30
for var _1_purpose - _20_purpose: replace X=36 if X >36
for var _1_acceptance - _20_acceptance: replace X=30 if X>30
for var _1_optimism - _20_optimism: replace X=24 if X>24

for var _1_cog93 - _20_cog93: replace X=0 if X <0
for var _1_cog93 - _20_cog93: replace X=15 if X >15


* Regression analyses with lagged dependent variables

* Model 1: Predictor + lagged outcome only
eststo: mi estimate, dots post: logit ghealth20 i.gs i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs cog93, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar cog93, cluster(idpriv)

* Model 2: Predictor + lagged outcome + all covariates except marital quality/trajectory
eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism cog93, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism cog93, cluster(idpriv)

* Model 3: Predictor + lagged outcome + all covariates including marital quality/trajectory
eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.ghealth93, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.limit93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.lonely93_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.depress93_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 cog93, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 cog93, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 cog93, cluster(idpriv)


*-------------------------------------------------------
* PART 16: ROBUSTNESS CHECK 3
* Attrition bias assessment
* Note: Restart from the main dataset WITHOUT keeping msample==1.
* Only keep those who participated in the 2004 survey.
*-------------------------------------------------------

keep if in2004 ==1
* N = 6,012

* Compare analytic sample members to non-participants in 2020
replace msample =0 if msample ==.
logit msample gs
logit msample i.similar
* Results: spousal similarity is not significantly associated with
* attrition, suggesting that sample selection into the 2020 wave
* is unlikely to bias the main findings.


*-------------------------------------------------------
* PART 17: ROBUSTNESS CHECK 4
* Control for well-being in 2004
* Note: Restart from the main dataset before running this section.
*-------------------------------------------------------

* Self-rated health in 2004
tab z_gx201re,m
gen health04 = z_gx201re
recode health04 (1 2 3=1)(4 5=0)
tab health04,m

* Functional limitations in 2004
for var z_ixch03re z_ixch04re z_ixch05re z_ixch06re z_ixch07re z_ixch08re z_ixch09re: replace X=. if X<0
for var z_ixch03re z_ixch04re z_ixch05re z_ixch06re z_ixch07re z_ixch08re z_ixch09re: recode X (2=0)

egen limit04 = rowtotal(z_ixch03re z_ixch04re z_ixch05re z_ixch06re z_ixch07re z_ixch08re z_ixch09re)
egen limitmiss04 = rowmiss(z_ixch03re z_ixch04re z_ixch05re z_ixch06re z_ixch07re z_ixch08re z_ixch09re)
tab limitmiss04
replace limit04 =. if limitmiss04 >0
tab limit04
gen limit04_b = 1 if limit04 >0 & limit04 <.
replace limit04_b = 0 if limit04 ==0
tab limit04,m
tab limit04_b,m

* Loneliness in 2004
gen lonely04 = z_iu008rer if z_iu008rer >=0
gen lonely04_b = 0 if lonely04==0
replace lonely04_b =1 if lonely04>0 & lonely04 <.
tab lonely04,m
tab lonely04_b,m

* Depressive symptoms in 2004
drop depress04
gen depress04 = z_gu024re if z_gu024re>=0
replace depress04 = 0 if z_gu002re==2

gen depress04_b = 0 if depress04==0
replace depress04_b =1 if depress04 >0 & depress04 <.

gen depress04_b2 = z_gu002re if z_gu002re>0
recode depress04_b2 (2=0)
tab depress04,m
tab depress04_b,m

* Cognitive functioning in 2004 (composite score across six domains,
* each rescaled to 0-100 before averaging)
replace z_gi101re =. if z_gi101re<0
rename z_gi101re WAIS2004

gen fluency04 = z_gi210rec
replace fluency04 =. if z_gi210rec <0

gen cat04 = z_gi310rec
replace cat04 =.a if z_gi310rec ==-2
replace cat04 =.b if z_gi310rec <-2

gen instant04 = z_gi413re
replace instant04 = .a if z_gi413re ==-2
replace instant04 = .b if z_gi413re <-2

gen delay04 = z_gi457re
replace delay04 = .a if z_gi457re ==-2
replace delay04 = .b if z_gi457re <-2

gen order04 = z_gi503re
replace order04 = .a if z_gi503re ==-2
replace order04 = .b if z_gi503re <-2

* Rescale each domain to [0, 1] using observed maximum scores
gen Pflu04 = ((fluency04-0)/(31-0))
gen Pcate04 = ((cat04-0)/(47-0))
gen Pim04 = ((instant04-0)/(10-0))
gen Pdl04 = ((delay04-0)/(10-0))
gen Podr04 = ((order04-0)/(12-0))
gen Pwais04 =((WAIS2004-0)/(12-0))
egen Pcog2004=rowmean(Pflu04 Pcate04 Pim04 Pdl04 Podr04 Pwais04)
gen Pcog04 = Pcog2004*100

sum Pcog04


* Multiple imputation including 2004 health covariates
mi set wide
mi register regular female age20 loghhinc childn gs health04
mi register imputed similar edu pedu IQ religion extraversion openness neuroticism conscientious agreeableness lengthmarri gc spent houfair disagree satisfy mtra1120 agediff edudis_c cogdis depressdis pgrowth purpose acceptance optimism Pcog04 depress04_b2 lonely04_b limit04_b

mi impute chained (regress) edu pedu IQ extraversion openness neuroticism conscientious agreeableness lengthmarri agediff cogdis depressdis pgrowth purpose acceptance optimism Pcog04 (logit) religion gc spent disagree satisfy depress04_b2 lonely04_b limit04_b (mlogit) similar houfair mtra1120 edudis_c, rseed(1) add(20) dots

* Bound imputed values
for var _1_IQ - _20_IQ: replace X=61 if X < 61
for var _1_IQ - _20_IQ: replace X=145 if X > 145

for var _1_extraversion - _20_agreeableness: replace X=2 if X < 2
for var _1_extraversion - _20_agreeableness: replace X=12 if X > 12

for var _1_depressdis - _20_depressdis: replace X=-7 if X < -7
for var _1_depressdis - _20_depressdis: replace X=7 if X >7

for var _1_pgrowth - _20_pgrowth: replace X= 30 if X >30
for var _1_purpose - _20_purpose: replace X=36 if X >36
for var _1_acceptance - _20_acceptance: replace X=30 if X>30
for var _1_optimism - _20_optimism: replace X=24 if X>24

for var _1_Pcog04 - _20_Pcog04: replace X=0 if X <0
for var _1_Pcog04 - _20_Pcog04: replace X=100 if X >100


* Regression analyses controlling for 2004 health outcomes
* (Model specifications follow the same three-model structure as Part 13)

eststo: mi estimate, dots post: logit ghealth20 i.gs i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar Pcog04, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism Pcog04, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.health04, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.limit04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.lonely04_b, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 i.depress04_b2, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 Pcog04, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120 Pcog04, cluster(idpriv)


*-------------------------------------------------------
* PART 18: ROBUSTNESS CHECK 5
* Restrict sample to respondents who remained in the same marriage after 2004
* Note: Restart from the main analytic sample (msample==1) before running.
*-------------------------------------------------------

keep if mtra1120 == 1

* Check missingness in restricted sample
tab similar,m
tab edu,m
tab pedu,m
tab IQ,m
tab religion,m
tab extraversion,m
tab openness,m
tab neuroticism,m
tab conscientious,m
tab agreeableness,m
tab lengthmarri,m
tab gc,m
tab spent,m
tab houfair,m
tab disagree,m
tab satisfy,m
tab agediff,m
tab edudis_c,m
tab cogdis,m
tab depressdis,m
tab pgrowth,m
tab purpose,m
tab acceptance,m
tab optimism,m

* Multiple imputation for restricted sample
mi set wide
mi register regular female age20 loghhinc childn gs
mi register imputed similar edu pedu IQ religion extraversion openness neuroticism conscientious agreeableness lengthmarri gc spent houfair disagree satisfy agediff edudis_c cogdis depressdis pgrowth purpose acceptance optimism

mi impute chained (regress) edu pedu IQ extraversion openness neuroticism conscientious agreeableness lengthmarri agediff cogdis depressdis pgrowth purpose acceptance optimism (logit) religion gc spent disagree satisfy (mlogit) similar houfair edudis_c, rseed(1) add(20) dots augment

* Bound imputed values
for var _1_edu - _20_edu: replace X = 21 if X >21
for var _1_IQ - _20_IQ: replace X=61 if X < 61
for var _1_IQ - _20_IQ: replace X=145 if X > 145
for var _1_extraversion - _20_agreeableness: replace X=2 if X < 2
for var _1_extraversion - _20_agreeableness: replace X=12 if X > 12
for var _1_lengthmarri - _20_lengthmarri: replace X=0 if X<0
for var _1_depressdis - _20_depressdis: replace X=-7 if X < -7
for var _1_depressdis - _20_depressdis: replace X=7 if X >7
for var _1_pgrowth - _20_pgrowth: replace X= 30 if X >30
for var _1_purpose - _20_purpose: replace X=36 if X >36
for var _1_acceptance - _20_acceptance: replace X=30 if X>30
for var _1_optimism - _20_optimism: replace X=24 if X>24

* Regression analyses (same three-model structure as Part 13)
eststo: mi estimate, dots post: logit ghealth20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism, cluster(idpriv)

eststo: mi estimate, dots post: logit ghealth20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit ghealth20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit limit20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely20_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: logit depress20_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: reg cog20 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)
eststo: mi estimate, dots post: mlogit z_q1a957re i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra1120, cluster(idpriv)


*-------------------------------------------------------
* PART 19: ROBUSTNESS CHECK 6
* Use 2011 health outcomes as alternative dependent variables
* Note: Restart from the main dataset. Do not keep msample==1.
* Keep only those who participated in both the 2004 and 2011 surveys.
*-------------------------------------------------------

gen msample2 =1 if in2004 ==1 & z_stat11p <8
keep if msample2 ==1
* N = 5,003

gen age11 = age20 - 9

* Marital trajectory through 2011
tab mtra11
recode mtra11 (2 3 4=0)

* Health outcomes in 2011

* Self-rated health
gen health11 = z_hx201re if z_hx201re >0
recode health11 (1 2 3=1)(4 5=0)

* Functional limitations
for var z_jxch04re z_jxch05re z_jxch06re z_jxch07re z_jxch08re z_jxch09re z_jxch10re: replace X=. if X<0
for var z_jxch04re z_jxch05re z_jxch06re z_jxch07re z_jxch08re z_jxch09re z_jxch10re: recode X (2=0)

egen limit11 = rowtotal(z_jxch04re z_jxch05re z_jxch06re z_jxch07re z_jxch08re z_jxch09re z_jxch10re)
egen limitmiss11 = rowmiss(z_jxch04re z_jxch05re z_jxch06re z_jxch07re z_jxch08re z_jxch09re z_jxch10re)
tab limitmiss11
replace limit11 =. if limitmiss11 >0
tab limit11
gen limit11_b = 1 if limit11 >0 & limit11 <.
replace limit11_b = 0 if limit11 ==0
tab limit11,m
tab limit11_b,m

* Loneliness
gen lonely11 = z_ju008rer if z_ju008rer >=0
gen lonely11_b = 0 if lonely11 ==0
replace lonely11_b =1 if lonely11 >0 & lonely11 <.

* Depressive symptoms
gen depress11_b2 = z_hu002re if z_hu002re>0
recode depress11_b2 (2=0)

gen depress11 = z_hu024re if z_hu024re>=0
replace depress11 = 0 if z_hu002re==2

gen depress11_b = 0 if depress11==0
replace depress11_b =1 if depress11 >0 & depress11 <.

* Cognitive functioning in 2011 (composite score across six domains)
gen fluency11 = z_hi210rec if z_hi210rec >=0
gen cfluency11 = z_hi310rec if z_hi310rec >=0
gen similarity11 = z_hi101re if z_hi101re >=0
gen instant11= z_hi413re if z_hi413re >=0
gen delay11 = z_hi457re if z_hi457re >=0
gen order11 = z_hi503re if z_hi503re >=0

replace fluency11 = fluency11 / 31
replace cfluency11 = cfluency11 / 47
replace similarity11 = similarity11/12
replace instant11 = instant11/10
replace delay11 = delay11 /10
replace order11 = order11/12

egen cog11 = rowmean(fluency11 cfluency11 similarity11 instant11 delay11 order11)
gen Pcog11 = cog11*100
sum Pcog11

* Missingness assessment for 2011 sample
tab health11,m
tab limit11_b,m         // 13.67%
tab lonely11_b,m        // 15.09%
tab depress11_b2,m      // 22.59%; higher missingness because ~80% of respondents were asked
tab Pcog11,m            // 1.20%
tab female,m
tab age20,m
tab loghhinc,m
tab childn,m
tab gs,m                // 0.08%
tab similar,m           // 0.76%
tab edu,m               // 0.76%
tab pedu,m              // 0.20%
tab IQ,m                // 5.10%
tab religion,m          // 22.21%
tab extraversion,m      // 8.65%
tab openness,m          // 7.60%
tab neuroticism,m       // 8.35%
tab conscientious,m     // 7.38%
tab agreeableness,m     // 7.54%
tab lengthmarri,m       // 0.32%
tab gc,m                // 0.10%
tab spent,m             // 9.57%
tab houfair,m           // 9.83%
tab disagree,m          // 12.19%
tab satisfy,m           // 10.53%
tab mtra11,m
tab agediff,m           // 0.60%
tab edudis_c,m          // 1.12%
tab cogdis,m            // 18.93%
tab depressdis,m        // 30.02%; higher missingness because the 2004 wave only asked
                        // depression questions of ~79% of respondents
tab pgrowth,m           // 8.59%
tab purpose,m           // 8.57%
tab acceptance,m        // 8.57%
tab optimism,m          // 8.55%

* Drop the 4 cases with missing gs to allow multiple imputation to run
keep if gs <.
* N = 4,999

* Multiple imputation for 2011 outcomes
mi set wide
mi register regular health11 female age20 loghhinc childn mtra11 gs
mi register imputed limit11_b lonely11_b depress11_b2 Pcog11 similar edu pedu IQ religion extraversion openness neuroticism conscientious agreeableness lengthmarri gc spent houfair disagree satisfy agediff edudis_c cogdis depressdis pgrowth purpose acceptance optimism
mi impute chained (regress) edu pedu IQ extraversion openness neuroticism conscientious agreeableness lengthmarri agediff cogdis depressdis pgrowth purpose acceptance optimism Pcog11 (logit) limit11_b lonely11_b depress11_b2 religion gc spent disagree satisfy (mlogit) similar houfair edudis_c, rseed(1) add(20) dots

* Bound imputed values
for var _1_IQ - _20_IQ: replace X=61 if X < 61
for var _1_IQ - _20_IQ: replace X=145 if X > 145
for var _1_extraversion - _20_agreeableness: replace X=2 if X < 2
for var _1_extraversion - _20_agreeableness: replace X=12 if X > 12
for var _1_lengthmarri - _20_lengthmarri: replace X=0 if X<0
for var _1_cogdis - _20_cogdis: replace X = -1 if X <-1
for var _1_cogdis - _20_cogdis: replace X = 1 if X >1
for var _1_depressdis - _20_depressdis: replace X=-7 if X < -7
for var _1_depressdis - _20_depressdis: replace X=7 if X >7
for var _1_pgrowth - _20_pgrowth: replace X= 30 if X >30
for var _1_purpose - _20_purpose: replace X=36 if X >36
for var _1_acceptance - _20_acceptance: replace X=30 if X>30
for var _1_optimism - _20_optimism: replace X=24 if X>24

* Regression analyses with 2011 outcomes
* (If statements used because some outcomes have additional missing values
* beyond those addressed by multiple imputation)

gen sample1=1 if health11<.
gen sample2=1 if limit11_b <.
gen sample3=1 if lonely11_b <.
gen sample4=1 if depress11_b2 <.
gen sample5=1 if Pcog11 <.

* Model 1: No covariates
eststo: mi estimate, dots post: logit health11 i.gs if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit health11 i.similar if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.gs if sample2 ==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.similar if sample2==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.gs if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.similar if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.gs if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.similar if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.gs if sample5==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.similar if sample5==1, cluster(idpriv)

* Model 2: All covariates except marital quality and trajectory
eststo: mi estimate, dots post: logit health11 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit health11 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample2==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample2==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample5==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism if sample5==1, cluster(idpriv)

* Model 3: All covariates including marital quality and trajectory
eststo: mi estimate, dots post: logit health11 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit health11 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample1==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample2==1, cluster(idpriv)
eststo: mi estimate, dots post: logit limit11_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample2==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit lonely11_b i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample3==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: logit depress11_b2 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample4==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.gs age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample5==1, cluster(idpriv)
eststo: mi estimate, dots post: reg Pcog11 i.similar age20 i.female edu pedu IQ lengthmarri loghhinc childn extraversion openness neuroticism conscientious agreeableness i.religion agediff i.edudis_c cogdis depressdis pgrowth purpose acceptance optimism i.gc i.spent i.houfair i.disagree satisfy i.mtra11 if sample5==1, cluster(idpriv)

* End of do-file
