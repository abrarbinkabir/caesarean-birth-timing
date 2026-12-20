**==============================================================================
** 02_main.do
** Cleaning MICS birth records, building calendar variables and estimating the models
**==============================================================================


**-------------------- Women's file, last birth in the past two years --------------------

foreach y in 2019 2025 {
    import spss using "$input/`y'/wm.sav", clear

    ** dropping duplicate women
    duplicates report WM1 WM2 LN
    duplicates drop WM1 WM2 LN, force

    ** keeping completed interviews with a live birth in the last two years
    keep if WM17 == 1 & CM17 == 1

    ** decoding the district name before value labels are dropped
    decode HH7A, gen(district_name)

    keep WM1 WM2 LN PSU HH6 HH7A district_name wmweight windex5 welevel WB4 ///
         BH4D_last BH4M_last BH4Y_last WM6D WM6M WM6Y ///
         MN20 MN21 MN22 MN23 MN36 MN37U MN37N MN38
    gen round = `y'
    save "$data/wm_births_`y'.dta", replace
}

use "$data/wm_births_2019.dta", clear
append using "$data/wm_births_2025.dta"
isid round WM1 WM2 LN


**-------------------- Delivery type, place of birth and newborn care --------------------

** recoding survey missing codes
mvdecode MN21 MN22 MN36 MN38, mv(9)
mvdecode MN23, mv(8 9)
mvdecode MN20, mv(99)
mvdecode BH4D_last, mv(98 99)

** grouping the place of birth, code 34 is an NGO clinic in 2019 only
gen birth_sector = .
replace birth_sector = 1 if inlist(MN20, 11, 12)
replace birth_sector = 2 if inrange(MN20, 21, 26)
replace birth_sector = 3 if inlist(MN20, 31, 32, 33, 36) | (MN20 == 34 & round == 2025)
replace birth_sector = 4 if inrange(MN20, 41, 46) | (MN20 == 34 & round == 2019)
replace birth_sector = 5 if inlist(MN20, 76, 96)
label define birth_sector 1 "Home" 2 "Public facility" 3 "Private facility" 4 "NGO facility" 5 "Other"
label values birth_sector birth_sector
tab MN20 birth_sector, missing

** building the delivery type, home births are never caesarean
gen byte facility_birth = inlist(birth_sector, 2, 3, 4)
gen byte caesarean      = MN21 == 1 if (facility_birth & !missing(MN21)) | birth_sector == 1
gen byte planned_cs     = caesarean == 1 & MN22 == 1 if !missing(caesarean)
gen byte emergency_cs   = caesarean == 1 & MN22 == 2 if !missing(caesarean)
gen byte delivery_type  = .
replace delivery_type = 1 if birth_sector == 1
replace delivery_type = 2 if facility_birth & caesarean == 0
replace delivery_type = 3 if planned_cs == 1
replace delivery_type = 4 if emergency_cs == 1
label define delivery_type 1 "Home birth" 2 "Facility vaginal" 3 "Planned caesarean" 4 "Emergency caesarean"
label values delivery_type delivery_type
label variable caesarean    "Caesarean delivery"
label variable planned_cs   "Planned caesarean"
label variable emergency_cs "Emergency caesarean"

** building newborn care outcomes
gen byte early_breastfeed = (MN37U == 0 | (MN37U == 1 & MN37N == 0)) if !missing(MN37U) & MN37U != 9
replace early_breastfeed = 0 if MN36 == 2
gen byte skin_to_skin = MN23 == 1 if !missing(MN23)
gen byte prelacteal   = MN38 == 1 if !missing(MN38)
label variable early_breastfeed "Breastfed within 1 hour"
label variable skin_to_skin     "Skin-to-skin contact"
label variable prelacteal       "Given other liquids first 3 days"

** harmonising mother's education, 2025 splits secondary and higher levels
gen mother_edu = welevel if round == 2019 & inrange(welevel, 0, 3)
replace mother_edu = welevel if round == 2025 & inlist(welevel, 0, 1)
replace mother_edu = 2 if round == 2025 & inlist(welevel, 2, 3)
replace mother_edu = 3 if round == 2025 & inlist(welevel, 4, 5)
replace mother_edu = 9 if missing(mother_edu)

** building controls and dropping impossible ages
gen mother_age      = WB4
replace mother_age  = . if !inrange(mother_age, 15, 49)
gen wealth_quintile = windex5
gen byte poorest_40 = inlist(windex5, 1, 2)
gen byte rural      = HH6 == 2
egen cluster_id     = group(round PSU)
label variable mother_age "Mother's age"

** cleaning the district name for mixed case, city corporations and spaces
replace district_name = proper(strtrim(itrim(district_name)))
replace district_name = subinstr(district_name, " City Corporation", "", .)
egen district_id = group(district_name)


**-------------------- Calendar variables --------------------

** building the exact birth date and dropping impossible dates
gen birth_date = mdy(BH4M_last, BH4D_last, BH4Y_last)
format birth_date %td
count if missing(birth_date)
drop if missing(birth_date)

** flagging births dated the 1st or 15th, the most common guessed days
gen birth_day = day(birth_date)
gen byte day_1_or_15 = inlist(birth_day, 1, 15)
tab day_1_or_15 round, col

** building the weekday, Friday is the weekly holiday and Saturday the second day off
gen weekday = dow(birth_date)
label define weekday 0 "Sun" 1 "Mon" 2 "Tue" 3 "Wed" 4 "Thu" 5 "Fri" 6 "Sat"
label values weekday weekday
gen byte friday   = weekday == 5
gen byte saturday = weekday == 6
label variable friday   "Born on a Friday"
label variable saturday "Born on a Saturday"

** listing Eid-ul-Fitr and Eid-ul-Adha dates in Bangladesh for the birth years
local eid_dates 26jun2017 02sep2017 16jun2018 22aug2018 05jun2019 12aug2019 ///
                22apr2023 29jun2023 11apr2024 17jun2024 31mar2025 07jun2025
gen days_to_eid = .
foreach d of local eid_dates {
    replace days_to_eid = birth_date - td(`d') if abs(birth_date - td(`d')) < abs(days_to_eid)
}
gen byte eid_window = abs(days_to_eid) <= 2
label variable eid_window "Born within 2 days of Eid"

** building month-by-year fixed effects
gen month_year = ym(year(birth_date), month(birth_date))
format month_year %tm

misstable summarize caesarean planned_cs early_breastfeed skin_to_skin prelacteal mother_age
compress
save "$data/births_sample.dta", replace


**-------------------- Daily birth counts --------------------

** counting births by day and delivery type
gen byte n_home      = delivery_type == 1
gen byte n_vaginal   = delivery_type == 2
gen byte n_planned   = delivery_type == 3
gen byte n_emergency = delivery_type == 4
gen byte n_planned_private = delivery_type == 3 & birth_sector == 3
gen byte n_planned_public  = delivery_type == 3 & birth_sector == 2
collapse (sum) n_home n_vaginal n_planned n_emergency n_planned_private n_planned_public, ///
    by(round birth_date)

** filling days with no births as zeros
tsset round birth_date
tsfill
foreach v of varlist n_* {
    replace `v' = 0 if missing(`v')
}

** rebuilding the calendar variables on the full set of days
gen weekday     = dow(birth_date)
gen month_year  = ym(year(birth_date), month(birth_date))
gen days_to_eid = .
foreach d of local eid_dates {
    replace days_to_eid = birth_date - td(`d') if abs(birth_date - td(`d')) < abs(days_to_eid)
}
gen byte eid_window = abs(days_to_eid) <= 2
label values weekday weekday
label variable eid_window "Within 2 days of Eid"
save "$data/births_daily.dta", replace


**-------------------- Main estimates --------------------

use "$data/births_sample.dta", clear

** setting the timing variables, instruments, controls, weights and fixed effects
local timing      friday saturday eid_window
local instruments friday eid_window
local controls    mother_age
local weight      [pw = wmweight]
local birth_fe    absorb(month_year district_id wealth_quintile mother_edu)

** Table 2. caesarean on Fridays and around Eid in all, private and public facilities
eststo cs_all:     reghdfe caesarean  `timing' `controls' if facility_birth `weight', `birth_fe' vce(cluster cluster_id)
eststo pl_all:     reghdfe planned_cs `timing' `controls' if facility_birth `weight', `birth_fe' vce(cluster cluster_id)
eststo cs_private: reghdfe caesarean  `timing' `controls' if birth_sector == 3 `weight', `birth_fe' vce(cluster cluster_id)
eststo pl_private: reghdfe planned_cs `timing' `controls' if birth_sector == 3 `weight', `birth_fe' vce(cluster cluster_id)
eststo cs_public:  reghdfe caesarean  `timing' `controls' if birth_sector == 2 `weight', `birth_fe' vce(cluster cluster_id)
eststo pl_public:  reghdfe planned_cs `timing' `controls' if birth_sector == 2 `weight', `birth_fe' vce(cluster cluster_id)

** Table 4. caesarean delivery and newborn care, OLS and 2SLS with holiday instruments
foreach y in early_breastfeed skin_to_skin prelacteal {
    eststo ols_`y': reghdfe `y' caesarean `controls' if facility_birth `weight', ///
        `birth_fe' vce(cluster cluster_id)
    eststo iv_`y': ivreghdfe `y' `controls' (caesarean = `instruments') if facility_birth `weight', ///
        `birth_fe' cluster(cluster_id)
    estadd scalar kp_f = e(widstat) : iv_`y'
}

** adding the outcome mean and saving each model
foreach m in cs_all pl_all cs_private pl_private cs_public pl_public ///
             ols_early_breastfeed iv_early_breastfeed ols_skin_to_skin iv_skin_to_skin ///
             ols_prelacteal iv_prelacteal {
    estimates restore `m'
    estadd ysumm, mean
    estimates save "$data/est_`m'", replace
}

** Table 3. daily birth counts by weekday and around Eid with Poisson models
use "$data/births_daily.dta", clear
foreach v in n_planned n_emergency n_vaginal n_home n_planned_private n_planned_public {
    poisson `v' ib1.weekday eid_window i.month_year, vce(robust) irr
    estimates save "$data/est_pois_`v'", replace
}


**-------------------- Appendix estimates --------------------

use "$data/births_sample.dta", clear

** Table A1. dropping births dated the 1st or 15th
eststo nh_cs: reghdfe caesarean `timing' `controls' if facility_birth & !day_1_or_15 `weight', ///
    `birth_fe' vce(cluster cluster_id)
eststo nh_pl: reghdfe planned_cs `timing' `controls' if facility_birth & !day_1_or_15 `weight', ///
    `birth_fe' vce(cluster cluster_id)
eststo nh_pl_private: reghdfe planned_cs `timing' `controls' if birth_sector == 3 & !day_1_or_15 `weight', ///
    `birth_fe' vce(cluster cluster_id)

** Table A2. caesarean timing in each round
foreach y in 2019 2025 {
    eststo r_pl_`y': reghdfe planned_cs `timing' `controls' if facility_birth & round == `y' `weight', ///
        `birth_fe' vce(cluster cluster_id)
    eststo r_pr_`y': reghdfe planned_cs `timing' `controls' if birth_sector == 3 & round == `y' `weight', ///
        `birth_fe' vce(cluster cluster_id)
}

** Table A3. reduced form in facilities and placebo among home births where no caesarean happens
foreach y in early_breastfeed skin_to_skin prelacteal {
    eststo fac_`y': reghdfe `y' `instruments' `controls' if facility_birth `weight', ///
        `birth_fe' vce(cluster cluster_id)
    eststo home_`y': reghdfe `y' `instruments' `controls' if birth_sector == 1 `weight', ///
        `birth_fe' vce(cluster cluster_id)
}

** Table A4. first stage by household wealth and area
local i = 0
foreach g in "poorest_40 == 1" "poorest_40 == 0" "rural == 1" "rural == 0" {
    local ++i
    eststo fs_`i': reghdfe caesarean `instruments' `controls' if facility_birth & `g' `weight', ///
        `birth_fe' vce(cluster cluster_id)
}

** adding the outcome mean and saving each model
foreach m in nh_cs nh_pl nh_pl_private r_pl_2019 r_pr_2019 r_pl_2025 r_pr_2025 ///
             fac_early_breastfeed home_early_breastfeed fac_skin_to_skin home_skin_to_skin ///
             fac_prelacteal home_prelacteal fs_1 fs_2 fs_3 fs_4 {
    estimates restore `m'
    estadd ysumm, mean
    estimates save "$data/est_`m'", replace
}
