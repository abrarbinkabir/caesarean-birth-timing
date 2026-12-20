**==============================================================================
** 03_tables_figures.do
** Building the main and appendix tables and figures from the saved estimates
**==============================================================================


**-------------------- Saved estimates --------------------

** loading every saved model under its own name
eststo clear
local est_files : dir "$data" files "est_*.ster"
foreach f of local est_files {
    local name = subinstr(subinstr("`f'", "est_", "", 1), ".ster", "", 1)
    estimates use "$data/`f'"
    eststo `name'
}


**-------------------- Main tables --------------------

local table_options b(3) se(3) star(* 0.10 ** 0.05 *** 0.01) label booktabs ///
    nonotes compress replace

use "$data/births_sample.dta", clear

** Table 1. births by place and delivery type in each round
foreach y in 2019 2025 {
    eststo t1_`y': estpost tabulate birth_sector delivery_type if round == `y', nototal
}
esttab t1_2019 t1_2025 using "$tables/tab1_births_by_place_type.tex", ///
    cell(rowpct(fmt(1))) unstack noobs booktabs replace nonumbers collabels(none) ///
    mtitles("2019" "2025") eqlabels(, lhs("Place of birth"))

** Table 2. caesarean on Fridays and around Eid in facility births
esttab cs_all pl_all cs_private pl_private cs_public pl_public ///
    using "$tables/tab2_cs_friday_eid.tex", `table_options' keep(friday saturday eid_window) ///
    mgroups("All facilities" "Private" "Public", pattern(1 0 1 0 1 0)) ///
    mtitles("Any CS" "Planned" "Any CS" "Planned" "Any CS" "Planned") ///
    stats(ymean N, labels("Outcome mean" "Observations") fmt(3 %9.0fc))

** Table 3. daily birth counts by weekday and around Eid
esttab pois_n_planned pois_n_emergency pois_n_vaginal pois_n_home pois_n_planned_private ///
    pois_n_planned_public using "$tables/tab3_daily_counts_poisson.tex", `table_options' eform ///
    keep(0.weekday 2.weekday 3.weekday 4.weekday 5.weekday 6.weekday eid_window) ///
    coeflabels(0.weekday "Sunday" 2.weekday "Tuesday" 3.weekday "Wednesday" 4.weekday "Thursday" ///
    5.weekday "Friday" 6.weekday "Saturday" eid_window "Within 2 days of Eid") ///
    mtitles("Planned CS" "Emergency CS" "Vaginal" "Home" "Planned, private" "Planned, public") ///
    stats(N, labels("Days") fmt(%9.0fc))

** Table 4. caesarean delivery and newborn care
esttab ols_early_breastfeed iv_early_breastfeed ols_skin_to_skin iv_skin_to_skin ///
    ols_prelacteal iv_prelacteal using "$tables/tab4_cs_newborn_care_iv.tex", `table_options' ///
    keep(caesarean) mgroups("Breastfed within 1 hour" "Skin-to-skin" "Other liquids first", ///
    pattern(1 0 1 0 1 0)) mtitles("OLS" "2SLS" "OLS" "2SLS" "OLS" "2SLS") ///
    stats(ymean kp_f N, labels("Outcome mean" "Kleibergen-Paap F" "Observations") ///
    fmt(3 1 %9.0fc))


**-------------------- Main figures --------------------

** setting the graph font to match the paper
graph set window fontface "CMU Serif"

local graph_style graphregion(color(white)) plotregion(color(white)) ///
    ylabel(, angle(horizontal) grid glcolor(gs14)) legend(region(lcolor(white)))
local week_axis xlabel(0 "Sat" 1 "Sun" 2 "Mon" 3 "Tue" 4 "Wed" 5 "Thu" 6 "Fri") xtitle("")

** Figure 1. births by weekday relative to an even spread, by delivery type
preserve
contract delivery_type weekday if !missing(delivery_type), freq(births)
bysort delivery_type: egen type_total = total(births)
gen weekday_index = births / (type_total / 7)
gen plot_day = cond(weekday == 6, 0, weekday + 1)
twoway (connected weekday_index plot_day if delivery_type == 3, lcolor(navy) mcolor(navy)) ///
       (connected weekday_index plot_day if delivery_type == 4, lcolor(maroon) mcolor(maroon)) ///
       (connected weekday_index plot_day if delivery_type == 2, lcolor(gs8) mcolor(gs8)) ///
       (connected weekday_index plot_day if delivery_type == 1, lcolor(gs12) mcolor(gs12) lpattern(dash)), ///
    yline(1, lcolor(gs10)) `week_axis' ytitle("Births relative to an even spread") ///
    legend(order(1 "Planned caesarean" 2 "Emergency caesarean" 3 "Facility vaginal" 4 "Home") ///
    rows(2) position(6)) `graph_style'
graph export "$figures/fig1_weekday_by_type.png", replace width(2400)
restore

** Figure 2. planned caesareans by weekday, private against public facilities
preserve
keep if planned_cs == 1 & inlist(birth_sector, 2, 3)
contract birth_sector weekday, freq(births)
bysort birth_sector: egen sector_total = total(births)
gen weekday_index = births / (sector_total / 7)
gen plot_day = cond(weekday == 6, 0, weekday + 1)
twoway (connected weekday_index plot_day if birth_sector == 3, lcolor(navy) mcolor(navy)) ///
       (connected weekday_index plot_day if birth_sector == 2, lcolor(maroon) mcolor(maroon)), ///
    yline(1, lcolor(gs10)) `week_axis' ytitle("Planned caesareans relative to an even spread") ///
    legend(order(1 "Private facility" 2 "Public facility") rows(1) position(6)) `graph_style'
graph export "$figures/fig2_planned_cs_private_public.png", replace width(2400)
restore

** Figure 3. births around Eid, planned caesareans against vaginal births
use "$data/births_daily.dta", clear
keep if inrange(days_to_eid, -10, 10)
collapse (mean) n_planned n_vaginal, by(days_to_eid)
foreach v in n_planned n_vaginal {
    summarize `v' if abs(days_to_eid) > 3, meanonly
    gen `v'_index = `v' / r(mean)
}
twoway (connected n_planned_index days_to_eid, lcolor(navy) mcolor(navy)) ///
       (connected n_vaginal_index days_to_eid, lcolor(gs8) mcolor(gs8)), ///
    xline(0, lpattern(dash) lcolor(gs10)) yline(1, lcolor(gs10)) ///
    xtitle("Days from Eid") ytitle("Births relative to days 4-10 away") ///
    legend(order(1 "Planned caesarean" 2 "Facility vaginal") rows(1) position(6)) `graph_style'
graph export "$figures/fig3_births_around_eid.png", replace width(2400)

** Figure 4. caesarean rate by place of birth and round
use "$data/births_sample.dta", clear
graph bar (mean) caesarean if facility_birth, over(round) over(birth_sector) asyvars ///
    bar(1, color(gs10)) bar(2, color(navy)) ytitle("Share of births by caesarean") ///
    legend(rows(1) position(6)) `graph_style'
graph export "$figures/fig4_cs_rate_by_sector.png", replace width(2400)


**-------------------- Appendix tables --------------------

** Table A1. dropping births dated the 1st or 15th
esttab nh_cs nh_pl nh_pl_private using "$tables/tabA1_no_day_1_or_15.tex", `table_options' ///
    keep(friday saturday eid_window) mtitles("Any CS" "Planned" "Planned, private") ///
    stats(ymean N, labels("Outcome mean" "Observations") fmt(3 %9.0fc))

** Table A2. caesarean timing in each round
esttab r_pl_2019 r_pr_2019 r_pl_2025 r_pr_2025 using "$tables/tabA2_by_round.tex", `table_options' ///
    keep(friday saturday eid_window) mgroups("2019" "2025", pattern(1 0 1 0)) ///
    mtitles("All facilities" "Private" "All facilities" "Private") ///
    stats(ymean N, labels("Outcome mean" "Observations") fmt(3 %9.0fc))

** Table A3. reduced form in facilities and placebo among home births
esttab fac_early_breastfeed home_early_breastfeed fac_skin_to_skin home_skin_to_skin ///
    fac_prelacteal home_prelacteal using "$tables/tabA3_reduced_form_home_placebo.tex", ///
    `table_options' keep(friday eid_window) mgroups("Breastfed within 1 hour" "Skin-to-skin" ///
    "Other liquids first", pattern(1 0 1 0 1 0)) mtitles("Facility" "Home" "Facility" "Home" "Facility" "Home") ///
    stats(ymean N, labels("Outcome mean" "Observations") fmt(3 %9.0fc))

** Table A4. first stage by household wealth and area
esttab fs_1 fs_2 fs_3 fs_4 using "$tables/tabA4_first_stage_groups.tex", `table_options' ///
    keep(friday eid_window) mtitles("Poorest 40%" "Richer 60%" "Rural" "Urban") ///
    stats(ymean N, labels("Outcome mean" "Observations") fmt(3 %9.0fc))


**-------------------- Appendix figures --------------------

** Figure A1. reported day of the month and the heaping on round days
histogram birth_day, discrete percent color(navy%70) lcolor(white) ///
    xtitle("Day of the month of birth") ytitle("Percent of births") `graph_style'
graph export "$figures/figA1_day_of_month.png", replace width(2400)

** Figure A2. births by calendar month and delivery type
graph bar (count) birth_date if inlist(delivery_type, 2, 3), over(delivery_type) ///
    over(month_year, label(nolabels)) asyvars stack bar(1, color(gs10)) bar(2, color(navy)) ///
    ytitle("Births") b1title("Birth month, 2017-19 and 2023-25") legend(rows(1) position(6)) `graph_style'
graph export "$figures/figA2_births_by_month.png", replace width(2400)

** Figure A3. caesarean share by weekday among facility births
preserve
keep if facility_birth
collapse (mean) cs_mean = caesarean (sd) cs_sd = caesarean (count) cs_n = caesarean, by(weekday)
gen hi = cs_mean + 1.96 * cs_sd / sqrt(cs_n)
gen lo = cs_mean - 1.96 * cs_sd / sqrt(cs_n)
gen plot_day = cond(weekday == 6, 0, weekday + 1)
twoway (bar cs_mean plot_day, color(navy) barwidth(0.7)) (rcap hi lo plot_day, lcolor(black)), ///
    `week_axis' ytitle("Share of facility births by caesarean") legend(off) `graph_style'
graph export "$figures/figA3_cs_share_by_weekday.png", replace width(2400)
restore

** Figure A4. planned caesareans by weekday in each round
preserve
keep if planned_cs == 1
contract round weekday, freq(births)
bysort round: egen round_total = total(births)
gen weekday_index = births / (round_total / 7)
gen plot_day = cond(weekday == 6, 0, weekday + 1)
twoway (connected weekday_index plot_day if round == 2019, lcolor(gs8) mcolor(gs8)) ///
       (connected weekday_index plot_day if round == 2025, lcolor(navy) mcolor(navy)), ///
    yline(1, lcolor(gs10)) `week_axis' ytitle("Planned caesareans relative to an even spread") ///
    legend(order(1 "2017-19 births" 2 "2023-25 births") rows(1) position(6)) `graph_style'
graph export "$figures/figA4_planned_cs_by_round.png", replace width(2400)
restore

** Figure A5. emergency caesareans by weekday, private against public facilities
preserve
keep if emergency_cs == 1 & inlist(birth_sector, 2, 3)
contract birth_sector weekday, freq(births)
bysort birth_sector: egen sector_total = total(births)
gen weekday_index = births / (sector_total / 7)
gen plot_day = cond(weekday == 6, 0, weekday + 1)
twoway (connected weekday_index plot_day if birth_sector == 3, lcolor(navy) mcolor(navy)) ///
       (connected weekday_index plot_day if birth_sector == 2, lcolor(maroon) mcolor(maroon)), ///
    yline(1, lcolor(gs10)) `week_axis' ytitle("Emergency caesareans relative to an even spread") ///
    legend(order(1 "Private facility" 2 "Public facility") rows(1) position(6)) `graph_style'
graph export "$figures/figA5_emergency_cs_private_public.png", replace width(2400)
restore
