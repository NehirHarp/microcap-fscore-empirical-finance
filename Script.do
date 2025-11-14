* Setting up Stata

clear all
cd "C:\Users\ahmad\OneDrive\Desktop\Melis Cinar\Empirical Methodology\Analysis\"
set more off


* Constructing annual Piotroski FSCORE

use "Dataset.dta", clear

format %11.0g PERMNO

preserve

* Collapsing data to a unique firm-fiscal year panel

duplicates drop PERMNO fyear, force
drop if fyear == .
xtset PERMNO fyear

* Following Piotroski (2000), we exclude financial firms (SIC 6000-6999) as their balance sheet structure makes leverage and liquidity metrics non-comparable.

destring sic, replace
drop if sic >= 6000 & sic <= 6999 & !missing(sic)


* Importing key annual accounting variables

* Making the panel balanced by filling in gaps
tsfill

* Using linear interpolation to fill any "in-between" gaps.
local fundamentals_interp at ni act lct csho gp revt seq
foreach var of local fundamentals_interp {
    qui bys PERMNO (fyear): ipolate `var' fyear, gen(`var'_imp)
    qui drop `var'
    qui rename `var'_imp `var'
}

* Replacing remaining missing values with 0 for specific variables.
local fundamentals_zero oancf dltt txditc pstk pstkr pstkrv
foreach var of local fundamentals_zero {
    qui replace `var' = 0 if missing(`var')
}


* Profitability Signals (4 components)
* These signals measure the firm's current profitability and quality of earnings.

gen at_lag = L.at
gen roa = ni / at_lag
gen F_ROA = (roa > 0) if !missing(roa)

gen F_CFO = (oancf > 0) if !missing(oancf)

gen droa = roa - L.roa
gen F_DROA = (droa > 0) if !missing(droa)

gen F_ACC = (oancf > ni) if !missing(oancf, ni)

* Leverage, Liquidity, & Source of Funds Signals (3 components)
* These signals measure changes in financial risk and capital structure. Improvements in these areas are positive signals.

gen leverage = dltt / at
gen dlev = leverage - L.leverage
gen F_DLEV = (dlev < 0) if !missing(dlev)

gen current_ratio = act / lct if lct > 0
gen dliq = current_ratio - L.current_ratio
gen F_DLIQ = (dliq > 0) if !missing(dliq)

gen F_EQ = (csho <= L.csho) if !missing(csho, L.csho)

* Operating Efficiency Signals (2 components)
* These signals measure improvements in the core operations of the business.

gen gross_margin = gp / revt if revt > 0
gen dgm = gross_margin - L.gross_margin
gen F_DGM = (dgm > 0) if !missing(dgm)

gen asset_turnover = revt / at_lag if at_lag > 0
gen dturn = asset_turnover - L.asset_turnover
gen F_DTURN = (dturn > 0) if !missing(dturn)

* Aggregate the 9 binary signals into the final FSCORE

local f_components F_ROA F_CFO F_DROA F_ACC F_DLEV F_DLIQ F_EQ F_DGM F_DTURN
egen FSCORE = rowtotal(`f_components')

clonevar link_year = fyear

keep PERMNO fyear FSCORE `f_components' link_year

save "COMPUSTAT with FSCOREs Annual.dta", replace

restore

* Preparing monthly data and firm characteristics

gen Monthly_Date = mofd(MthCalDt)
format Monthly_Date %tm

gen Year = year(MthCalDt)

gen Month = month(MthCalDt)

duplicates drop PERMNO Monthly_Date, force

sort PERMNO Monthly_Date
xtset PERMNO Monthly_Date

* Calculate Market Capitalization (ME) and Book Equity (BE)

* ME is in thousands of USD since ShrOut is in thousands
gen ME = abs(MthPrc) * ShrOut

gen L_ME = L.ME

gen ps = pstkrv
replace ps = pstkr if missing(ps)
replace ps = pstk if missing(ps)
replace ps = 0 if missing(ps)

gen be_annual = seq + txditc - ps
replace be_annual = seq if missing(be_annual)
replace be_annual = at - dltt - lct if missing(be_annual)
replace be_annual = . if be_annual <= 0

* Defining Micro-Cap stocks
* Portfolios are formed annually at the end of June based on ME.
* We identify the bottom 10% of firms by ME in June and classify them as micro-caps for the subsequent 12 months (July to June). This ensures that the portfolio classification is based on publicly available information.

sort Monthly_Date ME

by Monthly_Date: gen temp_decile = ceil(10 * _n / _N) if !missing(ME)

gen size_decile = temp_decile if Month == 6

sort PERMNO Monthly_Date

by PERMNO: carryforward size_decile, replace

drop temp_decile

gen micro_cap = (size_decile == 1)


* Aligning annual and monthly data
* To avoid look-ahead bias, we follow the Fama-French (1993) convention. Accounting data from fiscal year 'Y-1' is assumed to be public by the end of June of year 'Y'. It is then used to form portfolios and predict returns from July of year 'Y' to June of year 'Y+1'.

* Creating the linking variable for the merge

gen port_formation_year = year(MthCalDt)
replace port_formation_year = year(MthCalDt) - 1 if month(MthCalDt) <= 6

gen link_year = port_formation_year - 1

* Merge the lagged annual FSCORE data into the monthly file

sort PERMNO link_year

merge m:1 PERMNO link_year using "COMPUSTAT with FSCOREs Annual.dta"

keep if _merge == 3
drop _merge

sort PERMNO Monthly_Date
xtset PERMNO Monthly_Date

* Creating the correctly-timed Book-to-Market (BM) ratio
* The BM ratio is calculated at the end of June each year and held constant for the next 12 months. It uses Book Equity from the fiscal year ending in calendar year Y-1 and Market Equity from the end of December of year Y-1.

gen me_dec = ME if Month == 12
sort PERMNO Monthly_Date
by PERMNO: carryforward me_dec, replace

* When calculating BM, ME from Dec (me_dec) is in thousands be_annual is in millions. So me_dec needs to be converted to millions millions (/1000).
gen BM = be_annual / (me_dec / 1000)
* This uses the book equity from the merge (be_annual, from link_year) and the market equity from the end of the previous calendar year (me_dec).

gen is_june = (Month == 6)


* Final variable construction

* Create FSCORE groups

recode FSCORE (0/3=1 "Low") (4/6=2 "Medium") (7/9=3 "High"), gen(fscore_group)

* Final sample selection

keep if curcd == "USD"
drop if loc == "CAN"
keep if micro_cap == 1

* Classifying firms based on their country of headquarters into developed (EAFE) and emerging markets

gen EAFE = 1 if loc == "AUS" | loc == "AUT" | loc == "BEL" | loc == "CHE" | loc == "DEU" | loc == "DNK" | loc == "ESP" | loc == "FIN" | loc == "FRA" | loc == "GBR" | loc == "HKG" | loc == "IRL" | loc == "ISR" | loc == "ITA" | loc == "JPN" | loc == "NLD" | loc == "NOR" | loc == "NZL" | loc == "SGP" | loc == "SWE"
replace EAFE = 0 if EAFE == .
lab var EAFE "1 if Developed EAFE markets, 0 otherwise"
* 20 countries

gen Emerging = 1 if loc == "ARG" | loc == "BMU" | loc == "BRA" | loc == "CHL" | loc == "CHN" | loc == "COL" | loc == "CYM" | loc == "GRC" | loc == "IND" | loc == "KOR" | loc == "LUX" | loc == "MAC" | loc == "MEX" | loc == "MYS" | loc == "PER" | | loc == "PHL" | | loc == "PNG" | | loc == "POL" | loc == "TWN" | loc == "VEN" | loc == "ZAF"
replace Emerging = 0 if Emerging == .
lab var Emerging "1 if Emerging markets, 0 otherwise"
* 21 countries

* Generating Standard Asset Pricing Factors

gen SZ = log(me_dec)

gen ln_ret = ln(1 + MthRet)
bysort PERMNO (Monthly_Date): gen cumulative_ln_ret = sum(ln_ret)
gen MOM_log = L2.cumulative_ln_ret - L13.cumulative_ln_ret
gen MOM = exp(MOM_log) - 1
drop cumulative_ln_ret MOM_log
label var MOM "Momentum (t-12 to t-2)"

gen OP = gp / be_annual

gen at_lag = L12.at // previous year's at
gen INV = (at / at_lag) - 1

gen ROE = ni / be_annual

gen roa = ni / at_lag

save "Cleaneddataset.dta", replace


* Table 1
* Summary statistics for the key firm characteristics at the time of portfolio formation (end of June) for the final international micro-cap sample, split by market development status.

* United States

codebook PERMNO if loc == "USA"

* Developed EAFE markets

codebook PERMNO if loc == "AUS"
codebook PERMNO if loc == "AUT"
codebook PERMNO if loc == "BEL"
codebook PERMNO if loc == "CHE"
codebook PERMNO if loc == "DEU"
codebook PERMNO if loc == "DNK"
codebook PERMNO if loc == "ESP"
codebook PERMNO if loc == "FIN"
codebook PERMNO if loc == "FRA"
codebook PERMNO if loc == "GBR"
codebook PERMNO if loc == "HKG"
codebook PERMNO if loc == "IRL"
codebook PERMNO if loc == "ISR"
codebook PERMNO if loc == "ITA"
codebook PERMNO if loc == "JPN"
codebook PERMNO if loc == "NLD"
codebook PERMNO if loc == "NOR"
codebook PERMNO if loc == "NZL"
codebook PERMNO if loc == "SGP"
codebook PERMNO if loc == "SWE"

* Emerging markets

codebook PERMNO if loc == "ARG"
codebook PERMNO if loc == "BMU"
codebook PERMNO if loc == "BRA"
codebook PERMNO if loc == "CHL"
codebook PERMNO if loc == "CHN"
codebook PERMNO if loc == "COL"
codebook PERMNO if loc == "CYM"
codebook PERMNO if loc == "GRC"
codebook PERMNO if loc == "IND"
codebook PERMNO if loc == "KOR"
codebook PERMNO if loc == "LUX"
codebook PERMNO if loc == "MAC"
codebook PERMNO if loc == "MEX"
codebook PERMNO if loc == "MYS"
codebook PERMNO if loc == "PER"
codebook PERMNO if loc == "PHL"
codebook PERMNO if loc == "PNG"
codebook PERMNO if loc == "POL"
codebook PERMNO if loc == "TWN"
codebook PERMNO if loc == "VEN"
codebook PERMNO if loc == "ZAF"


* Table 2

* Summary Statistics for the United States
tabstat FSCORE SZ BM MOM OP INV roa ROE if loc == "USA" & is_june==1, statistics(mean sd median) columns(statistics)

* Summary Statistics for Emerging Markets
tabstat FSCORE SZ BM MOM OP INV roa ROE if Emerging == 1 & is_june==1, statistics(mean sd median) columns(statistics)

* Summary Statistics for Developed EAFE Markets
tabstat FSCORE SZ BM MOM OP INV roa ROE if EAFE == 1 & is_june==1, statistics(mean sd median) columns(statistics)


* Table 3
* Size-Adjusted Returns for Micro-Caps

* We define a "class" as stocks of a similar size within the same country, for a given month. We sort firms into 5 size groups (quintiles) within each country for each month.
bysort loc Monthly_Date (ME): gen size_quintile = ceil(5 * _n / _N) if !missing(ME)

preserve
* Now, calculating the average return for each of these country-size groups.
* This is our "class average" or "benchmark return".
tempfile size_benchmarks
collapse (mean) benchmark_ret = MthRet, by(loc Monthly_Date size_quintile)
save `size_benchmarks'
restore

* Size-Adjusted Return = The stock's actual return - its "Class Average" return.

* Add the "class average" return back to each individual firm.
merge m:1 loc Monthly_Date size_quintile using `size_benchmarks', nogen

* Calculate the size-adjusted return.
gen size_adj_ret = MthRet - benchmark_ret
label var size_adj_ret "Size-Adjusted Monthly Return"


* For US market

preserve

keep if loc == "USA"

* Calculating average for Low, Medium, and High FSCORE portfolios
collapse (mean) avg_adj_ret = size_adj_ret, by(Monthly_Date fscore_group)

reshape wide avg_adj_ret, i(Monthly_Date) j(fscore_group)

rename avg_adj_ret1 low
rename avg_adj_ret2 med
rename avg_adj_ret3 high

gen high_low = high - low

su

ttest low == 0
ttest med == 0
ttest high == 0
ttest high_low == 0

restore

* For Developed (EAFE) Markets

preserve

keep if EAFE == 1

* Calculating average for Low, Medium, and High FSCORE portfolios
collapse (mean) avg_adj_ret = size_adj_ret, by(Monthly_Date fscore_group)

reshape wide avg_adj_ret, i(Monthly_Date) j(fscore_group)

rename avg_adj_ret1 low
rename avg_adj_ret2 med
rename avg_adj_ret3 high

gen high_low = high - low

su

ttest low == 0
ttest med == 0
ttest high == 0
ttest high_low == 0

restore

* For Emerging markets

preserve

keep if Emerging == 1

* Calculating average for Low, Medium, and High FSCORE portfolios
collapse (mean) avg_adj_ret = size_adj_ret if Emerging == 1, by(Monthly_Date fscore_group)

reshape wide avg_adj_ret, i(Monthly_Date) j(fscore_group)

rename avg_adj_ret1 low
rename avg_adj_ret2 med
rename avg_adj_ret3 high

gen high_low = high - low

su

ttest low == 0
ttest med == 0
ttest high == 0
ttest high_low == 0

restore


* Table 4
* Fama-MacBeth Cross-Sectional Regressions

* The goal is to test if FSCORE predicts next month's returns after controlling for other factors. We use the Fama-MacBeth (1973) two-step procedure.

preserve

sort PERMNO Monthly_Date
gen F_MthRet = F1.MthRet

* Winsorizing variables to mitigate the influence of outliers
foreach var of varlist F_MthRet BM MOM OP INV {
    summarize `var', detail
    replace `var' = r(p1) if `var' < r(p1) & !missing(`var')
    replace `var' = r(p99) if `var' > r(p99) & !missing(`var')
}

tab loc, gen(country_)

* Regression for the Full International Micro-Cap Sample
xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if loc == "USA"

* Regression for Developed (EAFE) Micro-Caps
xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if EAFE == 1

* Regression for Emerging Micro-Caps
xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if Emerging == 1

quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if loc == "USA", save(FM CS Reg.doc) nest replace dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if EAFE == 1, save(FM CS Reg.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV country_* if Emerging == 1, save(FM CS Reg.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b) end

restore


* Table 5

preserve

keep if Month == 6

xtset PERMNO fyear

* Short-term (1-year ahead) profitability
gen F_ROA1 = F1.roa

* Long-term (avg profitability over years t+2 to t+5)
gen F_ROA_long = (F2.roa + F3.roa + F4.roa + F5.roa) / 4

* The best annual size measure from Compustat is the log of total assets.
gen SZ_annual = log(at)
label var SZ_annual "Size (Log of Total Assets)"

* Generate country dummies for the regression
tab loc, gen(country_)

* Running Fama-MacBeth Regressions ---

* US Market
xtfmb F_ROA1 roa SZ_annual FSCORE country_* if loc == "USA"
xtfmb F_ROA_long roa SZ_annual FSCORE country_* if loc == "USA"

* Developed EAFE Markets
xtfmb F_ROA1 roa SZ_annual FSCORE country_* if EAFE == 1
xtfmb F_ROA_long roa SZ_annual FSCORE country_* if EAFE == 1

* Emerging Markets
xtfmb F_ROA1 roa SZ_annual FSCORE country_* if Emerging == 1
xtfmb F_ROA_long roa SZ_annual FSCORE country_* if Emerging == 1

quietly asdoc xtfmb F_ROA1 roa SZ_annual FSCORE country_* if loc == "USA", save(FM CS Future profit.doc) nest replace dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_ROA_long roa SZ_annual FSCORE country_* if loc == "USA", save(FM CS Future profit.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_ROA1 roa SZ_annual FSCORE country_* if EAFE == 1, save(FM CS Future profit.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_ROA_long roa SZ_annual FSCORE country_* if EAFE == 1, save(FM CS Future profit.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_ROA1 roa SZ_annual FSCORE country_* if Emerging == 1, save(FM CS Future profit.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_ROA_long roa SZ_annual FSCORE country_* if Emerging == 1, save(FM CS Future profit.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b) end

restore


* Table 6

preserve

* Robustness of Return Predictability - Controlling for Liquidity
* This is a robustness check for the main Fama-MacBeth results from Table 4. We add a stock liquidity measure (log of turnover) to the regression to ensure that FSCORE's predictive power is distinct from a liquidity effect.

gen turnover = (MthPrcVol / MthPrc) / (ShrOut * 1000) if MthPrc > 0 & !missing(MthPrc)

* Liquidity measures are often skewed. We use the log transformation.
* We add 1 to avoid taking the log of zero for firms with zero volume.
gen log_turnover = ln(1 + turnover)
label var log_turnover "Liquidity (Log of Turnover)"

tabstat log_turnover if loc == "USA" & Month==6, statistics(mean sd median) columns(statistics)
tabstat log_turnover if Emerging == 1 & Month==6, statistics(mean sd median) columns(statistics)
tabstat log_turnover if EAFE == 1 & Month==6, statistics(mean sd median) columns(statistics)

sort PERMNO Monthly_Date
gen F_MthRet = F1.MthRet

* Winsorizing variables
foreach var of varlist F_MthRet BM MOM OP INV log_turnover {
    summarize `var', detail
    replace `var' = r(p1) if `var' < r(p1) & !missing(`var')
    replace `var' = r(p99) if `var' > r(p99) & !missing(`var')
}

tab loc, gen(country_)

* Regression for the Full International Micro-Cap Sample
xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if loc == "USA"
est store All_Markets_robust

* Regression for Developed (EAFE) Micro-Caps
xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if EAFE == 1
est store EAFE_Markets_robust

* Regression for Emerging Micro-Caps
xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if Emerging == 1
est store Emerging_Markets_robust

quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if loc == "USA", save(Robustness.doc) nest replace dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if EAFE == 1, save(Robustness.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b)
quietly asdoc xtfmb F_MthRet FSCORE SZ BM MOM OP INV log_turnover country_* if Emerging == 1, save(Robustness.doc) nest dec(4) fs(12) font(Times New Roman) fhc(\b) end

restore