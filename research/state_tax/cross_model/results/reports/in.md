# Cross-model validation: IN

Class: broad | Generated: 2026-12-28 | Verdict: **PASS**

Acceptance: match@$100 >= 95% in every canonical-window cell
(2017-2020 TAXSIM, 2021+ PolicyEngine), on the clean subset where
defined (federally aligned records; see README).

## Cell summary

| year|model        |     n| n_clean| match_15| match_100| match_15_clean| match_100_clean| share_both_zero| median_abs_diff| mean_signed|
|----:|:------------|-----:|-------:|--------:|---------:|--------------:|---------------:|---------------:|---------------:|-----------:|
| 2017|taxsim       | 16394|    6479|   0.4406|    0.8944|         0.8592|          0.9965|          0.0306|         32.2199|     53.0906|
| 2017|taxsim       |  4109|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2018|taxsim       | 16229|    8987|   0.4452|    0.8934|         0.6607|          0.9864|          0.0307|         32.2450|     54.5447|
| 2018|taxsim       |  4272|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2019|taxsim       | 16105|    8984|   0.4479|    0.8925|         0.6611|          0.9864|          0.0305|         30.7729|     57.1567|
| 2019|taxsim       |  4403|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2020|taxsim       | 16110|    8958|   0.4337|    0.8739|         0.6369|          0.9618|          0.0301|         37.6680|     48.9813|
| 2020|taxsim       |  4393|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2021|policyengine |  6714|    2522|   0.4550|    0.7483|         0.8335|          0.9849|          0.0544|         27.4763|   -400.9171|
| 2021|policyengine |  2130|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2022|policyengine |  6711|    2756|   0.4521|    0.7400|         0.7627|          0.9808|          0.0547|         30.7341|   -395.9032|
| 2022|policyengine |  2104|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2023|policyengine |  6613|    2967|   0.4316|    0.7298|         0.7560|          0.9801|          0.0484|         35.7479|   -565.3264|
| 2023|policyengine |  2207|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2024|policyengine |  6607|    2971|   0.4361|    0.7292|         0.7620|          0.9808|          0.0516|         35.3161|   -579.8896|
| 2024|policyengine |  2209|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|
| 2025|policyengine |  6605|    2346|   0.4419|    0.7278|         0.8009|          0.9778|          0.0507|         35.5460|   -479.4192|
| 2025|policyengine |  2209|      NA|       NA|        NA|             NA|              NA|              NA|              NA|          NA|

## Mismatch stage diagnosis (TAXSIM |diff| > $15)

| year|fed_aligned |stage            |    n|
|----:|:-----------|:----------------|----:|
| 2017|TRUE        |1 state AGI      |  347|
| 2017|TRUE        |2 exemptions     |  566|
| 2017|TRUE        |4 taxable income |   86|
| 2017|TRUE        |5 state EITC     |    2|
| 2017|FALSE       |1 state AGI      | 8714|
| 2017|FALSE       |2 exemptions     |  321|
| 2017|FALSE       |4 taxable income | 2180|
| 2017|FALSE       |5 state EITC     |  545|
| 2018|TRUE        |1 state AGI      | 1611|
| 2018|TRUE        |2 exemptions     |  632|
| 2018|TRUE        |4 taxable income | 1160|
| 2018|TRUE        |5 state EITC     |    2|
| 2018|FALSE       |1 state AGI      | 7575|
| 2018|FALSE       |2 exemptions     |  224|
| 2018|FALSE       |4 taxable income | 1034|
| 2018|FALSE       |5 state EITC     |  530|
| 2019|TRUE        |1 state AGI      | 1699|
| 2019|TRUE        |2 exemptions     |  604|
| 2019|TRUE        |4 taxable income | 1115|
| 2019|TRUE        |5 state EITC     |    2|
| 2019|FALSE       |1 state AGI      | 7622|
| 2019|FALSE       |2 exemptions     |  216|
| 2019|FALSE       |4 taxable income |  989|
| 2019|FALSE       |5 state EITC     |  522|
| 2020|TRUE        |1 state AGI      | 1895|
| 2020|TRUE        |2 exemptions     |  597|
| 2020|TRUE        |4 taxable income | 1114|
| 2020|TRUE        |5 state EITC     |    2|
| 2020|FALSE       |1 state AGI      | 7710|
| 2020|FALSE       |2 exemptions     |  209|
| 2020|FALSE       |4 taxable income |  974|
| 2020|FALSE       |5 state EITC     |  509|

## Known differences applied

|state |model        | year_min| year_max|category       |action   |description                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
|:-----|:------------|--------:|--------:|:--------------|:--------|:------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
|ALL   |taxsim       |     2017|     2024|structural     |annotate |TAXSIM optimizes federal itemization using its own computed state income tax (SALT circularity) and iterates federal-state 3 rounds; our pass is one-way federal-to-state until Phase 7                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
|ALL   |taxsim       |     2017|     2024|structural     |annotate |TAXSIM imputes the sales-tax deduction from IRS Pub. 600 regressions; we use as-reported salt_inc_sales                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
|ALL   |taxsim       |     2021|     2024|vintage        |annotate |TAXSIM state law 2021+ is inflated ~2020 law, not enacted law; cells in this window are non-canonical (PolicyEngine is the tie-breaker)                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                  |
|ALL   |taxsim       |     2017|     2024|input-coverage |annotate |TAXSIM-35 has no tax-exempt interest input, so it can never apply state exempt-interest addbacks (or count exempt_int in the federal EITC investment-income test); records with exempt_int > 0 are outside the clean-subset metrics                                                                                                                                                                                                                                                                                                                                                                                                                                      |
|ALL   |taxsim       |     2017|     2024|input-coverage |annotate |TAXSIM-35 has no state-refund input, so state-mode crosswalk omits state_ref entirely (states subtract their own refunds); TAXSIM federal AGI runs low by state_ref, handled inside the fed_aligned flag                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
|ALL   |taxsim       |     2017|     2024|federal-side   |annotate |State EITCs piggyback on federal EITC; TAXSIM's own federal EITC (amount and eligibility) can differ from ours, propagating scaled differences into state EITC; clean-subset metrics condition on federal EITC agreement                                                                                                                                                                                                                                                                                                                                                                                                                                                 |
|ALL   |both         |     2017|     2025|structural     |exclude  |US-obligation interest is exempt from state tax in every state (31 U.S.C. 3124); the model subtracts an assumed US_OBLIGATION_INT_SHARE (15%) of taxable interest for states encoding sub_us_int, because the source split is unobserved in the PUF. Neither TAXSIM (no input) nor PolicyEngine (us_govt_interest input not handed; split equally unobservable) takes the subtraction, so records where the assumed subtraction is large enough to break the match tolerance (above roughly $5,000 of taxable interest at top state rates) cannot agree with either external model. The divergence is the assumption, not either encoding                                |
|ALL   |taxsim       |     2017|     2020|federal-side   |exclude  |Federal income tax disagreement leaking through a state deduction for federal tax (AL, IA, LA, MO, MT, OR). The clean subset conditions on federal AGI, taxable income and the EITC, not on federal tax itself, so where TAXSIM's federal tax differs from ours (education and foreign tax credits it has no input for, AMT, special-rate gains -- including our own unrecaptured section 1250 / collectibles slicing bug in tax.R, under repair) the state deduction differs by the same amount. Documented, not triaged, under the federal-divergence policy. Keyed where the gap at a 5% rate exceeds $100; fires only in states with a nonzero federal tax deduction |
|ALL   |policyengine |     2021|     2025|federal-side   |exclude  |Federal income tax disagreement leaking through a state deduction for federal tax (AL, IA, LA, MO, MT, OR): the PolicyEngine twin of the TAXSIM row. Compares PolicyEngine's income_tax_before_refundable_credits (exported as pe_fed_income_tax) with our liab_iit. Includes the unrecaptured section 1250 slicing bug in our tax.R (2021 record 177113: our federal tax $378,073, PolicyEngine's $571,926; Iowa deduction gap $194,000), under repair. Keyed where the gap at a 5% rate exceeds $100                                                                                                                                                                   |
|ALL   |both         |     2017|     2025|input-coverage |exclude  |Nonrefundable education credits in states that deduct federal income tax (AL, IA, LA, MO, MT, OR): the deduction is federal tax after nonrefundable credits, so an American Opportunity / lifetime learning credit shrinks it, and neither crosswalk has an education-expense input. Generalizes the Iowa finding (2019: 28 TAXSIM misses at exactly the $1,500 credit). Keyed where the credit at a 6% rate exceeds $100                                                                                                                                                                                                                                                |
|ALL   |both         |     2017|     2025|input-coverage |exclude  |Federal foreign tax credit in states that deduct federal income tax (AL, IA, LA, MO, MT, OR): the credit shrinks federal tax after nonrefundable credits, and neither TAXSIM-35 nor the PolicyEngine crosswalk has a foreign-tax input. Generalizes the Alabama and Iowa rows. Keyed where the credit at a 6% rate exceeds $100                                                                                                                                                                                                                                                                                                                                          |
|ALL   |both         |     2017|     2025|structural     |exclude  |Child and dependent care credit take-up: the federal calculator draws 90% take-up for the care credit (cdctc.R, calibrated to 2019 claims) and every state care credit shares the draw (JI 2026-10-08); TAXSIM and PolicyEngine assume full take-up. A family with care expenses drawn as a non-taker gets no state care credit from us and the full credit from them; where federal tax is zero either way the record stays federally aligned. Keyed on care expenses with the draw at zero (in a state without a care credit the hits match and drop out harmlessly)                                                                                                   |
|ALL   |policyengine |     2021|     2025|federal-side   |exclude  |Our federal child and dependent care credit (src/calc/functions/credits/cdctc.R) has no bar on married-filing-separately returns; IRC 21(e)(2) denies the credit to separate filers unless the spouses lived apart for the last six months (treated as unmarried), which the PUF does not identify. PolicyEngine pays such filers nothing federally (probe 2026-10-09, MD 2024 records 40953, 48820, 42620: cdcc 0), so every state credit built on the federal one (MD 502CR Part B here) diverges by the state credit. Federal-side: documented, not fixed in the state workstream                                                                                     |
|ALL   |policyengine |     2021|     2025|input-coverage |exclude  |PolicyEngine twin of the per-state TAXSIM crosswalk rows: the PolicyEngine input carries property tax, mortgage interest and charitable gifts but no investment interest or other itemized deductions (Schedule A lines 9 and 16, our inv_int_item_ded_potential + other_item_ded_potential = xw_unhanded_item), so a state itemized deduction built from federal Schedule A is short by them in PolicyEngine. Found on IA 2022 records 220684 and 163276: PolicyEngine's Iowa itemized deductions are lower than ours by exactly other_item_exp ($7,819 and $848)                                                                                                       |

