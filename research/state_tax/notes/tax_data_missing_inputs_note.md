---
title: "Inputs the state income tax calculator is missing: request to John Ricco"
role: notes
workstream: state_tax
status: open
updated: 2026-12-26
sot: research/state_tax/plan.md
supersedes: []
superseded_by: null
---

# Inputs the state income tax calculator is missing: what we ask of Tax-Data

For John Ricco, from John Iselin. This note stands on its own. It is written
against the Tax-Data branch `rebuild-joint-model` as of 21 December 2026
(commit `77251dd`). Paths below are under `research/rebuild/pipeline/` there.
Nothing in Tax-Data has been changed or run for this note, apart from reading
the code and the installed 7 December files.

## The short version

Tax-Simulator now calculates income tax for every state that has one. Where a
state's rule needs something the tax file does not carry, the rule is skipped or
approximated. We keep a list of these: 614 state provisions, of which 38 matter
a lot for the state's revenue or for who pays it.

**Two additions would unlock 26 of those 38:**

1. **Where pension income comes from**: military, other government, railroad,
   or private. 14 of the 38, and 70 provisions in 36 states overall.
2. **Rent, and property tax for owners who do not itemize.** 12 of the 38, and
   31 provisions in 23 states overall.

The surveys you already load record nearly all of this. The pipeline reads the
pension detail in the Survey of Income and Program Participation (SIPP) and adds
it up into one number. The Survey of Consumer Finances (SCF) asks rent and
property tax, but the build does not read those questions.

Without these inputs we overtax retirees and renters: 65 of the 70 pension
provisions and 28 of the 31 housing provisions err in that direction.

## What the rebuild already solves

Three items on our older list are in the rebuild's files, so publishing them is
enough. Counts are from the installed 2019 file.

| Input | In the 2019 file | What it unlocks |
|---|---|---|
| Elective deferrals to retirement plans, `trad_contr_er1`, `trad_contr_er2` | 45.1 million units, $248.6 billion; 11.2 million, $78.1 billion | Pennsylvania and New Jersey tax these deferrals. The production file has zeros. |
| Childcare spending without the federal cap, `care_exp` | 9.4 million units, $60.6 billion | State care credits with higher limits than the federal credit |
| Blindness, `blind1`, `blind2` | filled | State exemptions and deductions for blindness |

## What we ask for, in order

The names in code type are the ones our calculator already looks for
(`config/interfaces/supplemental_inputs_schema.yaml` in Tax-Simulator). If the
tax file or a side file uses them, the calculator can read them. Some of the
provisions still have to be encoded on our side; that is our work, not yours.

### 1. Pension income by source

**Columns:** `pension_military`, `pension_public` (federal civilian, state and
local), `pension_railroad`. Dollars within `txbl_pens_dist`; whatever is left is
private. Please keep each spouse's amount, because many state limits apply per
person.

**What the surveys have, and where it is dropped**

- **SIPP** has eight separate amounts, `TRET1AMT` to `TRET8AMT`: company or
  union, federal civilian, state, local, military, railroad, National Guard or
  reserve, other. `prep/sipp_read.py` reads all eight.
  `shared_items()` in `prep/roster_sipp.py` (line 83) sums them into
  `own_pensions`.
- **The Annual Social and Economic Supplement of the Current Population Survey
  (CPS)** has the source and amount of up to two pensions per person: `SRCPEN1`,
  `SRCPEN2`, `INCPEN1`, `INCPEN2`. Before tax year 2018 they are `SRCRETI1`,
  `SRCRETI2`, `INCRETI1`, `INCRETI2`. `prep/build_cps.R` already uses the source
  codes for survivor and disability benefits.

**The surveys give the pattern, not the level.** They miss much of this income,
and the military sample is thin.

| Tax year 2023 unless noted | CPS | SIPP | Administrative |
|---|---|---|---|
| Military | 0.70 million people, $26.3 billion (327 respondents) | 1.33 million, $35.8 billion (171) | About 2 million retirees, $60.9 billion, plus 0.30 million survivors, $4.4 billion (fiscal 2022) [1] |
| Federal civilian | 1.66 million, $61.4 billion | 2.17 million, $55.5 billion | 2.23 million retirees plus 0.48 million survivors, $96.6 billion (fiscal 2022) [2] |
| State and local | 6.03 million, $196.9 billion | 8.37 million, $214.3 billion | 12.19 million beneficiaries, $386.9 billion [3] |
| Railroad | 0.02 million, $0.8 billion (11) | 0.21 million, $5.3 billion (34) | About 0.49 million, $13.9 billion (fiscal 2023) [4] |

State and local counts add the two sources, so a person with both counts twice.
Concepts differ too: administrative figures are gross benefits, and railroad
includes the part taxed like Social Security.

**Suggested approach**

- Make the source a drawn item, present only when the unit has pension income,
  and train it on both surveys. The tip items are the closest precedent
  (`SIPP_AMOUNTS` and `SIPP_CATEGORIES` in `prep/build_table.py`).
- Add the administrative totals as targets.
- **Tie military pensions to state.** The CPS has military retirees in 42 states,
  with a median of five or six respondents each, so it cannot give the state
  pattern. Counts by state are published for military retirees, federal retirees
  and railroad beneficiaries. If the state weights do not see the source, each
  state gets the national mix, and Virginia's military subtraction will be too
  small.
- Survey pensions are mostly regular benefits, while `txbl_pens_dist` also
  includes withdrawals from 401(k)-type accounts. Those withdrawals should stay
  in the private remainder, not be shared out by the survey's source mix.

### 2. Rent and property tax

**Columns:** `tenure` (1 owner, 2 renter), `rent_paid`, `property_tax_paid`.
Yearly dollars on the main home.

**The gap in the file.** In the 2019 file 91.0 million units own a home
(`value.primary_home`), but only 34.6 million have property tax (`salt_prop`,
$213.8 billion), because that column describes itemizers. No column says who
rents or what they pay. State property tax credits go mostly to people who do
not itemize.

**What the surveys have**

- **SCF:** tenure `X701`, rent and its period `X708` and `X709`, property tax and
  its period `X721` and `X722`. `prep/build_scf.R` reads none of them. Our
  tabulation of the 2022 survey gives 40.7 million households paying $615 billion
  in rent and 85.1 million paying $363 billion in property tax.
- **Consumer Expenditure Survey:** tenure, rent and property tax. Rent is already
  inside `c_housing_utilities` in `prep/build_cex.R`, added to owners' costs and
  utilities.
- **CPS:** owner or renter (`HHTENURE`), but no amounts.
- **American Community Survey:** rent, property tax and tenure, with large state
  samples. The rebuild does not train on it, and it need not. We suggest it only
  for state totals to aim at.

**Suggested approach**

- Draw tenure first, then rent for renters and property tax for owners.
- Keep it consistent with the rest of the record: a unit with
  `value.primary_home` above zero is an owner, and where `salt_prop` is filled,
  `property_tax_paid` should not be below the main home's part of it.
- Aim for state totals from the American Community Survey. Rents and property
  taxes differ too much across states for a national draw to work.
- Decide what a second tax unit in a household gets. We suggest zero property
  tax, and rent only if the survey records that unit paying it.

### 3. Income that is not taxed

**Columns:** `hh_resources_inc`, better still its parts: Supplemental Security
Income (SSI), cash welfare, food assistance, veterans' benefits, child support
and workers' compensation. Also `nontax_support_inc`.

States test low-income credits against total household income. With taxable
income alone, we give New Mexico's low-income rebate and Pennsylvania's tax
forgiveness to people who are over the limit. This affects 13 provisions in 12
states, 2 of them among the 38.

The CPS has every part (`INCSSI`, `INCWELFR`, `SPMSNAP`, `INCVET`, `INCCHILD`,
`INCWKCOM`). SIPP has at least the first five. The build already reads SSI, but only to infer Social
Security number status. Surveys undercount these programs, so they
also need administrative totals. For veterans' compensation, for example, the
CPS total for all veterans' payments is $111.1 billion, against $133.1 billion
for compensation alone in fiscal 2023 [5].

### 4. Splitting couples' retirement income

**Columns:** `ss_person1`, `ss_person2`, `pension_person1`, `pension_person2`.
They must add up to `gross_ss` and `txbl_pens_dist`.

Many states cap a retirement exclusion per person. This affects 42 provisions in
29 states, 1 among the 38. Both surveys record these amounts per person. A
spouse's share, built like `spouse_wage_share`, would be enough.

### 5. Disability, veterans and military pay

**Columns:** `disabled1`, `disabled2`, `veteran1`, `veteran2`, `military_pay1`,
`military_pay2`.

Disability alone affects 19 provisions in 18 states; none is among the 38. The
CPS has `DIFFANY` and `VETSTAT`, and `prep/roster_cps.py` and `prep/build_cps.R`
already read them for other purposes. `CLASSWLY` identifies armed forces pay.

### 6. Dependents

**Columns:** `dep_student_n` (dependents aged 19 to 23 in school),
`dep_disabled_n`, `dep_age4plus` (dependents beyond the three whose ages the
file holds). This affects 24 provisions in 17 states, none among the 38.

### Lower priority

`health_premiums` (5 states), and contributions to 529 college savings plans (25
states, each small). Neither is worth a retrain alone.

## What we are not asking for

Eight of the 38 cannot be solved with these surveys, so please do not spend time
on them:

- local income taxes in Indiana, Maryland, New York, Ohio and Pennsylvania, which
  need a county or city for each record;
- Oregon's kicker credit, which needs last year's state tax;
- Washington's capital gains tax, which needs the type of asset sold;
- the District of Columbia's unincorporated business tax.

## Two ways to deliver it

**A. A side file first, with no retraining.** Draw the items after the tax file is
built, matching survey respondents to records on age, marital status, income,
pension amount and home ownership, then scale to the totals above. Save one file
per year keyed by `id`. The branch `industry-variable` already does this for
industry (`research/industry/industry_imputation/`), and our calculator has an
interface for such files. The weakness is that the items are related to the rest
of the record only through the matching variables.

**B. Inside the model at the next retrain.** Add the items to the slot lists in
`prep/build_table.py`, fill them in the survey builders, add targets, and write
them out through `shared/calculator_input.py` and `output/taxsim_file.py`. This
gives better joint patterns, above all with state and wealth.

**We suggest A for items 1 and 2 now, and B for everything at your next planned
retrain.** We can build the side file on our side if you agree with the
definitions, so that it costs you only a review.

## How we would check it

- National totals against the administrative figures above, by year.
- Military and federal retirees by state against the published counts.
- Rent and property tax by state and income group against the American Community
  Survey.
- State credits and exclusions against each state's own published totals, where
  they exist. We will run these.
- Federal tax must not change at all: every new column only describes or splits
  amounts, or adds information federal tax does not use.

## What we need from you

1. **Do you agree with a side file first and the model later?** If you have a
   retrain planned soon, we would skip the side file for anything that can make
   it in.
2. **Can the state step see the pension source?** Would you show it to the model
   when state is drawn, add it as a state target, or both?
3. **Are the definitions right?** In particular: military, public and railroad
   amounts as parts of `txbl_pens_dist`, and property tax as the full amount on
   the main home whether or not the unit itemizes.
4. **When will the rebuild replace the production file?** Elective deferrals and
   uncapped childcare spending are waiting only on that.
5. **Please correct anything we have misread** in the pipeline.

## Sources

Survey figures are our own weighted tabulations of the CPS (tax year 2023), the
SIPP (2023, from the rebuild's extract) and the SCF (2022).

1. Congressional Research Service, RL34751, *Military Retirement*:
   https://www.everycrsreport.com/files/2024-06-03_RL34751_bc71dd13fe195ed4f5aae3d1711d61009359c65c.html.
   Counts by state are in the Defense Department actuary's *Statistical Report on
   the Military Retirement System*, fiscal 2022, which we have not opened: the
   site blocks automated downloads.
   https://media.defense.gov/2023/Oct/06/2003315292/-1/-1/0/MRS%20STATRPT%202022%20V999.PDF
2. Congressional Research Service, 98-972, with counts by state:
   https://www.everycrsreport.com/reports/98-972.html
3. Census Bureau, Annual Survey of Public Pensions, 2023. Its state is the pension
   system's, not the retiree's:
   https://www2.census.gov/programs-surveys/aspp/datasets/2023/aspp-historical-datasets/ASPP_Unit_File_2023.csv
4. Railroad Retirement Board, 2023 statistical tables. Table B27 has benefits by
   state: https://rrb.gov/sites/default/files/2024-09/ST23partb.pdf
5. Veterans Benefits Administration, *Annual Benefits Report*, fiscal 2023:
   https://www.benefits.va.gov/REPORTS/abr/docs/2023-abr.pdf

The list of provisions is `research/state_tax/tax_data_gaps.csv` in
Tax-Simulator.
