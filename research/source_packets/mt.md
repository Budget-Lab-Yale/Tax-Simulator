# State Source Packet: Montana

State: `MT`
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-12-26` (TY2026 law); previous: `2026-10-07`

## Scope

- Tax years covered: 2017-2027 (TY2026-2027 from HB 337; see the last section)
- Baseline only
- Major structural features: two regimes either side of SB 399 (2021),
  effective TY2024; a seven-bracket ladder with STATUS-INVARIANT bounds
  before that and two status-varying brackets after; a percentage-of-income
  standard deduction replaced by the federal one; a federal income tax
  deduction that lived INSIDE the state itemized schedule; and a capital
  gains preference that changed form from a credit to a rate schedule

## Primary sources

- Montana DOR Form 2 and its instruction booklet, TY2017-TY2025, plus the
  one-page annual rate sheets, Schedule I and Schedule 3 (TY2024+),
  Schedule 2EC and Form 2441-M, with text extractions retained
- MCA Title 15 Chapter 30, notably 15-30-2103 (rates and indexation),
  15-30-2114 (exemptions), 15-30-2120 (subtractions) and 15-30-2131 to 2132
  (deductions)
- The Legislative Services Division memo on SB 399, which carries the
  statutory base bracket amounts and the pre-2024 provisions it repealed
- SB 159 (2021), SB 399 (2021), SB 121 (2023), HB 221 (2023), HB 225 (2023),
  SB 104 (2023), SB 554 (2023) and HB 337 (2025)

## Parameter inventory by file

### `ord.yaml`

- Encoded: the seven-bracket ladder for TY2017-TY2023 with its bounds
  repeated across all four statuses (which is the encoding of the fact, not
  an oversight), the TY2024+ two-bracket schedule by status, and the
  preferential long-term capital gains rates and thresholds
- Known approximations: the TY2017-only Pease limitation

### `agi.yaml`

- Encoded: federal-AGI start point in both regimes; the pension/annuity/IRA
  exemption with its two-dollars-per-dollar phase-out; the 65-and-older
  interest exemption; US-obligation interest and state refunds
- Known approximations: Montana's own Social Security schedule; the
  per-spouse ceiling on the pension exemption; railroad retirement, military
  and tribal subtractions; the TY2024 transition adjustment

### `ded.yaml`

- Encoded: the 20%-of-Montana-AGI standard deduction with its floor and cap
  by status group; the federal standard deduction from TY2024; the itemized
  components with state income tax excluded; the federal income tax
  deduction and its status-varying cap, flagged as living inside the
  itemized schedule
- Known approximations: the deduction's cash basis; the recovery worksheet's
  one-year lag; the household and dependent care deduction; the TY2024+ SALT
  cap interaction

### `exempt.yaml`

- Encoded: the per-exemption amount through TY2023, applied to taxpayer,
  spouse, dependants, age and blindness alike, and the TY2024+ age-65
  subtraction in the aged slot
- Known approximations: the double exemption for a disabled child

### `credits.yaml`

- Encoded: the earned income credit at 3%, 10% and 20% of federal,
  refundable; the 2% capital gains credit through TY2023
- Known approximations: the Elderly Homeowner/Renter Credit; the EITC
  reduction worksheet; adoption, pass-through entity, other-state and
  business credits

### `filing.yaml`

- Encoded: the printed gross-income thresholds by status, under 65, for
  TY2017-TY2023, and the federal-requirement passthrough from TY2024
- Known approximations: the age and blindness additions to the threshold;
  the exclusion of unemployment compensation from the gross-income test

## New machinery this state required

- `st_ord.kg_pref_rate_low` / `_rate_high` / `_thresh` — a preferential rate
  schedule on net long-term capital gains, stacked federal-style
- `st_ded.fed_tax_ded_in_itemized` — the federal tax deduction placed inside
  the itemized base rather than alongside it, so it reaches only itemizers
  and feeds the itemize-versus-standard election
- `st_agi.pension_excl_po_rate` — a phase-out expressed in dollars of
  exclusion per dollar of income rather than proportionally
- `st_agi.int_excl_senior` / `_min_age` — a senior exemption on interest
  alone, distinct from the existing senior investment cap
- `st_credits.kg_credit_rate` — a nonrefundable credit as a share of net
  capital gain

## Worksheet tests added

MT-1 the capped percentage standard deduction; MT-2 the federal tax
deduction inside the itemized schedule flipping the election; MT-3 head of
household taking the SINGLE federal tax cap and the JOINT standard-deduction
bounds at once; MT-4 the pension exemption losing two dollars per dollar;
MT-5 the senior interest exemption; MT-6 the standard-deduction floor
binding; MT-7 the 2% capital gains credit; MT-8 the TY2024 two-bracket
regime on the federal standard deduction; MT-9a and MT-9b the preferential
gains schedule stacked above and below the threshold; MT-10 the age-65
subtraction; MT-11a and MT-11b the earned income credit tripling for TY2024.

## Research findings worth flagging

- **The pre-2024 bracket bounds do not vary by filing status at all.** A
  single filer and a joint couple faced the identical ladder. This is the
  fact that makes filing status 2a the dominant choice for two-earner
  couples, and the joint and head-of-household series in `ord.yaml` repeat
  the single one deliberately.
- **The federal income tax deduction was an ITEMIZED deduction.** A filer
  taking Montana's percentage standard deduction got none of it. Montana's
  itemize-versus-standard decision therefore cannot be inherited from the
  federal one for any pre-2024 year.
- **Head of household is grouped with SINGLE for the federal tax deduction
  cap ($5,000) and with JOINT for the standard-deduction bounds (double).**
  The two groupings run in opposite directions, which is easy to get
  backwards in either place.
- **Two rates were enacted and then repealed before they ever applied**: SB
  399's 6.5% top rate (cut to 5.9% by SB 121 before TY2024) and SB 399's 30%
  long-term capital gains subtraction (replaced by HB 221's rate schedule
  before TY2024). Neither was ever law for any taxpayer.
- **The 5.65% rate is a TY2026 figure**, from HB 337 of 2025. Secondary
  summaries have misdated it to TY2024 or TY2025.
- **The Montana EITC's first effective year is TY2019, not TY2017.** HB 391
  created it in the 2017 session, but the DOR booklet dates the start and
  there is no EITC line on the TY2017 or TY2018 return.
- **Montana had no child and dependent care CREDIT** in this period — only
  an itemized deduction on Form 2441-M, which the SB 399 repeal of the
  itemized schedule took with it.
- **The pension exemption has no age test.** It was gated purely on federal
  AGI, so the under-65 and 65-plus caps are the same figure.
- The pre-2024 filing thresholds show two exact regularities in all seven
  years: the under-65 threshold equals that status's standard-deduction
  MAXIMUM, and each 65-or-older or blind exemption adds one personal
  exemption amount. Useful as an internal consistency check, though every
  encoded cell was read from the printed chart rather than derived.
- The TY2024 "repealed deductions" list does not name the federal income tax
  deduction, because that item lived on the itemized schedule and the
  schedule was eliminated wholesale rather than itemized for repeal.

## State EITC cross-check, 2026-10-07

The "separate forms" exclusion from the Montana EITC is printed through TY2023 (Form 2 instructions 2021
p.10) but not in TY2024, when Montana adopted the federal filing status and the credit became "10 percent of
the federal EITC claimed on your federal return". Through TY2023 a federal separate filer could still claim
on a same-form return (status 2a), which is unobservable, so the credit follows the federal one in every
year. Note clarified; no gate.

## Known differences

- **Filing status 2a, married filing separately ON THE SAME FORM, is the
  largest Montana gap.** Two columns, a per-spouse standard deduction, a
  per-spouse pension exemption and a per-spouse $5,000 federal tax deduction
  cap, all against the SAME status-invariant ladder — near-universally
  better than joint filing for a two-earner couple through TY2023, and the
  only route to the household and dependent care deduction for a married
  non-joint filer. Needs the generic minimum-liability election pass already
  queued for Wisconsin Act 15, Alabama separate returns and the Arkansas Low
  Income Tax Tables. Montana is the fourth state waiting on it.
- **Montana ran its own IRC 86 Social Security computation** through TY2023,
  on a Montana modified-income base that the pension exemption fed into, and
  with married-filing-separately base and second-tier amounts of $16,000 and
  $6,000 in BOTH columns where the federal rule zeroes the base for spouses
  who lived together. The model carries the federal taxable amount.
- **The federal tax deduction is cash-basis** — tax paid during the year,
  not liability for the year — and a refund of previously deducted federal
  tax is a Montana addition computed on a tax-benefit worksheet that needs
  the prior year's Montana taxable income and standard deduction. The model
  deducts current-year liability and omits the recovery.
- The Elderly Homeowner/Renter Credit is refundable, survived SB 399
  unchanged, and is claimable by filers with no filing requirement at all.
  It runs on rent paid, months of occupancy and the income of every
  household member, none of which are model inputs.
- From TY2024 the adjusted federal itemized deduction starts from the
  SALT-capped federal total; the encoding starts from uncapped property and
  personal property taxes, which agrees exactly whenever property plus
  income taxes fall under the federal cap.
- The TY2024 transition additions and subtractions bridging the two regimes,
  the HB 225 adoption credit, the SB 554 pass-through entity credit and the
  SB 104 working-military-retiree subtraction are all real and none is
  derivable from a cross-section.

## Cross-model validation notes

- TAXSIM years 2017-2020; PolicyEngine 2021-2024
- Expected mismatch reasons: every two-earner married cell before TY2024
  will diverge on the status 2a election; retiree cells before TY2024 will
  diverge on Montana's own Social Security schedule and on whether the
  external model applies the pension phase-out as dollars or as a share;
  itemizer cells before TY2024 turn on whether the external model puts the
  federal tax deduction inside the schedule; and TY2024+ cells with realised
  long-term gains turn on whether it implements the HB 221 stacking.

### Closure 2026-10-21

All eight scored cells clear on the id-keyed sample (TY2021 PolicyEngine fully excluded,
P5): TAXSIM 2017-20 0.970 / 0.966 / 0.966 / 0.986; PolicyEngine 2022-25 0.975 / 0.971 /
0.989 / 0.991 (from 0.79-0.95).

- **Our side (TY2024+ itemized deductions).** The Department's revised Worksheet A
  ("Revision to 2024 Form 2 Instructions for Taxpayers Claiming Itemized Deductions",
  V1 1/2025, https://revenue.mt.gov/files/Forms/SALT-Cap-Instructions.pdf) starts from the
  federal itemized total and removes only the state-income-tax share of the CAPPED SALT
  deduction, not below the federal standard deduction; the worksheet is for federal
  itemizers only. Encoded as generic `item_component_style` 4 with `item_coupling` 1 from
  TY2024 (property tax had been carried uncapped and federal standard-deduction filers
  allowed to itemize). The 2025 instructions keep the same arithmetic as Worksheet B, an
  addition to federal taxable income. Tests MT-14, MT-14b, MT-14c.
- **Model-wide fix found here.** The federal calculator zeroes `std_ded` for itemizers;
  worksheet line 8 needs the itemizer's standard deduction. New `std_ded_potential`
  (kept by `do_taxes()` before the election, like the itemized `*_potential` copies) now
  feeds every state path that limits an add-back to the excess over the federal standard
  deduction (MT style 4, LA `item_less_fed_std`, the SALT add-back limit for CO ID MN NM
  SC VT). Re-scored 2026-10-21: no cell fell; LA PE 2021 +1.9pp, NM PE 2022-25 +0.6-0.9pp.
- **External.** P47 (PolicyEngine capital gain credit goes negative on a loss), P48 and
  T64 (both models omit the partial pension/IRA exemption), P49 (PolicyEngine old-age
  subtraction for 65+ dependents), P50 (PolicyEngine TY2025 flat $40,000 SALT limit), the
  HB 222 property tax rebate netted into TY2022-23 (P5 class), and PolicyEngine's Elderly
  Homeowner/Renter Credit (data gap; harness exports `pe_mt_elderly_hrc`).

## Aggregate validation notes

- HT2 targets once weights land; the Montana DOR publishes an annual
  Biennial Report with individual income tax statistics for a revenue-agency
  benchmark.

## TY2026 and TY2027 law, 2026-12-26

| Item | TY2026 | TY2027 | Source |
|---|---|---|---|
| Rates | 4.7% / 5.65% | 4.7% / 5.4% | HB 337 (Ch. 227, L. 2025) sections 1 and 2 |
| Bracket, single and separate / head / joint | $47,500 / $71,250 / $95,000 | $65,000 / $97,500 / $130,000 | same |
| Long-term gain rates | 3.0% / 4.1% | 3.0% / 4.1% | same; the thresholds move with the bracket |
| EITC match | 20% | 20% | HB 337 section 3 (already encoded) |
| Age-65 subtraction | $5,810 | $6,020 | **PRELIMINARY**, computed from MCA 15-30-2120(7) |

Sources: https://archive.legmt.gov/content/Sessions/69th/Contractor_index/CH0227.pdf and
https://revenue.mt.gov/news/recent-news/HB-337.

- **Indexing is suspended for both years** and resumes in TY2028 on CPI-U with June
  2026 as the base. The TY2027 bracket is carried forward from there.
- **Conflict: the age-65 subtraction.** The statute's formula gives $5,810, and the same
  formula reproduces the published $5,660 for TY2025. The 2026 and 2027 estimated-tax
  booklets (Publication 1) still print $5,660, which looks like carried-over text. Confirm
  against the 2026 Form 2.
- **Not modeled:** the new $3,000 subtraction for volunteer firefighters and emergency
  care providers (HB 129).
- Worksheet cases MT-15a to MT-15d.

## Federal tips, overtime, vehicle loan and senior deductions, 2026-12-26

All-state table with sources: `research/state_tax/schedule_1a_conformity.csv`. The
four are the Schedule 1-A deductions of P.L. 119-21, in force TY2025-2028.

**All four are allowed, TY2025-2028.** Montana starts from federal taxable income by
statute (MCA 15-30-2101, 15-30-2120), and the 2025 Form 2 instructions (line 2) say the
four "are included in the calculation of Montana taxable income". Our encoding starts
from federal AGI and had left them out, overtaxing TY2025 and later. They are now
subtracted (`sub_fed_*`). TY2026-2028 rest on the statute; no 2026 form was found.

**Montana's own tip exemption, through TY2023**, was also missing: customer tips earned
in food, beverage or lodging work come off in full (MCA 15-30-2110(2)(f); Form 2
instructions 2021-2023, Subtractions Schedule line 9), repealed from TY2024. Encoded as
`own_tip_sub_cap` with `own_tip_sub_lh`. TY2017-2020 rest on the statute. The Tax-Data
flag covers all leisure and hospitality, slightly wider than the law.
