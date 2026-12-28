# Indiana State Source Packet

State: `IN`  
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-08-11` (exemption structure corrected from IC

> **Status note (as of 2026-08-11), kept from the packet's former Status line:**
> baseline encoded; record-level worksheet tests complete
6-3-1-3.5 + TAXSIM probe: dependent = $1,000 base + $1,500 dependent-CHILD
add-on, not a flat $1,500; the $1,000 65+/blind exemptions are universal
and now encoded — only the extra income-tested $500 remains omitted)

## Scope

- Tax years covered: 2017-2035. State rates are encoded through the enacted 2027 rate; later years carry 2.90 percent pending annual review.
- Resident state IIT only. County income tax, which depends on county of residence on January 1, is outside this state-level baseline.
- Major features: federal-AGI base, broad personal/dependent exemptions, flat state rate, and refundable state EITC.

## Primary sources

- [Indiana current individual forms](https://www.in.gov/dor/tax-forms/individual/current/), including the 2025 IT-40 booklet, Schedule 3, Schedule IN-EIC, and CT-40 county schedule.
- [Indiana Rates, Fees & Penalties](https://www.in.gov/dor/resources/tax-rates-and-reports/rates-fees-and-penalties/) for 2026 and 2027 state rate reductions.
- [Income Tax Information Bulletin #3](https://www.in.gov/dor/files/ib03.pdf) for rate history and exemptions.
- [Indiana EITC credit guidance](https://www.in.gov/dor/i-am-a/individual/tax-credits/) and [IRS state EITC table](https://www.irs.gov/credits-deductions/individuals/earned-income-tax-credit/states-and-local-governments-with-earned-income-tax-credit).

## Parameter inventory

- `agi.yaml`: federal AGI start, municipal-interest addition with own-state carve-out, and statutory interest/Social Security flags.
- `ded.yaml`: no broad standard or itemized deduction.
- `exempt.yaml`: $1,000 personal and $1,000 dependent exemptions plus the
  $1,500 dependent-child add-on (`dep_child_addl`, tracked deps through age
  23 proxying under-19-or-student-under-24) and universal $1,000 65+/blind
  add-ons. *(Corrected 2026-08-11 — was a flat $1,500 per dependent with no
  aged/blind amounts; every family with children was overtaxed $32.30/child
  and every senior $32.30.)*
- `ord.yaml`: 3.23 percent through 2022, 3.15 in 2023, then enacted reductions to 2.90 percent in 2027.
- `credits.yaml`: refundable EITC at 9 percent through 2021 and 10 percent from 2022 (corrected 2026-12-28).
- `filing.yaml`: exemption-linked gross-income proxy.

## Worksheet tests

- IN-1: 2025 single filer with one personal exemption and $1,000 federal EITC: verifies the 3 percent rate and $100 refundable Indiana EITC.
- IN-2: dependent-child exemption stack ($1,000 + $1,500 per child; 2019 MFJ, TAXSIM agrees exactly).
- IN-3: universal $1,000 aged exemption (2019; TAXSIM agrees exactly).

## Known differences

- County income tax is excluded because county January-1 residence is not yet an input; do not interpret `liab_st_iit` as combined state-plus-county liability. (TAXSIM also excludes it — probe-verified 2026-08-11.)
- The ADDITIONAL income-tested $500 elderly exemption (65+ under $40,000 federal AGI) remains omitted (needs the generic income-tested exemption feature), as does the $3,000 first-year dependent exemption (needs dependent-tenure input).
- TAXSIM grants the $1,500 dependent-child add-on to dependents of ANY age (probe: a 21-year-old dependent receives it); we bound it at tracked age 23 — residual only for 24+ dependents (rare).
- Indiana-specific renter, 529, adoption, property, and certified credits are not encoded.
- U.S.-obligation and own-state municipal-interest shares are unobserved in the PUF and use shared flags/proxies.

## Cross-model and aggregate validation

- Cross-model: `todo`; compare 2017, 2023, 2025, and 2027 resident cases against TAXSIM after its Indiana interface is available.
- Aggregate: blocked until state weights land; compare state-only HT2 liability with DOR statistics before separately layering county tax.

## Closed, 2026-10-11

Every 2017-2025 cell clears 0.95 (run in_run_1011): TAXSIM 0.994 / 0.985 /
0.987 / 0.986, PolicyEngine 0.986 / 0.982 / 0.976 / 0.985 / 0.983. All three
fixes were Indiana law we had not encoded; both external models apply them.

- **Unemployment compensation deduction** (IC 6-3-2-10; IT-40 Schedule 2 line
  10 worksheet). Taxable unemployment for Indiana is the smaller of the
  benefits and half of federal AGI over $12,000 ($18,000 joint; $0 for
  separate filers who lived with the spouse, assumed); the rest is deducted.
  Reuses the Wisconsin worksheet code with a new flag (`sub_ui_worksheet_
  net_ss_ref` = 0: plain federal AGI). It was 23 of 39 PolicyEngine 2021
  misses. Test IN-4.
- **Decoupled earned income credit, TY2017-2022.** Indiana computed its own
  credit (Schedule IN-EIC Worksheets A/B): at most two qualifying children,
  the single-filer phase-out start for every status (the 2022 limit, $49,399,
  is the federal two-child single figure), and in 2021 the pre-ARPA childless
  parameters. From 2023 Indiana follows the federal credit. New generic
  `eitc_rc_*`; test IN-5.
- **Unified tax credit for the elderly** (IC 6-3-3-9; Schedule 5 line 5).
  Refundable, by IT-40 line 1 income below $10,000: $140 / $90 / $80 for a
  joint return with both 65 or older, $100 / $50 / $40 with one. New generic
  table-driven `elderly_credit_*`; test IN-6. Amounts read from the 2024
  booklet; 2017-2020 assumed identical [UNVERIFIED].

## Federal tips, overtime, vehicle loan and senior deductions, 2026-12-26

All-state table with sources: `research/state_tax/schedule_1a_conformity.csv`. The
four are the Schedule 1-A deductions of P.L. 119-21, in force TY2025-2028.

SEA 243 (2026) allows deductions equal to the federal ones for **tips, overtime and
vehicle loan interest, TY2026 only** (IC 6-3-2-31 to -33; Income Tax Information
Bulletin 128, June 2026). Nothing for TY2025, TY2027 or TY2028, and no senior
deduction (inferred: it is absent from the act and the bulletin).

## Credit corrections, 2026-12-28

- **The state EITC is 10% of the federal credit for TY2022, not 9%.** The
  [2022 Indiana earned income credit publication](https://forms.in.gov/Download.aspx?id=15432)
  prints "Multiply line 9 by .10 (10%)" in its worksheets.
- **Conflict.** [Information Bulletin 92](https://www.in.gov/dor/files/ib92.pdf) dates the
  increase from January 1, 2023. We follow the publication, which is what filers used.
- TY2022 keeps the two-child limit and single phase-out start. Test IN-5.
- **Cross-model rerun, 2026-12-28.** PolicyEngine agrees with 10% for TY2022: of the 524
  clean records whose tax changed, 489 are now within $15 of it, up from 134. The share of
  clean TY2022 records within $100 rises from 0.979 to 0.981. Other years do not change.
