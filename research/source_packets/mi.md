# Michigan State Source Packet

State: `MI`  
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-10-22` (self-employment tax addition; cross-model close-out); previous: `2026-10-13`

> **Status note (as of 2026-07-13), kept from the packet's former Status line:**
> baseline encoded; record-level worksheet tests complete

## Scope

- Tax years covered: 2017-2035. Published exemptions and tax rates are transcribed through 2025; 4.25 percent carries forward pending review.
- Resident individual income tax only. Homestead property-tax credit is not part of this initial liability.
- Major features: federal-AGI base, indexed personal/dependent exemptions, flat rate, and refundable EITC.

## Primary sources

- [2025 Michigan individual income tax guidance](https://www.michigan.gov/taxes/iit/tax-guidance/tax-year-info/tax-year-2025-guidance).
- [2025 MI-1040 instructions](https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/MI-1040-Book.pdf).
- [Michigan EITC guidance](https://www.michigan.gov/taxes/iit/tax-guidance/credits-exemptions/eitc).
- [Michigan retirement and pension guidance](https://www.michigan.gov/taxes/iit/tax-guidance/tax-situations/retirement-and-pension-benefits).

## Parameter inventory

- `agi.yaml`: federal AGI start; municipal/U.S.-obligation interest flags; Social Security subtraction.
- `exempt.yaml`: $4,050 in 2017 through $5,800 in 2025 for each taxpayer and dependent.
- `ord.yaml`: 4.25 percent except for the temporary 4.05 percent rate in 2023.
- `credits.yaml`: refundable EITC at 6 percent through 2021 and 30 percent from 2022.

## Worksheet tests

- 2025 single filer with a $5,800 exemption and $1,000 federal EITC: verifies the 30 percent refundable state EITC.

## Data-gap batch (2026-10-13)

- Tier-1 (born before 1946) unlimited public pension subtraction (MCL
  206.30(9)(a); Form 4884 Section A) encoded on the `pension_public`
  overlay (`pension_excl_public_uncapped_min_age`, the born-before-1946 age
  series; S43): inert until a producer publishes it. Tests MI-11a..c.
- Blind special exemption (MI-1040 line 9b): law fix from the Tax-Data
  `blind1/2` columns, amounts transcribed from each year's form ($2,600
  2017 to $3,400 2025); deaf/disabled filers and blind dependents remain
  unobserved. Test MI-12. Both external models tax the amount (exclude row).
- Homestead property tax credit (MI-1040CR): waits on the generic
  refundable circuit breaker (decision S46(a), JI review); meanwhile the
  harness excludes PolicyEngine's and TAXSIM's homestead credits, both
  computed on `salt_prop` with no rent. Home heating credit (MI-1040CR-7):
  OUT of liability by decision S46(b); PolicyEngine's input-free payment is
  excluded.
- Spec: `research/state_tax/notes/datagap_spec_mi_mo_or.md` §1-2.

## Self-employment tax addition and cross-model close-out, 2026-10-22

- **Schedule 1 line 2** adds back the federal "deduction for taxes on, or measured by, income including
  self-employment tax taken on your federal return" (2018 form; 2025 form adds electing flow-through entity tax;
  Treasury "Additions and Subtractions" page). The model had not, so self-employed filers were under-taxed by 4.25%
  of the half-SE-tax deduction. New generic switch `st_agi.add_seca_ded`; test MI-13. Both TAXSIM and PolicyEngine
  (`mi_additions` = `self_employment_tax_ald`) add it. The electing flow-through entity share is unobserved.
- Harness: PolicyEngine's Tier 1 subtraction reads `taxable_private_pension_income` / `taxable_public_pension_income`,
  which the driver never filled, so Tier 1 retirees got no subtraction; Michigan pensions are now copied into the
  private component (`PE_PRIVATE_PENSION_STATES`, as for Missouri).

Attributed to the external models (issues doc T77-T79, P61):

- T77 TAXSIM gives the age-67 standard deduction per spouse ($20,000 each) rather than $40,000 on the older
  spouse's birth year.
- T78 TAXSIM applies it from 65, not 67, and keeps the Tier 3 personal exemption.
- T79 TAXSIM gives Tier 1 filers (born before 1946) the flat $20,000 instead of the Form 4884 and senior investment
  subtractions (the 2026-08-11 annotate row, promoted to exclude).
- TAXSIM nets the home heating credit at actual household income, not only at the $1.01 artifact (S46: outside the
  income tax concept).
- P61 (concept) TY2022 earned income credit: 30% by statute (PA 4 of 2023, retroactive) against PolicyEngine's 6%
  form rate, the extra 24 points having been paid as 2023 checks. We keep the statutory rate.
- Out-of-state municipal interest: our 25% add-back assumption; PolicyEngine adds none.

## Known differences

- The retirement subtraction is ENCODED as of 2026-07-23 (elderly survey follow-up; full research in [research/raw/mi_retirement_research.md](research/raw/mi_retirement_research.md)): per-return age bands on the older spouse (new `pension_excl_band_*` family) expressing the birth-year tiers (Tier 1 born <1946: indexed Form 4884 cap, $50,509/$101,019 in 2017 to $65,897/$131,794 in 2025; Tier 2 born 1946-52: $20,000/$40,000) and the PA 4 of 2023 phase-in (25/50/75/100% of the cap for the expanding born-1946-to-1958/-62/-66 windows, printed amounts $15,380/$32,020/$49,423 single; everyone from 2026, floored at age 59 for the IRA-59.5/plan-retirement rules). The senior investment income subtraction (MCL 206.30(1)(p), born <1946, $11,259 to $14,688 single) is also encoded, reduced by the retirement subtraction taken. The Tier-2/3 67+ Michigan Standard Deduction is ALSO properly encoded (same date) as an all-income deduction via the new `senior_std_*` params: $20,000/$40,000 for 67+ older-spouse returns born after 1945, full for Tier-2 ages, netted by taxable SS (suspended 2026-2028 per PA 4) and exemption amounts for Tier-3 ages per the Worksheet 2 netting, mutually exclusive with the Form 4884 subtraction (calculator takes the better). Motivated by cross-model point masses at +$850/+$1,700 (= 20k/40k x 4.25%) on 67+ no-pension records. Tests MI-2..MI-10. Remaining known-differences: public pensions (unlimited for Tier 1) treated as private/capped — source unobservable; 457/TSP/unmatched-401(k) amounts would not qualify but sit in the PUF pension concept; military-pay/military-retirement reductions to the caps and standard deduction unobserved; SSA-exempt add-ons, fire/police (2023+), and surviving-spouse elections unobservable; 2026+ caps carry 2025 published values (CPI-indexed in law).
- Homestead property-tax/rent credit needs household resources, rent, property tax, and disability inputs and is omitted.
- Disabled-veteran, stillbirth, disabled, and other special exemptions are omitted pending eligibility inputs.
- Interest ownership and Michigan-bond shares remain shared PUF proxy limitations.

## Cross-model and aggregate validation

- Cross-model: closed 2026-10-22 (see the close-out section above and the rollout tracker for scores).
- Aggregate: blocked until weights land; reconcile MI HT2 and Department of Treasury annual income-tax revenue, with retirement/homestead differences called out separately.

## Federal tips, overtime, vehicle loan and senior deductions, 2026-12-26

All-state table with sources: `research/state_tax/schedule_1a_conformity.csv`. The
four are the Schedule 1-A deductions of P.L. 119-21, in force TY2025-2028.

2025 PA 24 (MCL 206.30(1)(ee)) allows the federal **tips and overtime** deductions,
**TY2026-2028**, at the federal amount. The Treasury notice of January 6 2026 confirms
neither applies to TY2025. Vehicle loan interest and the senior deduction are not
allowed. Guidance: Revenue Administrative Bulletin 2026-14.
