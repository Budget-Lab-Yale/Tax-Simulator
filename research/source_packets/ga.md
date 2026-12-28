# Georgia State Source Packet

State: `GA`  
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-08-11` (married-filing-joint personal exemption

> **Status note (as of 2026-08-11), kept from the packet's former Status line:**
> baseline encoded; record-level worksheet tests complete
corrected: $7,400 TOTAL per O.C.G.A. 48-7-26 / HB 386 of 2012, had been
transcribed as a $3,700 joint total — $212.75 at 5.75% on every married
return 2018-2023, the dominant GA cross-model wedge; a TAXSIM WASM probe
matches our corrected law EXACTLY on the joint case and on four other
structural cases: wage baseline, 65+ earned-cap exclusion + aged std
deduction, broad unearned exclusion, and the 2017 graduated schedule.
Test GA-4 pins the $7,400.)

## Scope

- Tax years covered: 2017-2035. Published Form 500 values are transcribed through 2025; the final published flat rate carries forward.
- Baseline only. Resident individual income tax; no nonresident apportionment.
- Major features: federal-AGI base, Social Security exclusion, age-62 retirement exclusion, standard/itemized deductions, personal/dependent exemptions through 2023, 2024/25 rate reductions, and the child/dependent-care credit.

## Primary sources

- [Georgia IT-511 instruction booklet landing page](https://dor.georgia.gov/it-511-individual-income-tax-instruction-booklet), including 2017-2025 Form 500 instructions.
- [2025 IT-511 booklet](https://dor.georgia.gov/document/document/2025-it-511-individual-income-tax-booklet/download) for the 5.19 percent rate and 50 percent child/dependent-care credit.
- [2024 IT-511 booklet](https://dor.georgia.gov/document/document/2024-it-511-individual-income-tax-booklet/download) for the 5.39 percent rate, deduction/exemption changes, and 30 percent care credit.
- [Georgia retirees FAQ](https://dor.georgia.gov/retirees-faq) for the Social Security and retirement-income rules.
- O.C.G.A. 48-7-20, 48-7-27, and 48-7-29.10 for rate, retirement, and care-credit law.

## Parameter inventory

- `agi.yaml`: federal AGI start; U.S. obligation flag; full Social Security subtraction; generic per-spouse retirement exclusion with 2017-23 $4,000 and 2024+ $5,000 earned-income caps.
- `ded.yaml`: status-specific standard deduction history, age/blind additions through 2023, federal-election coupling, and generic federal-itemized carry-through.
- `exempt.yaml`: pre-2024 personal/dependent exemptions and the 2024 dependent-exemption increase.
- `ord.yaml`: six-bracket schedules through 2023; flat 5.39 percent in 2024 and 5.19 percent in 2025.
- `credits.yaml`: nonrefundable federal child/dependent-care credit match, 30 percent through 2024 and 50 percent from 2025.
- `filing.yaml`: federal-filer-or-liability rule.

## Worksheet tests

- 2025 age-65 single filer: earned-income-first ordering and $65,000 retirement exclusion.
- 2023 age/blind standard deduction before the 2024 restructuring.
- 2025 child/dependent-care credit match.

## Known differences

- The PUF does not identify pension ownership, disability eligibility under age 62, royalty income, or all qualifying retirement-income types. The generic calculator splits jointly held non-wage amounts equally and treats observable categories as the best available proxy.
- U.S. obligation interest is unobservable in taxable interest and therefore only retained as a law flag.
- Georgia itemization has a state-income-tax adjustment not separable from the aggregate SALT input. The model carries the federal itemized amount and documents this omission rather than applying an incorrect all-state-tax addback.
- Low-income, adoption, education, military, caregiver, and other IND-CR credits require data or eligibility not available in the baseline PUF.
- The unborn-child exemption beginning in 2024 is not observable.
- Post-2025 rate policy requires annual review before a new rate is encoded.

### T60 (2026-10-16)

TAXSIM extends the retirement exclusion's earned-income portion to an under-62 spouse whenever the other spouse is
65+ (probe: $8,000 excluded at ages 70/55, $0 at 55/58). Georgia tests each taxpayer separately (O.C.G.A.
48-7-27(a)(5)); our encoding stands. Excluded; it alone held the 2018-2020 TAXSIM cells at 0.948 on the resampled
harness (S47). Two possible our-side issues surfaced in the residual and are NOT yet checked against Schedule 1:
the unearned-retirement base reads raw `kg_lt + kg_st` (uncapped capital losses, `st_agi.R`
`st_retir_unearned`), and `retirement_excl_incl_passthru` puts `other_inc` in the base.

## Cross-model and aggregate validation

- Cross-model: `todo`; compare 2017, 2023, and 2025 cases, emphasizing retirement-income ordering and itemization.
- Aggregate: blocked until state weights land; inspect Georgia HT2 income strata and compare state-wide liability to DOR annual reports.

## Federal tips, overtime, vehicle loan and senior deductions, 2026-12-26

All-state table with sources: `research/state_tax/schedule_1a_conformity.csv`. The
four are the Schedule 1-A deductions of P.L. 119-21, in force TY2025-2028.

Georgia did not adopt the federal deductions (HB 1199, 2026) and wrote its own
(HB 463, 2026; O.C.G.A. 48-7-27(a)(16) and (17); 2026 IT-511 Schedule 1 lines 7 and
8): up to **$1,750 of tips and $1,750 of overtime per taxpayer, TY2026-2028**, with no
income phase-out. Encoded as `own_tip_sub_cap` and `own_ot_sub_cap`.

- Overtime is limited to full-time employees paid by the hour. Unobserved, so every
  worker with imputed overtime qualifies [overstates the subtraction].
- Nothing for TY2025, and nothing for vehicle loan interest or seniors. "None" for
  seniors is read from the form, which has no such line.

## Credit corrections, 2026-12-28

- **New child tax credit from TY2026: $250 for each child under 6.** O.C.G.A. 48-7-29.27,
  added by [HB 136](https://www.legis.ga.gov/legislation/69740) as passed. It is limited to
  the tax, has no carryforward and has no income limit.
- **It has no end date.** The repeal on December 31, 2030 in the same act applies only to
  the employer credit in 48-7-29.28.
- Section 1-1 of the act confirms the 50% care credit from TY2025, already encoded.
- Tests GA-6a to GA-6c.
