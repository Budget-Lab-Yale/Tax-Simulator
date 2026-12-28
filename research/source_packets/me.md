# Maine State Source Packet

State: `ME`
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-12-27`

> **Status note (as of 2026-08-17), kept from the packet's former Status line:**
> ENCODED 2026-08-17 (baseline/me/, tests ME-1..ME-9); cross-model not yet run

## Scope

- TY2026 law and amounts: see "TY2026 law and indexing" below.
- TY2017-2025 transcribed from primary forms (1040ME booklets/general
  instructions, Schedules 1/1A/1S/2/A/PTFC-STFC, MRS annual rate
  schedules) plus 36 M.R.S. statute text. Resident Form 1040ME only.
- Structure: three brackets 5.8/6.75/7.15% (all years, plus a 2% surcharge at
  high incomes from TY2026; the 2016 ballot 3%
  surtax was REPEALED before effect -- P.L. 2017 c. 284 Pt. D; the 2017
  schedule is literally titled "no surcharge"); standard deduction =
  FEDERAL amounts; a WHOLE-DEDUCTION linear phase-out (standard AND
  itemized) in every year; Schedule 2 itemized with an indexed overall cap
  (medical-only exemption); personal exemption with its own phase-out
  (2017 = the federal exemption incl. dependents and the federal PEP);
  the dependent exemption tax credit from 2018; a large per-person
  pension deduction reduced by gross SS; refundable EITC ALL years;
  refundable-to-$500 child care credit; the refundable income-keyed sales
  tax fairness credit (ENCODED as a dense table); the property tax
  fairness credit (documented, Tier 1).

## Corrections to the batch survey (STATE_ENCODING_REVIEW_2026_08_11 §2.1)

1. **The ME EITC has been REFUNDABLE for residents since TY2016**
   (5219-S(4)) -- not "5% nonrefundable through 2019".
2. **The STFC is income-keyed only** (no purchase/rent data needed) -- the
   review's "Tier-1-blocked" applied only to the PTFC. The STFC is encoded.
3. **The 2024+ pension cap is the SS-maximum rule** ($45,864 in 2024,
   $48,216 in 2025, printed on Schedule 1S line P2) -- the P.L. 2021 c.
   635 schedule's $35,000-for-2024 was superseded.
4. The 2017 itemized cap is the INDEXED $28,600, not the statutory base
   $28,350.

## Primary sources / retrieval

- NBER archive `taxsim.nber.org/historical_state_tax_forms/ME/{2017..2024}/`
  via curl (booklets, schedules, worksheets, PTFC/STFC); maine.gov/revenue
  for the 2025 set and the 2024 Schedule 1S; legislature.maine.gov statute
  HTML (5111, 5122, 5124-B, 5125, 5126-A, 5213-A, 5219-KK, 5219-S).
- **TY2019 rate schedule unobtainable** (maine.gov 404; Wayback down at
  retrieval): 2019 lower thresholds and all bases verified against the
  official 2019 TAX TABLE; the HoH/MFJ UPPER thresholds ($77,550/$103,400)
  are DERIVED (verified single upper x statutory 1.5/2.0 x uniform COLA)
  -- flagged in ord.yaml.
- All downloads + extractions preserved in the encoding session's scratch
  dir; per-value citations in the YAML `reference:` keys.

## Encoding decisions

1. **Whole-deduction phase-out**: the line-17 worksheet reduces whichever
   deduction is taken linearly to zero over $75,000/$112,500/$150,000 of
   MAINE AGI above the year's threshold (2017: 70k/105k/140k; 2025:
   100k/150k/200,050; MFS = single). Standard side: the RI stepped
   machinery at a $1 step (share 1/width; within half a basis point of the
   4-decimal worksheet ratio). Itemized side: the NY share machinery with
   share1 = 1 over the same thresholds (both mapped to ONE set of
   dedpo_* subparams).
2. **Cap-then-phase-out order**: Schedule 2 caps at line 5 and the
   phase-out hits line 7's total (INCLUDING the cap-exempt medical). The
   calculator's flat-cap block was MOVED ahead of the share-based
   phase-out to match -- behavior-preserving for OK (no share phase-out)
   and NY (no flat cap), verified by the full suite.
3. **Itemized base**: federal itemized less ALL taxes-paid plus REAL
   ESTATE and PERSONAL PROPERTY taxes PAID -- i.e., property taxes escape
   the federal $10,000 SALT cap (5125(3)(A-1)), which is exactly the
   model's default state itemized base with salt_addback = 1. Cap
   $28,600 -> $36,300 with ONLY medical exempt (the charitable carve-out
   was repealed by P.L. 2015 c. 267); `item_include_medical: 1` declared
   for the cap-exemption sizing (the OK convention). Only federal
   itemizers may itemize, best-of (MD item_fed_gate).
4. **2017 exemption regime**: Maine used the federal line-42 amount --
   $4,050 x exemptions INCLUDING dependents, net of the federal PEP --
   encoded as personal+dep amounts 4,050 with the 2017 federal PEP
   (2%/$2,500 steps at the federal thresholds, federal AGI). 2018+:
   taxpayer/spouse-only ($4,150 -> $5,150), LINEAR phase-out over $125,000
   ($62,500 MFS) of Maine AGI (the $1-step machinery again).
5. **Pension deduction** (Schedule 1S worksheet): per-person cap ($10,000
   2017-2021, $25,000 2022, $30,000 2023, $45,864 2024, $48,216 2025 --
   the SS-max rule floats it after; CPI-indexed forward as an
   approximation of the wage-indexed SS maximum), reduced by GROSS SS/RR
   received (`pension_cap_less_gross_ss`, the MD convention: the
   worksheet nets per person in separate columns, we net total-vs-total --
   interior-equivalent, corner differences documented), IRAs ELIGIBLE
   (`pension_excl_incl_ira = 1`), no age gate. **NEW 2025 phase-out**
   (P.L. 2025 c. 388 Pt. H) = new generic `pension_excl_po_thresh/width`
   (FAGI > 125k/187.5k/250k, $100k width, $50k MFS). Military pensions
   fully exempt with no cap/offset/phase-out -- unobservable subset,
   documented [overstates ME tax for military retirees].
6. **DETC as NY-style ctc_style 2** with the new `ctc_po_step` generic:
   $300/dependent nonref 2018-2023 ($7.50 per $1,000 over $200k/$400k,
   round up, aggregate), REFUNDABLE from 2024, and the 2025 restructure
   ($610 under-6 at year-end / $305 for 6+, $20 per $500 over
   100k/125k/150k/75k of Maine AGI). Dependent ages tracked to 23 --
   older adult dependents missed (documented).
7. **Child care credit**: 25% of the federal CDCC, refundable UP TO $500
   -- the new `cdctc_ref_cap` generic splits the refundable portion at the
   cap (the .inf default preserves every other state). The 50%
   quality-certificate rate is unobservable (documented).
8. **STFC encoded as a dense table** (credit_id `stfc`, new st_stfc output
   in the household module): per-return amount by filing status x capped
   dependent count with the stepped phase-out ($10/$500 single, $15/$750
   HoH, $20/$1,000 MFJ) baked into the printed bands. All NINE vintages
   2017-2025 transcribed programmatically from the printed tables
   (PyMuPDF word coordinates), endpoint- and decrement-verified, worked
   examples reproduced; the 2017 exemption-keyed table is mapped into
   (status x dependents) space. MFS ineligible = no fs-3 rows (stated in
   every year's instructions). Income concept = federal AGI + nontaxable
   SS + exempt interest (`stfc_add_*` flags); the loss and above-the-line
   add-backs of the form's broad "total income" are documented
   approximations [overstate the credit for loss/deduction units].
9. **Conformity**: fixed-date advanced by act (Dec 31 2024 for TY2025 --
   OBBBA NOT conformed; the 2025 forms use pre-OBBBA federal std amounts,
   which is what the transcribed values carry). Modeled rolling (group 0):
   the unconformed items are below-AGI or business-side, and Maine let the
   ARPA TY2020 UI exclusion flow through (no 2020 Schedule 1A add-back
   line -- structural verification; the MRS Tax Alert itself was not
   retrieved).
10. Printed rate-schedule bases are rounded to whole dollars (e.g. 2024
    single base 1,511 vs continuous 1,510.90); worksheet tests pin the
    CONTINUOUS values (VT convention).

## Worksheet tests (ME-1..ME-14, all hand-computed)

ME-1 2024 basic single; ME-2 the 2017 federal-style exemption regime;
ME-3 the deduction phase-out on the standard deduction; ME-4 the itemized
cap (medical exempt) then phase-out, in the worksheet's order, with the
best-of election; ME-5 the 2024 SS-max pension cap less gross SS with
aged standard add-ons; ME-6 the 2025 pension phase-out stacked on the
deduction phase-out; ME-7 the 2022 credit stack (25% EITC, nonrefundable
DETC, capped-refundable care credit, STFC from the table); ME-8 the 2025
DETC restructure ($500 steps); ME-9 the STFC alone mid-phase-out; ME-12 the
TY2026 surcharge by filing status; ME-13 the TY2027 federal standard deduction
with Maine's phase-out; ME-14 the TY2026 DETC. (ME-10 and ME-11 are described
below.)

## Cross-model status (2026-10-13)

CLOSED. Clean match within $100: TAXSIM 2017-2020 0.962 / 0.956 / 0.961 /
0.958; PolicyEngine 2022-2025 0.959 / 0.957 / 0.951 / 1.000. TY2021: the P5 row for the 2022 relief payment
removes 84% of the cell; the 66 records left were triaged 2026-10-14 (below)
rather than treated as dropped.
What closed it:

- Our side: the dependent exemption tax credit reaches every dependent
  claimed for the federal CTC or the credit for other dependents (5219-SS;
  the old age cap of 23 dropped dependents 24+). The sales tax fairness
  credit's total income adds back losses and above-the-line deductions
  (5213-A(1)(B); `stfc_unnet_losses`), which removed the credit from
  negative-AGI records.
- TAXSIM: T47 (the DETC only for CTC children) and T48 (no DETC phase-out).
- PolicyEngine: P37 (the TY2025 $300 affordability payment, a direct
  payment, netted into liability) and the property tax fairness credit,
  paid on `salt_prop` with no rent input (ours waits on the rent and
  property-tax overlays).

## Known differences (documented in the YAML)

Military pension full exemption (decision 5); PTFC (property tax/rent --
Tier 1; PE models it -> expect a one-sided PE divergence at low income
like the WI homestead); STFC broad-income add-backs; per-person pension
netting corners + the always-both-caps MFJ approximation; pre-55
non-SEPP distributions; ITIN
filers in the EITC (2021+) [understate ME EITC]; quality-care 50%; adult dependent
care credit; student loan repayment credit (5217-E); 529 subtraction
(2023+); MainePERS pick-ups; bonus-depreciation add-back (model-wide);
MFS same-method and no-income-spouse rules; 4-decimal worksheet-ratio
rounding (~$1.50 max).

## Cross-model follow-up 2026-10-14

The 7 remaining TY2021 misses (all above the relief payment's income limits)
were two classes, both excluded, both present in every PE year:

- **Out-of-state municipal interest.** We add back 25% of exempt interest
  (the 75% own-state convention); PE's `me_additions` is zero on every
  probed record (339465: $24,375 x 7.15% = the $1,711 gap).
- **Pension deduction spousal attribution** (data-proxy). The worksheet nets
  each spouse's own Social Security against that spouse's cap; attribution is
  unobserved, so we net combined benefits against the combined cap, while the
  harness gives PE the pension split evenly and all SS on the primary.

PE cells now 1.000 / 0.984 / 0.979 / 0.972 / 1.000 (2021-2025).

## Uncertainties

1. The 2019 HoH/MFJ upper bracket thresholds are derived, not
   form-verified (see retrieval note).
2. The 2021 pension worksheet was not directly opened ($10,000 rests on
   statute + the 2022 "Important Changes" narrative).
3. Per-year IRC conformity dates 2017-2019 not transcribed (immaterial:
   the forms embed the conformed amounts).
4. The TY2026 dependent credit amounts and thresholds and pension phase-out
   starts are computed from the statute, not read from a form (see the TY2026
   section).

## Cross-model validation notes

- TAXSIM 2017-2020 / PE 2021+. Expected wedges: military-pension share
  (ours-high on ME tax); PTFC (PE-low at low income); STFC income-concept
  approximations; TAXSIM's ME pension/SS-offset handling worth probing
  (the MD experience: TAXSIM std-ded vintage bugs).
- The 2019 derived thresholds only matter above ~$77k HoH / $103k MFJ in
  2019 TAXSIM cells -- if those cells show a uniform wedge at exactly
  0.40pp of the affected slice, revisit the derivation.

## Aggregate validation notes

- HT2 ME total tax once weights land; MRS annual "Maine Revenue Services
  collections" and the Maine Compendium of State Fiscal Information as
  revenue-agency benchmarks.

## TY2026 law and indexing, 2026-12-27

**Statutes read** (legislature.maine.gov, text as of 2026-10-05): 36 M.R.S. 111, 5111,
5122, 5124-C, 5125, 5126-A, 5219-SS, 5402, 5403, and the committee's Enacted Law
Summaries for the 2026 session (https://legislature.maine.gov/doc/12536).

- **Surcharge** (5111(7), P.L. 2025 c. 650 Pt. DDDD): 2% of Maine taxable income over
  $1,000,000 single, $1,500,000 joint and head of household, $750,000 separate, from
  TY2026, with the thresholds indexed from TY2027. Encoded in `me/surtax.yaml`. It is
  kept out of the rate schedule because the pass-through entity tax uses the top rate
  without it (5199-C). The statute makes it part of the 5111 tax, which nonrefundable
  credits can offset; the calculator adds it after them.
- **Standard deduction** (5124-C): $15,000 for TY2025 and $15,700 for TY2026 are set in
  the statute, x1.5 for heads of household and x2 for joint returns. From TY2027 it is
  the federal standard deduction, still subject to Maine's phase-out. The calculator
  used to take a federal standard deduction after the phase-out step, which would have
  dropped the phase-out; the order is now reversed. No other state is affected.
- **Conformity** (111(1-A)): the Internal Revenue Code as of December 31, 2025.
- **Indexing** (5402, 5403): the Chained Consumer Price Index for the year to June,
  rounded DOWN to $50 ($5 for the dependent credit). The files had used the regular
  index rounded to the nearest $50.

**Where each TY2026 amount comes from.** Maine Revenue Services refuses automated
retrieval, so its 2026 PDFs were not opened.

| Amount | TY2026 | Source |
|---|---|---|
| Brackets (single, joint, head) | 27,400/64,850; 54,850/129,750; 41,100/97,300 | Thomson Reuters report of the September 15, 2025 release |
| Exemption | $5,300 | same |
| Standard deduction | $15,700 | statute |
| Extra for age or blindness | $2,050 / $1,650 | federal amounts, same report |
| Deduction phase-out starts | $102,250 / $204,550 / $153,400 | 1040ES-ME worksheet as reproduced at quantcalc.app |
| Exemption phase-out starts | $341,000 / $409,150 / $375,050 | same |
| Itemized cap | $37,100 | same |
| Pension deduction cap | $49,824 | 12 x the $4,152 maximum published by the Social Security Administration |
| Pension phase-out starts | $127,900 / $255,800 / $191,850 | **computed** from 5403(11) |
| Dependent credit | $315, $630 under 6 | **computed** from 5403(9) |
| Dependent credit phase-out starts | $102,300 / $153,450 / $127,900 | **computed** from 5403(10) |

Check on the computation: with the price index as first published (inferred from the
printed exemption phase-out starts), the same formula reproduces every bracket,
exemption and deduction amount above that is indexed from 2015, 2016 or 2017. The
computed amounts can be off by one $50 step where the result falls near a multiple of
$50, as all three pension phase-out starts do.

Correction to the earlier note here: the YAML had named the price index only from 2025,
and an index chain cannot start late, so the exemption, standard deduction, itemized
cap, pension cap and phase-out starts had all stayed at their 2025 amounts in every
projected year. They now index from TY2027.

**Not modeled:** the new add-backs for research costs, production property, opportunity
zones and small business stock (5122(1), Pt. K); the property tax fairness credit cap,
$1,500 rather than $1,000 under age 65 from TY2026 (Pt. CCCC).

**Still open:**
- Replace the computed amounts, and confirm the quantcalc.app ones, against the 2026
  Form 1040ME when it is published. The TY2026 sales tax fairness credit table also
  waits for that form; the model carries the TY2025 table.
- Bracket thresholds stay at the TY2026 amounts from TY2027 on, as they do for every
  state with a graduated schedule here. Maine indexes them, so projected tax is
  overstated.

## Credit corrections, 2026-12-28

- **Workers without children aged 18-24 now get the state EITC from TY2020.**
  [36 M.R.S. 5219-S(5), (6)](https://legislature.maine.gov/statutes/36/title36sec5219-S.html).
  The credit is 25% of the federal credit computed without its minimum age in TY2020, 20%
  in TY2021 and 50% from TY2022. The federal maximum age of 64 still applies.
- Still not modeled: filers with an individual taxpayer identification number (TY2021+).
- Tests ME-15a to ME-15c.
- **Cross-model rerun, 2026-12-28.** Share of clean records within $100 of PolicyEngine:
  0.983 to 0.989 in TY2022, 0.984 to 0.989 in TY2023 and 0.982 to 0.988 in TY2024. Of the
  84 records whose tax changed in those years, 78 are now within $15, up from 5. Agreement
  with TAXSIM (TY2017-2020) does not change.
