# State Source Packet: South Carolina

State: `SC`
Status: see `../state_tax/state_parameter_rollout.csv`
Last updated: `2026-12-26` (TY2026 law); previous: `2026-08-11`
Earner Credit encoded — the two largest SC cross-model wedges; 5-case TAXSIM
probe now agrees within $10 everywhere, incl. retirees at $0)

## Scope

- Tax years covered: 2017-2026. TY2026 (H.4216/Act 110) is a structural reform
  (federal-AGI start + SC Income Adjusted Deduction, 1.99%/5.21% schedule,
  $200 EITC cap), encoded 2026-12-26 from the act; see the last section.
- Baseline only.
- Major structural features: starts from federal TAXABLE income; FIXED-DATE IRC
  conformity (annual); ONE rate schedule for all filing statuses (subtraction
  method); 2022 reform collapsing 6 brackets to 3 with a top rate falling
  7% -> 6.5% (2022) -> 6.0% (2025 floor); 44% net-capital-gain deduction; full
  SS exemption; retirement + age-65 deductions; per-dependent exemption (2018+);
  nonrefundable SC EITC phasing to 125% of federal.

## Primary sources

- SCDOR forms at `https://dor.sc.gov/sites/dor/files/forms/`: `SC1040TT_{YEAR}`
  (tax tables + Tax Rate Schedule), `SC1040Instr_{YEAR}` / `IITPacket_{YEAR}`,
  `SC1040TC`, `TC-60` (EITC), `I-319` (tuition).
- Statute: S.C. Code Title 12 ch. 6 (`scstatehouse.gov/code/t12c006.php`), esp.
  12-6-510/520 (rates/indexing), 12-6-40 (conformity), 12-6-1120/1140/1150/1170
  (modifications/deductions), 12-6-3632 (EITC), 12-6-560 (start point).
- Reform: 2022 rate act; contingent reductions in 12-6-510; H.4216/Act 110
  (2026, SCDOR "Information about H.4216").
- Conformity dates: annual conformity Acts + SCDOR IRC Conformity Guides 18-20, 21-23.

## Parameter inventory by file

- `ord.yaml`: single (non-mapped) `rates` + `brackets`, per year 2017-2025.
  Pre-2022 brackets = 1x..5x the indexed 0% ceiling. Reform-year element-3
  boundary calibrated so `(top-0.03)*B1 + 0.03*B0` equals the exact published
  constant C (658/670/659/642), making tax exact above B1.
- `agi.yaml`: `start_point=2`; `conformity_group=3` (fixed_date_annual, ready
  false); year-keyed `conformity_year`; `add_exempt_int=1`/`own_state_exempt=1`
  (out-of-state muni addback); `sub_us_int=1` (flag; not modeled);
  `sub_state_ref=1`; `ss_sub_share=1` (full SS exemption);
  `cap_gains_excl_share=0.44`; retirement deduction via
  `pension_excl_under65=3000`/`pension_excl_65plus=10000`/`pension_excl_min_age=0`.
- `ded.yaml`: `salt_addback=1` (state/local income-or-sales tax addback for
  itemizers); no standard/itemized deduction.
- `exempt.yaml`: per-dependent `dep_amount` (0 in 2017; 4110->4930 for 2018-2025).
- `filing.yaml`: `req_type=3`, `req_if_fed_filer=1`.
- `credits.yaml`: `eitc_match` (0 -> 1.25 over 2018-2023), `eitc_refundable=0`.

## Known differences / approximations

- **Fixed-date conformity** modeled as reference-group 3. Ready since
  2026-10-13 (S44): the group's reference law is the enacted federal baseline,
  so a federal-reform scenario does not flow into SC's base; baseline-law runs
  are unchanged (current-law federal values). SC's ~1-year conformity lag --
  adopting a federal change the following year if the legislature re-conforms
  -- is not modeled and is a known-difference. SC is in `states=all`.
- **Age-65 deduction** ($15,000/person, reduced by the retirement deduction;
  12-6-1170(B)): **ENCODED 2026-08-11** via the generic aged-deduction
  machinery + a new `age_ded_less_pension_sub` offset flag (elderly survey
  recommendation #3). Unit-level offset — exact for singles and both-65+
  couples; over-offsets by up to $3,000 when only an under-65 spouse claims
  (A). Tests SC-8/SC-9; TAXSIM matches retiree probe cases within $3.20.
- **Military-retirement deduction** (fully deductible 2022+) not separately
  identified; **44% cap-gain deduction** needs net LT gain over net ST loss
  (PUF has it at return level).
- **Under-6 dependent deduction** (line t) encoded 2026-10-21 from the observed dependent ages (TY2017: the federal personal exemption amount, $4,050, per the 2017 instruction packet).
- **SALT addback** uses the shared mechanism; SC's exact $10k-cap interaction is
  a known-difference vs the CO form.
- **US-obligation subtraction**: flag only, not modeled (PUF share unobserved;
  Fannie/Freddie/Ginnie do not qualify).
- **Two Wage Earner Credit** (12-6-3330): **ENCODED 2026-08-11** on the WI
  married-couple-credit machinery (0.7% of the lesser earner's earned income,
  cap phased $30k→$50k in six Act-266 steps, max $210→$350). TAXSIM's 2019
  value matches exactly (256.67). Tests SC-10/SC-11. SC-source qualified
  earned income proxied by total earned income (known-difference).
- **Credits not modeled**: Child & Dependent Care (7% of federal Sec.21
  EXPENSES, a different base than the model's cdctc match, so omitted rather
  than mis-encoded); Tuition (refundable, needs student data); nursing-home,
  motor-fuel (2018-2022), excess-premium.
- **65+ filing threshold** (federal threshold + $15k/$30k) not modeled (federal-
  filer trigger used).
- Reform-year 0% ceiling B0 carries $10-50 uncertainty; the exact constant C is
  preserved so tax above B0 is exact.

## Closure 2026-10-21

All nine cells clear: TAXSIM 2017-20 0.993 / 0.967 / 0.967 / 0.968; PolicyEngine 2021-25
1.000 / 0.963 / 0.962 / 0.960 / 0.978 (from 0.874-0.902).

- **Our side.** Line t for dependents under 6; the child and dependent care credit (7% of
  IRC 21 expenses, $210 / $420, nonrefundable, separate filers barred; 2025 SC1040
  instructions line 11); the TY2025 OBBBA nonconformity (SC conforms to the IRC as of
  December 31, 2024, so SC1040 line e adds back the Schedule 1-A tips, overtime,
  vehicle-loan and senior deductions and, for federal non-itemizers, the standard deduction
  over the pre-OBBBA $15,000 / $30,000 / $22,500). The S44 conformity bridge points SC's
  group at enacted federal law, so this departure is carried in agi.yaml. The 2025 line a
  worksheet itself uses the $40,000 federal limit (not $10,000), which we read as the limit
  actually applied after the high-income reduction (P52). The line a limit to the excess
  over the standard deduction now reads `std_ded_potential` (model-wide fix).
- **External.** T65 (TAXSIM has no line t in TY2017), T66 (TAXSIM's care credit ignores
  the IRC 21 earned-income and age limits), P51 (PolicyEngine's out-of-state municipal
  interest line is commented out), P52.
- **Not modeled.** Tuition credit, military retirement deduction, niche credits (see
  `tax_data_gaps.csv`).

## TY2026 law: Act 110 (H.4216), 2026-12-26

Sources: the act (https://www.scstatehouse.gov/sess126_2025-2026/bills/4216.htm); SCDOR
Information Letter 26-20 (https://dor.sc.gov/sites/dor/files/policies/IL26-20.pdf); the
SCDOR individual income tax page. The 2026 SC1040 is due after January 1, 2027.

| Item | TY2026 |
|---|---|
| Starting point | federal AGI; no federal standard, itemized, business income, senior, tips, overtime or car-loan deduction |
| Rates, every status | 1.99% below $30,000; 5.21% less $966 above |
| Income Adjusted Deduction, single and separate | $15,000, phased out over federal AGI $40,000-$95,000 |
| ... head of household | $22,500, over $60,000-$142,500 |
| ... joint | $30,000, over $80,000-$190,000 |
| Dependent exemption, and the same again under age 6 | $5,040 |
| EITC | 125% of the federal credit, at most $200, nonrefundable |
| Everything else | retained: Social Security, retirement and age-65 deductions, 44% of net capital gain, two-wage-earner and care credits |

- **Do not calibrate to the 2026 SC1040ES or WH-1603F.** Both predate the act and use the
  old 0/3/6% schedule.
- **The phase-out runs on federal AGI**, so taxable Social Security counts even though the
  state exempts it (case SC-15b).
- **Rounding.** The statute rounds the reduction down to $10; the model does not. The
  difference in tax is at most $0.52.
- **Rate cuts to come.** From TY2027 the top rate falls whenever income tax revenue is
  projected to grow at least 5%. The Revenue and Fiscal Affairs Office projects no cut for
  TY2027 and a $200 million cut for TY2028. Neither is law, so 5.21% is carried forward.
- **Conformity stays at December 31, 2024** (H.3368 failed 3/31/2026). The federal-AGI
  differences this creates, such as the dependent care exclusion, are not modeled.
- **Filing threshold.** The act sets it at the Income Adjusted Deduction plus the age-65
  deduction. The model still uses the federal filing requirement.
- **Aggregate check available:** the fiscal impact statement gives average liability by
  federal AGI band, 2,757,573 returns, average tax falling from $2,321 to $2,209, and
  -$308.7 million in total. Not yet compared with a model run.
- Worksheet cases SC-15, SC-15b and SC-16.
