---
title: "State Individual Income Tax Module — Plan"
role: plan
workstream: state_tax
status: current
updated: 2026-12-26
sot: self
supersedes: [research/archive/state_tax_plan_2026-10-22_pre-rewrite.md]
superseded_by: null
---

# State Individual Income Tax Module — Plan

What is decided, what is built, and what is next. The module is built and
validated record by record; this plan now looks forward. The plan as it stood
through the build (phases 0-6, the full as-built design, the weights
prototypes) is `research/archive/state_tax_plan_2026-10-22_pre-rewrite.md`.
Evidence behind the original design choices:
`research/state_tax/notes/state_tax_model_research_notes.md`.

---

## 1. Goal and guiding decisions

Add state individual income tax modeling to Tax-Simulator on a long-lived branch,
mirroring the federal design. Parameters built from primary governmental sources
(state forms, instructions, statutes); existing models (TAXSIM, TPC/Bakija,
PolicyEngine) used for validation and structural reference only.

Decisions already made (validated by research):

- **D1 — With-state / without-state mode.** Without-state runs are bit-identical to
  today. With-state runs use the same PUF records carrying split-weight vectors over
  53 jurisdictions (51 modeled + `PR`/`OA` no-tax buckets, §5.4), with the constraint
  `Σ_st w_{i,st} = w_i` so federal aggregates are mechanically unchanged. This is
  the OTA TP-6 / TPC split-weight design.
- **D2 — Federal once, states as a downstream layer.** The federal static pass runs
  once per record-year. State liability is computed per state on the same records
  (51 cheap vectorized passes over ~221k records). Baseline federal calculation keeps
  *reported* `salt_inc_sales`; the coupled federal↔state iteration (TAXSIM-style,
  ≤3 rounds) is a later, opt-in mode for reforms that need it.
- **D3 — Uniform state parameters, state as a join key.** Unlike PolicyEngine's
  state-prefixed variable names, a vectorized model wants ONE set of
  `calc_st_*()` functions with uniform column names (`st_ord.rates1`,
  `st_std.amount`, …) and per-state *values* supplied via a `(year, filing_status,
  state)` join. Structural heterogeneity (own-base states, coupling rules) is encoded
  as parameter flags, not per-state code, wherever possible.

---

## 2. Architecture

### 2.1 to 2.4 As built (pointers)

The design of record for what exists is `docs/model_documentation.md` section 10.
In one paragraph: state weights are fit and published by Tax-Data and read here
through the `State-Weights` interface (`build_state_weights(method = "interface")`
in `src/data/state_weights.R`; `research/state_weights/MOVED.md`). State law is
one directory per jurisdiction under `config/scenarios/tax_law/default/state/`,
parsed by the federal machinery with an `st_` prefix
(`config/scenarios/tax_law/default/state/README.md` holds the conventions, and
`params_schema.yaml` there declares every parameter). The calculator is the
generic `src/calc/state/` stack, run per state after the federal pass inside
`run_one_year()`. Outputs are `totals/state.csv`, `supplemental/state_rev_est.csv`,
and the optional detail files described in the repo `CLAUDE.md`.

Three conventions from the build still bind new work:

- **Anchor every year-keyed value list at 2017**, the state law floor. A
  subparameter first keyed later produces an empty series when the simulation
  window ends before that year.
- **Every subparameter carries a `reference:`** to a form line or statute.
- **A missing later year silently reuses the last keyed value**
  (`generate_time_series()` in `src/data/tax_law.R`). Unless the subparameter
  has an `i_measure` rule, a dollar amount is therefore held fixed, not indexed.
  Section 3.3 exists because of this.

### 2.5 Coupled mode (deferred)

For reforms where state tax changes should feed federal SALT (or federal changes feed
AL/MO/OR bases): iterate federal↔state ≤3 rounds on *liability* (TAXSIM precedent),
replacing `salt_inc_sales` with computed state income tax + an imputed sales-tax
election for non-income-tax states (Pub 600-style regression — separate task). Only
itemizers (~9% of filers) trigger the loop; run it on that subset. Not needed for
state-static estimates.

### 2.6 Local income taxes (deferred; design sketch, JI 2026-07-12)

Eventually the model should cover localities with individual income taxes. Proposed
approach: **extend the split-weight design one level down**, using **IRS SOI
county-level data** (https://www.irs.gov/statistics/soi-tax-stats-county-data —
county × AGI-class return counts and income items, same family as HT2) to further
split a state's weights across sub-state areas, conditional on the state weights:

- **Formal structure:** split `w_{i,st}` into `w_{i,st,loc}` with
  `Σ_loc w_{i,st,loc} = w_{i,st}` — the same per-record split constraint one level
  down, so state totals (and hence national totals) are preserved by construction.
  The Tax-Data fit applies unchanged with county targets in place of the
  state targets.
- **Cleanest implementation:** treat taxing localities as **additional jurisdiction
  columns in the same weights file** — e.g., split NY into `NY-NYC` and `NY-xNYC`,
  both running NY state law, with NYC local law layered on the first. The weights
  format (`id, state, weight` with `state` generalized to a jurisdiction key), the
  per-jurisdiction loop, and the sum-to-national invariant all carry over without
  structural change. NYC = 5 boroughs = 5 counties, so SOI county data targets it
  directly.
- **Scoping task (first step):** enumerate the subset of states with local income
  taxes and the localities within them, by structure: NYC + Yonkers (NY); MD county
  add-on rates (statewide, county-level — good county-data fit); IN county rates;
  OH municipal and school-district taxes and PA local EIT (**sub-county** — county
  data cannot resolve these; approximate at county level or defer); KY occupational
  licenses; MO (KC/St. Louis earnings taxes); AL occupational; DE Wilmington; NJ
  Newark; OR metro (Portland).
- **Known limits to document:** residence-based reweighting cannot capture
  **workplace-based** taxes (OH municipal work-place withholding, Yonkers
  nonresident earnings tax, KC/St. Louis earnings taxes on commuters); SOI county
  data is filer-only (non-filer county margins would need ACS);
  sub-county jurisdictions (OH/PA) need an allocation assumption on top of county
  calibration.
- Open to alternative reweighting refinements — the NYC/non-NYC split is the
  motivating case; the same mechanism generalizes to any sub-state partition with
  SOI county coverage.

Priority: after sections 3.2 and 3.3; NYC first (largest
local PIT, cleanest county mapping), MD counties second (statewide coverage,
county-native).

---

## 3. What is built and what is next

**Built (phases 0-6 of the original plan).** All 51 jurisdictions are encoded
for TY2017-2025, enabled, and clear the cross-model bar (TAXSIM-35 for
2017-2020, PolicyEngine US for 2021-2025; 95% of federally aligned records
within $100 in every cell). Production state weights are the default. Full-sample
state-mode runs exist, with a first comparison to Census collections and state
agency tables (`research/state_tax/aggregate/README.md`). Current facts are in
`research/STATUS.md`; per-state status is in
`research/state_tax/state_parameter_rollout.csv`.

**Next, in this order** (JI, 2026-11-10): 3.1 documentation, then 3.2 and 3.3 in
parallel. Everything in section 7 waits.

### 3.1 Documentation

Shrink `research/STATUS.md` and this plan to what is current, index the gap
diagnostics and the PTET work, and bring `research/tools/check_conventions.R`
to zero findings. Done 2026-11-10 except where section 7 says otherwise.

### 3.2 Pass-through entity taxes (PTET)

A PTET is an elective state income tax paid by a partnership or S corporation on
its owners' behalf. The entity deducts it federally without limit, so the owners
avoid the federal cap on the deduction for state and local taxes (SALT); the
state then gives the owners a credit or an income exclusion. Today
`do_salt_workaround_baseline()` (`src/calc/do_taxes.R`) approximates the federal
half in every year and every state, and the state calculator has nothing. It is
the leading explanation for modeled NY, CA and CT liability running 1.2-1.5 times
the agency figures from TY2021.

Documents: the design of record `research/state_tax/ptet/ptet_methodology.md`
(read its section 2 first); the proposal `research/state_tax/ptet/ptet_proposal.md`;
the law table `research/state_tax/ptet/ptet_state_law.csv` with notes in
`research/state_tax/ptet/ptet_state_law.md`; draft per-state parameters and the
list of law items still on secondary sources in
`research/state_tax/ptet/params_draft/README.md`; the note to John Ricco on what
this needs from Tax-Data, `research/state_tax/ptet/ptet_tax_data_note.md`. Steps
1 to 4 below, and the state-mode counterfactual half of step 5, are built behind
a switch that defaults to the old method, so no result has changed (2026-11-12).
The
section as it stood before decision S48 is in
`research/archive/state_tax_plan_2026-11-10_pre-reported-income.md`.

**The income concept (S48, JI 2026-11-11).** The Tax-Data baseline is assumed
to be John Ricco's generative model (Tax-Data `rebuild-joint-model`), which
post-trains each year's records to IRS amounts by income bracket. Those amounts
are reported: net of the PTET for electing owners, in pass-through income and in
itemized state income tax. So the design holds a record's **reported** income
fixed across the states it is weighted to and infers income before the PTET
state by state, `Y_t[r, s] = Y_r / (1 - elect[r, s] x rate[s])`. The alternative,
holding income before the PTET fixed and subtracting a PTET federally, fits only
a file aged from a pre-PTET year by one national factor, which is what
production Tax-Data builds today; applied to the generative file it would gross
up owners who never elected and move each bracket off its IRS target.
Methodology section 2 gives the full argument and when to revisit it.

**Decided (JI).**

- Calibrate to the Joint Committee on Taxation paper (Comey, Gallagher and
  Gorman 2025; `docs/papers/`): for TY2024, $30.9B of S-corporation and $33.1B
  of partnership tax moved off individual returns, an $18.1B federal cost, about
  80% of it in the top 1%; 85% of partnership PTET benefits individuals.
  (2026-10-28)
- **Reported income held fixed** (S48, above). The federal baseline takes no
  PTET adjustment; `do_salt_workaround_baseline()` is removed and not replaced.
- **Two modes.** In a state-mode run the baseline federal calculation runs once;
  in a counterfactual, records whose election changes in some state get federal
  tax per group of states, each with that group's reported income, summed with
  the state weights. In a federal-only run a counterfactual prices elections with
  a national rate series by year and entity type, stored in federal law YAML and
  derived from a state-mode run.
- **Rate buckets bound the cost.** States are grouped into K buckets per year
  (tunable, about 12 by default); each row carries the record's weight-averaged
  rate within its bucket, so a record's total PTET is exact.
- **Rate.** The top PTET rate per state, year and entity type. Graduated entity
  schedules (NY and others) are documented, not applied. Maryland's county rate
  is excluded from the state credit.
- **Base.** The owner's share of income before the PTET (2026-11-11).
- **Enacted law only.** No PTET in 2017; 2018-2020 only where enacted.
- **Reforms regenerate the national series.** A federal-only reform run needs a
  series produced by a state-mode run of that reform; the model stops with a
  clear error if it is missing.

**Design.** Where a record elects in a state, the PTET is
`rate / (1 - rate) x max(0, reported income)`, by entity type. A record elects
when its federal gain (marginal rate times the PTET that would otherwise be lost
to the SALT cap) exceeds a threshold scaled by a take-up parameter per entity
type, on the existing `salt_workaround` random-number stream. In a baseline run
the gain comes from the one federal calculation of the reported file, and the
elections change nothing federally: they say whose reported income is net of a
PTET, and where. On the state side `st_agi.R` adds the PTET back where the
record elects and the state requires the add-back, then `st_credits.R` applies
the state's credit (`credit_share x PTET`) or exclusion. The state SALT add-back
keeps reading the file's `salt_inc_sales`, which is the reported amount, so
section 5 item 7 stands. In a counterfactual, a record that stops electing in a
state reports income higher by the PTET and itemized state income tax higher by
the state relief; a record that starts electing reports both lower. The
state-group federal pass is a wrapper around the unchanged `do_taxes()`, run
only for records whose election changes, after behavioral feedback.

**What depends on the generative Tax-Data baseline, and what does not.**
Removing the federal adjustment does not: the file pinned today (vintage
`2026102315_rebuild`) is the aged 2017 file, whose pass-through income grows on
SOI reported income for 2018-2019 and CBO's pass-through series from 2020, and
so is net of the PTET in aggregate to the extent CBO's series follows reported
income (not yet checked; corrected 2026-12-12), and today's
function subtracts it a second time on either file. What depends on the
generative file is where the netting sits. The aged file spreads it evenly
over owners who did and did not elect
(methodology section 2), so an elector's income before the PTET is overstated
(by about 7% of the PTET for a New York owner) and non-electors' income is
understated. The design runs on the aged file, and step 6's validation shows
that error.

**Projection years.** The file is the baseline as it stands only for years fit
to observed returns. Later years carry the last observed year's netting forward
while the incentive changes: the SALT cap is $40,000 from 2025, phases down, and
returns to $10,000 in 2030, and the MN and OR PTETs end after 2027. So from the
first projected year the baseline itself applies step 5's election-change
machinery, comparing each year's elections under that year's law with the
elections under the last observed year's law, and moving reported income and
SALT for records whose election differs. This needs the last observed year for
pass-through income and SALT from Tax-Data
(`research/state_tax/ptet/ptet_tax_data_note.md`).

**Steps, each separately verifiable.**

| # | Work | Gate | Moves the federal baseline? |
|---|---|---|---|
| 1 (built) | Characterization test pinning today's `do_salt_workaround_baseline()` (`src/tests/test_salt_workaround.R`); a federal test runner (`research/state_tax/scripts/run_federal_tests.R`) | Totals match `research/state_tax/ptet/01_quantify_workaround.R` | No |
| 2 (built) | `st_ptet.*` schema; `{st}/ptet.yaml` for 42 jurisdictions, moved from the drafts | Quick state tests pass; state totals identical | No |
| 3 (built) | `calc_ptet()` (`src/calc/ptet.R`) turns `do_salt_workaround_baseline()` off behind the switch `ptet.mode` (0 legacy, the default; 1 new). Elections and the PTET per record, state and entity type are attributed in the state calculator (step 4), from the one federal calculation | Legacy mode bit-identical to step 1; new mode's federal output bit-identical to a run with `item.salt_workaround_allowed_*` set to 0 | Yes, when the default flips, which waits for step 5 (checkpoint 1): up by today's workaround cost, $3.2B in 2017 and $11-16B a year after |
| 4 (built) | State election, add-back, credit and exclusion (`src/calc/state/st_ptet.R`) | Worksheet cases: NY credit, CT 87.5%, WI exclusion, PA none, and one record that elects in NY and not in TX | No (state totals move) |
| 5 (state-mode counterfactuals built; projection years and federal-only runs not) | Counterfactual elections, and the same machinery over time in the baseline's projection years: the reform's (or the year's) gain, the change in reported income and SALT for records whose election changes, the state-group federal pass for those records only, collapse back to one row per record. Measure runtime and memory for one year at K = 12 and at K = every distinct rate before fixing the default | A reform identical to the baseline changes no election and is bit-identical; row weights sum to the record weight | No |
| 6 | Calibrate to the TY2024 targets; build the national series; validate the federal cost (a no-PTET counterfactual against $18.1B), its top-1% share, and published NY, CA, CT, NYC and MA credit totals and the agency ratios | Targets met; NY, CA and CT ratios fall toward about 1.1 | No |
| 7 | Retire scenario parameters nothing reads; map `item.salt_workaround_allowed_*` to take-up caps | Scenarios parse | No |

**Checkpoints that need JI, in order.**

1. Before the default flips, which is after step 5 and not after step 3: the
   sign-off package for John Ricco. The federal baseline rises by today's
   workaround cost in every year, because the reported data already carry the
   PTET; check the baseline against CBO receipts at the same time. The flip
   waits for step 5 because until elections can change, a reform to the SALT
   cap would leave every election in place, where today's function at least
   switches off when the cap and the AMT exemption are both removed.
2. After step 5's measurement: the default K, and whether fractional flags in
   collapsed detail files are acceptable for distribution tables.
3. Before step 6: whether the 85% partnership share applies only in the $33.1B
   target (the per-record base is already the owner's own share), and whether
   the election gain nets the QBI deduction and below-100% state credits. On
   the last, a test reform with no SALT cap (2026-11-12) shows Connecticut
   owners still electing, because the rule ignores the 12.5% of the PTET that
   the 87.5% credit leaves them paying; recommended: net the state cost out.
   Also whether to keep the assumption that a standard-deduction filer keeps
   the standard deduction, which leaves about $1.1B of New York's PTET in
   place when the cap is removed.
4. Deferred unless raised: the MN and OR sunsets after 2027, the resident credit
   for another state's PTET, and the law items still on secondary sources.

### 3.3 TY2026 state law

Scope (JI, 2026-11-10): the seven states with known unencoded provisions, plus
an audit of statutorily indexed values in the states the tracker calls
`carry-forward`. Not a full 51-state re-research. No external model covers 2026,
so validation is worksheet cases plus the smoke and continuity tests.

**The seven states are done (2026-12-26).** Each packet's last section has the
values, sources and open questions; the tracker's `ty2026_law` cell says what is
preliminary.

| State | Encoded | Recheck when the 2026 form is published |
|---|---|---|
| SC | Act 110: federal-AGI start, income adjusted deduction, 1.99% / 5.21%, $200 EITC cap | SC1040 lines; whether a TY2027 or TY2028 rate cut is certified |
| MT | HB 337 rates, brackets and gain thresholds, TY2026 and TY2027 | Age-65 subtraction: $5,810 by formula, $5,660 as printed in the estimated-tax booklet |
| ND | Preliminary schedules from Form ND-1ES | Marriage penalty credit worksheet constants (derived) |
| DC | EITC match 85%; District standard deduction; tips, overtime, car-loan and senior deductions allowed | Whether any child tax credit is on the D-40 (we read none); childless credit phase-out start |
| RI | TY2026 and TY2027 indexed values; child credit and surtax from TY2027 | TY2027 income limits for the Social Security and pension modifications |
| NM | Child credit and low-income rebate, derived from the statutory CPI formula | Both, against the 2026 PIT-RC |
| CT | $500 family child care home credit on an optional input; IRA share 100% | Nothing: the 2026 booklet is published |

**Federal tips, overtime, vehicle loan and senior deductions, all states
(2026-12-26).** `research/state_tax/schedule_1a_conformity.csv` has one row per state
and deduction with the source. Allowed in some form: AL, AZ, CO, DC, GA, HI, IA, ID,
IN, MI, MT, ND, NY, OR. Recheck each spring: states change these yearly, IL, MS, and
the 2026-2028 rows for AR, CA, DE and PA rest on secondary or incomplete sources, and
IN is one year only.

Change in modeled state income tax, $ millions, from a before-and-after run on a 25%
sample (Tax-Data and State-Weights `2026102315_rebuild`, TY2023-2026, static); all
other states and years are unchanged:

| State | TY2023 | TY2024 | TY2025 | TY2026 |
|---|---|---|---|---|
| AL | 0 | -197 | -127 | -34 |
| AZ | 0 | 0 | 0 | +20 |
| GA | 0 | 0 | 0 | -47 |
| HI | 0 | 0 | 0 | -11 |
| IN | 0 | 0 | 0 | -112 |
| MI | 0 | 0 | 0 | -167 |
| MT | -6 | 0 | -66 | -60 |
| NY | 0 | 0 | 0 | -145 |
| OR | 0 | 0 | -192 | -184 |

Outside check: the Oregon Legislative Revenue Office puts tips, overtime and vehicle
loans at $370m for the 2025-27 biennium, about $185m a year. Oregon's TY2026 figure
also includes about $28m of higher earned income credit.

**Still to do in this section: the indexed-value audit below.**

**Indexed-value audit.** For each carry-forward state, list the parameters
indexed by statute (brackets, standard deduction, exemptions, credit thresholds)
in `research/state_tax/ty2026_indexed_audit.csv`, then for each row transcribe
the published TY2026 value, or add an `i_measure` rule where the statute gives a
formula the parser supports, or leave it fixed and record "awaiting publication".
Add a coverage script that reports the last keyed year per state parameter, and
rewrite the tracker's boilerplate `ty2026_law` cells to say what is true.

### 3.4 Later scope, in rough priority order

Coupled federal-state iteration with a sales-tax election imputation (2.5);
local income taxes through county-level sub-state weights (2.6); cross-border
wage taxation (nonresident returns, other-state credits, reciprocity) with a
work-state imputation from the Census LODES origin-destination matrix; state
marginal rates and combined-rate behavioral feedback; state distribution tables;
state AMTs; years before 2017; aging the weights with state population
projections.

---

## 4. Validation strategy (summary)

| Level | Test | Benchmark |
|---|---|---|
| Parameter | transcription check | Tax Foundation / TPC / ITEP tables |
| Record | form-worksheet unit tests | hand-computed state returns |
| Record | cross-model | TAXSIM-35 (2017-2020) and PolicyEngine US (2021-2025), `src/tests/state/cross_model/` |
| Aggregate | state totals by year | Census state tax collections (`research/state_tax/aggregate/README.md`) |
| Aggregate | resident totals by income class | state agency tables (NY, CA, CT so far), same README |
| Invariant | federal unchanged | with-state vs without-state byte-diff |

Federal-side disagreements are logged to
[`cross_model/federal_divergences.md`](cross_model/federal_divergences.md) and
conditioned out of the state metrics, per the 2026-07-18 policy. **One of them
is now a confirmed defect on our side and is owned by the federal model, not
this plan:** section 5 of that file, married-filing-separately drawing the
unmarried aged/blind standard-deduction bonus (IRC 63(f)(3)). One-line fix,
deliberately not applied inside state triage because it moves federal taxable
income in every year.

**Divergence classes are swept across states, not re-derived per state.** Where
a class has been verified in one state, the sweep asks every state's *resolved*
law whether the class has a route there, measures whether it bites, and tests
the measurement against the states whose encoding gives it no route at all. The
2026-08-22 pass is recorded in
[`cross_model/class_sweep_2026_08_22.md`](cross_model/class_sweep_2026_08_22.md):
22 rows added across two classes, 11 candidates measured and rejected. The
control is the load-bearing part — it is what separated a mechanism-specific
predicate (state-itemizing, which fires on no record in any of the ten no-route
states) from one that merely tracks record complexity (federal-itemizing, which
depresses match rates in states with no route at all).

---

## 5. Decisions (all made)

Reasons and dates are in the archived plan and `research/decisions_log.md`.

1. **Years of state law:** 2017 forward, matching the microdata floor.
2. **Weights home:** Tax-Data, read through the `State-Weights` interface
   (moved 2026-09-12).
3. **State detail files:** off by default; one compact per-year liability matrix
   when on (`state_detail`), plus the long component file at `state_detail = 2`.
4. **Non-state buckets:** `PR` and `OA` are carried as no-tax jurisdictions, so
   53 jurisdictions and the split weights sum to the national weight.
5. **Mode switch:** `jurisdictions` in the economy leg's `states.yaml` (a
   runscript column until 2026-12-26); the baseline must cover a superset of
   every counterfactual.
6. **Fixed-date and selective conformity:** groups reference the enacted federal
   baseline (decision S44).
7. **State SALT add-back reads the post-workaround `salt_inc_sales`**
   (2026-07-12). Under the PTET design (S48) this stands: the file's
   `salt_inc_sales` is the reported amount, already net of the PTET.
8. **Year horizon:** law encoded through TY2025 and carried forward; TY2026
   changes recorded per state in the tracker (decision S45). Section 3.3 is the
   work this left.

---

## 6. Risks

- **State weights in projection years** carry the TY2023 state shares;
  state-differential growth is not tracked.
- **Conditional-independence limits.** Weights cannot capture attribute variation
  driven by state policy; state-varying attributes belong in the calculator.
- **`salt_inc_sales` mixes income and sales tax.** Fine for state-static
  estimates; the coupled mode and the PTET base (3.2, checkpoint 2) both run
  into it.
- **Published benchmarks are not the model's concept.** Census collections
  include nonresidents, timing and PTET effects; agency tables differ in which
  credits sit inside liability. The gap diagnostics locate differences; they do
  not size them.
- **No external model for 2026.** TY2026 law is validated by worksheet cases only.
- **Maintenance load.** 41 income-tax states with annual updates is the real
  long-run cost; the `reference:` discipline, the per-state tests and the
  frozen-value coverage script (3.3) are what keep it tractable.

---

## 7. Open and deferred notes this plan owns

`research/CONVENTIONS.md` requires a note with `status: open` to be cited from
its workstream's plan; an open note no plan points at is how outstanding work
goes missing. This section is that citation, and the waiting list: work that is
real but not on the track in section 3.

| Note | Status | What it owns, and what unblocks it |
|---|---|---|
| `research/state_tax/ptet/ptet_proposal.md` | **open** | The PTET proposal for John Ricco. Active: section 3.2. Its decision 3 (the base) and decision 4 (how the federal pass handles state) are superseded or pending as 3.2 records. |
| `research/state_tax/ptet/ptet_tax_data_note.md` | **open** | Note to John Ricco: what the PTET design assumes about the Tax-Data file and what it asks of the Tax-Data process. Closes when he has answered its questions. |
| `research/state_tax/ptet/params_draft/README.md` | **open** | Encoding record for the 42 `ptet.yaml` files now in the state law tree (read only under `ptet.mode` 1); the list of PTET law items still on secondary sources; five disagreements with our own state rate parameters (NE, GA, AR, MT, ME) that belong to 3.3. |
| `research/state_tax/aggregate/README.md` | current (evidence) | The gap diagnostics: modeled liability against Census collections and agency tables. Rerun after 3.2 step 6. Per-state aggregate validation beyond NY, CA and CT needs more agency tables in the State-Ind repo. |
| `research/state_tax/notes/state_data_imputation_plan.md` | **open** | The data extensions the state calculators need, tiered by materiality — 14 items since 2026-10-13, rebuilt from the machine-readable crosswalk `research/state_tax/tax_data_gaps.csv` (614 rows, 45 jurisdictions; decision S43). **Tier 1 is the live one**: tenure/rent/property tax (23 states, 12 high-materiality rows, incl. MN's 2024+ renter credit), the pension source split (36 states; the military flag alone unlocks most), and household-resources income (12 states). Item 4 (elective deferrals) is a Tax-Data FILL, not an imputation: `trad_contr_er1/2` exists and is all zero. Since S43 encoding no longer waits on any of this — a data-blocked provision is encoded against an optional variable in `config/interfaces/supplemental_inputs_schema.yaml` and switched on by a producer through the supplemental-inputs interface (`research/state_tax/supplemental_inputs_interface.md`, `role: method`). §6's `salt_inc_sales` risk is the same work seen from the coupled-mode side. |
| `research/state_tax/notes/tax_data_missing_inputs_note.md` | **open** | Request to John Ricco: the inputs Tax-Data would need to add for the data-blocked state provisions, written against `rebuild-joint-model` at `77251dd`. Pension income by source, then rent and property tax, come first. Closes when he has answered its five questions. |
| `research/state_tax/notes/ca_misc_amt_plan.md` | **deferred** (was `open`; changed 2026-08-19 to match the note's own §Sequencing) | CA miscellaneous itemized deductions and CA AMT, in that order — implementing misc without AMT overstates deductions for exactly the high-income itemizers most likely to be in AMT. **Trigger: when top-of-distribution CA output matters** (P1 production use, or CA distributional tables). Not needed for the cross-model bar, which CA already clears. |
| `research/state_tax/notes/or_kicker_design_note.md` | **deferred** (JI, 2026-10-13; S46) | The Oregon kicker (ORS 291.349) and every other provision that reads a PRIOR-YEAR state liability (HI/IA/LA/MT carryforwards; crosswalk item 13, overlay `prior_year_liab`). Not encoded; excluded in the harness where an external model pays it. **Trigger: when Oregon output matters** -- then design the prior-year carry through the sequential year loop (and its SLURM equivalent) before writing the credit. |
| `research/state_tax/notes/state_interstate_migration_design_note.md` | **deferred** | Interstate migration. No trigger set. |
| `research/state_tax/notes/datagap_spec_mi_mo_or.md` | **open** | **JI review of the circuit-breaker provisions (S46).** Before the generic refundable circuit-breaker component (MI-1040CR homestead credit, MO-PTS/PTC property tax credit; reads only the rent / property-tax / household-resources overlays) ships, JI reviews the provisions as encoded: the MI senior rate ladder and senior/disabled exemption ladder, the MO step table, the household-resources income concepts, and which other states' circuit breakers (WI Schedule H, MT 2EC, ME 5219-KK, RI-1040H, VT, NJ ANCHOR) it should carry next. The three review items the spec flags are `cb_elig_disabled`, `cb_offsets_nonref` and the MO TY2026 values. The sibling spec `research/state_tax/notes/datagap_spec_hi_ky_pa.md` was executed 2026-10-13 (commit 507c41ef1). |
| `research/state_tax/notes/bakija_comparison.md` | **open** | Bakija's IncTaxCalc (2019) read as a mechanism checklist against our module. Owns four items: **document the CO and WI state AMTs** (the no-state-AMT policy requires documenting them and both are silent, unlike MN/CA/IA), feed his 39-parameter circuit-breaker taxonomy into the Tier 1 rent/property case, declare the four spouse-allocation dimensions per state when AL/AR/MS are wired (his `itemalloc`/`stdalloc`/`exalloc`/`credalloc` against our single even-split convention), and audit our low-income relief against his 11 `lowtype` designs. Also records what he models that we ALREADY do, so it is not re-derived. Unblocked by nothing; the AMT documentation is the cheap half. |
| `research/state_tax/acs_test/README.md` | current (evidence) | Which rows of the data-gap registry the ACS records under the Affordability-Index matched file could fill. Feeds tier 1 of the imputation plan. |
| `research/state_tax/cross_model/external_model_issues.md` | current (evidence) | The TAXSIM (T1-T81) and PolicyEngine (P1-P61) findings. **Not yet sent upstream.** |
| Pass-through losses in Arkansas, Massachusetts and Mississippi (no note) | **open** | These three take partnership and S-corporation income as allowed on the federal return (`ob_passthru_as_federal`), and the code reads `part_scorp`, the positive half only. That matched federal AGI until `main` (`8a6b8579b`) let a net pass-through loss reduce it. JI to decide whether the three states should now take the net amount, `part + scorp`. |

Also waiting, with no note of their own: the Wisconsin 2025 Act 15
retirement-income election (documented in `research/source_packets/wi.md`),
interstate migration beyond the design note, local income taxes (2.6) and the
coupled mode (2.5).

Notes with `status: current` (`ca_p1_readiness_analysis`, `ca_parameter_analysis`,
`child_credit_survey`, `elderly_retirement_provisions`,
`state_eitc_align_crosscheck`) are surveys and cross-checks cited from where they
are used; `status: historical` and `status: executed` notes are records. Neither
kind carries outstanding work.
