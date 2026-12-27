# Tax-Simulator: Model Documentation

**Last updated:** 2026-11-10 for section 10 (branch `state-gap-diagnostics`); other sections 2026-07-19
**Scope:** the full federal model — data, configuration, calculator, behavior,
outputs, validation — plus the state income tax module and its current status.
**Audience:** a new analyst who needs to understand, run, and extend the model.
**Related:** `README.md` (quick start), `CLAUDE.md` (operational reference for
agents/automation), `docs/website/` (the older R Markdown site this document
supersedes in coverage), `.claude/skills/policy-config/SKILL.md` (reform YAML
details), `research/README.md` (the state-tax research corpus: plans, methods,
evidence).

---

## 1. What the model is

Tax-Simulator is The Budget Lab at Yale's policy microsimulation model for
U.S. federal (and, in progress, state) individual income and payroll taxes.
It simulates a representative population of tax units, calculates each unit's
liability under current law and under counterfactual reforms, and aggregates
the results into revenue estimates, distribution tables, and effective
marginal tax rate (EMTR) analyses.

Conceptually it has two components:

1. **A policy calculator** — a deterministic, fully parameterized function
   representing tax law: inputs are a tax unit's attributes, outputs are
   liability and every intermediate 1040 quantity. Current law is just one
   configuration of the calculator's parameters.
2. **A population simulator** — the machinery that projects the tax-unit
   population forward (delegated to the upstream **Tax-Data** model, §3) and
   simulates behavioral responses to policy (behavioral modules, §7).

The model produces **static** estimates (behavior held fixed), **conventional**
estimates (tax-avoidance-style responses via behavioral feedback modules), and
**partial dynamic** estimates (first-order economic responses such as labor
supply). Full general-equilibrium dynamics are out of scope by design.

## 2. The model ecosystem

Tax-Simulator is one node in a system of versioned models that communicate
through files. A **vintage** is a timestamped snapshot of a model's output;
`config/interfaces/interface_versions.yaml` pins the vintage of every
dependency, and `config/interfaces/output_roots.yaml` maps the `local` and
`production` filesystem roots. Every run reads dependency data from
`{root}/model_data/{MODEL}/v{version}/{vintage}/{scenario}/` and writes its own
output under a new vintage stamp (timestamp by default). Runscripts can
override any dependency vintage per scenario via `dep.{MODEL}.vintage` /
`dep.{MODEL}.ID` columns.

Current dependencies:

| Model | Role |
|---|---|
| **Tax-Data** | The input microdata: projected tax-unit files per year (§3) |
| **Macro-Projections** | Economic series: CPI-U, chained CPI, Average Wage Index, aggregates used for indexation and growth adjustments |
| **Value-Added-Tax-Model** | Price-level offsets when a VAT scenario is stacked |
| **Off-Model-Estimates** | Estimates appended to receipts outside the microsimulation |
| **Wealth-Tax-Simulator / Cost-Recovery-Simulator / Estate-Tax-Distribution** | Companion simulators whose outputs join at post-processing |
| **State-Weights** | Per-year split of each record's national weight across the 53 jurisdictions (Tax-Data's `main_state_weights.R`); pinned only by runs that compute state taxes, must be fit on the Tax-Data vintage the scenario reads (§10.3) |
| **Affordability-Index** (first producer under the supplemental-inputs contract) | Optional record-level data columns the state calculator may read -- rent paid, tenure, pension source, household resources -- that Tax-Data does not carry; opted into per run with `supplemental_inputs`, no default vintage (§10.6) |

## 3. Input data: the Tax-Data pipeline

The microdata come from the companion repository
[**Tax-Data**](https://github.com/Budget-Lab-Yale/Tax-Data), which produces one
tax-unit file per year (`tax_units_{year}.csv`, ~220k records for recent
vintages). Tax-Simulator treats these files as given; anything about *who is in
the data and what their attributes are* is Tax-Data's domain. The pipeline, in
execution order (`Tax-Data/src/main.R`):

1. **Base file.** The 2015 IRS Public Use File (~150k records, ~1% sample)
   plus its demographic supplement (age ranges, gender for a subset). The PUF
   is restricted-access; the model cannot run without it, which is why the
   repos are public but the model is not fully open-source.
2. **Historical aging to 2017** (`process_targets.R`, `reweight.R`,
   `create_2017_puf.R`). Record weights are adjusted by a linear-programming
   targeting algorithm to hit SOI Publication 1304 tabulations (return counts
   and amounts by AGI group, filing status × age), then dollar amounts are
   rescaled — the Ricco (2020) / O'Hare (2009) two-stage approach.
3. **Historical aging 2018+** (`project_puf.R`). TCJA broke the comparability
   of itemized-deduction tabulations (the itemizer universe collapsed), so
   later years use demographic weight growth (SSA population by age × marital
   status) plus per-filer growth scaling of variables mapped to income
   categories, anchored to CBO's supplemental revenue projections, NIPA
   mortgage interest, and Giving USA charitable totals.
4. **Non-filer imputation** (`impute_nonfilers.R`). Synthetic non-filer
   records appended from Piketty–Saez–Zucman's 2017 public-use microdata, so
   reforms affecting non-filers (e.g., fully refundable credits) are scored on
   a full-population base.
5. **Variable imputation** (`process_puf.R`, `impute_variables.R`). Age
   (primary, secondary, dependents), gender, the earnings split on joint
   returns (Saez tabulations), and pass-through/QBI structure — SSTB status
   (20% assumption), employer status (Treasury TP-4 probabilities), and wage
   bills allocated to match observed 2018 QBI deduction aggregates.
6. **Future aging** (`project_puf.R`). Same method as 2018+ historical aging
   but with CBO demographic and 1040-aggregate projections (Long-Term Budget
   Outlook beyond the ten-year window). Economic projections are swappable —
   an alternative macro scenario is just a different Macro-Projections
   vintage.

**Data caveats to keep in mind downstream** (from Tax-Data's own notes):
QBI/SSTB structure is imputed and calibrated *by construction* to 2018
aggregates — not robust to reforms that dramatically restructure §199A;
several TCJA-censored variables are projected coarsely; some 2015/2017-era
hard-coding remains; the LP targeting algorithm currently runs for historical
years only.

## 4. Running the model

### 4.1 Runscripts

A runscript (`config/runscripts/*.csv`) is the recipe for a simulation: one
row per scenario, with `baseline` as a reserved ID. Required columns: `ID`,
`tax_law` (a directory under `config/scenarios/tax_law/`), `behavior`
(a module path under `config/scenarios/behavior/`, blank for none), `years`
(`start:end` — start at least one year before any policy change), `dist_years`
(years for the expensive distribution tables), `mtr_vars` / `mtr_types`
(space-delimited; paired). Optional columns: dependency overrides, and the
state-mode columns `states`, `state_tax_law`, `state_detail` (§10).

### 4.2 Invocation

```bash
Rscript src/main.R <runscript> <scenario_id|NULL> <user_id> <local> \
    <vintage|NULL> <pct_sample> <stacked> <baseline_vintage|NULL> \
    <delete_detail> <multicore>
```

Argument meanings: `local` — write to the local (1) or production (0) root;
`vintage` — output folder name (NULL = timestamp); `pct_sample` — fraction of
records to simulate (1 for real runs); `stacked` — produce stacked reports
across the runscript's reforms; `baseline_vintage` — reuse an existing
baseline run rather than recomputing; `delete_detail` — purge the large
per-unit detail files after post-processing; `multicore` — parallelize across
`scenario` or `year` (`none` on Windows; `year` is unsafe for behavioral
modules that require sequential years).

### 4.3 Execution flow

`main.R` → `parse_globals()` (parses the runscript, resolves interface paths,
validates cross-scenario consistency, creates the output tree) → for each
scenario, `do_scenario()`:

1. Build price/wage indexes and offsets (`generate_indexes()`; VAT price and
   excess-growth offsets), then `build_tax_law()` from the scenario's YAML.
2. `run_sim()` → `run_one_year()` per year: read microdata, join tax law by
   year × filing status, apply data adjustments — the SALT workaround
   (reassigning entity-level pass-through-workaround amounts off individual
   Schedule A), SS COLA, capital, and excess-growth scaling; run the
   **static pass** (`do_taxes()` + MTRs + detail write + totals); if
   behavioral modules are configured, run the **conventional pass**
   (feedback → `do_taxes()` again).
3. Post-processing: totals and receipts; then 1040 reports, revenue
   estimates, distribution, horizontal-equity, and time-burden tables
   (counterfactuals), or the CBO comparison (baseline only).

After all scenarios, `main.R` builds stacked reports (`stacked=1`): stacked
1040 reports, stacked revenue estimates, and stacked state revenue estimates —
incremental deltas in runscript order.

### 4.4 SLURM pipeline

`slurm_run.sh` distributes the same computation across cluster nodes
(setup → baseline year array → counterfactual year array → aggregation →
stacked phase). It **duplicates orchestration logic** from `main.R` /
`run_sim()` / `do_scenario()`; the sync table in `CLAUDE.md` maps which
changes require which `src/slurm/*.R` updates. Changes confined to
`run_one_year()`, calculator functions, YAML, or behavioral modules never
need SLURM syncing.

## 5. Tax law parameterization

Tax law lives in YAML files, one per thematic parameter group
(`config/scenarios/tax_law/default/*.yaml`: `ord`, `pref`, `agi`, `std`,
`item`, `pe`, `qbi`, `amt`, `niit`, `ctc`, `eitc`, `cdctc`, `char`, `below`,
`pr`, `rebate`, …). Each **parameter** contains **subparameters** holding a
time series of values plus optional indexation rules (`i_measure`,
`i_base_year`, `i_direction`, `i_increment`), with file-level
`indexation_defaults` and a `filing_status_mapper` for status-varying values.
`build_tax_law()` parses this into a wide year × filing-status table
(`ord.rates1`, `eitc.po_thresh_1`, …) that joins directly onto tax units.

**Reforms are subparameter-level overwrites, not merges.** A reform directory
contains only the YAML for parameters it changes, but each overridden
subparameter must carry its complete time series and indexation fields.
Common mistakes and full override semantics are documented in the
`policy-config` skill. Reforms that need new *structure* (a parameter that
does not exist under current law) extend the calculator function and the
baseline YAML together — the `rebate` and `agi_surtax` parameters exist for
exactly this kind of generic hook.

## 6. The federal tax calculator

`src/calc/` implements the calculator as pure functions of
(tax unit attributes, law parameters). `do_taxes()` orchestrates:
`derive_vars()` → payroll (`calc_pr`: FICA/SECA, OASDI/HI, Additional
Medicare, employer/employee split) → the 1040 pass (`do_1040()`, run twice
when charitable above-the-line vs. itemized optimization applies) →
filer/expanded-income flags → `remit_taxes()` (withheld vs. non-withheld
timing).

`do_1040()` sequence — the model's 1040 in code order:

```
calc_kg          Schedule D: taxable capital gains (incl. basis inflation option)
calc_agi         AGI, above-the-line deductions, taxable SS (calc_ss), excess business loss
calc_std_ded     standard deduction
calc_item_ded    itemized deductions (medical, SALT, interest, charitable, casualty, misc)
calc_pe_ded      personal exemptions
calc_qbi_ded     §199A QBI deduction
calc_below_ded   below-the-line deductions (tips, overtime, senior)
calc_txbl_inc    standard-vs-itemized choice, taxable income
calc_tax         regular tax: ordinary brackets + preferred-rate buckets (incl. 1250/collectibles)
calc_alt_max     Alternative Maximum Tax cap (IRC §1A)
calc_amt         Alternative Minimum Tax
calc_cdctc … calc_eitc
                 credits in order: CDCTC, education, saver's, (caregiver: disabled),
                 CTC/ACTC/ODC, EITC
calc_rebate      generic per-person refundable credit (stimulus/UBI hook)
calc_wage_subsidy  individual-level wage subsidy hook
calc_niit        Net Investment Income Tax
calc_agi_surtax  generic AGI surtax hook
calc_liab        credit allocation (refundable/nonrefundable), refund, net liability
```

**MTR machinery** (`calc_mtrs()`): EMTRs are computed by perturb-and-recompute
on the full calculator. `"nextdollar"` adds $1 to the variable (correctly
propagating composite variables, e.g. `tips1` → tips → wages) and takes the
liability delta; `"extensive"` zeroes the variable and divides by its original
value (average rate on the whole amount). MTRs feed behavioral modules and the
published EMTR outputs; requesting them in the runscript is what makes them
available to modules.

## 7. Behavioral feedback

Behavioral modules (`config/scenarios/behavior/{type}/{name}.R`) implement
`do_{type}()` functions receiving the full tax-unit frame plus baseline and
static-counterfactual MTR frames, and returning the modified frame. They run
at the start of the conventional pass, so the conventional estimate embeds the
response. The helper `apply_mtr_elasticity()` (`src/sim/behavior.R`) covers
standard elasticity applications with four functional forms (`semi`, `arc`,
`netoftax`, `taxprice`); heterogeneous elasticities, probabilistic extensive-
margin responses (with `set.seed(globals$random_seed)`), and arbitrary logic
are all supported — modules are ordinary R. The behavioral-modules paper in
`docs/behavior_modules.pdf` develops the framework in full.

## 8. Outputs

Per scenario, under `{output_root}/{ID}/`:

```
{ID}/
├── static/                          # always
│   ├── detail/
│   │   ├── {year}.csv               # per-unit microdata incl. mtr_* columns
│   │   └── state/{year}.csv         # state mode + state_detail>=1: id × per-state liability
│   │       └── components/{year}.csv.gz  # state_detail=2: long (id, state) components
│   ├── totals/                      # payroll.csv, 1040.csv, 1040_by_agi.csv,
│   │   ...                          # receipts.csv, state.csv (state mode)
│   └── supplemental/
│       ├── tax_law.csv              # the parsed law actually used
│       ├── revenue_estimates.csv    # counterfactuals: deltas vs baseline
│       ├── distribution.csv         # counterfactuals, dist_years only
│       ├── horizontal.csv           # horizontal-equity ETR dispersion
│       ├── time_burden.csv          # compliance time burden
│       ├── state_rev_est.csv        # state mode, counterfactuals
│       ├── 1040.xlsx                # 1040 report
│       └── cbo_comparison.csv       # BASELINE ONLY: line-by-line vs CBO
└── conventional/                    # counterfactuals (copied from static if no behavior)
    └── (same tree, with its own supplemental/revenue_estimates.csv)
```

Distribution is a static concept and exists only under `static/`. The stacked
reports (`stacked_rev_est_*.csv`, `stacked_state_rev_est_*.csv`, stacked 1040
workbooks) land at the vintage root, above the scenario folders.
`delete_detail=1` purges the large detail files after post-processing.

## 9. Validation and testing

- **CBO comparison** (baseline-only, automatic): every baseline run writes a
  line-by-line comparison of the simulated 1040 build-up against CBO's
  published baseline detail (`resources/cbo/`).
- **Cross-model, federal**: `src/tests/test_taxsim.R` maintains a
  record-level crosswalk to NBER TAXSIM-35 (run locally via `usincometaxes`
  WASM). The crosswalk was substantially repaired in July 2026 (a dozen
  latent input bugs; QBI inputs now mapped). Known remaining federal-side
  divergences are cataloged with a review policy in
  `research/state_tax/cross_model/federal_divergences.md` —
  notably un-root-caused EITC amount disagreements and a p99 federal-AGI
  tail vs. TAXSIM.
- **Unit tests**: `src/tests/` — tax law parsing regressions, state
  form-worksheet cases, and behavioral-module tests (some execute
  automatically whenever the source tree is loaded).
- **State cross-model harness**: §10.4.

## 10. The state income tax module

*Status date: 2026-11-10, branch `state-gap-diagnostics`. Plan:
`research/state_tax/plan.md`; current status: `research/STATUS.md` and the
per-state tracker `research/state_tax/state_parameter_rollout.csv`. As of this
date all 51 jurisdictions are encoded and enabled (`states = all`), all 51 have
closed the cross-model check, production state weights are the default, and the
data gaps are registered in `research/state_tax/tax_data_gaps.csv` (decision
S43).*

### 10.1 Architecture

State taxes are a **strictly downstream, vectorized layer**: the federal
calculator runs once, state-blind, and each state's calculator then runs on
the federally-calculated units. Three structural commitments:

1. **Split state weights.** Each record's national weight is split across 53
   jurisdictions (50 states + DC modeled; PR and OA as no-tax buckets):
   `Σ_st w(i,st) = w_i`. National aggregates are therefore invariant to state
   mode *by construction* — acceptance-tested: with-state federal outputs are
   byte-identical to without-state.
2. **Parameter reuse.** State law lives in per-state YAML under
   `config/scenarios/tax_law/default/state/{baseline|reform}/{st}/`, parsed by the
   same machinery as federal law with `st_` prefixing, primary-source
   citations on every subparameter, and credit tables carried as attributes.
   Reform overlays work exactly like federal ones (`state_tax_law` runscript
   column).
3. **One-way federal → state in v1.** No SALT circularity, no federal↔state
   iteration (TAXSIM does three rounds). Pass-through entity taxes are not
   yet modeled on the state side; that work is section 3.2 of
   `research/state_tax/plan.md`.

State mode is switched on by three runscript columns: `states` (2-letter
codes or `all`; the baseline row must cover a superset of every
counterfactual's states — validated at parse time), `state_tax_law` (a reform
overlay directory), and `state_detail` (0/1/2).

Within each year, `run_one_year()` then does the following, after the federal
pass:

1. **Build state law** for that year from the per-state YAML.
2. **Validate federal conformity.** States that conform to the IRC as of a
   fixed date (CA, SC) are *guarded*: they are excluded from `states=all` and
   refuse federal-reform runs until frozen-federal-base bridge law is
   encoded.
3. **Build reference contexts** — for guarded-conformity situations, federal
   variables are recomputed under the frozen law the state actually couples
   to.
4. **Build the split weights** (§10.3).
5. In both the static and conventional passes, `get_state_totals()` loops
   every requested state through `do_state_taxes()` — the chain
   `calc_st_agi → st_ded → st_exempt → st_txbl → st_tax → st_credits →
   st_liab`, plus `st_special` for narrow regimes (WA capital-gains excise
   and WFTC; NH/TN interest-and-dividends taxes) — and aggregates each
   state's results with that state's weight column.

Outputs: `totals/state.csv`, `supplemental/state_rev_est.csv` (counterfactual
deltas vs. baseline), the optional compact per-year state detail matrix, and
stacked state revenue estimates at the vintage root.

### 10.2 What is encoded

All 51 jurisdictions have baseline configs: the 41 states with a broad income
tax plus DC, the narrow-tax states NH and TN, WA's excise+credit regime, and
six no-tax stubs (AK FL NV SD TX WY). Encodings run 2017-forward from forms and statutes, including structural
features like NY's tax-benefit recapture, CO's TABOR rate history, OH's
Business Income Deduction and ordered credit stack, and UT's taxpayer tax
credit. Each state's known modeling gaps are documented in
`research/state_tax/state_parameter_rollout.csv` (the tracker).

### 10.3 State weights — production fit, read through the interface

Since 2026-09-29 the dispatcher `build_state_weights(method = "interface")`
reads `state_weights_{year}.csv.gz` from the pinned **State-Weights**
interface, written by Tax-Data. Since 2026-10-24 the default vintage is the
Phase 4 P6 production fit (`2026102315_rebuild`, arm `C_10_warmB_pct`, fitted
2017-23, carried 2024-97, on Tax-Data `2026102315_rebuild`), replacing the
dry run (`dryrun_B_2022_2023`, fitted 2022-23, carried 2024-25). Full-sample
`states = all` baseline runs for TY2017-2025 exist on it (27 GB peak per year
task; federal totals byte-identical to a federal-only run), and
`research/state_tax/aggregate/README.md` compares them with published figures:
modeled liability summed over states is 0.97-1.02 times Census state tax
collections for TY2017-2022 and 1.06-1.09 for TY2023-2024, and NY, CA and CT
run 1.2-1.5 times their agencies' resident figures from TY2021 because the
pass-through entity tax credit is not modeled. These are diagnostics, not yet
revenue estimates. The bake-off that chose the original method concluded
2026-07-19
(`research/state_weights/state_weights_phase1_summary.md` has methods, results, and the TPC/OTA
comparison):

- Targets: 22 SOI Historic Table 2 series × AGI stub × state for filers
  (share-normalized to PUF national totals) + ACS cells for non-filers.
- Method: counts-backbone IPF prior → joint gradient fit (softmax
  parameterization with KL anchor — the Deville–Särndal exponential-tilting
  family; per-target IPF was *proven structurally unable* to satisfy ~21
  constraints per cell).
- Chosen configuration: anchor strength β=1e-4 with 3,000 cosine-annealed
  Adam steps — **95.3% of targets within 2% (MARD 0.43%)**, the best
  untargeted generalization, and healthy weight diagnostics. Looser anchors
  fit better on paper (96.9%) but degrade held-out geography and weight
  quality — rejected as overfitting.
- Pilot liability under candidate weights: IL within ~1% of external
  benchmarks; CO consistent once TABOR refunds are accounted for; NY
  overshoots even after the (large) PTET adjustment.

### 10.4 Cross-model validation — complete for all 51 jurisdictions

A record-level harness (code in `src/tests/state/cross_model/`, records in
`research/state_tax/cross_model/`) validates each state's calculator against
**TAXSIM-35 (2017–2020)** and **PolicyEngine US (2021–2025)** on stratified
samples of filers, with a federal-alignment "clean subset" filter, a
machine-readable known-differences list (with predicate-based exclusions), and
per-state markdown verdicts. Status (2026-10-22): **all 51 jurisdictions
pass** — at least 95% of clean records within $100 in every year of both
windows. Every remaining difference is a row of
`src/tests/state/cross_model/known_differences.csv`. Issues for the
maintainers of both external models are written up in
`research/state_tax/cross_model/external_model_issues.md` (not yet sent).

### 10.5 Open questions and needed improvements (flagged)

**Blocking state results being publishable:**

- [x] **Wire the decided weights into production** -- the writer is Tax-Data's
  `src/main_state_weights.R` (the `State-Weights` interface, every year
  2017-2097) and `build_state_weights(method = "interface")` reads it
  (2026-09-29). The production vintage `2026102315_rebuild` is the default
  since 2026-10-24.
- [x] **Per-year fits.** The production vintage is fitted for each of
  TY2017-2023; later years carry the TY2023 state shares.
- [x] **Cross-model triage** — all 51 jurisdictions clear the ≥95%
  clean-match bar (2026-10-22).
- [ ] **Aggregate validation.** A first comparison with Census collections and
  with NY, CA and CT agency tables exists
  (`research/state_tax/aggregate/README.md`); the gaps it locates, the
  pass-through entity tax first, are not yet closed.

**Known weaknesses in the weights (documented in the Phase 1 summary):**

- Untargeted geography is far from targeted quality (MARD ~22% held-out vs
  0.4% targeted); retirement income, social security, and business income
  geography are the weak dimensions — **demographic target expansion**
  (QWI sex×age, ACS marital×age; fetchers already built) is the ranked #1
  improvement.
- A 2.3% structural core of targets (thin PUF support × extreme HT2 shares,
  top AGI stubs) cannot be fit by any configuration — needs assembly-level
  pruning/reporting.
- Filing-propensity geography leaks into count targets (return-count errors
  correlate −0.6 with state EITC take-up); take-up stays an untargeted
  covariate, and a filing-rate covariate for the non-filer partition is the
  candidate fix.
- `kg_amt` and negative business income are excluded (sign-mixed);
  the dual-space maxent alternative would reclaim them.

**Concept and coverage gaps (by design in v1, need eventual resolution):**

- [ ] **Nonresident and cross-border liability** (NY nonresidents alone:
  ~$8bn/yr): residence-based weights cannot represent it; LODES
  origin-destination commuter matrices are the planned Phase 7 basis.
  Reciprocity agreements and other-state credits are in the same bucket.
- [ ] **PTET (pass-through entity tax) credits** are unmodeled — the main
  wedge in NY, CA and CT liability from TY2021. The proposal is
  `research/state_tax/ptet/ptet_proposal.md`, the state law table
  `research/state_tax/ptet/ptet_state_law.csv`, and the JCT 2024 federal
  targets are in
  `docs/papers/summaries/comey_gallagher_gorman_2025_salt_workarounds.md`.
- [ ] **SALT circularity / federal↔state iteration** (Phase 7) — currently
  one-way; matters most for itemizers near the standard/itemized margin.
- [ ] **Local income taxes** (NYC, Yonkers, MD counties, OH school districts):
  planned as a second-level weight split using SOI county data (plan §2.6).
- [x] **Fixed-date conformity bridges** (CA, SC, VA; decision S44,
  2026-10-13): every positive conformity group references the enacted
  federal baseline, so a federal-reform scenario does not flow into those
  states; the state YAMLs carry every departure from enacted law explicitly.
  Lagged adoption by annual conformers is not modeled.
- [ ] **State EITC take-up**: state credits currently assume full claiming
  among filers; fine for validation, a bias for revenue estimates.
- [ ] **Behavioral feedback is federal-only**: no migration responses, no
  state-MTR-driven behavior; state EMTRs are not yet computed.

**Process/infrastructure:**

- [ ] The cross-model harness's raw per-year files hold only the most recent
  run's state set — partial reruns silently strip other states' stage
  diagnostics from regenerated reports (manual merge required today).
- [x] `research/STATUS.md` is a short page of current facts (rewritten
  2026-11-10); the tracker CSV
  (`research/state_tax/state_parameter_rollout.csv`) is the source of truth
  for per-state status.
- [ ] Send the drafted TAXSIM (T-series) and PolicyEngine (P-series) issue
  reports upstream (`research/state_tax/cross_model/external_model_issues.md`).

### 10.6 Data gaps and supplemental inputs (2026-10-13)

Roughly 600 state provisions across 45 jurisdictions cannot be computed as
written because the Tax-Data file lacks an input (rent paid, tenure, pension
source, nontaxable household income, disability, dependent detail, ...). They
are registered one row per (state, provision) in
`research/state_tax/tax_data_gaps.csv`, with the nearest Tax-Data column and
its status, the current handling, and the **overlay variable** the provision
is encoded against; `research/state_tax/notes/state_data_imputation_plan.md`
keeps the prose rollup (14 items) and the ordered asks of Tax-Data. Under
decision S43 a data-blocked provision is encoded now against an optional data
column with a neutral default (`config/interfaces/supplemental_inputs_schema.yaml`;
`ensure_st_data()`) and switches on when a producer publishes the variable
through the **supplemental-inputs interface**
(`research/state_tax/supplemental_inputs_interface.md`): per-producer entries
in `interface_versions.yaml` under one file contract, a `supplemental_inputs`
entry in the economy leg's `states.yaml`, pins checked against the row's Tax-Data vintage, columns
joined only inside the per-state loop so federal output is untouched, and a
per-run coverage file. Affordability-Index (ACS records matched to Tax-Data
ids) is the first producer; Tax-Data absorbing a variable natively needs no
simulator change.

## 11. Known limitations and open questions — federal model and data

- **QBI/SSTB structure is imputed** and calibrated to 2018 aggregates by
  construction (§3); treat §199A restructuring reforms with caution.
- **Federal cross-model divergences** await review: EITC amount
  disagreements with TAXSIM are not root-caused; the federal AGI p99 tail
  (~+$14k vs TAXSIM) has untraced candidates (taxable SS, capital-loss
  limitation interplay). See
  `research/state_tax/cross_model/federal_divergences.md` — policy
  is document-then-condition-away for state validation, but someone should
  confirm none indicates a bug in our federal calculator.
- **PUF vintage**: the 2015 base is aged nine-plus years; distributional
  detail for post-2015 phenomena (gig income composition, post-TCJA
  itemization behavior) rests on imputation and aggregate calibration.
- **Caregiver credit** is implemented but disabled (hard-set to 0) in
  `do_1040()` pending design decisions.
- **Documentation debt**: the `docs/website/` R Markdown site is ~19 months
  stale (December 2024) and predates the QBI crosswalk work, recent runscript
  options, and the entire state module; `post_processing.Rmd` is a stub, and
  the user guide has an empty data-zip link. This document is the interim
  replacement; the website should either be regenerated from it or retired.
