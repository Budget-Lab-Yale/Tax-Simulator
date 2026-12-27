---
title: "Merging main, then porting the state module to Python"
role: notes
workstream: state_tax
status: open
updated: 2026-12-27
sot: research/state_tax/plan.md
supersedes: []
superseded_by: null
---

# Merging `main`, then porting the state module to Python

**Where this stands, 2026-12-27.** Part 1, the merge, is done and is pull request
141; both recommendations under "Choices" were adopted (decisions S49 and S50).
Of Part 2, stages 0 and 1 are done except the state weights: tax before credits
for Colorado, Illinois and New York matches R to the cent. That work is on the
local branch `state-tax-port` of `tax-simulator-gpu`, not pushed. Stage 2 is
under way. The questions for John Ricco at the end are still open.

The rest of this note is the plan as written on 2026-12-26, before the merge.
The conflict counts come from a simulated
merge (`git merge-tree`) of `origin/main` into `state-gap-diagnostics` at
`28e9e116d`. "The Python model" is the Budget Lab's `tax-simulator-gpu`
repository, a rewrite of Tax-Simulator in Python and JAX (a library that
compiles array code for processors and graphics cards and also computes
derivatives). It has no state income tax today.

## Recommendation

1. Merge `main` into the state branch first, on a separate branch.
2. Get the result into `main`, so there is one R version of state law.
3. Port the state calculator to the Python model, checked against the R version
   household by household. Start with one end-to-end slice, not all 51
   jurisdictions.

The merge comes first because `main` and the Python model share a
configuration layout: tax law under `tax_law/default` with reforms in
`tax_law/alternatives`, plus `economy` and `behavior` folders. Our branch
predates that layout. Once merged, the state law files should be readable by
both models with few changes. Porting first would mean moving them twice.

## Part 1. The merge

`main` has 345 commits we lack and we have 110 it lacks. Use a merge, not a
rebase: commit `1f39b771b` is cited elsewhere and must stay reachable.

### What conflicts

| Group | Size | How to resolve |
|---|---|---|
| New files in folders `main` moved | 49 files | Move state law to `config/scenarios/tax_law/default/state/{st}/` |
| Runscript schema, configuration parser, `src/sim/run.R`, `slurm_run.sh` | 15 conflict blocks | Take `main`'s structure and re-add our features (next table) |
| Federal calculators | 5 files | Take `main`'s, except where listed under "Choices" |
| State calculators | 3 files | Keep both sides: our tests of investment income with `main`'s rent and estate income measure |
| Tests, plan, `CLAUDE.md`, interface pins, one reform file | 8 files | Combine by hand |
| `src/misc/rng.R` | 1 file | See "Choices" |

Our features need a new home, because `main` allows exactly eight runscript
columns:

| Ours today | After the merge |
|---|---|
| `states`, `state_detail`, `state_weights_method` columns | `states.yaml` in an economy alternative (exists on `main`) |
| `state_detail: 2` (the household-by-state component file) | New allowed value for `detail` in `states.yaml` |
| `state_tax_law` column | A `state/` folder inside a tax law alternative (exists) |
| `dep.State-Weights.*` columns | `interfaces.yaml` in an economy alternative (exists) |
| `supplemental_inputs` column and producer pins (decision S43) | New entries in `states.yaml` and `interfaces.yaml` |
| Pass-through entity tax counterfactual runs (`ptet.mode`) | Rewritten test runscripts and tax law alternatives |

### Risks a clean merge would hide

- **Text that merges cleanly can still be wrong.** `main` now nets capital-loss
  carryovers once, before state rules run. A first search found no place where
  our branch also nets them, but the before-and-after run has to confirm it.
- **Data pins.** `main` pins State-Weights to a dry-run vintage. State runs must
  use the matching pair `2026102315_rebuild` for Tax-Data and State-Weights.
- **The multi-node pipeline.** `main` rewrote much of `src/slurm/`; we changed one
  line. It will merge without complaint, but the state and pass-through entity tax
  steps we added to `run.R` still have to be checked there.

### Choices

1. **Random draws.** We draw each household's random numbers from its record id
   (decision S23), so results do not shift when the number of records changes.
   `main` deliberately replaced this with one draw across all years' ids, joined
   by id, when the wealth work was merged on 2026-11-09. The two can be combined:
   keep `main`'s sample, and compute the numbers from the id.
   *Recommendation: combine them, and tell John Ricco, because it changes federal
   results slightly.*
2. **Earned income tax credit for married people filing separately.** From 2021
   the law allows it to a filer with a child who lives apart from the spouse. We
   assume the living-apart test is met. `main` requires a flag, `mfs_apart`, and
   treats it as "no" when the data lack it. *Recommendation: take `main`'s, then
   report what it changes in state credits that match the federal one.*

### Order of work and checks

1. New branch and worktree from `state-gap-diagnostics`. Before merging, save
   the parsed state law for every state, 2017 to 2030, and a real-data run.
2. Resolve in this order: file moves, configuration, federal, state, pipeline,
   tests and documents.
3. Checks, all required:
   - The four state suites pass, including the 786 worksheet cases, and so do
     `main`'s own tests.
   - Parsed state law is identical before and after.
   - A federal-only run matches `main`, apart from choice 1.
   - State totals before and after: every difference is traced to a named
     `main` change.
   - One year run through both `main.R` and the multi-node pipeline agrees.
   - The comparison with TAXSIM and PolicyEngine is repeated for a few states.
4. Open a pull request to `main`.

## Part 2. The Python port

### Why it is feasible

- The R calculator is already general: about 6,600 lines, driven by 657 scalar
  parameters and 23 parameter families, with no code for individual states.
  That suits a calculation applied to many states at once.
- Of 139 inputs the state code reads from outside itself, 108 exist in the
  Python model under the same name. The other 31 are in three groups:
  - "As if itemizing" deduction amounts and care-credit intermediates, which the
    federal calculator can export.
  - State liability itself, which the port computes.
  - Optional inputs, such as public pension income, that Tax-Data does not carry
    either. They stay at their defaults.
- The 786 worksheet cases can test both versions.

### What it buys

- All states, years and reforms in one run. The R model took about 24 minutes
  for four years on a 25 percent sample with one processor. The Python model's
  goal is ten federal scenarios over thirty years in about three minutes on a
  graphics card. How much state taxes add to that is unmeasured.
- Combined federal and state marginal rates, and so behavior that responds to
  state taxes.
- A replacement for the Python model's current approximation of pass-through
  entity taxes, which prorates reported state tax.

### Design

- **Code:** `src/taxmodel/taxes/state/`, one module per R file, so the two can be
  read side by side.
- **Law:** the same YAML files, compiled to arrays with an added state dimension.
  One copy should be authoritative, with an automatic check that the other
  matches.
- **Weights:** a household-by-state table of shares, added to the step that
  converts Tax-Data for Python.
- **Memory:** 221,831 households times 51 jurisdictions is 11.3 million cells,
  about 90 MB for each variable held. So compute one state (or a small batch) at a
  time and keep only weighted sums and the household totals that later steps need.
- **Compilation:** a separate compiled program from the federal one, so
  federal-only runs pay nothing.

### What will be hard

| Issue | Approach |
|---|---|
| Marginal rates come from derivatives. Some state rules jump: income cliffs, rounding to steps, lookup tables, the choice between two filing methods | Decide a rule for each. Compare with a one-dollar change in R, away from thresholds |
| The law compiler rejects some state patterns, such as indexing that stops and resumes (Montana), and allows at most 16 brackets | Extend the compiler for state files; leave the federal checks as they are |
| Pass-through entity taxes depend on the federal return and change it (decision S48) | Port last, after income taxes match |
| Two versions of 51 states' law drifting apart | Shared YAML and worksheet cases; stop adding new R mechanisms during the port |

### Stages

| Stage | Contents | Done when |
|---|---|---|
| 0. Foundations | Export the worksheet cases and R results on made-up households to files both languages read. Export the missing federal amounts | R passes from the exported cases |
| 1. One slice | Law compiler, weights, and the simplest path from income to tax for three states: Illinois (flat), Colorado (starts from federal taxable income), New York (graduated, with recapture) | Tax before credits matches R to the cent. Run time and memory for all states are measured |
| 2. Full base and tax | Income, deductions, exemptions and rates for every state; the separate-filing choice | Tax before credits matches R in every state and year |
| 3. Credits | Earned income, child, care, senior and household credits | All 786 cases pass, and real-data liability matches R |
| 4. Model integration | Reports, marginal rates, behavior | Totals match R under the same weights and draws |
| 5. Pass-through entity taxes | The election and the effect on the federal return | Matches R with `ptet.mode` on |

Stage 1 is the decision point. If the measured cost or the size of the compiled
program is unacceptable, little has been spent. Real-data comparisons stay on
the cluster; only made-up households go into either repository.

## Decisions needed

**From John Iselin**
1. Start the merge now, on a separate branch.
2. Accept the recommendations on random draws and the separate-filer credit.
3. After the merge, limit R work to law updates and bug fixes, with new
   mechanisms added in Python first.

**To settle with John Ricco, who leads the Python repository**
1. Whether state taxes belong in that repository, and who reviews them.
2. Which repository holds the authoritative law files. Suggested: Tax-Simulator
   until stage 4, the Python repository afterward.
3. Whether the federal calculator can export the "as if itemizing" amounts.
4. Whether id-based random draws are acceptable on `main`, and whether the Python
   model's draws should be loaded from R for comparison runs.
