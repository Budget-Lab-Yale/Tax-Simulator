---
title: "Pass-through entity taxes in Tax-Data and Tax-Simulator: methodology and proposal"
role: notes
workstream: state_tax
status: open
updated: 2026-12-12
sot: research/state_tax/plan.md
supersedes: []
superseded_by: null
---

# Pass-through entity taxes in Tax-Data and Tax-Simulator: methodology and proposal

For review by John Ricco and John Iselin. This document stands on its own. It
describes what pass-through entity taxes are, where they appear in the data we
use, how our models treat them today, and a proposal for treating them
consistently across Tax-Data and Tax-Simulator. The design of record for the
Tax-Simulator side is `research/state_tax/ptet/ptet_methodology.md` (decision
S48 in `research/decisions_log.md`). This document restates that design, adds
the Tax-Data side, and sets out a plan and the decisions the plan needs.

## Summary

A pass-through entity tax (PTET) is a state income tax that a partnership or S
corporation pays on its owners' shares of income. The business deducts the tax
on its federal return without limit, so the owners' state income tax is not
subject to the federal cap on the deduction for state and local taxes (SALT).
The state then gives the owners a credit or an exclusion on their own state
returns. In tax year 2024, 36 states had a PTET, and the staff of the Joint
Committee on Taxation (JCT) estimate that the taxes moved about $64 billion of
deductions off individual returns at a federal cost of about $18 billion.

An owner whose business elects reports less pass-through income and less
itemized state income tax on the federal return. The federal return shows
neither the election nor the amount of the PTET. The published IRS statistics
that our tax data are fit to are totals of those reported amounts. So where a
file is fit to those statistics, its pass-through income already reflects
PTETs, but the file does not say which owners elected or in which states.

Our models do not treat the files that way today. Tax-Simulator subtracts an
approximation of the PTET from every baseline file before it computes federal
tax, in every state and in every year including 2017. The calculator inside the
new Tax-Data pipeline does the same when it fits each year's file to IRS
totals. The state calculator has no PTET in its default setting, and modeled
resident liability in New York, California and Connecticut runs 1.2 to 1.5
times the state agencies' figures from tax year 2021.

We propose three things.

- **The federal baseline is the file as reported.** Neither calculator adjusts
  pass-through income or SALT for PTETs in a baseline run, and Tax-Data makes no
  PTET adjustment to the file.
- **A separate PTET module assigns elections and computes the tax by state.**
  For each record and each state it is weighted to, the module decides whether
  the owner's business elected, computes the PTET, and applies the state's
  add-back and its credit or exclusion. The PTET is reported as state revenue
  alongside the individual income tax.
- **The federal return changes only when a PTET changes.** A reform that
  changes who elects, or the amount of the tax or the credit – a state
  repealing its PTET, or a change in the federal cap – moves reported income
  and itemized state tax for those owners, and federal and state tax are
  recomputed for them.

Much of the Tax-Simulator side is built behind a switch (`ptet.mode`) that
defaults to today's method, so no result has changed. Section 4.6 gives the
remaining steps, with an owner and a test for each. Section 4.7 lists the
decisions we need from the two of us.

The evidence for the first proposal is strongest for the rebuild's files for
2015 to 2023, where pass-through income is fit directly to IRS totals by income
group. It is weaker for itemized state tax before the cap, which no file is fit
to, and for projected years. Section 2 says where, and step 1 of the plan
checks it.

## 1. What pass-through entity taxes are

### The SALT cap and the entity-level deduction

For tax years 2018 through 2024, individuals who itemized could deduct at most
$10,000 of state and local taxes. The 2025 reconciliation act (P.L. 119-21)
raised the cap to $40,000 for 2025 and $40,400 for 2026, with increases of 1
percent a year through 2029. The higher cap is reduced by 30 percent of
modified adjusted gross income above a threshold – $500,000 in 2025, $505,000
in 2026, and 1 percent more each year through 2029 – but not below $10,000. The
cap returns to $10,000 in 2030. Each of these amounts is halved for married
people filing separately.

The cap applies to taxes an individual pays. It does not apply to taxes a
business pays and deducts in computing its income. Partnerships and S
corporations do not pay federal income tax themselves – their income passes
through to the owners' returns – so historically the state income tax on that
income was paid by the owners and fell under the cap. A PTET moves the state
tax to the business. In Notice 2020-75, the IRS said that state income taxes
imposed on and paid by a partnership or S corporation are deductible by the
business in computing its ordinary income, and are not counted against any
owner's SALT cap.

### How states make owners whole

A state that taxed the business and then taxed the owners again on the same
income would be double taxing it. States avoid this in one of two ways.

- **Credit.** The owner reports the income on the state return and claims a
  credit for their share of the PTET. Most states do this, and in most of them
  the credit is 100 percent of the owner's share. The exceptions in our law
  table are Connecticut (93.01 percent in 2018 and 87.5 percent from 2019),
  Massachusetts (90 percent), Rhode Island (90 percent from 2025), Maine (90
  percent, from 2026) and Iowa (100 percent less the top individual rate, 91
  to 96 percent). Many credit states also require the owner to add the
  business's deduction back to state income, so that the state taxes income
  before the PTET.
- **Exclusion.** The owner leaves the income on which the business paid out of
  state taxable income. Arkansas, Georgia, Louisiana, North Carolina, Oklahoma,
  South Carolina and Wisconsin do this. New Mexico did in 2022 and has given a
  credit since 2023.

Our law table (`research/state_tax/ptet/ptet_state_law.csv`, with sources in
`research/state_tax/ptet/ptet_state_law.md`) covers the 41 states with a broad
income tax and the District of Columbia for 2018 to 2030. The number of states
with a PTET in effect is 4 in 2018, 9 in 2020, 19 in 2021, 34 in 2022, 36 in
2023 through 2025, 37 in 2026 and 2027, and 35 from 2028, when the Minnesota
and Oregon taxes end under current law. In nearly every state the tax is an
annual election by the business. Connecticut's was mandatory from 2018 through
2023.

### Who gains, and how much

The federal gain to an owner is approximately the owner's federal marginal
rate times the state tax that the cap would otherwise have disallowed. Setting
aside other parts of the return, an owner who would be at the cap with or
without the election, or who takes the standard deduction either way, gains on
the whole PTET. An itemizer with room left under the cap gains less. The state
neither gains nor loses when three things hold: the add-back leaves the
owner's state tax before credits unchanged, the credit is 100 percent, and the
owner can use all of the credit or have it refunded. The PTET the state
collects from the business then equals the credit it gives the owner.

**Example.** An owner in New York has $1,122,334 of S-corporation income before
any PTET in 2024 and would be at the $10,000 cap either way. The example
applies New York's top entity rate of 10.9 percent to the owner's whole share,
as the model does. New York's actual entity schedule is graduated on the
business's income, from 6.85 percent, so the tax on a small business would be
lower. `I` is the owner's New York individual income tax before the credit.

| | No election | Election |
|------|---|------|
| PTET paid by the business | $0 | $122,334 |
| Pass-through income on the federal return | $1,122,334 | $1,000,000 |
| New York individual tax paid by the owner | `I` | `I` less a refundable credit of $122,334 |
| New York revenue from the business and the owner | `I` | `I` |
| Federal tax at a 37 percent rate | | about $45,000 lower |

The federal figure ignores the deduction for qualified business income (QBI).
Where the income qualifies in full for that 20 percent deduction, taxable
income falls by 80 percent of the PTET and the federal gain is about $36,000.

The staff of the JCT (Comey, Gallagher and Gorman 2025) estimate that in tax
year 2024 PTETs raised business deductions for taxes by $69.8 billion, of which
$64.0 billion benefited individuals – $30.9 billion through S corporations and
$33.1 billion through partnerships, the latter under an assumption that 85
percent of partnership PTET benefits individuals. They put the federal cost at
$18.1 billion, with a range of $13.1 billion to $19.7 billion across that
assumption, and find that about 80 percent of the cost goes to the top 1
percent of the income distribution.

## 2. Where they show up in the tax data

### On federal returns

A PTET changes several lines on federal returns. None of them identifies the
tax.

| Where | What changes for an electing owner | Is the PTET visible? |
|----|--------|-----|
| The business's return | The deduction for taxes and licenses (Form 1065 line 14, Form 1120-S line 12) is higher by the PTET | No. It is combined with every other tax the business deducts |
| The owner's Schedule K-1 and Schedule E | Ordinary business income (K-1 box 1, then Schedule E) is lower by the owner's share of the PTET, and so are adjusted gross income (AGI) and qualified business income | No |
| A partner's self-employment earnings | Generally lower where the partner's share is subject to self-employment tax. S-corporation shareholders are not affected | No |
| The owner's Schedule A | State income tax paid by the owner (line 5a, before the cap is applied on line 5e) is lower by the state tax the PTET replaced | No |

There is no line on the individual return for the election, the PTET or the
state credit. A refund of a PTET credit can also be taxable income in the next
year; we do not model that. The JCT estimate comes from business returns: it
compares the taxes-and-licenses deduction of pass-through businesses with that
of C corporations, in states with and without a PTET, before and after
enactment.

### On state returns and in state statistics

The election and the amounts are visible to the states. An owner in a credit
state claims the credit on the state return and, where required, adds back the
business's deduction. Some states publish totals. New York reports $12.44
billion of PTET credits claimed by full-year residents for tax year 2024. Most
other published figures are fiscal-year collections of the entity tax
(`research/state_tax/ptet/ptet_proposal.md`, section 3, lists them). State
individual income tax statistics are net of the credit, and the entity tax is
collected separately, so comparing modeled individual income tax with a state's
total collections requires knowing where the state counts the entity tax.

### In the published IRS statistics

The IRS Statistics of Income (SOI) tables that our files are fit to are totals
of what individuals reported. Partnership and S-corporation income by AGI class
(Table 1.4) is net of PTETs for owners whose businesses elected. The deduction
for state and local taxes (Table 2.1, and by state in Historical Table 2) is
lower where PTETs replaced owners' state tax, though for owners at the cap the
deduction as limited does not change. From 2021 these tables carry the effect
of PTETs in volume, in the income classes and states where owners elected.

### In our files

**Production Tax-Data (branch `main`).** Records are 2017 Public Use File
returns, from before any state had a PTET, aged to later years. Pass-through
income grows with SOI average reported income for 2018 and 2019, and from 2020
with CBO's projection of pass-through income on individual returns
(`resources/cbo_1040.csv`, `src/project_puf.R`), then with macroeconomic
series. Each factor is national. To the extent CBO's series follows reported
income, the total is net of PTETs, but the reduction is spread evenly over
owners who did and did not elect, in every state. We have not checked CBO's
series against reported amounts, and earlier notes that describe the growth as
SOI Table 1.4 throughout are wrong on that point.

**The rebuild (branch `rebuild-joint-model`), 2015 to 2023.** Records are
generated, and each year is reweighted to that year's SOI tables. Partnership
and S-corporation net income and net loss are targets by AGI group, with
separate groups above $1 million, and the two are targeted separately from
2021. So
pass-through income in these files is a reported amount, and the reduction from
PTETs sits in the income groups where SOI shows it, up to the fit's residuals.
Itemized state tax is different. The target is the deduction after the cap, as
the calculator computes it. No target holds state income or sales tax before
the cap (`salt_inc_sales`), so from 2018 that column is modeled.

**The rebuild, 2024 and later.** The 2024 file is the 2023 file with dollar
amounts grown and weights refit, using CBO's projections and the IRS's
November filing-season table by AGI group. Later years are grown and reweighted
from the 2024 file. All parts of partnership and S-corporation income grow by
one common business factor. The last year fit to complete SOI tables is 2023.

**State weights.** Records carry no state. The state weights split each record
across states to match Historical Table 2. In the rebuild, the dollar amounts
of partnership and S-corporation income and of income or sales tax paid are not
state targets: with them the joint solve does not converge
(`pipeline/reweight/state_targets.py`). The state target for taxes is the
deduction as claimed. An earlier calculation for the note to John Ricco put 73
percent of 2024 S-corporation income and 78 percent of partnership income in
states with a PTET under the production weights. The JCT's figures are 71.7
and 61.5 percent, from 2022 business returns classified by 2024 law. The two
measure different things – where owners live and where businesses file – and
our calculation is not archived, so step 3 of the plan reproduces it.

**Columns.** The Tax-Simulator file carries partnership and S-corporation
income in active, passive, loss and section 179 pieces, the flags for
specified service businesses (`sstb_part`, `sstb_scorp`), and itemized state
income or sales tax (`salt_inc_sales`) apart from property taxes. It carries no
PTET amount and no election flag.

### What this means for the models

| File and years | Pass-through income | State income tax before the cap |
|----|-----|-----|
| Rebuild, 2015–2023 | Reported, by AGI group | Modeled; only the capped deduction is fit |
| Rebuild, 2024 and later | The 2023 pattern, grown by one factor | Modeled |
| Production `main` | Reported in total if CBO's series is; spread evenly across owners | Grown from 2017 |

Where pass-through income is fit to SOI, the file holds federal income as the
federal government observes it. Two things are missing from every file: income
before the PTET, and which owners elected in which states. Both have to be
modeled, and both matter only for state taxes and for reforms that change a
PTET. State income tax before the cap matters when a reform changes the cap.
No file is fit to it, and that is a limit of the data and not of this proposal.

## 3. How we model them today

### Tax-Simulator, federal: a share of itemized SALT becomes a business loss

`do_salt_workaround_baseline()` (`src/calc/do_taxes.R`, added December 2023)
runs on baseline data before the federal calculation.

- It splits each record's state income or sales tax (`salt_inc_sales`) by the
  shares of net partnership and S-corporation income in the record's gross
  income. It does not test whether the record itemizes.
- Each record's random draw is compared with a probability, 75 percent for
  specified service businesses and for others
  (`item.salt_workaround_allowed_sstb` and `_non_sstb`). A separate switch
  turns partnerships off.
- For participants, the amount leaves `salt_inc_sales` and is added to
  partnership or S-corporation active losses. Pass-through income falls and
  the amount no longer counts against the cap.
- The function is on whenever the SALT cap or the alternative minimum tax
  exemption is finite, which is every year.

On Tax-Data vintage `2026102315_rebuild` at full sample
(`research/state_tax/ptet/01_quantify_workaround.R`):

| Tax year | SALT moved ($ billion) | Federal cost ($ billion) |
|---|---|---|
| 2017 | 36.1 | 3.2 |
| 2018 | 37.7 | 11.1 |
| 2020 | 39.3 | 11.7 |
| 2021 | 48.2 | 14.7 |
| 2022 | 53.2 | 16.2 |
| 2024 | 51.8 | 15.8 |
| 2025 | 53.0 | 15.1 |

The 2024 total is 81 percent of the JCT's $64.0 billion and the cost is 87
percent of its $18.1 billion. The function has four problems.

- **It subtracts something the file already reflects.** Where the file's
  pass-through income is a reported amount (section 2), the function lowers it
  a second time.
- **Timing.** It moves $36 billion in 2017, when no state had a PTET, and about
  $38 billion a year in 2018 to 2020, when four to nine states did.
- **Geography.** About 11 percent of the 2024 amount is in states with no PTET
  or no income tax under the state weights, including $1.7 billion in Florida.
- **No response.** Participation is a fixed draw. It does not respond to the
  size of the cap or to state PTET law. It changes only when a scenario changes
  the participation parameters, or removes both the cap and the alternative
  minimum tax exemption.

### Tax-Simulator, state: nothing by default

In the default setting the state calculator has no PTET add-back, credit or
exclusion. The federal adjustment also runs before the state calculation, so
state AGI starts from pass-through income that the function has already
lowered. For a participating owner in a credit state there are two errors with
opposite signs. The missing credit raises modeled individual liability by
about the PTET. The missing add-back and the function's extra subtraction
lower it by the state tax on those amounts. The first is much larger.

Modeled liability of New York full-year residents is 1.08 to 1.17 times the
state's figure before 2021 and 1.36 to 1.49 times from 2021, when the credit
arrives. From 2021 to 2024, about two-thirds to three-quarters of that gap is
above $2 million of state AGI. In 2024 the gap is $18.8 billion, of which $2.3
billion is in tax before credits and the rest in credits
(`research/state_tax/aggregate/results/agency_ratio_sw_states_nfgate.csv`).

### Tax-Data: no adjustment to the file, but the same function in the fit

Neither Tax-Data pipeline adjusts the file for PTETs. The rebuild does use a
tax calculator when it fits each year: taxable income, income tax before
credits, the QBI deduction and the itemized deductions are computed by
`tax-simulator-gpu` at a pinned commit and matched to SOI
(`research/rebuild/TARGETS.md`, "Calculator targets"). That calculator has a
function of the same kind (`apply_salt_workaround` in
`src/taxmodel/frame/steps_jax.py`, reading the same parameters and the same
draw; we have not compared the two implementations line by line). So each past
year's weights are chosen with pass-through income lowered a second time for
participating records. The rebuild's own report separates the gap between the
calculator's AGI and the file's AGI into parts, one of which is this function
(`pipeline/output/report_calculator.py`), and its roadmap lists the question as
open: "whether the calculator's pass-through entity tax workaround subtracts
taxes SOI's partnership and S corporation income is already net of."

### What is built behind the switch

`ptet.mode` in `config/scenarios/tax_law/baseline/ptet.yaml` selects the
method. The default, 0, is everything described above. Under 1:

- the federal baseline takes no adjustment (`calc_ptet()`, `src/calc/ptet.R`);
- the state calculator assigns elections and applies each state's add-back,
  credit or exclusion (`calc_st_ptet()`, `src/calc/state/st_ptet.R`), reading
  PTET law for 42 jurisdictions from
  `config/scenarios/tax_law_state/baseline/{st}/ptet.yaml`;
- state totals include the PTET and the owner credit (`st_ptet` and
  `st_ptet_credit` in `src/data/post_processing/summary_stats.R`);
- in a counterfactual run with state taxes on, records whose election, PTET
  rate or credit share changes have their reported income and SALT moved and
  their federal tax recomputed (`do_taxes_ptet()`), in up to 12 groups of
  states.

Not built: the take-up parameters are not calibrated; runs without state taxes
cannot change a PTET in a counterfactual; the baseline does not change
elections over the projection years; and the module does not read the flag for
a mandatory PTET, so Connecticut's 2018 to 2023 tax is treated as elective.

## 4. Proposal

### 4.1 Three principles

1. **Federal income is what the federal government observes.** The file's
   pass-through income is a reported amount. The federal baseline is the file,
   in Tax-Data's calculator and in Tax-Simulator.
2. **PTETs are modeled in one module, at the state level.** The module assigns
   elections, computes each record's PTET in each state, and gives the state
   calculator the add-back and the credit or exclusion. Nothing else in either
   model computes a PTET.
3. **The two sides interact through the PTET.** A change in state or federal
   law that changes an owner's election, the amount of the PTET or the state's
   relief changes what the owner reports federally. The models recompute
   federal and state tax for those owners and for no one else.

### 4.2 The federal baseline: the file as reported

**Tax-Simulator.** `do_salt_workaround_baseline()` is turned off. On the
vintage in use today, baseline federal revenue rises by what the function
costs: $3.2 billion in 2017 and $11 billion to $16 billion a year from 2018
(section 3). The federal cost of PTETs stops being an amount subtracted inside
the baseline. It becomes the difference between the baseline and a
counterfactual in which no state has a PTET.

**Tax-Data.** The rebuild's calculator turns its function off, and the past
years are fit again. The file itself gets no PTET adjustment: no gross-up to
income before the PTET and no election flag. Elections depend on state law and
on the scenario, so they belong in the simulator.

**The two changes are made together.** The rebuild's weights are chosen so
that the calculator's taxable income and tax match SOI. If the fit and the
simulation treat PTETs differently, the simulated baseline will not reproduce
those totals. So Tax-Data publishes a vintage fit with the function off, and
Tax-Simulator changes its default on that vintage. The release reports two
effects separately: turning the function off on a fixed file, and refitting
the weights.

**What Tax-Data publishes for the simulator.** The last year fit to observed
returns for pass-through income (2023 for complete tables), and what
pass-through income and itemized state tax grow on in later years. Section 4.4
uses both.

### 4.3 The PTET module

The module takes a federal calculation of the file, the state weights, and
each state's PTET law. For each record, each state the record is weighted to,
and each type of business (partnership, S corporation), it returns whether the
business elected, the PTET, and the state's add-back, credit or exclusion.

**Income before the PTET.** A record is split across several states, and it
cannot have both the same reported income and the same income before the PTET
in all of them. The module holds reported income `Y_r` fixed, because that is
what the file contains. For each type of business, with `rate` the state's top
PTET rate for the year (zero where no PTET is in effect):

```
PTET if elected[r, s] = rate[s] / (1 - rate[s]) x max(0, Y_r)
PTET[r, s]            = elect[r, s] x PTET if elected[r, s]
Y_t[r, s]             = Y_r + PTET[r, s]
```

A record with zero or negative net income of a type does not elect for that
type. A record reporting $1,000,000 of S-corporation income that is weighted
to New York and Texas has income before the PTET of $1,122,334 in its New York
share if it elects there, and $1,000,000 in its Texas share. Its federal return
is the same in both.

**Elections.** The module computes one federal gain per record and state, over
both types of business together:

```
gain[r, s] = mtr[r] x (P - min(relief_share[s] x P, room under the cap[r]))
P          = PTET if elected, partnership + S corporation
```

`relief_share x P` is the state tax the owner would pay directly without the
election: the credit share in a credit state, and all of the PTET in an
exclusion state, which approximates the state tax on the excluded income.
`mtr` is the owner's ordinary bracket rate, and room under the cap is zero for
an owner at the cap or taking the standard deduction. Each type of business
then elects if the gain exceeds a threshold and the record's random draw falls
below the take-up rate for that type. The draw is the record's existing one,
so it is the same in every scenario. Because the rule depends on the gain, the
path of the federal cap and any reform to it change elections with no new
parameters.

The gain is an approximation. It ignores the QBI deduction and the alternative
minimum tax, assumes an owner taking the standard deduction keeps taking it,
and does not count the state tax an election costs where the credit is below
100 percent. Decision 5 in section 4.7 covers these.

**State treatment.** State AGI starts from federal AGI, which is net of the
PTET. Where the record elects in a state, the state calculator:

1. adds the PTET back, if the state requires it;
2. applies the credit (`credit_share x PTET`, refundable or limited to tax as
   the state provides) or the exclusion;
3. records the PTET as state revenue from the business, separate from
   individual income tax.

**Outputs.** For each state and year: PTET collected, owner credits, and
individual income tax net of the credit, which the totals already carry, plus
a combined measure, PTET plus net individual income tax. The combined measure
is the one to compare with a state's total collections. Net individual income
tax alone is the one to compare with a state agency's liability tables.

**Calibration and validation.** Two take-up rates, one for S corporations and
one for partnerships, are set so that elected PTET in tax year 2024 matches the
JCT's $30.9 billion and $33.1 billion. The module is then compared, without
tuning, with:

| Check | Published | Model today |
|-------|----|----|
| Federal cost in 2024: no PTET in any state, against the baseline | $18.1 billion (range $13.1–19.7 billion) | $15.8 billion (old method) |
| Share of that cost in the top 1 percent | about 80 percent | 84 percent (old method) |
| New York PTET credits, full-year residents, 2024 | $12.44 billion | none |
| Modeled resident liability over agency figures, New York, California, Connecticut | | 1.36–1.49, 1.31, 1.20–1.30 |

These are benchmarks, not pass-or-fail tests. We expect the state ratios to
fall toward the ratios for tax before credits. New York's was 1.03 in 2024.

### 4.4 Interactions

**A state changes its PTET.** Suppose New York repeals its PTET from 2027. The
scenario sets `available: 0` in New York's PTET law. For each record's New York
share:

- The election ends. Reported pass-through income rises from `Y_r` to
  `Y_t[r, NY]`, that is, by the PTET.
- The owner now pays New York tax on that income directly. Itemized state
  income tax rises by the change in what the owner pays. The module
  approximates that change by the credit the owner used to receive (and in an
  exclusion state by the whole PTET). The federal SALT cap limits how much of
  it is deductible.
- Federal tax is recomputed for the New York share of the record. Federal
  revenue rises.
- New York stops collecting the PTET and stops giving the credit. New York's
  credit is 100 percent and refundable and the state requires the add-back, so
  the two offset and New York's total revenue is unchanged.
- Records with no weight in New York, and the Texas share of a record weighted
  to both, are unchanged.

For the owner in the section 1 example, reported income rises by $122,334,
deductible SALT does not change because the owner is at the cap, and federal
tax rises by about $45,000 (about $36,000 with a full QBI deduction). New York
collects $122,334 less in PTET and $122,334 more in individual income tax.

The same steps apply when a state changes its rate or its credit share, or
enacts a PTET. A record that starts electing reports income lower by the PTET
and itemized state tax lower by the state relief. In a state without a full,
usable credit or without the add-back, total state revenue does change, and
the module computes the difference.

**Federal law changes the incentive.** A reform that removes the cap removes
the gain for owners who can deduct the state tax they would pay directly. Those
owners stop electing, their reported income and itemized state tax rise, and
the state collects individual income tax where it collected the PTET. Under
the current rule, owners taking the standard deduction keep electing: in a
test with no cap, about $1.1 billion of New York's PTET remains. Owners in
states with a credit below 100 percent also keep electing, although the
election now costs them state tax. A reform that disallows the business-level
deduction is handled the same way.

**Projection years.** The file reflects actual elections only through the last
year fit to observed returns. Later years carry that year's pattern forward
while the incentive changes: the cap is $40,000 from 2025 and $10,000 from
2030, and Minnesota's and Oregon's PTETs end after 2027. The baseline handles
this as follows.

- Elections are computed once under the law of a reference year (2023, or 2024
  if we treat the filing-season data as observed; decision 9) and held as the
  reference.
- In each later year, elections are computed under that year's law. Where a
  record's election, PTET or relief differs from the reference, reported
  income and SALT move, as for a reform.
- The adjustment is applied once, to the year's file as Tax-Data wrote it. It
  is right only if Tax-Data's growth series for pass-through income and state
  tax do not already include the response to the new cap (decision 7).
- The same adjustment applies in runs with and without state taxes.

**How the federal recalculation works.** A record whose PTET changes in some
states now has a different federal return in those states than in the others.
For those records only, federal tax is computed once per group of states with
a similar change (up to 12 groups a year) and combined with the record's state
weights. Records with no change keep one federal calculation.

**Runs without state taxes.** Most production runs are federal only, and they
need the same baseline adjustment in projection years and the same responses
to reforms. There are two ways to provide them.

- *Option A: run the module in every run.* A federal-only run reads the state
  weights and the states' PTET law and runs the same module. It does not run
  the rest of the state calculator. One method serves every run, and a reform
  needs nothing prepared in advance. Federal-only runs gain a dependency on the
  state weights and some run time.
- *Option B: a national series.* A run with state taxes on produces, by year
  and type of business, a national PTET rate and election share, stored with
  federal law. Federal-only runs use it. This is the design in the current
  plan. A national average loses the relation between elections and income,
  room under the cap and state, and each reform that changes the incentive
  needs its own series.

Decision 3 chooses between them. We recommend option A.

### 4.5 What the proposal does not do

- **Where the business operates.** The file does not say where a partnership or
  S corporation operates, so the module taxes each owner in the owner's state
  of residence. PTET paid to another state, the resident credit for it,
  nonresident owners and composite returns are not modeled. This may be part
  of why partnership income in PTET states looks high (section 2); we have not
  measured it.
- **The business itself.** Each record has one net amount per type of
  business, so several businesses, some with losses, are netted before the
  PTET is computed. Trusts and estates as owners and tiered partnerships are
  not distinguished.
- **Graduated entity schedules.** New York and four other states tax the
  business on a graduated schedule. The schedule applies to the business's
  income, which the file does not carry, so the module uses the top rate.
- **Mandatory and local entity taxes.** Connecticut's mandatory years are
  treated as elective until the module reads the flag (step 2). New York City's
  PTET is recorded in the parameters and not applied.
- **Take-up.** Take-up is one rate per type of business. It does not vary by
  state or by the year since enactment.
- **Timing of credits.** A nonrefundable credit that exceeds tax is lost in the
  model. Carryforwards, and the federal tax on a refunded credit, are not
  modeled.
- **Self-employment tax.** When an election changes, the module moves income
  tax amounts. It does not move partners' self-employment earnings.
- **State income tax before the cap.** No file is fit to it after 2017
  (section 2). Reforms to the cap depend on it with or without this proposal.
- **Production Tax-Data on the aged 2017 file.** The proposal runs on it, but
  the reduction in pass-through income stays spread over owners who did not
  elect.
- **Income measures in distribution tables.** Tables rank records by expanded
  income, which is built from reported pass-through income. An electing owner's
  income before the PTET is higher. We do not propose changing the measure.

### 4.6 Plan

Steps 1 to 8 produce test results only. Step 9 is the release.

| # | Step | Owner | Test |
|-|----------|----|----------|
| 1 | **Check the premise on the rebuild.** (a) Confirm from the target definitions that the file's partnership and S-corporation income is fit to SOI Table 1.4 as reported, and report the fit's residuals for those cells in 2021 and 2023. (b) On the finished 2023 file at fixed weights, run the calculator with the function on and off, and compare its pass-through income and AGI with SOI by AGI group. (c) Refit 2021 and 2023 with the function off | John Ricco | (a) and (b): with the function off, the calculator's pass-through income and AGI match SOI to within the residuals in (a), and with it on they are lower by the amount the function moves. (c): the calculator targets for taxable income, income tax before credits and the QBI deduction are met with residuals and an effective sample size no worse than today's fit. Taxable income and tax at fixed weights are not a test, because today's weights were chosen with the function on |
| 2 | **Settle the election rule and the partnership share** (decisions 5 and 8), and make the module read the mandatory flag | John Iselin | Worksheet cases pass for each rule that changes, including a Connecticut record in 2022 |
| 3 | **Calibrate** the two take-up rates to the JCT's 2024 amounts on the pinned vintage, and reproduce the shares of pass-through income in PTET states | John Iselin | Elected PTET within 1 percent of $30.9 billion and $33.1 billion. If a target cannot be reached at 100 percent take-up, report the shortfall |
| 4 | **Compare the state side with published figures** | John Iselin | Reported, not pass or fail: New York credits against $12.44 billion; the New York, California and Connecticut ratios before and after; Massachusetts collections. Pass or fail: state totals in states with no PTET are unchanged |
| 5 | **Add the combined state revenue measure** | John Iselin | In a no-PTET counterfactual, the combined measure is unchanged in states with the add-back and a 100 percent refundable credit |
| 6 | **Runs without state taxes** (decision 3), and the cost of the state-group calculation | John Iselin | A federal-only run of a cap repeal and of a no-PTET reform matches the run with state taxes on: exactly under option A, within a tolerance we set under option B. Run time and memory measured at 12 groups and at one group per distinct change |
| 7 | **Projection years in the baseline** | John Iselin, with the reference year and growth series from John Ricco | No record moves in the reference year or earlier. Cases run for 2025 (the higher cap), 2028 (Minnesota and Oregon end) and 2030 (the cap returns to $10,000). Federal-only and state runs give the same federal baseline |
| 8 | **Acceptance scenarios**, added to `config/runscripts/tests/ptet_counterfactual.csv`, which has the first and last today: a reform identical to the baseline; no PTET in any state; New York repeals its PTET; the federal cap is removed | John Iselin | Exact: the identical reform changes no election; the New York repeal changes federal tax only for records weighted to New York and leaves New York's combined revenue unchanged. Benchmarks: no PTET costs about $18.1 billion in 2024 with about 80 percent in the top 1 percent. Local and Slurm runs agree |
| 9 | **Release.** Tax-Data fits a vintage with the function off in the pinned calculator; Tax-Simulator sets `ptet.mode` to 1 on that vintage | Both: John Ricco the calculator commit and the vintage, John Iselin the simulator default | The federal baseline is compared with SOI and with CBO receipts before and after, with the effect of the function and the effect of the refit shown separately. Scenarios that set `item.salt_workaround_allowed_*` still parse and still turn elections off |
| 10 | **Retire** `do_salt_workaround_baseline()`, `apply_salt_workaround` and the parameters nothing reads | Both | Scenarios parse |

Step 1 can run now and does not depend on the others, but the calibration in
step 3 is repeated on the vintage that step 9 releases. Steps 3 to 5 need only
what is built, once step 2 is settled. Steps 6 and 7 are new work in
Tax-Simulator.

### 4.7 Decisions

1. **The premise (John Ricco).** Do you agree that the rebuild's partnership
   and S-corporation income is a reported amount in 2015 to 2023, and that
   neither calculator should lower it again? Step 1 is the check.
2. **Timing of the Tax-Data change (John Ricco).** When can a vintage be fit
   with the function off, and does anything else in the rebuild depend on the
   function being on?
3. **Runs without state taxes (both).** Option A or option B in section 4.4.
   We recommend A. It replaces the national series in the current plan.
4. **When the default changes (both).** The plan changes it at step 9, after
   federal-only runs and projection years work. The alternative is to change
   it after step 5 for runs with state taxes only. We recommend the plan as
   written unless the state results are needed sooner.
5. **The election rule (John Iselin, before calibration).** Whether the gain is
   net of the state tax an election costs where the credit is below 100
   percent (recommended), whether it is net of the QBI deduction, and whether
   an owner taking the standard deduction is assumed to keep taking it.
6. **Pass-through income by state (John Ricco).** The joint solve does not
   converge with partnership and S-corporation income as a state target. Is
   there a weaker target that would – a share of income in a few large states,
   say – or do we accept the current split?
7. **Projected income and state tax (John Ricco).** What do the common
   business factor and the growth of `salt_inc_sales` follow after 2024? If
   either anticipates the response to the $40,000 cap, step 7 would count that
   response twice.
8. **The partnership share (both, before calibration).** The JCT's 85 percent
   applies to the $33.1 billion target. We propose not applying it again to
   each record, whose partnership income is already the owner's own share.
9. **The reference year for projections (both).** 2023, the last year fit to
   complete SOI tables, or 2024, which uses the filing-season table. PTET law
   differs between them mainly in Connecticut, whose tax became elective in
   the second of the two. We recommend 2023. The JCT targets are for 2024, so
   calibration uses the 2024 file under 2024 law either way.
10. **State income tax before the cap (John Ricco).** How does the rebuild set
    `salt_inc_sales` after 2017, and is there a target that could hold it?
11. **The release (both).** Whether published estimates that used the old
    function are revised or noted, and how a release is rolled back if the
    baseline comparison in step 9 fails.

## Sources

- Comey, M., B. Gallagher and W. Gorman (2025), "SALT Cap Workarounds," Joint
  Committee on Taxation working paper, October 2025 (`docs/papers/`).
- Internal Revenue Service, Notice 2020-75, November 2020.
- 26 U.S.C. 164(b)(6) and (7), as amended by P.L. 119-21.
- `research/state_tax/ptet/ptet_methodology.md`: the design of record for the
  Tax-Simulator side.
- `research/state_tax/ptet/ptet_proposal.md`: the evidence on today's method
  and the published state totals.
- `research/state_tax/ptet/ptet_state_law.csv` and
  `research/state_tax/ptet/ptet_state_law.md`: state law and sources.
- `research/state_tax/ptet/ptet_tax_data_note.md`: the earlier note to John
  Ricco, which this document replaces for review.
- Tax-Data branch `main`: `src/project_puf.R`.
- Tax-Data branch `rebuild-joint-model`, under `research/rebuild/`:
  `README.md`, `TARGETS.md`, `ROADMAP.md`,
  `pipeline/targets_config/2023/targets.yaml`,
  `pipeline/reweight/state_targets.py`,
  `pipeline/output/report_calculator.py`.
- `Budget-Lab-Yale/tax-simulator-gpu`: `src/taxmodel/frame/steps_jax.py`.

## Revision history

- **2026-12-12** — written for review, then revised after five independent
  reviews, one per section and one of the plan. Main changes: the description
  of how each Tax-Data file sets pass-through income and state tax; the state
  revenue conditions; the election formulas as coded; the premise check in
  step 1; option A for runs without state taxes; decisions 3 and 9 to 11.
