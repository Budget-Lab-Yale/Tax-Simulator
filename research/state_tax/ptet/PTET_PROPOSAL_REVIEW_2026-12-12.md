---
title: "Review of the PTET cross-model proposal, first draft"
role: review
workstream: state_tax
status: frozen
updated: 2026-12-12
true_as_of: 2026-12-12
sot: research/state_tax/plan.md
supersedes: []
superseded_by: null
---

# Review of the PTET cross-model proposal, first draft (2026-12-12)

Five independent reviews of the first draft of
`research/state_tax/ptet/ptet_cross_model_proposal.md`, one per part, run with
the Codex command-line tool in read-only mode on 12 December 2026. The text of
each review is as returned. They describe the first draft, not the document as
it stands: the proposal was revised the same day, and its revision history
lists the main changes. Line numbers and quotations refer to the first draft.

What was done with the findings. Each was checked against the code and both
repositories before it was applied. Nearly all were applied. Not applied:
numeric tolerances for most tests in the plan (left for JI and John Ricco to
set), and the reviewer's replacement wording where the document says the same
thing in its own words. Two findings corrected claims carried over from
earlier notes, and those notes were corrected too:
`research/state_tax/ptet/ptet_methodology.md` section 2,
`research/decisions_log.md` S48 and `research/state_tax/plan.md` section 3.2
(how production Tax-Data ages pass-through income; the 4 to 5 percent figure).
`research/state_tax/ptet/ptet_tax_data_note.md` still carries the 4 to 5
percent figure and is replaced for review by the proposal.

One reviewer could not verify that `tax-simulator-gpu` has its own workaround
function. It does: `apply_salt_workaround` in
`src/taxmodel/frame/steps_jax.py` of `Budget-Lab-Yale/tax-simulator-gpu`,
found by a code search of that repository.


## Review 1. Section 1: what pass-through entity taxes are

### Errors (things that are wrong)

1. **“New York tax on this income paid by the owner: about $122,334”; “$0 (tax of $122,334 less a credit of $122,334).”**

   The example equates the entity tax with the owner’s individual liability. New York’s individual schedule does not impose a flat 10.9% on $1,122,334; liability depends on filing status, other income, deductions and benefit recapture. The credit can leave tax payable or produce a refund. Moreover, an entity with only $1,122,334 of PTET taxable income pays **6.85%**, or **$76,880**, rather than $122,334. See the [2024 individual instructions](https://www.tax.ny.gov/forms/html-instructions/2024/it/it201i-2024.htm), tax computation worksheets, and [entity schedule](https://www.tax.ny.gov/e-services/ptet/calculations.htm).

   The arithmetic **under the assumed flat 10.9% rate** is correct: PTET = $122,334.406; reported income = $999,999.594; federal savings = $45,263.73 without QBI and $36,210.98 with the full marginal 20% deduction.

   **Replacement:** “Illustration using the model’s flat top-rate approximation: PTET is $122,334 and reported income is approximately $1 million. If the owner’s pre-credit New York liability is \(I\), liability after the refundable credit is \(I-$122,334\), and combined state revenue remains \(I\). These are not calculations under New York’s actual graduated schedules.”

2. **“The higher cap is reduced by 30 percent of modified adjusted gross income above $500,000”; “$10,000 for everyone in 2030.”**

   The phase-down threshold also increases: $505,000 in 2026, then 1% annually through 2029. Married filing separately has half the ordinary cap and threshold, including a $5,000 floor and post-2029 cap. “Since tax year 2018…at most $10,000” also needs an explicit 2024 endpoint. Evidence: [26 USC §164(b)(6)–(7)](https://www.law.cornell.edu/uscode/text/26/164).

   **Replacement:** “The TCJA imposed a $10,000 cap for 2018–2024. P.L. 119-21 raised it to $40,000 in 2025 and $40,400 in 2026, increasing 1% annually through 2029. The cap falls by 30% of MAGI above $500,000 in 2025, $505,000 in 2026, and a threshold increasing 1% annually thereafter, subject to a $10,000 floor. It returns to $10,000 in 2030. Caps, thresholds and floors are halved for married filing separately.”

3. **“It is 87.5 percent in Connecticut (from 2019) and 90 percent in Massachusetts and Maine.”**

   This omits two material reduced-credit cases: Iowa and Rhode Island. The stated percentages themselves are correct. Evidence: [Iowa parameters](C:/Users/ji252/Documents/GitHub/Tax-Simulator/config/scenarios/tax_law_state/baseline/ia/ptet.yaml:37), [Rhode Island parameters](C:/Users/ji252/Documents/GitHub/Tax-Simulator/config/scenarios/tax_law_state/baseline/ri/ptet.yaml:52), and CSV rows 136–139 and 464–469.

   **Replacement:** “Exceptions include Connecticut (93.01% in 2018; 87.5% thereafter), Massachusetts (90%), Maine (90%, beginning 2026), Rhode Island (90%, beginning 2025), and Iowa (91.47%, 94%, 94.3% and 96.2% in 2022, 2023, 2024 and 2025 onward, respectively).”

### Unverified claims

None requiring a separate finding within the assigned scope.

### Clarity

1. **“Arkansas, Georgia, Louisiana, North Carolina, Oklahoma, South Carolina and Wisconsin do this.”**

   The list matches current exclusion states but leaves its time coverage unstated in a discussion covering 2018–2030. New Mexico used exclusion in 2022 before switching to credit. Evidence: [New Mexico parameters](C:/Users/ji252/Documents/GitHub/Tax-Simulator/config/scenarios/tax_law_state/baseline/nm/ptet.yaml:29).

   **Replacement:** Append: “New Mexico also used exclusion in 2022, switching to a refundable credit in 2023.”

2. **“An owner who is already at the cap…gains on the whole PTET.”**

   Being capped before election does not establish that the owner remains capped after personal state-tax payments decline. QBI also reduces the taxable-income benefit, as the subsequent example acknowledges.

   **Replacement:** “Ignoring QBI and other tax interactions, an owner who remains capped after electing, or takes the standard deduction in both cases, benefits from deducting the whole PTET.”

### Substance

1. **“The state loses nothing when the credit is 100 percent.”**

   Credit percentage alone does not establish revenue neutrality: the owner’s pre-credit state liability must also remain unchanged, and the full credit must be usable or refundable. The document itself notes varying add-back rules.

   **Suggested change:** Replace with: “Where the PTET leaves the owner’s pre-credit state liability unchanged and provides a fully usable or refundable 100% credit, entity receipts exactly offset the owner credit.”

### Verdict

The mechanism, Notice 2020-75 treatment, state counts, Connecticut’s mandatory years and JCT figures check out against the specified sources. Correct the federal-law qualifications and credit exceptions, and recast the worked example explicitly as a model approximation before circulating this section.

## Review 2. Section 2: where they show up in the tax data

### Errors (things that are wrong)

1. **“Each record’s pass-through income grows by one national factor based on reported income per return in SOI Table 1.4. The total is therefore net of PTETs from 2018.”**  
   This describes only the 2018–2019 growth source. From 2020, production uses CBO’s pass-through series, with macro growth where unavailable, divided by a variable-specific growth factor for income holders. Consequently, components need not receive identical factors, and the claimed PTET netting does not follow from the code. Evidence: `Tax-Data/src/project_puf.R:64–135,266–295,535–656`; multiplication occurs through `src/materialize.R`, called by `src/write_outputs.R:54`.  
   **Replacement:** “Production ages the 2017 PUF using SOI average-income growth for 2018–2019 and CBO/macro growth thereafter, with adjustments for growth in income holders. Whether later-year amounts incorporate PTET deductions requires checking those projection series.”

2. **“Pass-through income and itemized state tax in these files are reported amounts, and the reduction from PTETs sits in the income groups where SOI shows it.”**  
   This overstates what the rebuild identifies, particularly for SALT. Partnership and S-corporation income are targeted by AGI group, separately from 2021. But the itemized-tax target is the calculator’s **deduction after the SALT cap**, not uncapped `salt_inc_sales`. State fitting also excludes uncapped income/sales-tax dollar amounts. Evidence, all on `Tax-Data@origin/rebuild-joint-model`: `pipeline/targets_config/2023/targets.yaml:336–348,748–756`; `catalog.yaml:290–294`; `pipeline/reweight/state_targets.py:217–223`, under `research/rebuild/`.  
   **Replacement:** “Historical rebuild files target reported pass-through income by AGI group. Their capped itemized-tax deductions are also targeted; uncapped income/sales-tax payments and the allocation of PTET deductions among owners remain modeled.”

3. **“Years after 2023 are reweightings … The last year fit to observed returns is therefore 2023.”**  
   Projection years also change dollar values. Moreover, 2024 incorporates observed November filing-season growth by AGI group, blended with CBO growth; Schedule E receives “mostly trust.” Evidence: rebuild `TARGETS.md:354–376,426–433`; `pipeline/targets_config/filing_season_trust.csv:8`.  
   **Replacement:** “Full annual SOI fitting ends in 2023. The 2024 file grows and reweights 2023 records using CBO and partial IRS filing-season evidence; later years grow and reweight the 2024 file. State shares remain anchored to 2023.”

4. **“A PTET changes four things on federal returns”**, including **“The owner’s state tax refund or balance due.”**  
   The fourth row describes a state-return outcome, while omitting federal self-employment effects. PTET deductions generally reduce partnership earnings subject to SECA where the underlying income enters that base; S-corporation distributive income is treated differently. Refunds attributable to deductible PTET payments can also trigger federal income inclusion under the tax-benefit rule, depending on credit/payment ordering—even for standard-deduction filers. Evidence: [IRS partnership self-employment worksheet](https://www.irs.gov/instructions/i1065), [AICPA discussion of PTET refunds](https://www.thetaxadviser.com/issues/2022/nov/federal-implications-passthrough-entity-tax-elections/).  
   **Replacement:** “Federal effects include business-income deductions, possible changes to partnership self-employment earnings, itemized income-tax payments, and potentially taxable recoveries of previously deducted PTET payments. State refunds and balances belong in the state-return discussion.”

### Unverified claims

1. **“About 4 to 5 percent of pass-through income from 2021.”**  
   Could not verify. I traced this to `ptet_methodology.md:94–101,120–125` and decision S48, but found no supporting numerator, denominator, calculation, or year-specific series. Those passages repeat the production-aging premise contradicted above. Remove the percentage pending a documented calculation.

2. **“73 percent … S-corporation income … 78 percent of partnership income.”**  
   Could not independently reproduce these shares. `ptet_tax_data_note.md:109–115` repeats them, but the supplied results contain workaround amounts rather than the required state income numerators and denominators. Add the calculation, data/weight vintages, income definition, and PTET-state list.

### Clarity

1. **“The owner’s Schedule K-1 and Schedule E”; “The owner’s Schedule A.”**  
   The reader cannot distinguish uncapped payments from the allowed deduction.  
   **Replacement:** “For ordinary business income, PTET enters Form 1065 line 14 or Form 1120-S line 12, lowers K-1 box 1, and flows to Schedule E line 28, subject to owner-level limitations. Personally paid income taxes enter Schedule A line 5a; the cap applies at line 5e. Sales-tax electors need not show a corresponding reduction.” Evidence: [IRS entity instructions](https://www.irs.gov/instructions/i1120s), [K-1 instructions](https://www.irs.gov/instructions/i1065sk1), [Schedule A](https://www.irs.gov/pub/irs-prior/f1040sa--2024.pdf).

### Substance

1. **“Close to the JCT figure of 71.7 percent … against 61.5 percent.”**  
   The JCT numbers are correctly converted from 0.717/0.615, but are based on **2022 business samples classified using 2024 PTET laws**, not observed 2024 individual-owner income. Add that qualification and treat the comparison as diagnostic; business geography and owner residence are different concepts. Evidence: JCT paper, §5.1 and Table 3.

2. **“Our files hold federal income as the federal government observes it.”**  
   Replace this blanket conclusion with separate statements by file and period. Require a reconciliation of historical pass-through targets, actual fitted totals, uncapped SALT, and calculator-adjusted AGI before using it to justify the baseline change.

### Verdict

The conclusion is defensible for the rebuild’s historically targeted income aggregates, subject to fitting residuals; it is not established for production `main` after 2019. It is weakest for uncapped SALT and projected years. The JCT identification summary and listed income columns are broadly correct, but the section needs the corrections above before supporting implementation decisions.

## Review 3. Section 3: how we model them today

### Errors (things that are wrong)

1. **“State liability is overstated by roughly the PTET less the state tax on it.”**  
   This omits the extra legacy subtraction. Let reported income be \(Y\), actual PTET \(P\), legacy subtraction \(W\), and usable credit \(C\). In a credit state requiring an add-back, modeled liability is approximately \(T(Y-W)\), while correct individual liability is \(T(Y+P)-C\). The overstatement is therefore \(C-[T(Y+P)-T(Y-W)]\), approximately \(C-t(P+W)\). With a full credit and \(W=P\), this is \(P-2tP\). Evidence: `src/calc/do_taxes.R:753–755`; `src/calc/state/st_ptet.R:121–135`; `src/calc/state/st_agi.R:619`.  
   **Replacement:** “Missing owner credits raise modeled individual liability, while the missing state add-back and the extra legacy income subtraction lower it. Their net effect depends on the credit actually usable and both income adjustments.”

2. **“The gap is almost entirely above $2 million of state AGI and in credits, not in tax before credits.”**  
   The ratios quoted immediately before this are correct, but this characterization overstates the concentration. Recomputing the current `sw_states_nfgate` results, classes above $2 million account for **65–72 percent** of the liability gap in 2021–2024. Tax-before-credit differences account for **12–31 percent** of the total gap. In 2024, the respective amounts are $12.84 billion and $2.26 billion against an $18.83 billion liability gap. Evidence: `research/state_tax/aggregate/results/agency_ratio_sw_states_nfgate.csv:402–457,780–793`.  
   **Replacement:** “From 2021 through 2024, roughly two-thirds to three-quarters of the liability gap is above $2 million of state AGI. Credit differences explain most, but tax before credits also contributes.”

3. **“It splits each itemizer’s state income or sales tax…”**  
   There is no itemizer eligibility test. The function processes `salt_inc_sales` on all supplied records; itemization is determined later. Evidence: `src/calc/do_taxes.R:710–748`; `src/sim/run.R:350–381`.  
   **Replacement:** “It allocates each record’s `salt_inc_sales` using its net partnership and S-corporation shares of the function’s gross-income measure, without testing whether the record itemizes.”

4. **“It does not respond … to any reform short of removing both the cap and the alternative minimum tax exemption.”**  
   Reforms can directly disable participation through the workaround parameters. The partnership switch independently disables partnership amounts. Evidence: `src/calc/do_taxes.R:731–748`; `config/scenarios/tax_law/baseline/item.yaml:84–93`.  
   **Replacement:** “Participation does not respond to the size of the cap or state PTET law. It changes when the workaround parameters change, or when both the SALT limit and AMT exemption are infinite.”

### Unverified claims

1. **“That calculator has the same function (`apply_salt_workaround`).”**  
   Could not verify the named GPU function or implementation equivalence. On `origin/rebuild-joint-model`, `research/rebuild/pipeline/reweight/tax_worker.py:25,87` verifies the pinned commit and calculator invocation; `research/rebuild/pipeline/output/report_calculator.py:85–107` explicitly decomposes workaround amounts. Neither contains `apply_salt_workaround`, and the external GPU implementation was unavailable locally. The calculator-target description and roadmap quotation do check out.

2. **“In Florida the amount moved is sales tax.”**  
   Could not verify this component attribution. `workaround_by_state.csv` contains only moved amounts and costs. Its producer allocates each record’s existing national amount using state weights; it does not reconstruct Florida-specific income-versus-sales tax (`01_quantify_workaround.R:173–180`).  
   **Replacement:** “The state weights assign $1.73 billion of the 2024 amount to Florida, despite its having no PTET; this diagnostic does not identify the tax component.”

### Clarity

1. **“A random draw … against a 75 percent probability … decides who participates.”**  
   This hides relevant eligibility and allocation rules.  
   **Replacement:** “The same record-level draw is compared with separate SSTB and non-SSTB probabilities, both currently 75 percent. Missing entity-type flags exclude that type. Setting `item.salt_workaround_allowed_part` to zero disables partnerships only. Partnership SALT is allocated first; the S-corporation allocation cannot exceed the remaining SALT.” Evidence: `src/calc/do_taxes.R:723–748`.

### Substance

1. **“Records whose election changes…”**  
   Expand the implementation inventory: it also handles **rate or credit-share changes while an election remains on** (`src/calc/ptet.R:290–299`). Suggested addition: “Counterfactual recalculation also covers continuing electors whose PTET rate or relief share changes; affected state portions are grouped, with a default maximum of 12 groups.” This matters for deciding which proposed scenarios already work.

### Verdict

Section 3 broadly describes the implemented architecture correctly. The national table, 81/87 percent comparisons, approximately 11 percent geography share, New York ratios, and 42 jurisdiction files check out; the state-liability algebra and strength of the New York diagnostic claim need correction before review.

## Review 4. Sections 4.1 to 4.5: the design

### Errors (things that are wrong)

1. **“Itemized state income tax rises by the credit the owner used to receive.”** This equates the nominal credit with the change in deductible payments. Nonrefundable credits may be unused; refundable excess credits require a payment/refund timing convention. Exclusion relief is the individual tax avoided, not the PTET. The code makes this approximation in `src/calc/ptet.R:180` and `:298`.

   **Replacement:** “Move SALT by the modeled change in owner-paid state tax, accounting for credit utilization, refunds and timing. The current code approximates this using the nominal credit, or the entire PTET for exclusions.”

2. **“With a 100 percent credit … total revenue is unchanged.”** This requires an unchanged individual tax base, ordinarily through the add-back, and full credit utilization or refundability. Let PTET be $122,334 and individual tax on income **after the add-back** be $80,000. With refundability, revenue is $122,334 − $42,334 = $80,000; with a nonrefundable credit, current-year revenue is $122,334. Without an add-back, even refundable credits need not preserve revenue. See `src/calc/state/st_ptet.R:109`, `src/calc/state/st_credits.R:587` and `:623`.

   **Replacement:** “Revenue is unchanged when the add-back preserves the tax base and the full credit is usable or refundable; otherwise calculate the difference explicitly.”

3. **“A reform that removes the cap removes the gain … owners … stop electing.”** This contradicts the implementation and is not universally true. Standard-deduction filers retain zero cap room in `src/calc/ptet.R:96`; AMT can also preserve an advantage. The methodology records approximately $1.1 billion of surviving New York PTET under cap repeal (`ptet_methodology.md:317`).

   **Replacement:** “Cap repeal removes the SALT-cap advantage for owners who can deduct the replacement payments. Recompute itemization, QBI and AMT before determining whether an advantage remains.”

4. **“`Y_t = Y_r / (1 − elect × rate)`”** followed by the positive-part PTET formula. These identities disagree for negative income when `elect=1`: the first implies a negative PTET, the second zero. The code prevents election on nonpositive net income (`src/calc/ptet.R:176`, `:196`).

   **Replacement:** “For each entity type, set `PTET = elect × rate/(1−rate) × max(0,Y_r)` and `Y_t = Y_r + PTET`, with `elect=0` for nonpositive income.”

5. **“Changes … an election … recompute … for those owners and for no one else.”** Rate or credit-share changes can alter reported income or SALT while election status remains unchanged. The code correctly recognizes these cases (`src/calc/ptet.R:292`).

   **Replacement:** “Recompute affected owners when election status, PTET amount or owner relief changes.”

### Unverified claims

- **“This is the likely reason partnership income in PTET states is too high.”** The supplied law table and methodology establish missing interstate sourcing, but do not identify its contribution relative to state-weight misspecification. I could not verify the causal attribution. Replace with: “Missing interstate sourcing is one possible explanation; its contribution has not been measured.”

### Clarity

1. **“A file fit with the function on … the reverse is the situation today …”** The first clause correctly concerns calculator-derived targets, not every SOI total; the “reverse” does not describe today’s documented configuration, where both calculators apply the workaround.

   **Replacement:** “Using different PTET treatments in fitting and simulation changes calculator-derived moments at fixed weights. Publish a vintage fitted with the workaround off and switch Tax-Simulator on that vintage.” Evidence: Tax-Data rebuild `TARGETS.md:99`; this document’s section 3.

2. **“The gain … for its type of business.”** The equation uses elected PTET before deciding election. Moreover, code computes one combined partnership-plus-S-corporation gain, shares cap room once, then applies separate take-up cutoffs (`src/calc/ptet.R:181–199`).

   **Replacement:** Define hypothetical PTET before election and state whether decisions are joint or separate. For separate decisions, evaluate the four election combinations; do not allocate the same cap room twice.

### Substance

1. **Projection rules need an explicit reference calculation.** Tax-Data grows dollar components and reweights: 2024 starts from 2023; later years normally start from 2024 (`TARGETS.md:352–375`). Freeze imputed reference-year elections, document growth of embedded deductions, and apply each adjustment once to the unadjusted year file. Business components, section 179 and SALT have different growth rules; SALT also has explicit add factors. Verify whether those factors already absorb policy responses. Apply projection corrections in federal-only baselines too; otherwise sections 4.4’s two baseline descriptions conflict.

2. **The national series is underspecified.** Average rates and election shares lose correlations with income, cap room, QBI, state relief and business type; they do not determine record-level income/SALT changes. A simpler common design is to run the same PTET attribution module with state weights in every run, including federal-only runs, and aggregate afterward. Benchmark grouping against exact state calculations.

3. **Expand 4.5’s limits and distribution conventions.** Include multiple businesses and offsetting losses within each type, trusts/estates, tiered partnerships, composite returns, nonresidents, mandatory Connecticut years, credit carryforwards, state conformity and the separate SALT add-back. Code ignores the mandatory flag. Holding reported income fixed across state-weighted synthetic owners is coherent, but does not identify true pre-PTET income. Distribution code uses expanded income (`src/data/post_processing/distribution.R:150`), not simply reported income; specify the ranking and reconcile it with JCT’s measure.

### Verdict

The reported-income baseline is defensible, and the example’s federal arithmetic checks: $122,334 of PTET implies approximately $45,264 of federal tax, or $36,211 with full QBI relief. The design needs explicit owner-payment accounting, election rules and projection conventions before it provides a reliable implementation contract.

## Review 5. Sections 4.6 and 4.7: the plan and decisions, and the document as a whole

### Errors (things that are wrong)

1. **“We recommend 2024, since PTET law is the same in the two years.”** (§4.7, decision 4)

   Connecticut changes from mandatory in 2023 to elective in 2024, including a base change. The document itself acknowledges the mandatory/elective change at lines 110–111; `ptet_state_law.csv:72–73` records both years.

   **Replacement:** “We recommend calibrating to projected 2024 because the JCT targets describe 2024. Use each year’s law; Connecticut’s election and base rules change between 2023 and 2024.”

2. **“Add state PTET revenue to the state outputs.”** (step 4)

   Both PTET and owner-credit aggregates already exist in `src/data/post_processing/summary_stats.R:472–473`, alongside net individual liability at line 462. The remaining work is defining and validating combined revenue, rather than adding PTET revenue.

   **Replacement:** “Validate existing PTET and credit outputs; add an explicitly defined combined state-revenue measure. Compare its change with the no-PTET counterfactual, using credits actually usable and the modeled tax effect of exclusions.”

### Unverified claims

- **“The two calculators agree on the vintage.”** (step 8)

  I checked the rebuild calculator contract and `pipeline/reweight/taxes.py:89–119`, which enforce the GPU calculator’s pinned commit. Neither supplies a cross-calculator agreement threshold or PTET release check. **Could not verify** agreement; specify common input records, law, variables, tolerances, and documented allowable differences.

### Clarity

1. **“Step 8 is the only step that changes a published result.”**

   This is true only as a release restriction. Calibration changes state estimates; projection adjustments change future federal baselines; retiring compatibility parameters can change legacy scenarios. Section 4.2 also describes the baseline increase on unchanged data, whereas step 8 includes a refitted vintage whose weights can change.

   **Replacement:** “Steps 1–7 produce experimental results only. Step 8 authorizes production release. Report separately the calculator-only effect on a fixed vintage, the refit effect, and projection-election effects.”

2. **“From the first projected year, the baseline compares each year’s elections…”** versus **“In those [federal-only] runs the baseline is the file with no PTET calculation.”** (§4.4)

   These instructions leave federal-only projected baselines inconsistent with state-mode baselines.

   **Replacement:** “Specify how federal-only projected baselines receive the same election adjustments—through a validated national approximation or a documented adjustment already incorporated by Tax-Data.”

### Substance

1. **Step 1 does not identify the premise.** A zero workaround report is guaranteed by disabling the function. Successful reweighting, even with smaller weight movements, does not establish whether input income is net: the solver trades target discrepancies against weight changes (`Tax-Data`, rebuild `TARGETS.md:25–30,99–104`). Replace the premise gate with an accounting audit tracing SOI income definitions through target construction, calculator conversion, and exported columns. On identical records and fixed weights, reconcile partnership income, S-corporation income, SALT, and AGI before/after the function. Use the refit comparison as a separate feasibility test, reporting standardized target residuals and effective sample size. Step 1 can run independently, but production calibration and validation must subsequently use the selected refitted vintage.

2. **Settle decisions 5 and 8 before calibration.** The existing plan explicitly requires this (`plan.md:277–285`). Changing the election gain changes eligible electors and invalidates calibrated take-up. Thus “steps 2 to 4 need only what is built” is mechanically plausible but insufficient for final acceptance. Split preliminary diagnostics from final calibration; resolve state cost, QBI, deduction switching, and partnership-share treatment first.

3. **Make every gate executable.** Steps 2–3 need fixed vintages, populations, years, numeric tolerances, and a response if targets cannot be reached. Treat ratios “toward 1.1” as diagnostics, not automatic rejection criteria. Step 5 needs a specified tolerance and multiple cap/rate reforms. Step 6 needs observed-year identity tests plus 2025, 2028 sunsets, and 2030 cases. Step 7 needs executable assertions for all four scenarios: the existing runscript contains only baseline, identical reform, and cap repeal (`ptet_counterfactual.csv:2–4`). Distinguish numerical invariants from approximate JCT benchmarks.

4. **Restore omitted checkpoints and release dependencies.** Add K=12 versus distinct-rate accuracy/runtime/memory measurement and the fractional-detail decision (`plan.md:262,275–276`); explain omission of NYC/MA validation (`:263`). Keep the production flip after federal-only and projection support and acceptance tests; an earlier flip should explicitly restrict unsupported runs. Assign Ricco ownership of the GPU commit and Tax-Data pin, Iselin ownership of simulator integration, and joint ownership of vintage/default compatibility, rollback, legacy-scenario migration, and published-estimate revision policy. Complete compatibility checks before release, even if deletion remains step 9. Include required SLURM synchronization and local/SLURM parity checks when orchestration changes (`CLAUDE.md:451–464`).

### Verdict

The proposal presents a coherent income-accounting design, and the checked national arithmetic is consistent, but its execution gates are not yet sufficient for a coordinated production release. The three highest-value changes are replacing the premise test, sequencing election-rule decisions before final calibration, and adding a versioned release contract with executable acceptance tests.
