#----------------------------------------------------
# Function to calculate state AGI (state income base)
#----------------------------------------------------

# Set return variables for function
return_vars$calc_st_agi = c('st_additions', 'st_subtractions', 'st_retirement_excl',
                            'st_agi', 'st_age_package_taken',
                            'st_age_package_forgone', 'st_bid', 'st_bus_excess',
                            'st_sub_pens', 'st_sub_capgain', 'st_sub_ss',
                            'st_st_gains')


calc_st_agi = function(tax_unit, fill_missings = F, credit_tables = NULL) {

  #----------------------------------------------------------------------------
  # Calculates the state income base: starting point per st_agi.start_point
  # (0 = own gross-income-class base, 1 = federal AGI, 2 = federal taxable
  # income) plus state additions minus state subtractions.
  #
  # Documented v1 approximations (plan known-differences):
  #  - own-state share of tax-exempt interest is unobserved; states exempting
  #    own-state bonds add back (1 - OWN_STATE_MUNI_SHARE) of exempt_int
  #  - US-obligation share of taxable interest is unobserved; sub_us_int
  #    subtracts US_OBLIGATION_INT_SHARE of txbl_int (assumed constant)
  #  - SS/pension age tests use unit-level approximation: primary age for SS
  #    flags, per-spouse caps summed for the pension exclusion
  #  - government vs private pension split unobserved; all pensions treated
  #    as private (understates NY subtraction)
  #
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - st_additions (dbl)    : total state additions to the federal base
  #   - st_subtractions (dbl) : total state subtractions
  #   - st_agi (dbl)          : state income base after modifications
  #----------------------------------------------------------------------------

  req_vars = c(

    # Tax unit attributes
    'agi',            # (dbl)  federal Adjusted Gross Income (post-federal calc)
    'txbl_inc',       # (dbl)  federal taxable income (post-federal calc)
    'exempt_int',     # (dbl)  tax-exempt interest income
    'interest_us_share',        # (dbl) optional data; schema default 0.15 (US-obligation share of txbl_int)
    'interest_own_state_share', # (dbl) optional data; schema default 0.75 (own-state share of exempt_int)
    'pension_public',               # (dbl) optional data; schema default 0 (government pension within txbl_pens_dist)
    'pension_er_funded_share',      # (dbl) optional data; schema default 1 (employer-funded share of the private remainder)
    'pension_public_pre1998_share', # (dbl) optional data; schema default 0 (KY Schedule P exempt percentage)
    'elective_deferral1',           # (dbl) optional data; schema default 0; Tax-Data trad_contr_er1 via tax_data_equivalent
    'elective_deferral2',           # (dbl) optional data; schema default 0; Tax-Data trad_contr_er2 via tax_data_equivalent
    'state_ref',      # (dbl)  taxable refunds of state/local taxes
    'st_ptet_addback', # (dbl) net PTET addition to state income (calc_st_ptet)
    'txbl_ss',        # (dbl)  taxable Social Security benefits (federal)
    'gross_ss',       # (dbl)  gross Social Security benefits received
    'txbl_pens_dist', # (dbl)  taxable pension distributions
    'txbl_ira_dist',  # (dbl)  taxable IRA distributions
    'wages1',         # (dbl)  primary filer wages
    'wages2',         # (dbl)  secondary filer wages
    'ei1',            # (dbl)  primary earned income (own-income cap on the aged deduction)
    'ei2',            # (dbl)  secondary earned income
    'ui',             # (dbl)  unemployment benefits (in federal AGI)
    'eitc',           # (dbl)  federal EITC (post-federal calc)
    'blind1',         # (bool) whether primary filer is blind
    'blind2',         # (bool) whether secondary filer is blind
    'sole_prop',      # (dbl)  sole proprietorship income or loss
    'part_active',    # (dbl)  active partnership income (gross; losses in part_active_loss)
    'part_active_loss',  # (dbl) active partnership losses (positive magnitude)
    'part',           # (dbl)  net partnership income or loss (utils.R: income - losses - s179)
    'scorp',          # (dbl)  S-corporation income or loss
    'part_scorp',     # (dbl)  partnership + S-corp income as allowed federally (Schedule E, after passive/at-risk limits)
    'farm',           # (dbl)  farm income or loss
    'txbl_int',       # (dbl)  taxable interest income
    'hsa_contr',      # (dbl)  deductible HSA contributions (federal above-the-line)
    'sl_int_ded',     # (dbl)  federal student loan interest deduction
    'ed_exp',         # (dbl)  federal educator expenses deduction
    'div_ord',        # (dbl)  ordinary dividends
    'div_pref',       # (dbl)  qualified dividends
    'kg_lt',          # (dbl)  long-term capital gains
    'kg_st',          # (dbl)  short-term capital gains
    'net_rent',       # (dbl)  net rental income or loss (rent - rent_loss)
    'net_estate',     # (dbl)  net estate and trust income (estate - estate_loss)
    'part_passive',   # (dbl)  passive partnership income (gross; losses in part_passive_loss)
    'part_passive_loss', # (dbl) passive partnership losses (positive magnitude)
    'other_gains',    # (dbl)  other gains or losses (Form 4797)
    'alimony',        # (dbl)  alimony received
    'other_inc',      # (dbl)  other taxable income
    'trad_contr_ira', # (dbl)  federal IRA deduction
    'keogh_contr',    # (dbl)  federal Keogh/SEP deduction
    'early_penalty',  # (dbl)  federal penalty on early withdrawal of savings
    'alimony_exp',    # (dbl)  alimony paid
    'se_health',      # (dbl)  federal self-employed health insurance deduction
    'liab_seca_er',   # (dbl)  half of self-employment tax (the federal deduction)
    'ot_ded',         # (dbl)  federal overtime deduction (post-federal calc)
    'tip_ded',        # (dbl)  federal qualified tips deduction (post-federal calc)
    'senior_ded',     # (dbl)  federal enhanced senior deduction (post-federal calc)
    'auto_int_ded',   # (dbl)  federal vehicle-loan interest deduction (Schedule 1-A, below the line)
    'std_ded',        # (dbl)  federal standard deduction (zero for itemizers)
    'tips1',          # (dbl)  tips included in wages, primary earner
    'tips2',          # (dbl)  tips included in wages, secondary earner
    'tips_lh1',       # (int)  whether tips1 is earned in leisure and hospitality
    'tips_lh2',       # (int)  whether tips2 is earned in leisure and hospitality
    'ot1',            # (dbl)  FLSA overtime pay (base and premium) included in wages, primary earner
    'ot2',            # (dbl)  FLSA overtime pay (base and premium) included in wages, secondary earner
    'char_cash',      # (dbl)  cash charitable contributions
    'char_noncash',   # (dbl)  non-cash charitable contributions
    'itemizing',      # (bool) whether unit itemizes on the federal return
    'age1',           # (int)  age of primary filer
    'age2',           # (int)  age of secondary filer (NA if none)
    'n_dep',          # (int)  number of dependents
    'filing_status',  # (int)  filing status (1 single, 2 MFJ, 3 MFS, 4 HoH)

    # State tax law
    'st_agi.start_point',           # (int) 0 own base, 1 fed AGI, 2 fed taxable income
    'st_agi.ob_class_floor',        # (int) floor each own-base class at zero
    'st_agi.ob_comp_share',         # (dbl) own-base share: compensation
    'st_agi.ob_comp_add_deferrals', # (int) compensation adds elective deferrals (PA)
    'st_agi.ob_int_share',          # (dbl) own-base share: taxable interest
    'st_agi.ob_div_share',          # (dbl) own-base share: dividends
    'st_agi.ob_bus_share',          # (dbl) own-base share: business/pass-through
    'st_agi.ob_bus_split',          # (int) business, partnership, S-corp floored separately (NJ)
    'st_agi.ob_gains_share',        # (dbl) own-base share: long-term/other gains
    'st_agi.ob_st_gains_share',     # (dbl) own-base share: SHORT-TERM gains (MA taxes these at their own rate)
    'st_agi.ob_rent_share',         # (dbl) own-base share: rents/royalties
    'st_agi.ob_retirement_share',   # (dbl) own-base share: pension/IRA distributions
    'st_agi.ob_ss_share',           # (dbl) own-base share: taxable Social Security
    'st_agi.ob_ui_share',           # (dbl) own-base share: unemployment benefits
    'st_agi.ob_alimony_share',      # (dbl) own-base share: alimony received
    'st_agi.ob_other_share',        # (dbl) own-base share: other income
    'st_agi.ob_estate_share',        # (dbl) own-base share: estate and trust income (own floored class)
    'st_agi.ob_cap_loss_limit',      # (dbl) own-base net capital loss limit, halved for MFS (Inf = none)
    'st_agi.ob_cg_class_net',        # (int) short- and long-term classes net against each other (MA Schedules B/D)
    'st_agi.ob_passthru_as_federal', # (int) 1 = partnership/S-corp income as allowed federally (part_scorp)
    'st_agi.ob_adj_ira',             # (int) own base subtracts the federal IRA deduction
    'st_agi.ob_adj_keogh',           # (int) ... the Keogh/SEP deduction
    'st_agi.ob_adj_penalty',         # (int) ... the early-withdrawal penalty
    'st_agi.ob_adj_alimony',         # (int) ... alimony paid (all of it, not gated on the TCJA divorce date)
    'st_agi.ob_adj_se_health',       # (int) ... the self-employed health insurance deduction
    'st_agi.ob_adj_hsa',             # (int) ... the HSA deduction
    'st_agi.ob_adj_seca',            # (int) ... half of self-employment tax (MS line 61)
    'st_agi.ob_adj_sl_int',          # (int) ... the student loan interest deduction (MA Schedule Y line 10)
    'st_agi.ob_adj_educator',        # (int) ... educator expenses (MA Schedule Y line 9a)
    'st_agi.add_exempt_int',        # (int) whether exempt interest is added back
    'st_agi.own_state_exempt',      # (int) whether own-state bonds stay exempt
    'st_agi.sub_state_ref',         # (int) whether state refunds are subtracted
    'st_agi.ss_sub_share',          # (dbl) share of taxable SS subtracted (flat)
    'st_agi.ss_full_sub_65plus',    # (int) full SS subtraction at 65+ (CO-style)
    'st_agi.ss_full_sub_5564',      # (int) full SS subtraction at 55-64 under AGI limit
    'st_agi.ss_5564_agi_limit',     # (dbl) AGI limit for the 55-64 SS subtraction
    'st_agi.ss_full_sub_allages',   # (int) full SS subtraction at any age under AGI limit
    'st_agi.ss_allages_agi_limit',  # (dbl) AGI limit for the all-ages SS subtraction
    'st_agi.ss_allages_po_step',    # (dbl) stepped phase-out step above the limit (MN)
    'st_agi.ss_allages_po_share',   # (dbl) share lost per step (MN 0.10)
    'st_agi.ss_allages_min_age',    # (dbl) minimum age where the AGI-capped subtraction is also age-gated (RI full retirement age; -.inf = no gate)
    'st_agi.ss_allages_sub_share',  # (dbl) share subtracted below the AGI limit (WV 0.35/0.65 in 2020/2021; 1 = full)
    'st_agi.ss_partial_max',        # (dbl) sliding partial SS subtraction maximum (MN)
    'st_agi.ss_partial_thresh',     # (dbl) provisional-income threshold (MN)
    'st_agi.ss_partial_rate',       # (dbl) phase-out rate on provisional income (MN 0.20)
    'st_agi.ss_taxable_gross_cap_share', # (dbl) cap on taxable SS as share of gross (CT 0.25)
    'st_agi.pension_sub_share',     # (dbl) share of pension income subtracted (CT-style)
    'st_agi.ira_sub_share',         # (dbl) share of IRA distributions subtracted (CT-style)
    'st_agi.pension_sub_er_funded_only', # (int) the share applies to public + employer-funded pensions only (HI)
    'st_agi.pension_excl_under65',  # (dbl) per-person pension exclusion cap, under 65
    'st_agi.pension_excl_65plus',   # (dbl) per-person pension exclusion cap, 65+
    'st_agi.pension_excl_min_age',  # (dbl) minimum age for the pension exclusion
    'st_agi.pension_excl_band_per_return', # (int) banded caps per return, older-spouse age
    'st_agi.pension_excl_public_uncapped_min_age', # (dbl) unlimited public pension at/above this age (MI Tier 1)
    'st_agi.pension_excl_tier_min_age', # (dbl) minimum age for the income-banded exclusion (NJ 62)
    'st_agi.pension_excl_orie',      # (int) unclaimed-exclusion component allowed (NJ line 28b Part I)
    'st_agi.pension_excl_orie_earned_max', # (dbl) earned-income ceiling for it (NJ $3,000)
    'st_agi.senior_inv_cap',        # (dbl) senior investment income cap (MI)
    'st_agi.senior_inv_min_age',    # (dbl) minimum (older-spouse) age for the cap
    'st_agi.senior_std_amount',     # (dbl) senior all-income standard deduction (MI)
    'st_agi.senior_std_min_age',    # (dbl) minimum older-spouse age (MI: 67)
    'st_agi.senior_std_no_net_min_age', # (dbl) at/above: no netting (MI Tier 2 ages)
    'st_agi.senior_std_ineligible_min_age', # (dbl) at/above: ineligible (MI Tier 1 ages)
    'st_agi.senior_std_net_ss_share', # (dbl) share of taxable SS netted (MI Tier 3)
    'st_exempt.personal_amount',    # (dbl) exemption feeders for the Tier-3 netting
    'st_exempt.dep_amount',         # (dbl)
    'st_agi.pension_cap_incl_ss',   # (int) whether taxable SS counts within the cap
    'st_agi.pension_excl_incl_ira', # (int) whether IRA distributions are eligible (MD 0)
    'st_agi.pension_excl_public_grandfather', # (int) pre-1998 government service excluded in full (KY)
    'st_agi.pension_excl_agi_limit', # (dbl) AGI cliff for the exclusion (WI)
    'st_agi.pension_excl_joint_shared', # (int) one eligible spouse may use the couple's combined cap (IA)
    'st_agi.pension_excl_po_thresh', # (dbl) linear phase-out FAGI threshold (ME 2025+; Inf = none)
    'st_agi.pension_excl_po_width',  # (dbl) linear phase-out width (ME $100k/$50k MFS)
    'st_agi.pension_excl_po_rate',   # (dbl) DOLLARS of exclusion lost per dollar above it (MT 2)
    'st_agi.int_excl_senior',        # (dbl) senior interest exemption, per return (MT $800/$1,600)
    'st_agi.int_excl_min_age',       # (dbl) minimum age for it (MT 65, either spouse)
    'st_agi.pension_cap_less_gross_ss', # (int) cap reduced by GROSS SS received (MD)
    'st_agi.sub_ui_agi_limit',      # (dbl) AGI cliff for the UI subtraction (MD RELIEF)
    'st_agi.twoearner_sub_max',     # (dbl) two-income couple subtraction cap (MD)
    'st_agi.retirement_excl_style', # (int) 1 = per-person earned/unearned exclusion
    'st_agi.retirement_excl_min_age', # (dbl) minimum age for broad exclusion
    'st_agi.retirement_excl_under65', # (dbl) per-person cap below 65
    'st_agi.retirement_excl_65plus',  # (dbl) per-person cap at 65+
    'st_agi.retirement_excl_earned_cap', # (dbl) per-person portion usable for earned income
    'st_agi.sub_char_nonitem_floor', # (dbl) floor for non-itemizer charitable sub
    'st_agi.sub_char_nonitem_share', # (dbl) share of the excess subtracted (MN 0.5)
    'st_agi.add_overtime_ded',      # (int) whether the federal OT deduction is added back
    'st_agi.sub_fed_tip_ded',       # (int) whether the federal tips deduction is subtracted (AZ 2025)
    'st_agi.sub_fed_ot_ded',        # (int) whether the federal OT deduction is subtracted (AZ 2025)
    'st_agi.sub_fed_senior_ded',    # (int) whether the federal senior deduction is subtracted (AZ 2025)
    'st_agi.sub_fed_auto_int_ded',  # (int) whether the federal vehicle-loan interest deduction is subtracted (AZ 2025)
    'st_agi.own_tip_sub_cap',       # (dbl) state's own tips subtraction, dollars per person (GA $1,750; Inf = uncapped)
    'st_agi.own_tip_sub_lh',        # (int) own tips subtraction reaches leisure and hospitality tips only (MT to 2023)
    'st_agi.own_ot_sub_cap',        # (dbl) state's own overtime-premium subtraction, dollars per person (GA $1,750)
    'st_agi.own_ot_excl_share',     # (dbl) share of the year's whole overtime pay excluded from income (AL 2024-25)
    'st_agi.add_fed_tip_ded',       # (int) federal tips deduction added back (SC 2025 nonconformity)
    'st_agi.add_fed_senior_ded',    # (int) federal senior deduction added back (SC 2025)
    'st_agi.add_fed_auto_int_ded',  # (int) federal vehicle-loan interest deduction added back (SC 2025)
    'st_agi.add_seca_ded',          # (int) federal deduction for half of SE tax added back (MI Schedule 1 line 2)
    'st_agi.add_std_above',         # (dbl) non-itemizer federal standard deduction above this is added back (SC 2025 pre-OBBBA amount; Inf = none)
    'st_agi.add_hsa',               # (int) whether the federal HSA deduction is added back (CA)
    'st_agi.cap_loss_limit',        # (dbl) state per-year net capital loss limit (WI $500)
    'st_agi.cap_gains_excl_share',  # (dbl) share of net LT capital gain excluded
    'st_agi.cap_gains_excl_flat',   # (dbl) flat-dollar alternative, greater-of (VT $5,000)
    'st_agi.cap_gains_excl_txbl_share', # (dbl) ceiling as a share of federal taxable income (VT 0.40; Inf = none)
    'st_agi.cap_gains_full_excl_above', # (dbl) gain above this excluded in full (AR $10,000,000; Inf = none)
    'st_agi.cap_gains_base_lt_only', # (int) 1 = gain base ignores ST items when net gain > 0 (AZ)
    'st_agi.div_excl_share',        # (dbl) share of qualified dividends excluded
    'st_agi.age_ded_amount',        # (dbl) per-person aged deduction (VA-style)
    'st_agi.age_ded_min_age',       # (dbl) minimum age for the aged deduction
    'st_agi.age_ded_no_test_min_age', # (dbl) age at/above which no income test applies
    'st_agi.age_ded_po_thresh',     # (dbl) income threshold for $1-per-$1 reduction
    'st_agi.age_ded_po_base',       # (int) reduction income base (st_income_base enum)
    'st_agi.age_ded_less_pension_sub', # (int) aged deduction reduced by the pension/retirement subtraction taken (SC)
    'st_agi.age_ded_less_ss_sub',    # (int) aged deduction reduced by the Social Security subtraction taken (WV)
    'st_agi.age_ded_own_income_cap', # (int) each person's aged amount capped at that person's own income (WV line 47 box (c))
    'st_agi.retirement_excl_incl_passthru', # (int) style-1 eligible base includes passive pass-through and other income (GA 1; DE 0)
    'st_agi.retire_sub_factor_income_base', # (int) factor-table income base (enum)
    'st_agi.age_excl_eitc',         # (int) age package and EITC/CLI mutually exclusive (VA)
    'st_agi.sub_ui_share',          # (dbl) share of unemployment benefits subtracted
    'st_agi.sub_ui_worksheet',      # (int) WI Schedule SB worksheet: taxable UI = lesser of UI or half of (AGI - base - taxable SS - state refunds)
    'st_agi.sub_ui_worksheet_base', # (dbl) that worksheet's base (filing-status mapped: $18,000 joint, $12,000 single/head, $0 separate living together)
    'st_agi.sub_ui_worksheet_net_ss_ref', # (int) 1 = the worksheet's AGI nets taxable SS and state refunds (WI); 0 = plain federal AGI (IN)
    'st_agi.bus_carveout',          # (int) OH-style business income carve-out active
    'st_agi.bus_ded_cap',           # (dbl) business income deduction cap (mapped)
    'st_agi.bus_excl_share',        # (dbl) flat share of business income subtracted (MO)
    'st_exempt.aged_addl',          # (dbl) aged exemption add-on (exclusivity choice)
    'st_exempt.blind_addl',         # (dbl) blind exemption add-on (exclusivity choice)
    'st_credits.eitc_match',        # (dbl) state EITC match (exclusivity choice)
    'st_credits.eitc_match_alt'     # (dbl) alternative EITC match (exclusivity choice)
  )

  # The share of tax-exempt interest from own-state bonds (for states that
  # exempt them) and the share of taxable interest from US obligations
  # (Treasuries, savings bonds, qualifying government-fund distributions,
  # exempt in every state under 31 U.S.C. 3124) are unobserved in the PUF.
  # Until 2026-10-13 they were the constants OWN_STATE_MUNI_SHARE = 0.75 and
  # US_OBLIGATION_INT_SHARE = 0.15 here; they are now the optional data
  # columns interest_own_state_share and interest_us_share with those same
  # schema defaults (config/interfaces/supplemental_inputs_schema.yaml), so a
  # producer can publish record-level shares with no code change. The 0.15
  # is a conservative constant anchored on household Treasury/government-MMF
  # holdings relative to total interest-bearing assets (Financial Accounts of
  # the US, ICI); the true share is rate-environment dependent (higher 2023+).
  # Known-difference: neither TAXSIM nor PolicyEngine takes an equivalent
  # input, so the subtraction is cross-model unverifiable

  # Federal per-year net capital loss limit (IRC 1211(b)), the ceiling on
  # the state cap-loss add-back computed from capped inputs
  FED_KG_LOSS_LIMIT = 3000

  tax_unit %<>%
    parse_calc_fn_input(req_vars, fill_missings)

  # Top marginal schedule rate, used only to approximate the value of the
  # aged deduction + aged/blind exemption package when a state makes it
  # mutually exclusive with the EITC/CLI (VA; documented approximation)
  rate_cols = str_subset(colnames(tax_unit), '^st_ord\\.rates[0-9]*$')
  st_top_rate = if (length(rate_cols) > 0) {
    reduce(map(rate_cols, ~ coalesce(tax_unit[[.x]], 0)), pmax)
  } else {
    rep(0, nrow(tax_unit))
  }

  # CT-style share-based pension/IRA subtraction factor: a filing-status-
  # keyed dense table (credit_tables id retirement_subtraction_factor)
  # covering both the 2017-2023 eligibility cliff and the 2024+ published
  # phase-out table, with income rounded to whole dollars per the worksheet
  # before the lookup. Defaults to 1 where a state carries no table (a
  # zero factor inside the table is real; absence is not)
  retire_factor = rep(1, nrow(tax_unit))
  if (!is.null(credit_tables) &&
      any(credit_tables$credit_id == 'retirement_subtraction_factor')) {
    rf_income = st_income_base(
      tax_unit, tax_unit$st_agi.retire_sub_factor_income_base
    )
    retire_factor = lookup_state_credit_table(
      floor(rf_income + 0.5), rep(0L, nrow(tax_unit)), credit_tables,
      'retirement_subtraction_factor', filing_status = tax_unit$filing_status
    )
  }

  # Age-deduction reduction income base per the uniform enum (VA: 5 = AFAGI,
  # federal AGI less taxable Social Security)
  st_age_po_income_v = st_income_base(tax_unit,
                                      tax_unit$st_agi.age_ded_po_base)

  # Pension/IRA exclusion caps. Default path: the scalar per-person
  # min-age/under-65/65-plus parameters. Age-BANDED path (MI Form 4884
  # tiers): where the pension_excl_band family is encoded, the cap is the
  # amount of the highest band the relevant age reaches -- bands are lower
  # age bounds, year-keyed so a birth cohort (age = year - birth year) and
  # a phase-in window are pure configuration. Convention: band 1 is age 0
  # (amount 0 where younger filers get nothing), so the closed-lower band
  # lookup needs no outside-the-table case. Two modes:
  #   per_return = 1 (MI): amounts are per-return (filing-status mapped in
  #     YAML) and the OLDER spouse's age controls (MCL 206.30(9): the older
  #     spouse's birth year governs the joint return)
  #   per_return = 0: per-person amounts, each spouse's own age
  cap1_v = with(tax_unit, if_else(
    age1 >= st_agi.pension_excl_min_age,
    if_else(age1 >= 65, st_agi.pension_excl_65plus,
                        st_agi.pension_excl_under65), 0))
  cap2_v = with(tax_unit, if_else(
    filing_status == 2 & !is.na(age2) &
      age2 >= st_agi.pension_excl_min_age,
    if_else(age2 >= 65, st_agi.pension_excl_65plus,
                        st_agi.pension_excl_under65), 0))
  # AGI-cliff gate on the scalar exclusion (WI 71.05(1)(ae): $5,000 at 65+
  # only when FAGI is under the limit)
  cap1_v = cap1_v * (tax_unit$agi < tax_unit$st_agi.pension_excl_agi_limit)
  cap2_v = cap2_v * (tax_unit$agi < tax_unit$st_agi.pension_excl_agi_limit)
  # Shared joint cap (IA 422.7(31) through TY2022: "up to a maximum of twelve
  # thousand dollars for a husband and wife who file a joint ... return"; the
  # IA 1040 line 21 instructions let a single eligible spouse take the
  # couple's whole $12,000). Where only one spouse is eligible, that spouse
  # carries twice the per-person cap; with both eligible the pooled total is
  # unchanged, since cap1 + cap2 is consumed as one unit cap below
  shared = tax_unit$st_agi.pension_excl_joint_shared == 1 &
           tax_unit$filing_status == 2
  cap1_v = if_else(shared, 2 * pmax(cap1_v, cap2_v), cap1_v)
  cap2_v = if_else(shared, 0, cap2_v)
  band_ages = st_family_matrix(tax_unit, 'st_agi.pension_excl_band_ages')
  if (!is.null(band_ages)) {
    band_amts = st_family_matrix(
      tax_unit, 'st_agi.pension_excl_band_amounts',
      1:ncol(band_ages), require_sentinel = FALSE
    )
    band_cap = function(age) {
      st_pick_slot(band_amts, st_band_index_lower(coalesce(age, 0), band_ages))
    }
    has_band   = !is.na(band_ages[, 1])   # rows of the banded state in a mixed slice
    per_return = tax_unit$st_agi.pension_excl_band_per_return == 1
    older_age  = pmax(tax_unit$age1,
                      if_else(tax_unit$filing_status == 2 &
                                !is.na(tax_unit$age2),
                              tax_unit$age2, tax_unit$age1))
    cap1_v = if_else(
      has_band,
      band_cap(if_else(per_return, older_age, tax_unit$age1)),
      cap1_v
    )
    cap2_v = if_else(
      has_band,
      if_else(!per_return & tax_unit$filing_status == 2 &
                !is.na(tax_unit$age2),
              band_cap(tax_unit$age2), 0),
      cap2_v
    )
  }
  # Unlimited public pension at or above the Tier-1 age (MI MCL 206.30(9)(a);
  # Form 4884 Section A lines 12-16): public benefits come out in full and
  # the private remainder takes the cap, i.e. the effective cap is
  # max(cap, public). Older-spouse age where the bands are per return; own
  # age otherwise. Reads pension_public (S43); inert at .inf / 0
  public_pool = pmin(pmax(0, tax_unit$pension_public), pmax(0, tax_unit$txbl_pens_dist))
  tier1_age   = if_else(tax_unit$st_agi.pension_excl_band_per_return == 1,
                        pmax(tax_unit$age1,
                             if_else(tax_unit$filing_status == 2 & !is.na(tax_unit$age2),
                                     tax_unit$age2, tax_unit$age1)),
                        tax_unit$age1)
  cap1_v = if_else(tier1_age >= tax_unit$st_agi.pension_excl_public_uncapped_min_age,
                   pmax(cap1_v, public_pool), cap1_v)

  # Own-base starting point (start_point 0): class shares times PUF income
  # concepts, each class floored at zero after the share where
  # ob_class_floor = 1 -- the PA/NJ gross-income-class rule that a loss in
  # one class never offsets income in another (and never carries forward).
  # Within-class netting happens at the unit level, a documented
  # approximation of the per-taxpayer/per-activity form rules (spousal and
  # cross-activity netting inside a class are unobserved in the PUF).
  # Partnership and rental income enter NET of their losses: the PUF fields
  # part_active/part_passive/rent are gross positive amounts with the losses
  # held separately, so using them alone counted losses as zero (2026-10-01,
  # NJ triage). Short- and long-term gains are one class on the NJ-1040 and
  # PA-40, so they are floored together (a no-op where ob_class_floor = 0;
  # Massachusetts taxes short-term gains at its own rate in calc_st_tax)
  ob_floor = function(x) {
    if_else(tax_unit$st_agi.ob_class_floor == 1, pmax(0, x), x)
  }
  # ob_passthru_as_federal: part and scorp net EVERY loss, but the federal
  # return allows a passive or at-risk-limited loss only up to Form 8582 /
  # 6198. part_scorp is the positive half of the net amount, which was the
  # figure in federal AGI until AGI began to take a net pass-through loss too;
  # whether these states should follow is open (research/state_tax/plan.md). A
  # state whose form takes Schedule E as reported federally (AR1000F line
  # 19) needs part_scorp; NJ and PA build the category themselves
  # (2026-10-01 AR triage: a -$3.55M S-corporation loss federal AGI ignores
  # was driving Arkansas income to -$3.3M)
  # The PUF gain fields are uncapped, so a state that follows the federal
  # IRC 1211(b) limit (AR, MS) needs it applied here; federal AGI already
  # carries it, which is why AGI-start states need nothing (2026-10-01, AR
  # triage: a $1M realized loss was wiping out wages)
  ob_cap_loss = function(x) {
    limit = tax_unit$st_agi.ob_cap_loss_limit / (1 + (tax_unit$filing_status == 3))
    pmax(x, -limit)
  }
  # Cross-class capital gain netting, in MA Schedule B order (2023 Schedule B
  # lines 20-32): (1) a net short-term loss first reduces interest and
  # dividends, at most ob_cap_loss_limit ($2,000; line 20); (2) the rest
  # offsets long-term gain (line 22); (3) a net long-term loss offsets
  # short-term gain (line 25); (4) a long-term loss left over reduces interest
  # and dividends within what remains of the same $2,000 (line 32). The
  # long-term class stays in the own base (ob_gains_share); the netted
  # short-term gain is returned as st_st_gains for the separate rate
  cg_lt     = tax_unit$st_agi.ob_gains_share * (tax_unit$kg_lt + tax_unit$other_gains)
  cg_st     = tax_unit$kg_st
  # (not halved for separate filers: Schedule B prints a flat $2,000)
  cg_cap    = tax_unit$st_agi.ob_cap_loss_limit
  cg_intdiv = pmax(0, tax_unit$txbl_int + tax_unit$div_ord + tax_unit$div_pref)
  cg_st_loss = pmax(0, -cg_st)
  cg_lt_loss = pmax(0, -cg_lt)
  cg_a      = pmin(cg_cap, cg_st_loss, cg_intdiv)
  cg_lt_net = pmax(0, pmax(0, cg_lt) - (cg_st_loss - cg_a))
  cg_b      = pmin(cg_lt_loss, pmax(0, cg_st))
  cg_c      = pmin(pmax(0, cg_cap - cg_a), cg_lt_loss - cg_b, cg_intdiv - cg_a)
  ob_cg_lt_term = cg_lt_net - cg_a - cg_c
  st_st_gains_v = if_else(tax_unit$st_agi.ob_cg_class_net == 1,
                          pmax(0, cg_st) - cg_b,
                          pmax(0, cg_st))
  st_own_base_v = with(tax_unit,
    ob_floor(st_agi.ob_comp_share       *
             (wages1 + wages2 +
              st_agi.ob_comp_add_deferrals *
                (pmax(0, elective_deferral1) + pmax(0, elective_deferral2)))) +
    ob_floor(st_agi.ob_int_share        * txbl_int) +
    ob_floor(st_agi.ob_div_share        * (div_ord + div_pref)) +
    # ob_bus_split = 1: business/farm, partnership and S-corporation income
    # are separate classes, each floored on its own (Schedule NJ-BUS-1 Parts
    # I-III -> NJ-1040 lines 18, 21, 22, "If loss, make no entry")
    if_else(st_agi.ob_bus_split == 1,
            ob_floor(st_agi.ob_bus_share * (sole_prop + farm)) +
              ob_floor(st_agi.ob_bus_share * part) +
              ob_floor(st_agi.ob_bus_share * scorp),
            ob_floor(st_agi.ob_bus_share * (sole_prop + farm +
                     if_else(st_agi.ob_passthru_as_federal == 1, part_scorp,
                             part + scorp)))) +
    if_else(st_agi.ob_cg_class_net == 1, ob_cg_lt_term,
            ob_floor(ob_cap_loss(st_agi.ob_gains_share    * (kg_lt + other_gains) +
                                 st_agi.ob_st_gains_share * kg_st))) +
    ob_floor(st_agi.ob_rent_share       * net_rent) +
    ob_floor(st_agi.ob_retirement_share * txbl_pens_dist) +
    ob_floor(st_agi.ob_ira_share        * txbl_ira_dist) +
    ob_floor(st_agi.ob_ss_share         * txbl_ss) +
    ob_floor(st_agi.ob_ui_share         * ui) +
    ob_floor(st_agi.ob_alimony_share    * alimony) +
    ob_floor(st_agi.ob_other_share      * other_inc) +
    ob_floor(st_agi.ob_estate_share     * net_estate) -
    # A state's OWN adjustments to income, where they repeat a federal
    # above-the-line item the own base would otherwise never apply (AL Form
    # 40 page 2 Part II: IRA, Keogh/SEP, early-withdrawal penalty, alimony
    # paid, self-employed health insurance, HSA; 2026-10-02 AL triage)
    (st_agi.ob_adj_ira * trad_contr_ira + st_agi.ob_adj_keogh * keogh_contr +
     st_agi.ob_adj_penalty * early_penalty + st_agi.ob_adj_alimony * alimony_exp +
     st_agi.ob_adj_se_health * se_health + st_agi.ob_adj_hsa * hsa_contr +
     st_agi.ob_adj_seca * liab_seca_er + st_agi.ob_adj_sl_int * sl_int_ded +
     st_agi.ob_adj_educator * ed_exp)
  )
  # Where the classes net under the Massachusetts regime, they are also kept
  # apart: a loss in the ordinary class (Part B: wages, business, rents,
  # pensions, ...) cannot reduce interest and dividends (Part A) or long-term
  # gains (Part C), and the investment class only takes the capital losses
  # Schedule B allows against it (lines 20 and 32). Rebuild the base as the
  # floored ordinary class plus the floored investment class plus the netted
  # long-term gain
  ob_intdiv_v = with(tax_unit, st_agi.ob_int_share * txbl_int +
                                 st_agi.ob_div_share * (div_ord + div_pref))
  ob_ordinary_v = st_own_base_v - ob_intdiv_v - ob_cg_lt_term
  st_own_base_v = if_else(
    tax_unit$st_agi.ob_cg_class_net == 1,
    pmax(0, ob_ordinary_v) + pmax(0, ob_intdiv_v - cg_a - cg_c) + cg_lt_net,
    st_own_base_v
  )

  # Starting point, computed ahead of the mutate as well because the
  # income-banded pension exclusion below tests TOTAL income -- the figure
  # BEFORE that exclusion, before every other subtraction, and before
  # exemptions and deductions (NJ-1040 line 27). Testing anything downstream
  # would be circular and would understate the exclusion
  st_start_v = case_when(
    tax_unit$st_agi.start_point == 0 ~ st_own_base_v,
    tax_unit$st_agi.start_point == 2 ~ tax_unit$txbl_inc,
    TRUE                             ~ tax_unit$agi
  )

  # Income-banded pension/retirement exclusion (NJ-1040 line 28a). In each
  # band the exclusion is the smaller of a flat cap and a share of eligible
  # pension income, which covers both shapes New Jersey has used: a single
  # band with a flat filing-status maximum and a hard cliff above it
  # (TY2017-2020), and the three-tier step-down that replaced it from TY2021,
  # where the middle bands allow a SHARE of pension income with no cap.
  #
  # Only a qualifying spouse's own pension income counts ("If only one spouse
  # is 62 or older or disabled, enter only the pension income of that
  # spouse"), so the pooled pension figure is prorated by how many spouses
  # meet the age test. Disability status is unobserved, so the age test alone
  # gates eligibility
  pens_tier_v = rep(0, nrow(tax_unit))
  pt_ub = st_family_matrix(tax_unit, 'st_agi.pension_excl_tier_bounds')
  if (!is.null(pt_ub)) {
    pt_cap = st_family_matrix(tax_unit, 'st_agi.pension_excl_tier_caps',
                              1:ncol(pt_ub), require_sentinel = FALSE)
    pt_shr = st_family_matrix(tax_unit, 'st_agi.pension_excl_tier_shares',
                              1:ncol(pt_ub), require_sentinel = FALSE)
    pt_min_age = tax_unit$st_agi.pension_excl_tier_min_age
    n_pt_qual  = (tax_unit$age1 >= pt_min_age) +
                 (tax_unit$filing_status == 2 & !is.na(tax_unit$age2) &
                    tax_unit$age2 >= pt_min_age)
    n_pt_tp    = 1 + (tax_unit$filing_status == 2)
    pt_elig    = pmax(0, tax_unit$txbl_pens_dist + tax_unit$txbl_ira_dist) *
                 (n_pt_qual / pmax(1, n_pt_tp))
    pens_tier_v = if_else(
      !is.na(pt_ub[, 1]) & n_pt_qual > 0,
      pmin(st_band_value(st_start_v, pt_ub, pt_cap),
           st_band_value(st_start_v, pt_ub, pt_shr) * pt_elig),
      0
    )

    # UNCLAIMED portion of the exclusion (NJ-1040 line 28b Part I, Worksheet
    # D). A filer who qualifies on age and total income but has $3,000 or less
    # of EARNED income may also exclude whatever is left of a ceiling that
    # runs on the same bands -- but against TOTAL income rather than pension
    # income.
    #
    # That difference is the whole provision and it is easy to get wrong. The
    # statutes use different nouns in otherwise identical sentences: N.J.S.A.
    # 54A:6-10(b)(1) allows a percentage of "payments" (line 20a, pension
    # income) for the exclusion above, while 54A:6-15(a)(1) allows the same
    # percentage of "income" (line 27, total income) here. Reusing one ceiling
    # for both fails SILENTLY -- it makes the unclaimed amount identically
    # zero for every tiered filer, which reads as "exclusion already fully
    # used" rather than as a bug.
    #
    # The $3,000 test counts only the four earned/active categories -- wages,
    # business, partnership and S corporation -- and excludes interest,
    # dividends, property dispositions, rents, gambling and alimony.
    orie_earned = pmax(0, tax_unit$wages1) + pmax(0, tax_unit$wages2) +
                  tax_unit$sole_prop + tax_unit$part + tax_unit$scorp +
                  tax_unit$farm
    orie_ceiling = pmin(st_band_value(st_start_v, pt_ub, pt_cap),
                        st_band_value(st_start_v, pt_ub, pt_shr) * st_start_v)
    pens_tier_v = pens_tier_v + if_else(
      !is.na(pt_ub[, 1]) & n_pt_qual > 0 &
        tax_unit$st_agi.pension_excl_orie == 1 &
        orie_earned <= tax_unit$st_agi.pension_excl_orie_earned_max,
      pmax(0, orie_ceiling - pens_tier_v),
      0
    )
  }

  tax_unit %>%
    mutate(

      # Income-banded pension exclusion (NJ), computed above
      st_sub_pens_tier = pens_tier_v,

      # Short-term gain taxed at the separate rate, after cross-class netting
      # where the state nets (MA), else the gross positive amount
      st_st_gains = st_st_gains_v,

      # Starting point
      st_start = case_when(
        st_agi.start_point == 0 ~ st_own_base_v,
        st_agi.start_point == 2 ~ txbl_inc,
        TRUE                    ~ agi
      ),

      # Additions: tax-exempt interest (own-state carve-out approximated) and
      # the federal overtime deduction where added back (CO 2026+; only
      # applies to a taxable-income start, where the deduction reduced it)
      st_add_muni = st_agi.add_exempt_int * exempt_int *
                    if_else(st_agi.own_state_exempt == 1, 1 - interest_own_state_share, 1),
      st_add_ot   = st_agi.add_overtime_ded * ot_ded,

      # Subtraction: federal below-the-line (Schedule 1-A) deductions carried
      # into a federal-AGI-start state (AZ TY2025 MCTCP worksheet lines 2-5,
      # entered on Form 140 page 6 item V). Each switch is separate because
      # states adopt them separately
      st_sub_fed_below = st_agi.sub_fed_tip_ded * tip_ded +
                         st_agi.sub_fed_ot_ded * ot_ded +
                         st_agi.sub_fed_auto_int_ded * auto_int_ded +
                         st_agi.sub_fed_senior_ded * senior_ded,

      # Subtraction: the state's OWN tips and overtime rules, which apply per
      # person and without the federal caps and income phase-out: a capped
      # dollar amount (GA 48-7-27(a)(16)-(17)), hospitality tips in full
      # (MT to TY2023), or a share of all overtime pay, base and premium
      # (AL Act 2023-421). The premium is the "half" of time and a half
      own_tips1_v = if_else(st_agi.own_tip_sub_lh == 1, tips1 * tips_lh1, tips1),
      own_tips2_v = if_else(st_agi.own_tip_sub_lh == 1, tips2 * tips_lh2, tips2),
      st_sub_own_tip_ot =
        if_else(st_agi.own_tip_sub_cap > 0,
                pmin(own_tips1_v, st_agi.own_tip_sub_cap) +
                  pmin(own_tips2_v, st_agi.own_tip_sub_cap), 0) +
        pmin(ot1 * OT_PREMIUM_SHARE, st_agi.own_ot_sub_cap) +
        pmin(ot2 * OT_PREMIUM_SHARE, st_agi.own_ot_sub_cap) +
        st_agi.own_ot_excl_share * (ot1 + ot2),

      # Addition: federally-allowed net capital loss beyond the state's own
      # per-year limit (WI $500 through 2022). The federal $3,000 cap makes
      # the add-back exact from capped inputs even though gross losses are
      # larger; diverging state loss carryforwards are not modeled
      # (documented in the state's yaml). MFS federal cap ($1,500) proxied
      # by the joint cap [known-difference, immaterial at PUF frequencies]
      st_add_cap_loss = pmax(0, pmin(pmax(0, -(kg_lt + kg_st)), FED_KG_LOSS_LIMIT) -
                               st_agi.cap_loss_limit),

      # Addition: federal above-the-line HSA deduction reversed where the
      # state does not conform to IRC 223 (CA; HSA account earnings are
      # unobserved and stay untaxed -- documented known-difference)
      st_add_hsa = st_agi.add_hsa * hsa_contr,

      # Additions: federal deductions from IRC sections the state has not
      # adopted, for a taxable-income start (SC TY2025 conforms to the IRC as
      # of 12/31/2024, so SC1040 line e adds back the OBBBA Schedule 1-A
      # deductions and the OBBBA increase in the standard deduction for
      # federal non-itemizers). Vehicle-loan interest is below the line
      # federally (in taxable income, not AGI), so it is added back here
      st_add_fed_obbba = st_agi.add_fed_tip_ded * tip_ded +
                         st_agi.add_fed_senior_ded * senior_ded +
                         st_agi.add_fed_auto_int_ded * auto_int_ded +
                         if_else(itemizing == 1, 0,
                                 pmax(0, std_ded - st_agi.add_std_above)),

      # Addition: the federal deduction for half of self-employment tax, a
      # tax "measured by income" (MI Schedule 1 line 2; MCL 206.30(1))
      st_add_seca = st_agi.add_seca_ded * liab_seca_er,

      st_additions = st_add_muni + st_add_ot + st_add_cap_loss + st_add_hsa +
                     st_add_fed_obbba + st_add_seca + st_ptet_addback,

      # Subtraction: state refunds included in the federal base
      st_sub_ref = st_agi.sub_state_ref * state_ref,

      # Subtraction: US-obligation interest (31 U.S.C. 3124), as an assumed
      # share of taxable interest -- the source split is unobserved
      st_sub_us_int = st_agi.sub_us_int * interest_us_share *
                      pmax(0, txbl_int),

      # Subtraction: Social Security. Full-subtraction share is the greater
      # of the flat share (IL/NY = 1), the CO-style age-conditional full
      # subtraction (primary age proxies the unit), and the all-ages
      # subtraction -- which is a cliff at the AGI limit by default, or
      # phases down po_share per po_step (or fraction) above the limit
      # where a step is encoded (MN 2023+ simplified method: 10% per $4,000)
      ss_age_full   = (st_agi.ss_full_sub_65plus == 1 & age1 >= 65) |
                      (st_agi.ss_full_sub_5564 == 1 & age1 >= 55 & age1 < 65 &
                       agi <= st_agi.ss_5564_agi_limit),
      # ss_allages_sub_share is the share granted BELOW the AGI limit, so a
      # state can gate a PARTIAL subtraction on income (WV 11-21-12(c)(8): 35%
      # in TY2020 and 65% in TY2021, both only where federal AGI is at or below
      # $50,000/$100,000). It defaults to 1, the full-subtraction behavior
      ss_allages_share = case_when(
        st_agi.ss_full_sub_allages != 1           ~ 0,
        age1 < st_agi.ss_allages_min_age          ~ 0,
        agi <= st_agi.ss_allages_agi_limit        ~ st_agi.ss_allages_sub_share,
        is.finite(st_agi.ss_allages_po_step)      ~
          st_agi.ss_allages_sub_share *
            pmax(0, 1 - st_agi.ss_allages_po_share *
                        ceiling((agi - st_agi.ss_allages_agi_limit) /
                                  st_agi.ss_allages_po_step)),
        TRUE                                      ~ 0
      ),
      ss_full_share = pmax(st_agi.ss_sub_share, as.integer(ss_age_full),
                           ss_allages_share),

      # Sliding partial SS subtraction (MN 2017-2022; the frozen 2023+
      # alternative method): min(taxable SS, max amount less rate x excess
      # of provisional income over the threshold), provisional income =
      # AGI less taxable SS plus 50% of gross benefits plus exempt
      # interest (M1M worksheet). The unit takes the better of this and
      # the full-share path below (the statutory greater-of election)
      ss_partial_provisional = agi - txbl_ss + 0.5 * gross_ss + exempt_int,
      st_sub_ss_partial = pmin(
        txbl_ss,
        pmax(0, st_agi.ss_partial_max -
                st_agi.ss_partial_rate *
                  pmax(0, ss_partial_provisional - st_agi.ss_partial_thresh))
      ),

      # CT-style cap on taxable SS as a share of gross benefits: above the
      # full-subtraction AGI limit, the CT-1040 SS Benefit Adjustment
      # Worksheet taxes at most 25% of benefits, i.e. subtracts
      # max(0, taxable SS - 0.25 x gross). The worksheet's min(gross, excess
      # over federal base) is approximated by gross: above the CT AGI limits
      # the federal excess-over-base is essentially always larger than gross
      # benefits (documented known-difference)
      ss_cap_extra = if_else(
        is.finite(st_agi.ss_taxable_gross_cap_share),
        pmax(0, txbl_ss - st_agi.ss_taxable_gross_cap_share * gross_ss),
        0
      ),
      st_sub_ss_full = pmax(txbl_ss * ss_full_share, ss_cap_extra,
                            st_sub_ss_partial),

      # Subtraction: pension/IRA exclusion. Per-person caps summed across
      # qualifying spouses (scalar or age-banded path, computed above).
      # Where SS shares the cap (CO): fully-subtracted SS reduces the cap
      # dollar-for-dollar; otherwise SS claims cap room first
      # KY Schedule P Part I: government pension income attributable to
      # pre-1998 service is excluded in full, outside the cap; the rest of
      # the government pension joins the capped pool. Reads the
      # pension_public and pension_public_pre1998_share optional data
      # columns (S43); inert at their defaults
      st_sub_pens_grand = st_agi.pension_excl_public_grandfather *
                          pmin(pmax(0, pension_public), pmax(0, txbl_pens_dist)) *
                          pmin(1, pmax(0, pension_public_pre1998_share)),
      pens_inc  = txbl_pens_dist +
                  st_agi.pension_excl_incl_ira * txbl_ira_dist -
                  st_sub_pens_grand,
      cap1      = cap1_v,
      cap2      = cap2_v,
      pens_cap  = case_when(
        # MD Worksheet 13A: the cap is reduced by GROSS SS/RR benefits
        # received (whether or not federally taxable); per-spouse SS
        # attribution is unobserved, so the unit's combined cap nets total
        # gross benefits (documented approximation)
        st_agi.pension_cap_less_gross_ss == 1 ~ pmax(0, cap1 + cap2 - gross_ss),
        st_agi.pension_cap_incl_ss == 0 ~ cap1 + cap2,
        ss_full_share >= 1              ~ pmax(0, cap1 + cap2 - txbl_ss),
        TRUE                            ~ cap1 + cap2
      ),
      st_sub_ss_cap = if_else(st_agi.pension_cap_incl_ss == 1 & ss_full_share < 1,
                              pmin(txbl_ss * (1 - ss_full_share), pens_cap),
                              0),
      st_sub_pens_raw = pmin(pens_inc, pmax(0, pens_cap - st_sub_ss_cap)),

      # Phase-out of the pension exclusion above a federal-AGI threshold,
      # in one of two forms. Where a rate is set the reduction is in
      # DOLLARS per dollar of income above the threshold (MT: "your
      # retirement exemption is reduced $2 for every $1 that your federal
      # adjusted gross income is over $34,260", inst_2017 p.19, applied
      # once to the combined per-spouse exclusion). Otherwise it is
      # proportional (ME 36 M.R.S. 5122(2)(M-3), TY2025+: the non-military
      # deduction is reduced by (FAGI - threshold) / width, to zero; the
      # worksheet's 4-decimal ratio rounding is a documented approximation).
      # .inf threshold = no phase-out
      st_sub_pens_raw = if_else(
        st_agi.pension_excl_po_rate > 0,
        pmax(0, st_sub_pens_raw - st_agi.pension_excl_po_rate *
                pmax(0, agi - st_agi.pension_excl_po_thresh)),
        st_sub_pens_raw *
          pmin(1, pmax(0, 1 - (agi - st_agi.pension_excl_po_thresh) /
                             st_agi.pension_excl_po_width))
      ),

      # Senior standard deduction against ALL income (MI Tier 2/3 Michigan
      # Standard Deduction, MCL 206.30(9)(b)/(e)): a per-return amount
      # (filing-status mapped) for units whose OLDER spouse is at least
      # senior_std_min_age and below the ineligible age (MI Tier 1 uses the
      # pension subtraction instead). Below the no-net age (MI Tier 3, born
      # after 1952), the amount is reduced by taxable Social Security (the
      # 2026-2028 statutory suspension enters via net_ss_share) and the
      # exemption amounts, replicating the Worksheet 2 netting; at/above it
      # (MI Tier 2) the full amount applies. Mutually exclusive with the
      # pension subtraction on the form -- the unit takes the better. The
      # military-pay/military-retirement reductions are unobserved
      # (known-difference)
      senior_std_age = pmax(age1, if_else(filing_status == 2 & !is.na(age2),
                                          age2, age1)),
      senior_std_exempt_amt = st_exempt.personal_amount *
                                (1 + (filing_status == 2)) +
                              st_exempt.dep_amount * n_dep,
      st_senior_std = case_when(
        senior_std_age < st_agi.senior_std_min_age ~ 0,
        senior_std_age >= st_agi.senior_std_ineligible_min_age ~ 0,
        senior_std_age >= st_agi.senior_std_no_net_min_age ~
          st_agi.senior_std_amount,
        TRUE ~ pmax(0, st_agi.senior_std_amount -
                       st_agi.senior_std_net_ss_share * txbl_ss -
                       senior_std_exempt_amt)
      ),

      st_sub_pens = pmax(st_sub_pens_raw, st_senior_std) + st_sub_pens_grand,
      st_sub_ss   = st_sub_ss_full + st_sub_ss_cap,

      # Subtraction: senior investment income (MI Schedule 1, MCL
      # 206.30(1)(p), born-before-1946 only -- encoded as a year-keyed
      # minimum age on the older spouse). Interest, dividends, and positive
      # net capital gains up to a per-return cap (filing-status mapped)
      # reduced by the retirement subtraction taken; the military/railroad
      # and elderly-credit reductions are unobserved (known-difference)
      st_sub_senior_inv = if_else(
        pmax(age1, if_else(filing_status == 2 & !is.na(age2), age2, age1)) >=
          st_agi.senior_inv_min_age,
        pmin(pmax(0, txbl_int + div_ord + div_pref + pmax(0, kg_lt + kg_st)),
             pmax(0, st_agi.senior_inv_cap - st_sub_pens)),
        0
      ),

      # CT-style share-based pension/annuity and IRA subtraction: statutory
      # phase-in shares times the AGI-banded factor (the 2019-2023 cliff and
      # the 2024+ published phase-out table; retire_factor computed above).
      # Military/railroad/teacher pensions have separate CT subtractions but
      # are unobservable subsets of pension income (known-difference)
      # HI N-11 line 13: where pension_sub_er_funded_only is set the share
      # applies to public pensions in full plus the employer-funded share of
      # the private remainder (elective deferrals and employee contributions
      # stay taxable). Reads pension_public and pension_er_funded_share
      # (S43); the defaults 0 and 1 reproduce the whole-pool subtraction
      pens_share_pool = if_else(
        st_agi.pension_sub_er_funded_only == 1,
        pmin(pmax(0, pension_public), pmax(0, txbl_pens_dist)) +
          pension_er_funded_share *
          pmax(0, txbl_pens_dist - pmax(0, pension_public)),
        pmax(0, txbl_pens_dist)
      ),
      st_sub_retire_share = retire_factor *
        (st_agi.pension_sub_share * pens_share_pool +
         st_agi.ira_sub_share     * pmax(0, txbl_ira_dist)),

      # Broad retirement exclusion (GA-style): each eligible spouse may use a
      # limited amount against own earned income first and then against
      # retirement-type unearned income. Jointly held non-wage income is split
      # equally because ownership is not observed in the PUF.
      st_retir_n = 1 + (filing_status == 2),
      st_retir_other_earned = sole_prop + (part_active - part_active_loss) +
                              scorp + farm,
      # Passive pass-through and other income count where the state's list
      # reaches them (GA "retirement income"); DE's eligible retirement
      # income stops at dividends, net gains, interest, net rental income from
      # real property and qualified plans (retirement_excl_incl_passthru 0)
      st_retir_unearned = txbl_int + div_ord + div_pref + kg_lt + kg_st +
                          net_rent + txbl_pens_dist + txbl_ira_dist +
                          st_agi.retirement_excl_incl_passthru *
                            ((part_passive - part_passive_loss) + other_inc),
      st_retir_cap1 = if_else(age1 >= st_agi.retirement_excl_min_age,
                               if_else(age1 >= 65,
                                       st_agi.retirement_excl_65plus,
                                       st_agi.retirement_excl_under65), 0),
      st_retir_cap2 = if_else(filing_status == 2 & !is.na(age2) &
                               age2 >= st_agi.retirement_excl_min_age,
                               if_else(age2 >= 65,
                                       st_agi.retirement_excl_65plus,
                                       st_agi.retirement_excl_under65), 0),
      st_retir_earned1 = pmax(0, wages1 + st_retir_other_earned / st_retir_n),
      st_retir_earned2 = pmax(0, wages2 + st_retir_other_earned / st_retir_n),
      st_retir_earned_take1 = pmin(st_retir_cap1,
                                   pmin(st_agi.retirement_excl_earned_cap,
                                        st_retir_earned1)),
      st_retir_earned_take2 = pmin(st_retir_cap2,
                                   pmin(st_agi.retirement_excl_earned_cap,
                                        st_retir_earned2)),
      st_retir_unearned_each = pmax(0, st_retir_unearned / st_retir_n),
      st_retirement_excl = if_else(
        st_agi.retirement_excl_style == 1,
        st_retir_earned_take1 + st_retir_earned_take2 +
          pmin(pmax(0, st_retir_cap1 - st_retir_earned_take1),
               st_retir_unearned_each) +
          pmin(pmax(0, st_retir_cap2 - st_retir_earned_take2),
               st_retir_unearned_each),
        0
      ),

      # Subtraction: flat per-person aged deduction with dollar-for-dollar
      # income-based reduction (VA-style). Each spouse at/above the minimum
      # age contributes the per-person amount; persons at/above the no-test
      # age (VA: born on or before 1/1/1939, encoded as a year-keyed age)
      # keep the full amount regardless of income. The remainder is reduced
      # $1 for each $1 the phase-out income base (federal AGI, or federal AGI
      # less taxable Social Security) exceeds the filing-status threshold.
      # MFS combined-spouse income is unobserved (own income used;
      # known-difference)
      st_age_q1  = age1 >= st_agi.age_ded_min_age,
      st_age_q2  = filing_status == 2 & !is.na(age2) &
                   age2 >= st_agi.age_ded_min_age,
      st_age_gf1 = st_age_q1 & age1 >= st_agi.age_ded_no_test_min_age,
      st_age_gf2 = st_age_q2 & age2 >= st_agi.age_ded_no_test_min_age,
      st_age_po_income = st_age_po_income_v,

      # Own-income cap (WV Schedule M line 47 box (c): "ONLY THE INCOME OF
      # THE SPOUSE WHO MEETS THE ELIGIBILITY REQUIREMENTS QUALIFIES", up to
      # the per-person amount). Earned income is observed per spouse; the
      # rest of federal AGI is not attributable, so a joint return splits it
      # evenly (documented convention)
      st_age_other_inc = pmax(0, agi - pmax(0, ei1) -
                                 if_else(filing_status == 2, pmax(0, ei2), 0)),
      st_age_own1 = pmax(0, ei1) +
                    if_else(filing_status == 2, st_age_other_inc / 2, st_age_other_inc),
      st_age_own2 = pmax(0, ei2) + st_age_other_inc / 2,
      st_age_amt1 = if_else(st_agi.age_ded_own_income_cap == 1,
                            pmin(st_agi.age_ded_amount, st_age_own1),
                            st_agi.age_ded_amount),
      st_age_amt2 = if_else(st_agi.age_ded_own_income_cap == 1,
                            pmin(st_agi.age_ded_amount, st_age_own2),
                            st_agi.age_ded_amount),
      st_sub_age_pot = st_age_amt1 * st_age_gf1 + st_age_amt2 * st_age_gf2 +
                       pmax(0, st_age_amt1 * (st_age_q1 & !st_age_gf1) +
                               st_age_amt2 * (st_age_q2 & !st_age_gf2) -
                               pmax(0, st_age_po_income -
                                       st_agi.age_ded_po_thresh)),

      # Aged-deduction offsets, where the state reduces the aged amount by
      # other retirement-related subtractions already claimed:
      #   SC 12-6-1170(B): reduced by the retirement deduction (12-6-1170(A))
      #   WV 11-21-12(c)(9): Schedule M line 47 box (d) reduces each person's
      #     $8,000 by that person's lines 29-34, which include the SOCIAL
      #     SECURITY subtraction
      # Both are applied at the unit level against the whole subtraction --
      # exact for single filers and both-qualifying couples (each cap sits
      # below the aged amount); a couple where only the non-qualifying spouse
      # claims the offset subtraction is over-offset by up to that spouse's
      # amount (documented approximation)
      st_sub_age_pot = pmax(0, st_sub_age_pot -
                               st_agi.age_ded_less_pension_sub * st_sub_pens -
                               st_agi.age_ded_less_ss_sub * st_sub_ss),

      # Age-package vs EITC/CLI mutual exclusivity (VA Form 760 Line 4 /
      # Schedule ADJ Line 17 rules): a return claiming the aged deduction or
      # any aged/blind exemption add-on may not claim the CLI or state EITC,
      # household-wide. The unit takes whichever side is worth more,
      # approximating the package's value at the top schedule rate and the
      # EITC side at the best available match rate (documented
      # approximation; both uncapped by liability here). Downstream:
      # st_exempt zeroes the add-ons when forgone; st_credits zeroes the
      # EITC/CLI when taken
      st_age_addl_pot = st_exempt.aged_addl *
                          ((age1 >= 65) +
                           (filing_status == 2 & !is.na(age2) & age2 >= 65)) +
                        st_exempt.blind_addl *
                          (coalesce(blind1, 0) + (!is.na(blind2) & blind2)),
      st_age_package_exists = (st_sub_age_pot + st_age_addl_pot) > 0,
      st_age_package_forgone = as.integer(
        st_agi.age_excl_eitc == 1 & st_age_package_exists & eitc > 0 &
          pmax(st_credits.eitc_match, st_credits.eitc_match_alt) * eitc >
            st_top_rate * (st_sub_age_pot + st_age_addl_pot)
      ),
      st_age_package_taken = as.integer(
        st_agi.age_excl_eitc == 1 & st_age_package_exists &
          st_age_package_forgone == 0
      ),
      st_sub_age = st_sub_age_pot * (1 - st_age_package_forgone),

      # Subtraction: unemployment benefits included in the federal base
      # (VA; MD RELIEF Act 2020-21 adds an AGI cliff)
      st_sub_ui = st_agi.sub_ui_share * pmax(0, ui) *
                  (agi < st_agi.sub_ui_agi_limit) +
                  # WI Schedule SB line 3 worksheet (71.05(6)(b)8, the
                  # pre-1987 federal rule): only the lesser of the benefits
                  # or half of federal AGI over a base (less taxable Social
                  # Security and state refunds) is taxable; the rest is
                  # subtracted
                  st_agi.sub_ui_worksheet *
                  (pmax(0, ui) - pmin(pmax(0, ui),
                                      0.5 * pmax(0, agi - st_agi.sub_ui_worksheet_base -
                                                    st_agi.sub_ui_worksheet_net_ss_ref *
                                                      (txbl_ss + state_ref)))),

      # Subtraction: two-income married couple (MD Form 502 line 14 /
      # 10-207(y)): the lesser-earning spouse's income up to the cap,
      # earned income proxying the form's income-attribution worksheet
      st_sub_twoearner = if_else(
        filing_status == 2,
        pmin(st_agi.twoearner_sub_max,
             pmax(0, pmin(pmax(0, wages1 + st_retir_other_earned / 2),
                          pmax(0, wages2 + st_retir_other_earned / 2)))),
        0
      ),

      # Subtraction: a share of charitable contributions for federal
      # non-itemizers in excess of the floor (CO 100%; MN 50% -- MN keys on
      # MN itemizing, proxied by the federal election [known-difference])
      st_sub_char = if_else(itemizing != 1 & is.finite(st_agi.sub_char_nonitem_floor),
                            st_agi.sub_char_nonitem_share *
                              pmax(0, char_cash + char_noncash -
                                      st_agi.sub_char_nonitem_floor),
                            0),

      # Subtraction: partial exclusion of net long-term capital gain (ND 40%,
      # SC 44%) and qualified dividends (ND 40%). The gain base is net LT gain
      # in excess of net ST loss (the smaller of net LT gain and net LT gain
      # less net ST loss), matching the ND/SC worksheets. With
      # cap_gains_base_lt_only the base is net LT gain alone, short-term items
      # ignored, on a return with a net capital gain (AZ Form 140 worksheet)
      st_cap_gain_base = if_else(
        st_agi.cap_gains_base_lt_only == 1,
        if_else(kg_lt + kg_st > 0, pmax(0, kg_lt), 0),
        pmax(0, kg_lt + pmin(0, kg_st))
      ),

      # The gain exclusion is the GREATER of a share of the eligible base and
      # a flat dollar amount capped at that base (VT 32 V.S.A. 5811(21)(B)(ii)
      # takes the greater of a flat $5,000 and 40% of eligible gain), and the
      # whole exclusion may then be capped at a share of federal taxable
      # income (VT IN-153 Part III line 20: 40% of federal taxable income).
      # Both extras default off -- flat 0 and ceiling Inf -- so share-only
      # states (ND/SC/WI) are unaffected
      # (the ceiling is guarded on is.finite: the default Inf share times a
      # zero taxable income would otherwise be NaN, not Inf). Gain above
      # cap_gains_full_excl_above is excluded outright (AR1000D line 7b caps
      # the gain taxed at 50% at $10,000,000); the default Inf leaves one tier
      st_cap_gain_tier1 = pmin(st_cap_gain_base, st_agi.cap_gains_full_excl_above),
      st_sub_capgain_uncapped =
        pmax(st_agi.cap_gains_excl_share * st_cap_gain_tier1,
             pmin(st_agi.cap_gains_excl_flat, st_cap_gain_tier1)) +
        (st_cap_gain_base - st_cap_gain_tier1) +
        st_agi.div_excl_share * pmax(0, div_pref),
      st_sub_capgain = if_else(
        is.finite(st_agi.cap_gains_excl_txbl_share),
        pmin(st_sub_capgain_uncapped,
             st_agi.cap_gains_excl_txbl_share * pmax(0, txbl_inc)),
        st_sub_capgain_uncapped
      ),

      # Business income carve-out (OH IT BUS, ORC 5747.01(A)(28)): the first
      # bus_ded_cap of positive business income is deducted; the excess stays
      # in the base but is carved out of the graduated schedule and taxed at
      # st_ord.bus_rate in calc_st_tax. st_bid is exposed for the modified-
      # state-AGI addback (st_income_base 7/8; OH MAGI, 5747.01(JJ)). Business
      # income proxied by Schedule C/F and pass-through components; rental
      # income and >=20%-owner compensation reclassification are unobserved
      # (documented known-differences)
      st_bus_inc  = pmax(0, sole_prop + part + scorp + farm),
      st_bid      = st_agi.bus_carveout * pmin(st_bus_inc, st_agi.bus_ded_cap),
      st_bus_excess = st_agi.bus_carveout *
                      pmax(0, st_bus_inc - st_agi.bus_ded_cap),

      # Flat SHARE of business income subtracted (MO 143.022 business income
      # deduction), as against Ohio's cap-and-carve-out above. The worksheet
      # base is the same Schedule C / Schedule E Part 2 / Schedule F pool
      # floored at zero ("amount cannot be less than zero"); Missouri's own
      # worksheet floors the Schedule C line separately before combining,
      # which differs only for a unit with a Schedule C loss against
      # pass-through profit (documented in the state's yaml)
      st_sub_bus_excl = st_agi.bus_excl_share * st_bus_inc,

      # Senior INTEREST exemption, a per-return dollar amount available
      # where either spouse meets the age test (MT: "If you are single and
      # age 65 or older ... you can exempt up to $800 of the interest
      # income ... if you are married and are filing a joint return with
      # your spouse and at least one of you is age 65 or older ... up to
      # $1,600", inst_2023). Distinct from the senior INVESTMENT cap above,
      # which reaches dividends and gains as well and nets the retirement
      # subtraction
      st_sub_senior_int = if_else(
        pmax(age1, if_else(filing_status == 2 & !is.na(age2), age2, age1)) >=
          st_agi.int_excl_min_age,
        pmin(pmax(0, txbl_int), st_agi.int_excl_senior),
        0
      ),

      st_subtractions = st_sub_ref + st_sub_us_int + st_sub_ss + st_sub_pens +
                        st_sub_char + st_retirement_excl + st_sub_capgain +
                        st_sub_retire_share + st_sub_age + st_sub_ui +
                        st_sub_senior_inv + st_sub_twoearner + st_bid +
                        st_sub_bus_excl + st_sub_pens_tier +
                        st_sub_senior_int + st_sub_fed_below +
                        st_sub_own_tip_ot,

      # State income base
      st_agi = st_start + st_additions - st_subtractions
    ) %>%
    select(all_of(return_vars$calc_st_agi)) %>%
    return()
}
