#-------------------------------------------
# Function to calculate state tax credits
#-------------------------------------------

# Set return variables for function
return_vars$calc_st_credits = c('st_hh_credit', 'st_eitc', 'st_ctc',
                                'st_dep_credit', 'st_cdctc', 'st_family_credit',
                                'st_exempt_credit', 'st_earned_credit', 'st_yctc',
                                'st_pct_credit', 'st_cli', 'st_ded_credit',
                                'st_lic', 'st_kg_credit', 'st_step_credit',
                                'st_pov_credit', 'st_elderly_credit',
                                'st_age_credit', 'st_retire_credit',
                                'st_senior_credit', 'st_jfc',
                                'st_forgive_credit', 'st_percap_credit',
                                'st_care_credit', 'st_lictr',
                                'st_marriage_credit', 'st_twoearner_credit',
                                'st_item_credit', 'st_char_credit', 'st_stfc',
                                'st_care_home_credit',
                                'st_credits_nonref', 'st_credits_ref')


calc_st_credits = function(tax_unit, fill_missings = F, credit_tables = NULL) {

  #----------------------------------------------------------------------------
  # Calculates state credits, orchestrating the five credit-family modules
  # (2026-07-17 review item #6):
  #   - st_credits_household.R : NY household credit, CA exemption credits,
  #                              UT taxpayer tax credit (credit in lieu of
  #                              deductions), CT Table E rate, KY family-size
  #                              rate, IL/CT property tax credit
  #   - st_credits_earned.R    : EITC matches (incl. the VA option choice and
  #                              CLI), CalEITC-style independent credits,
  #                              young-child credits
  #   - st_credits_child.R     : IL/NY/CO/UT child credits, CO FATC, AZ
  #                              dependent credit
  #   - st_credits_care.R      : CDCTC match and NY care-credit styles
  #   - st_credits_senior.R    : UT retirement/SS credits, OH banded
  #                              retirement + senior credits
  # Dense schedules are supplied through credit_tables instead of
  # state-specific code. Cross-family dependencies flow through arguments:
  # the household credit feeds the NY EITC offset, and the chosen state
  # EITC feeds the IL child credit.
  #
  # Two credits depend on REMAINING tax under the state's credit ordering
  # and are computed here after the family modules: the OH joint filing
  # credit (5747.05(E): banded share of tax net of the credits that precede
  # it under 5747.98) and the OH 2017-18 EITC limitation (50% of the same
  # remaining-tax quantity above the income threshold). For all other
  # nonrefundable credits, ordering does not change final liability.
  #
  # v1 approximations (documented known-differences):
  #  - NY ESCC style 1 folds the pre-TCJA ACTC into full refundability
  #  - CO CTC style 1 attributes the federal credit to under-6 children
  #    proportionally by child count
  #  - CO FATC's stepped phase-out is approximated linearly
  #  - MFS household credit uses own (not combined) AGI
  #  - NY college tuition and IL K-12 credits are data-limited (not computed)
  #  - the OH JFC qualifying-income test uses each spouse's earned income
  #
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #   - credit_tables (df)   : dense schedules (see build_state_credit_tables)
  #
  # Returns: dataframe of following variables:
  #   - st_hh_credit (dbl)      : household credit (nonrefundable)
  #   - st_eitc (dbl)           : state EITC
  #   - st_ctc (dbl)            : state child credits (incl. CO FATC)
  #   - st_dep_credit (dbl)     : dependent credit (AZ-style)
  #   - st_cdctc (dbl)          : state child/dependent care credit
  #   - st_family_credit (dbl)  : family-size percentage-of-tax credit
  #   - st_exempt_credit (dbl)  : exemption credits (CA/OH-style)
  #   - st_earned_credit (dbl)  : independent earned-income credit
  #   - st_yctc (dbl)           : state young-child credit
  #   - st_pct_credit (dbl)     : percentage-of-tax credit (CT Table E)
  #   - st_cli (dbl)            : credit for low-income individuals (VA)
  #   - st_ded_credit (dbl)     : credit in lieu of deductions (UT)
  #   - st_age_credit (dbl)     : retirement/SS credit (UT)
  #   - st_retire_credit (dbl)  : banded retirement income credit (OH)
  #   - st_senior_credit (dbl)  : senior citizen credit (OH)
  #   - st_jfc (dbl)            : joint filing credit (OH)
  #   - st_forgive_credit (dbl) : poverty-based forgiveness credit (PA)
  #   - st_percap_credit (dbl)  : per-person credit (ID grocery credit)
  #   - st_marriage_credit (dbl): two-earner marriage credit (MN)
  #   - st_twoearner_credit (dbl): married couple credit (WI)
  #   - st_item_credit (dbl)    : itemized-deduction credit (WI)
  #   - st_char_credit (dbl)    : charitable contribution credit (VT)
  #   - st_care_home_credit (dbl): licensed family child care home credit (CT)
  #   - st_credits_nonref (dbl) : total nonrefundable credits
  #   - st_credits_ref (dbl)    : total refundable credits
  #----------------------------------------------------------------------------

  req_vars = c(

    # Tax unit attributes
    'agi',               # (dbl)  federal AGI
    'exempt_int',        # (dbl)  tax-exempt interest (PA forgiveness income)
    'alimony',           # (dbl)  alimony received (PA forgiveness income)
    'st_agi',            # (dbl)  state income base
    'st_ptet_credit',    # (dbl)  owner credit for a pass-through entity tax (calc_st_ptet)
    'st_txbl_inc',       # (dbl)  state taxable income (MN marriage credit)
    'st_additions',      # (dbl)  additions to the federal AGI base
    'st_bid',            # (dbl)  business carve-out deduction (OH MAGI addback)
    'st_exempt',         # (dbl)  state exemption allowance (means-test bases)
    'st_tax_pre_credit', # (dbl)  state tax before credits
    'st_age_package_taken', # (int) aged package claimed under exclusivity (calc_st_agi)
    'eitc',              # (dbl)  federal EITC
    'ctc_nonref',        # (dbl)  federal CTC, nonrefundable portion
    'ctc_ref',           # (dbl)  federal CTC, refundable portion
    'cdctc_nonref',      # (dbl)  federal CDCTC, nonrefundable portion
    'cdctc_ref',         # (dbl)  federal CDCTC, refundable portion
    'cdctc_potential',   # (dbl)  federal CDCTC before the tax-liability limit
    'cdctc_takeup',      # (int)  federal CDCTC take-up draw (own-computation credits share it)
    'liab_bc',           # (dbl)  federal tax before credits (KY 2441-K liability limit)
    'ftc',               # (dbl)  federal foreign tax credit (same limit)
    'ed_nonref',         # (dbl)  federal education credits, nonrefundable (NY IT-213 Wks A line 8)
    'savers_nonref',     # (dbl)  federal saver's credit, nonrefundable (same)
    'ei',                # (dbl)  federal earned income (NY IT-213 Wks C line 4a)
    'liab_pr_ee',        # (dbl)  employee payroll + SE tax (Sch. 8812 3+-child alternative)
    'liab_add_med',      # (dbl)  Additional Medicare Tax (same)
    'care_exp',          # (dbl)  eligible dependent care expenses
    'kg_lt',             # (dbl)  net long-term capital gain (MT capital gains credit)
    'kg_st',             # (dbl)  net short-term capital gain (MT capital gains credit)
    'salt_prop',         # (dbl)  state/local real estate taxes paid
    'salt_pers',         # (dbl)  state/local personal property taxes paid
    'salt_item_ded',     # (dbl)  federal SALT deduction, capped (UT ded credit)
    'item_ded',          # (dbl)  federal itemized deductions post-limitation
    'std_ded',           # (dbl)  federal standard deduction (UT ded credit)
    'itemizing',         # (bool) whether unit itemizes federally
    'gross_ss',          # (dbl)  gross Social Security benefits (ME STFC income)
    'txbl_ss',           # (dbl)  taxable Social Security benefits (UT SS credit)
    'st_sub_ss',         # (dbl)  state Social Security subtraction (ND marriage credit)
    'txbl_pens_dist',    # (dbl)  taxable pension distributions (OH retirement credit)
    'txbl_ira_dist',     # (dbl)  taxable IRA distributions (OH retirement credit)
    'dep_age1',          # (int)  age of youngest dependent (NA if none)
    'dep_age2',          # (int)  age of second dependent (NA if none)
    'dep_age3',          # (int)  age of third dependent (NA if none)
    'n_dep',             # (int)  number of dependents
    'n_dep_ctc',         # (int)  federal CTC-qualifying dependent count
    'n_dep_eitc',        # (int)  federal EITC-qualifying dependent count
    'filing_status',     # (int)  filing status (1 single, 2 MFJ, 3 MFS, 4 HoH)
    'dep_status',        # (bool) whether filer is a dependent
    'age1',              # (int)  age of primary filer
    'disabled1',         # (lgl)  optional data; schema default FALSE (percap eligibility)
    'disabled2',         # (lgl)  optional data; schema default FALSE
    'hh_resources_inc',  # (dbl)  optional data; schema default 0 (nontaxable household income)
    'child_care_homes_owned', # (int) optional data; schema default 0 (CT child care home credit)
    'dep_disabled_n',    # (int)  optional data; schema default 0 (disabled dependents, care credit)
    'spouse_agi_mfs',    # (dbl)  optional data; schema default 0 (KY family size, HI N-311, PA SP)
    'has_spouse_agi_mfs',# (lgl)  whether spouse_agi_mfs was published for the record
    'living_apart',      # (lgl)  optional data; schema default FALSE
    'nontax_support_inc',# (dbl)  optional data; schema default 0 (PA Schedule SP nontaxable support)
    'age2',              # (int)  age of secondary filer (NA if none)
    'blind1',            # (bool) whether primary filer is blind
    'blind2',            # (bool) whether secondary filer is blind
    'ei1',               # (dbl)  primary earned income for independent EITCs
    'ei2',               # (dbl)  secondary earned income for independent EITCs
    'wages1',            # (dbl)  primary wages for zero-income child credits
    'wages2',            # (dbl)  secondary wages for zero-income child credits
    'sole_prop1',        # (dbl)  primary Schedule C income/loss (earned income net of losses)
    'sole_prop2',        # (dbl)  secondary Schedule C income/loss
    'farm1',             # (dbl)  primary Schedule F income/loss
    'farm2',             # (dbl)  secondary Schedule F income/loss
    'part_se1',          # (dbl)  primary partnership SE income/loss
    'part_se2',          # (dbl)  secondary partnership SE income/loss
    'sole_prop',         # (dbl)  Schedule C income/loss
    'other_inc',         # (dbl)  other income; negative = NOL carried in (NM LICTR add-back)
    'rent_loss',         # (dbl)  rental loss component (NM LICTR modified gross income)
    'part_active_loss',  # (dbl)  active partnership loss component (NM LICTR)
    'part_passive_loss', # (dbl)  passive partnership loss component (NM LICTR)
    'sch_e',             # (dbl)  Schedule E income/loss
    'farm',              # (dbl)  Schedule F income/loss
    'txbl_int',          # (dbl)  taxable interest (earned-credit investment test)
    'div_ord',           # (dbl)  ordinary dividends (earned-credit investment test)
    'div_pref',          # (dbl)  qualified dividends (earned-credit investment test)
    'txbl_kg',           # (dbl)  taxable net capital gain (earned-credit investment test)
    'net_rent',          # (dbl)  net rental and royalty income (earned-credit investment test)
    'net_estate',        # (dbl)  net estate and trust income (earned-credit investment test)

    # State tax law (scalar; vector table params accessed by column name),
    # declared per credit-family module
    st_credits_household_req_vars,
    st_credits_earned_req_vars,
    st_credits_child_req_vars,
    st_credits_care_req_vars,
    st_credits_senior_req_vars,

    # Ordered-credit parameters read here (JFC and the EITC liability cap)
    # Limited income credit / no-tax status (MA)
    'st_credits.lic_rate',
    'st_credits.lic_thresh',
    'st_credits.lic_per_dep',
    'st_credits.lic_income_base',
    'st_credits.lic_thresh_aged',      # (dbl) higher threshold where either filer meets the age test (IA)
    'st_credits.lic_aged_min_age',     # (dbl) that age test (IA 65)
    'st_credits.lic_band_mult',        # (dbl) no credit above this multiple of the threshold (MA 1.75; Inf = none)
    'st_credits.kg_credit_rate',       # (dbl) nonrefundable credit as a share of net capital gain (MT 0.02)
    'st_credits.elderly_credit_style', # (int) 1 = banded refundable elderly credit from the elderly_credit table (IN)
    'st_credits.elderly_credit_min_age', # (dbl) age for that credit
    'st_credits.elderly_credit_income_base', # (int) st_income_base enum for its income bands
    'st_credits.stepcred1_amount',      # (dbl) stepped flat credit 1: maximum per return (AR)
    'st_credits.stepcred1_thresh',      # (dbl) state taxable income up to which the maximum applies
    'st_credits.stepcred1_step',        # (dbl) income step above the threshold
    'st_credits.stepcred1_reduction',   # (dbl) reduction per step (or part of a step)
    'st_credits.stepcred1_joint_mode',  # (int) 1 = joint table (all four doubled); 2 = single table at joint income, doubled
    'st_credits.stepcred2_amount',      # (dbl) stepped flat credit 2: maximum per return (AR)
    'st_credits.stepcred2_thresh',      # (dbl) state taxable income up to which the maximum applies
    'st_credits.stepcred2_step',        # (dbl) income step above the threshold
    'st_credits.stepcred2_reduction',   # (dbl) reduction per step (or part of a step)
    'st_credits.stepcred2_joint_mode',  # (int) 1 = joint table (all four doubled); 2 = single table at joint income, doubled
    'st_credits.jfc_cap',
    'st_credits.jfc_min_each_income',
    'st_credits.jfc_income_base',
    'st_credits.jfc_magi_limit',
    'st_credits.jfc_magi_limit_base',
    'st_credits.child_care_home_credit', # (dbl) refundable amount per licensed child care home owned (CT)
    'st_credits.eitc_liab_cap_thresh',
    'st_credits.eitc_liab_cap_share',
    'st_credits.eitc_liab_cap_base',
    'st_credits.ctc_refundable',
    'st_credits.ctc_cdctc_greater_of', # (0/1) child and care credits are alternatives
    'st_credits.cdctc_ref_cap',        # (dbl) cap on the refundable care-credit portion (ME $500)
    'st_credits.cdctc_ref_agi_limit',  # (dbl) federal AGI at or below which it is refundable (LA $25,000)
    'st_credits.cdctc_ref_excess_only', # (0/1) only the excess over pre-credit state tax is refundable (MD 21B)
    'st_credits.percap_refundable',
    'st_credits.percap_max',        # (dbl) per-return cap on the per-person credit (AZ $100; Inf = none)
    'st_credits.lictr_refundable',
    'st_credits.stfc_refundable',
    'st_credits.mc_style',
    'st_credits.mc_min_lesser_income',
    'st_credits.mc_min_joint_txbl',
    'st_credits.mc_max',
    'st_credits.mc_share_offset',
    'st_credits.mc_retirement_split_share',
    'st_credits.mc_retirement_net_ss_sub',
    'st_credits.twoearner_rate',
    'st_credits.twoearner_max',
    'st_credits.item_credit_rate',
    'st_credits.item_credit_flat',   # (dbl) flat credit per taxpayer for a state itemizer (GA Form 500 line 19)
    'st_credits.char_credit_rate',     # (dbl) rate on capped charitable contributions (VT 0.05)
    'st_credits.char_credit_base_cap', # (dbl) contribution base cap (VT $20,000)
    'char_cash',         # (dbl) cash charitable contributions (char credit base)
    'char_noncash',      # (dbl) non-cash charitable contributions
    'st_credits.item_credit_incl_medical',
    'st_credits.item_credit_incl_mortgage',
    'st_credits.item_credit_incl_investment',
    'st_credits.item_credit_incl_charity',
    'st_credits.item_credit_incl_casualty',
    'st_std_ded',        # (dbl) state standard deduction (WI itemized credit)
    # As-if-itemizing amounts (see st_ded.R): WI Schedule 1 computes the
    # itemized-deduction credit from federal Schedule A amounts whether or
    # not the unit itemized federally
    'med_item_ded_potential',      # (dbl) deductible medical (WI itemized credit)
    'mort_int_item_ded_potential', # (dbl) deductible mortgage interest
    'inv_int_item_ded_potential',  # (dbl) deductible investment interest
    'char_item_ded_potential',     # (dbl) deductible charitable
    'casualty_item_ded_potential'  # (dbl) deductible casualty losses
  )

  tax_unit %<>%
    parse_calc_fn_input(req_vars, fill_missings)

  # Credit-family modules (cross-family inputs passed explicitly)
  hh     = st_credits_household(tax_unit, credit_tables)
  earn   = st_credits_earned(tax_unit, hh$st_hh_credit, credit_tables,
                             st_exempt_credit = hh$st_exempt_credit)
  child  = st_credits_child(tax_unit, earn$st_eitc)
  care   = st_credits_care(tax_unit, credit_tables)
  senior = st_credits_senior(tax_unit)

  # Where the child credit and the care credit are alternatives rather than
  # both claimable (OK 68 O.S. 2357.43: the greater of 20% of the federal CDCC
  # and 5% of the federal CTC), zero the smaller leg. Done here, before either
  # feeds the OH credit ordering or the refundable/nonrefundable split, so the
  # reported st_ctc and st_cdctc are the amounts actually claimed and every
  # downstream aggregation reconciles without knowing about the election
  greater_of = tax_unit$st_credits.ctc_cdctc_greater_of == 1
  ctc_wins   = greater_of & child$st_ctc >= care$st_cdctc
  cdctc_wins = greater_of & care$st_cdctc >  child$st_ctc
  child$st_ctc[cdctc_wins] = 0
  care$st_cdctc[ctc_wins]  = 0

  # Percentage-of-tax credits and aggregation
  # The family-size percentage applies to tax net of the personal tax
  # credits (KY Form 740: line 17 Section B/Schedule ITC credits subtract
  # before the line 21 family-size multiplication)
  st_family_credit = if_else(tax_unit$st_credits.family_credit_style == 1,
                             pmax(0, tax_unit$st_tax_pre_credit -
                                     hh$st_exempt_credit) *
                               hh$family_credit_rate,
                             0)
  st_pct_credit = hh$pct_credit_rate * pmax(0, tax_unit$st_tax_pre_credit)

  # Refundable/nonrefundable split of the care credit: the refundable
  # portion is capped at cdctc_ref_cap (ME 5218 "refundable up to $500"),
  # remainder nonrefundable; .inf keeps the all-or-nothing split. Louisiana
  # instead makes refundability turn on income -- the credit is refundable at
  # or below $25,000 of federal AGI and nonrefundable above it (R.S. 47:297.4)
  # Arkansas makes the same credit refundable only for care at an approved
  # early-childhood facility (AR1000F payments line 43), which is unobserved:
  # cdctc_ref_qual_share is the assumed qualifying share. A unit taking a
  # low-income alternative (VT) has it wholly refundable. Maryland refunds
  # only the excess of the credit over the Maryland tax BEFORE credits
  # (Worksheet 21B: Part B line 4 less Form 502 lines 21-21a); the rest is
  # an ordinary nonrefundable credit, so it is lost where other credits
  # (the 50% EIC on line 22) have already absorbed the tax
  cdctc_ref_amt = if_else(
    tax_unit$st_credits.cdctc_ref_excess_only == 1,
    pmax(0, care$st_cdctc - pmax(0, tax_unit$st_tax_pre_credit)),
    care$st_cdctc
  )
  cdctc_ref_part = if_else(
    care$st_cdctc_lowinc,
    care$st_cdctc,
    tax_unit$st_credits.cdctc_refundable *
      tax_unit$st_credits.cdctc_ref_qual_share *
      (tax_unit$agi <= tax_unit$st_credits.cdctc_ref_agi_limit) *
      pmin(cdctc_ref_amt, tax_unit$st_credits.cdctc_ref_cap)
  )

  # Remaining tax after the credits that precede the JFC/EITC in the OH
  # ordering (5747.98: retirement -> senior -> CDCTC -> exemption credit)
  cdctc_nonref_part = care$st_cdctc - cdctc_ref_part
  remaining_pre_jfc = pmax(
    0,
    tax_unit$st_tax_pre_credit - senior$st_retire_credit -
      senior$st_senior_credit - cdctc_nonref_part - hh$st_exempt_credit
  )

  # Joint filing credit (OH 5747.05(E)): a banded share of remaining tax,
  # capped per return; MFJ only, each spouse needing the minimum qualifying
  # income (earned-income proxy), and denied above the modified-income limit
  st_jfc = rep(0, nrow(tax_unit))
  jfc_ub = st_family_matrix(tax_unit, 'st_credits.jfc_bounds')
  if (!is.null(jfc_ub)) {
    jfc_rates  = st_family_matrix(tax_unit, 'st_credits.jfc_rates',
                                  1:ncol(jfc_ub), require_sentinel = FALSE)
    jfc_income = st_income_base(tax_unit, tax_unit$st_credits.jfc_income_base)
    jfc_magi   = st_income_base(tax_unit,
                                tax_unit$st_credits.jfc_magi_limit_base)
    jfc_rate   = st_band_value(jfc_income, jfc_ub, jfc_rates)
    jfc_elig   = tax_unit$filing_status == 2 &
                 tax_unit$ei1 >= tax_unit$st_credits.jfc_min_each_income &
                 tax_unit$ei2 >= tax_unit$st_credits.jfc_min_each_income &
                 jfc_magi < tax_unit$st_credits.jfc_magi_limit
    st_jfc = if_else(jfc_elig & !is.na(jfc_rate),
                     pmin(tax_unit$st_credits.jfc_cap,
                          jfc_rate * remaining_pre_jfc),
                     0)
  }

  # Two-earner marriage credit (MN Schedule M1MA, 290.0892): the joint
  # MFJ-schedule tax on state taxable income, less the SINGLE-schedule tax
  # on each spouse's imputed share -- the lesser earner's share is their
  # earned income less the share offset (half the MFJ standard deduction;
  # plus one exemption pre-2019), remainder to the other spouse. Both
  # eligibility floors must be met; result floored at zero and capped at
  # the published maximum. Each spouse's income is earned income (M1MA
  # lines 1-2) plus mc_retirement_split_share of the unit's taxable
  # pensions, IRA distributions and Social Security (lines 3-4): whose
  # they are is unobserved, so a state counting them divides them evenly
  # (0.5), the ST_SPLIT_HALVE convention; the default 0 counts earned
  # income only. The single-schedule brackets come in as the
  # mc_single_brackets family (the unit's own st_ord.brackets are its
  # filing-status-mapped MFJ schedule); rates are shared across statuses.
  # Nonrefundable
  st_marriage_credit = rep(0, nrow(tax_unit))
  mc_br = st_family_matrix(tax_unit, 'st_credits.mc_single_brackets')
  if (!is.null(mc_br)) {
    mc_rt = st_family_matrix(tax_unit, 'st_ord.rates', 1:ncol(mc_br),
                             require_sentinel = FALSE)
    jt_br = st_family_matrix(tax_unit, 'st_ord.brackets', 1:ncol(mc_br),
                             require_sentinel = FALSE)
    mc_sched = function(y, br) {
      upper = cbind(br[, -1, drop = FALSE], Inf)
      upper[is.na(upper)] = Inf
      rowSums(mc_rt * pmax(0, pmin(y, upper) - br), na.rm = TRUE)
    }
    # ND qualified income drops the Social Security the state itself
    # subtracts (ND-1 line 15; mc_retirement_net_ss_sub = 1)
    mc_retire = tax_unit$st_credits.mc_retirement_split_share *
                pmax(0, tax_unit$txbl_pens_dist + tax_unit$txbl_ira_dist +
                        tax_unit$txbl_ss -
                        tax_unit$st_credits.mc_retirement_net_ss_sub *
                          tax_unit$st_sub_ss)
    mc_ei_lo  = pmin(pmax(0, tax_unit$ei1), pmax(0, tax_unit$ei2)) + mc_retire
    mc_share1 = pmax(0, pmin(mc_ei_lo - tax_unit$st_credits.mc_share_offset,
                             tax_unit$st_txbl_inc))
    mc_share2 = tax_unit$st_txbl_inc - mc_share1
    mc_elig   = tax_unit$st_credits.mc_style == 1 &
                tax_unit$filing_status == 2 &
                mc_ei_lo >= tax_unit$st_credits.mc_min_lesser_income &
                tax_unit$st_txbl_inc >= tax_unit$st_credits.mc_min_joint_txbl
    st_marriage_credit = if_else(
      mc_elig & !is.na(mc_br[, 1]),
      pmin(tax_unit$st_credits.mc_max,
           pmax(0, mc_sched(tax_unit$st_txbl_inc, jt_br) -
                   mc_sched(mc_share1, mc_br) -
                   mc_sched(mc_share2, mc_br))),
      0
    )
  }

  # Two-earner credit (WI married couple credit, 71.07(6)): rate times the
  # lesser-earning spouse's earned income, capped; MFJ only, nonrefundable
  st_twoearner_credit = if_else(
    tax_unit$filing_status == 2 & tax_unit$st_credits.twoearner_rate > 0,
    pmin(tax_unit$st_credits.twoearner_max,
         tax_unit$st_credits.twoearner_rate *
           pmin(pmax(0, tax_unit$ei1), pmax(0, tax_unit$ei2))),
    0
  )

  # Itemized-deduction credit (WI 71.07(5)): rate times the excess of the
  # selected federal-style components (no taxes) over the state standard
  # deduction; nonrefundable. Component amounts use the federal-floor
  # definitions (documented approximation)
  st_item_credit = tax_unit$st_credits.item_credit_rate * pmax(
    0,
    tax_unit$st_credits.item_credit_incl_medical *
      tax_unit$med_item_ded_potential +
      tax_unit$st_credits.item_credit_incl_mortgage *
        tax_unit$mort_int_item_ded_potential +
      tax_unit$st_credits.item_credit_incl_investment *
        tax_unit$inv_int_item_ded_potential +
      tax_unit$st_credits.item_credit_incl_charity *
        tax_unit$char_item_ded_potential +
      tax_unit$st_credits.item_credit_incl_casualty *
        tax_unit$casualty_item_ded_potential -
      tax_unit$st_std_ded
  ) +
    # Flat itemizer credit (GA Resident Itemizer Tax Credit, Form 500 line
    # 19, TY2024+: "up to $300 per taxpayer" for residents who itemize;
    # nonrefundable, so the cap at tax comes with the nonrefundable total)
    tax_unit$st_credits.item_credit_flat * (tax_unit$st_itemizing == 1) *
      (1 + (tax_unit$filing_status == 2))

  # Charitable contribution CREDIT (VT 32 V.S.A. 5822(d)(3)): a rate on the
  # first char_credit_base_cap of contributions, available to EVERY filer
  # "regardless of whether they elect to itemize at the federal level" -- which
  # is why the base is the contribution amount rather than char_item_ded (the
  # itemizer-only deduction component) and why this is separate from the WI
  # item_credit above. In Vermont this credit REPLACED itemization outright
  st_char_credit = tax_unit$st_credits.char_credit_rate *
    pmin(pmax(0, tax_unit$char_cash + tax_unit$char_noncash),
         tax_unit$st_credits.char_credit_base_cap)

  # EITC liability-share limitation (OH 2017-18: above the income threshold,
  # the credit cannot exceed eitc_liab_cap_share of remaining pre-JFC tax)
  eitc_liab_income = st_income_base(tax_unit,
                                    tax_unit$st_credits.eitc_liab_cap_base)
  st_eitc = if_else(
    is.finite(tax_unit$st_credits.eitc_liab_cap_thresh) &
      eitc_liab_income > tax_unit$st_credits.eitc_liab_cap_thresh,
    pmin(earn$st_eitc,
         tax_unit$st_credits.eitc_liab_cap_share * remaining_pre_jfc),
    earn$st_eitc
  )

  # Limited income credit / no-tax status (MA Form 1 lines 27 and 29). One
  # formula covers both: the credit claws total tax down to lic_rate of the
  # excess of the state's own AGI measure over a dependent-scaled threshold,
  #     credit = max(0, tax - rate x max(0, income - threshold))
  # so a filer at or below the threshold has the whole tax removed -- that is
  # No Tax Status, the degenerate case -- and one inside the band pays the
  # 10% phase-in. Above the band the cap exceeds the tax and the credit falls
  # to zero on its own, which is why the published 1.75x ceiling needs no
  # separate encoding.
  #
  # Married-filing-separately ineligibility also falls out rather than being
  # gated: with the threshold left at zero the cap is rate x income, and for a
  # flat-rate state whose lic_rate exceeds its tax rate that always exceeds
  # the tax, so the credit is identically zero.
  lic_income = st_income_base(tax_unit, tax_unit$st_credits.lic_income_base)
  # A separate, higher threshold where either filer meets an age test (IA's
  # elderly variant of the alternate tax and low-income exemption: $32,000
  # and $24,000 against the ordinary $13,500 and $9,000, and the statute
  # applies it "even though one spouse has not attained the age of sixty-five,
  # if the other spouse is at least sixty-five at the end of the tax year")
  lic_aged = pmax(tax_unit$age1,
                  if_else(tax_unit$filing_status == 2 & !is.na(tax_unit$age2),
                          tax_unit$age2, tax_unit$age1)) >=
             tax_unit$st_credits.lic_aged_min_age
  lic_thresh = if_else(lic_aged, tax_unit$st_credits.lic_thresh_aged,
                       tax_unit$st_credits.lic_thresh) +
               tax_unit$st_credits.lic_per_dep * coalesce(tax_unit$n_dep, 0L)
  # The phase-in alone ends the credit only while tax is at most lic_rate of
  # the income measure; where some income is taxed outside that measure at a
  # higher rate (MA short-term gains at 8.5-12%), the published band ceiling
  # (MA: 1.75 x the No Tax Status threshold, 2024 booklet p.12) has to be
  # applied explicitly
  st_lic = if_else(
    tax_unit$st_credits.lic_rate > 0 &
      lic_income <= tax_unit$st_credits.lic_band_mult * lic_thresh,
    pmax(0, pmax(0, tax_unit$st_tax_pre_credit) -
            tax_unit$st_credits.lic_rate * pmax(0, lic_income - lic_thresh)),
    0
  )

  # Capital gains credit (MT Nonrefundable Credits Schedule line 1, through
  # TY2023: "2% of capital gain entered on page 1, line 7"). The base is the
  # net capital gain actually carried into the state's income, so it is the
  # federal net figure floored at zero -- a net loss earns no credit, and the
  # capital loss limitation has already been applied upstream. Repealed and
  # replaced by the preferential rate schedule from TY2024, so the rate goes
  # to zero rather than the parameter disappearing
  st_kg_credit = tax_unit$st_credits.kg_credit_rate *
                 pmax(0, tax_unit$kg_lt + tax_unit$kg_st)

  # Stepped flat credits (AR Inflationary Relief TY2022-23; AR Additional Tax
  # Credit for Qualified Individuals TY2022+): a maximum up to a threshold of
  # state net taxable income (AR1000F line 28), reduced by a fixed amount for
  # each step, or part of a step, above it, to zero. Joint returns either use
  # their own table with every figure doubled (mode 1) or read the single
  # table at joint income and double the result (mode 2). Nonrefundable
  stepcred = function(i) {
    p = function(x) tax_unit[[paste0('st_credits.stepcred', i, '_', x)]]
    joint = tax_unit$filing_status == 2
    scale = if_else(joint & p('joint_mode') == 1, 2, 1)
    v = pmax(0, scale * p('amount') - scale * p('reduction') *
                  ceiling(pmax(0, tax_unit$st_txbl_inc - scale * p('thresh')) /
                          (scale * p('step'))))
    v = if_else(joint & p('joint_mode') == 2, 2 * v, v)
    if_else(p('amount') > 0, v, 0)
  }
  st_step_credit = stepcred(1) + stepcred(2)

  # Banded elderly credit (IN unified tax credit for the elderly, IC 6-3-3-9;
  # IT-40 Schedule 5 line 5): a refundable amount from the state's
  # elderly_credit table, keyed by the number of filers at or over the age
  # (key 2 = joint return with both, Table A; key 1 = one, Table B) and banded
  # on the income base (IT-40 line 1, federal AGI; zero at $10,000 or more)
  n_elderly = (tax_unit$age1 >= tax_unit$st_credits.elderly_credit_min_age) +
              (tax_unit$filing_status == 2 & !is.na(tax_unit$age2) &
                 tax_unit$age2 >= tax_unit$st_credits.elderly_credit_min_age)
  st_elderly_credit = if_else(
    tax_unit$st_credits.elderly_credit_style == 1 & n_elderly > 0 &
      tax_unit$dep_status != 1,
    lookup_state_credit_table(
      floor(st_income_base(tax_unit, tax_unit$st_credits.elderly_credit_income_base)),
      pmin(n_elderly, 2L), credit_tables, 'elderly_credit'),
    0
  )

  # Licensed family child care home credit (CT PA 25-168 sec. 372, line 20e)
  st_care_home_credit = tax_unit$st_credits.child_care_home_credit *
                        tax_unit$child_care_homes_owned

  tibble(
    st_hh_credit     = hh$st_hh_credit,
    st_eitc          = st_eitc,
    st_ctc           = child$st_ctc,
    st_dep_credit    = child$st_dep_credit,
    st_cdctc         = care$st_cdctc,
    st_care_credit   = care$st_care_credit,
    st_family_credit = st_family_credit,
    st_exempt_credit = hh$st_exempt_credit,
    st_earned_credit = earn$st_earned_credit,
    st_yctc          = earn$st_yctc,
    st_pct_credit    = st_pct_credit,
    st_cli           = earn$st_cli,
    st_ded_credit    = hh$st_ded_credit,
    st_age_credit    = senior$st_age_credit,
    st_retire_credit = senior$st_retire_credit,
    st_senior_credit = senior$st_senior_credit,
    st_jfc           = st_jfc,
    st_forgive_credit = earn$st_forgive_credit,
    st_percap_credit  = hh$st_percap_credit,
    st_marriage_credit = st_marriage_credit,
    st_twoearner_credit = st_twoearner_credit,
    st_item_credit    = st_item_credit,
    st_char_credit    = st_char_credit,
    st_stfc           = hh$st_stfc,
    st_lictr          = hh$st_lictr,
    st_care_home_credit = st_care_home_credit,
    st_lic            = st_lic,
    st_kg_credit      = st_kg_credit,
    st_step_credit    = st_step_credit,
    st_pov_credit     = earn$st_pov_credit,
    st_elderly_credit = st_elderly_credit,

    # Nonrefundable credits other than the per-person credit, which may be
    # ordered AFTER the EITC (percap_after_eitc; KS K-40 lines 17-19): it then
    # takes only the tax left after every other nonrefundable credit and the
    # EITC, so a refundable EITC that already covers the tax leaves it nothing
    st_credits_nonref_other =
                        hh$st_hh_credit + hh$prop_credit + child$st_dep_credit +
                        st_family_credit + hh$st_exempt_credit + st_pct_credit +
                        earn$st_cli + hh$st_ded_credit + senior$st_age_credit +
                        senior$st_retire_credit + senior$st_senior_credit +
                        st_jfc + earn$st_forgive_credit + st_marriage_credit +
                        st_twoearner_credit + st_item_credit +
                        st_char_credit + st_lic + st_kg_credit + st_step_credit +
                        earn$st_pov_credit +
                        tax_unit$st_ptet_credit *
                          (1 - tax_unit$st_ptet.credit_refundable) +
                        hh$st_stfc *
                          (1 - tax_unit$st_credits.stfc_refundable) +
                        care$st_care_credit *
                          (1 - tax_unit$st_credits.care_credit_refundable) +
                        hh$st_lictr * (1 - tax_unit$st_credits.lictr_refundable) +
                        st_eitc * (1 - earn$st_eitc_ref_share) +
                        child$st_ctc *
                          (1 - tax_unit$st_credits.ctc_refundable) +
                        earn$st_earned_credit *
                          (1 - tax_unit$st_credits.earned_credit_refundable) +
                        cdctc_nonref_part,
    st_percap_nonref  = if_else(
                          tax_unit$st_credits.percap_after_eitc == 1,
                          pmin(hh$st_percap_credit *
                                 (1 - tax_unit$st_credits.percap_refundable),
                               # the nonrefundable EITC share is already in
                               # st_credits_nonref_other; add only the rest
                               pmax(0, tax_unit$st_tax_pre_credit -
                                       st_credits_nonref_other -
                                       st_eitc * earn$st_eitc_ref_share)),
                          hh$st_percap_credit *
                            (1 - tax_unit$st_credits.percap_refundable)),
    st_credits_nonref = st_credits_nonref_other + st_percap_nonref,
    st_credits_ref    = st_eitc * earn$st_eitc_ref_share +
                        child$st_ctc * tax_unit$st_credits.ctc_refundable +
                        earn$st_earned_credit *
                          tax_unit$st_credits.earned_credit_refundable +
                        earn$st_yctc +
                        cdctc_ref_part + st_elderly_credit + st_care_home_credit +
                        hh$st_percap_credit *
                          tax_unit$st_credits.percap_refundable +
                        hh$st_stfc * tax_unit$st_credits.stfc_refundable +
                        care$st_care_credit * tax_unit$st_credits.care_credit_refundable +
                        hh$st_lictr * tax_unit$st_credits.lictr_refundable +
                        tax_unit$st_ptet_credit *
                          tax_unit$st_ptet.credit_refundable
  ) %>%
    select(all_of(return_vars$calc_st_credits)) %>%
    return()
}
