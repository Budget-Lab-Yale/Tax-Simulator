#----------------------------------------------------------------
# Contains functions to calculate tax liability for all tax units
#----------------------------------------------------------------


do_taxes = function(tax_units, baseline_pr_er, vars_1040, vars_payroll,
                    calc_estate_flag = TRUE, calc_wealth_flag = TRUE) {

  #----------------------------------------------------------------------------
  # Calculates payroll and individual income taxes for all tax units. Form-
  # behavior optimization in which the filer needs to calculate taxes more
  # than once is performed here (rather than inside of a calc function.)
  # Currently supports charitable contribution reporting optimization when
  # a deduction is available both above the line and on Schedule A.
  #
  # Parameters:
  #   - tax_units (df)          : tibble of tax units, exogenous variables only
  #   - baseline_pr_er (df)     : tibble of baseline employer-side payroll
  #                               liabilities. NULL if baseline
  #   - vars_1040 (str[])       : vector of (calculated) names of 1040 variables
  #                               to return
  #   - vars_payroll (str[])    : vector of (calculated) names of payroll tax
  #                               variables to return
  #   - calc_estate_flag (bool) : whether to compute estate liability. TRUE for
  #                               the static and conventional passes, which read
  #                               it; FALSE for the callers that read only income
  #                               tax results, saving a pass over the frame.
  #                               Estate tax is computed after income tax and
  #                               never feeds back into it
  #   - calc_wealth_flag (bool) : whether to compute annual wealth tax liability,
  #                               under the same contract as calc_estate_flag.
  #                               The net_worth MTR sets it TRUE so that the
  #                               dollar bump reprices the marginal wealth rate
  #
  # Returns: tibble of tax units with new columns for calculated tax variables
  #          (df).
  #----------------------------------------------------------------------------
      
  
  # Derive useful policy-independent variables
  tax_units %<>% 
    derive_vars()
  
  # Set the flag for a married filing separately filer living apart from the
  # spouse (the EITC's separated-spouse rule) to 0 if the input data does not
  # carry it
  if (!('mfs_apart' %in% colnames(tax_units))) {
    tax_units$mfs_apart = 0
  }
  
  # Set the specified-student flags of the EITC age test to 0 if the input 
  # data does not carry them
  for (student_var in c('student1', 'student2')) {
    if (!(student_var %in% colnames(tax_units))) {
      tax_units[[student_var]] = 0
    }
  }
  
  
  #---------------
  # Payroll taxes
  #---------------
  
  if (!is.null(baseline_pr_er)) {
    
    # Calculate first-order change in employer-side payroll taxes
    pr_changes = tax_units %>% 
      bind_cols(do_payroll_taxes(., vars_payroll)) %>% 
      left_join(baseline_pr_er, by = 'id') %>% 
      select(id, baseline1, liab_fica_er1, baseline2, liab_fica_er2)
    
    # Adjust wages so as to hold total labor compensation fixed. Assume that 85% 
    # of the marginal non-payroll tax compensation is in nontaxable fringe benefits
    tax_units %<>%
      left_join(pr_changes, by = 'id') %>% 
      mutate(
        wages1 = wages1 * if_else(
          wages1 != 0, 
          1 + 0.85 * ((1 + baseline1 / wages1) / (1 + liab_fica_er1 / wages1) - 1), 
          1
        ),
        wages2 = wages2 * if_else(
          wages2 != 0, 
          1 + 0.85 * ((1 + baseline2 / wages2) / (1 + liab_fica_er2 / wages2) - 1), 
          1
        ),
        wages  = wages1 + wages2) %>% 
      select(-baseline1, -liab_fica_er1, -baseline2, -liab_fica_er2)
  }
  
  # Do payroll taxes
  tax_units %<>% 
    bind_cols(do_payroll_taxes(., vars_payroll)) 
  
  
  #-------------------------
  # Individual income taxes
  #-------------------------
  
  # Check whether individual income taxes need to be calculated more than once.
  # If both an above-the-line and an itemized charitable deduction are available,
  # the taxpayer chooses between the two by calculating their taxes twice
  if (any(tax_units$char.above_limit > 0 & tax_units$char.item_limit > 0)) {

    # Force filers to take each deduction form in turn
    legs = list(above = T, item = F) %>%
      imap(.f = ~ tax_units %>%
             do_1040(return_vars = vars_1040,
                     force_char  = T,
                     char_above  = .x) %>%
             mutate(id            = tax_units$id,
                    char_ded_type = .y))

    # Determine which is better
    opt = legs$above %>%
      select(above = liab_iit_net) %>%
      bind_cols(
        legs$item %>%
          select(item = liab_iit_net)
      ) %>%
      mutate(char_ded_type = if_else(above <= item, 'above', 'item')) %>%
      select(char_ded_type)

    # Select optimized answer
    tax_units %<>%
      bind_cols(opt) %>%
      left_join(bind_rows(legs), by = c('id', 'char_ded_type')) %>%
      select(-char_ded_type)
    
  # Standard case: just calculate the 1040 once
  } else {
    tax_units %<>%
      bind_cols(do_1040(., vars_1040))
  }


  #------------
  # Estate tax
  #------------

  # Calculate per-record liability conditional on death this year. It sits in the
  # chain so that each pass and each behavioral response reprices it; mortality is
  # a weights operation and stays in src/sim/estate.R. Drop any estate columns the
  # frame already carries, since the MTR loop re-runs do_taxes on frames that have
  # them.
  if (calc_estate_flag) {
    tax_units %<>%
      select(-any_of(ESTATE_OUTPUT_COLS)) %>%
      bind_cols(calc_estate(., globals$estate_params))
  }


  #------------
  # Wealth tax
  #------------

  # Calculate the annual wealth tax on the net_worth column set in run_one_year. It
  # sits in the chain so that every pass recomputes it on its own frame, including
  # the avoidance module's, which overwrites net worth, and the net worth MTR
  # bump's. Liability stays its own column and is never folded into income tax.
  if (calc_wealth_flag) {
    tax_units %<>%
      select(-any_of(WEALTH_OUTPUT_COLS)) %>%
      bind_cols(calc_wealth(.))
  }


  #----------------
  # Add other vars
  #----------------
  

  tax_units %<>%
    mutate(
      
      # Update filer status.
      #
      # LIMITATION, STATED DELIBERATELY: there is NO FILING ELASTICITY in this
      # model. Switching into filing is a deterministic, provision-specific
      # rule -- a non-filer files if and only if a recovery rebate
      # (rebate.R: filer == 0 & rebate > 0) or the fully-refundable CTC
      # (ctc.R: filer == 0 & qual_ei == 0 & ctc_ref > 0) would pay them. There
      # is no elasticity parameter, no take-up probability, and no
      # filing-cost threshold anywhere in the model.
      #
      # The consequence that bites hardest: NO EITC-INDUCED FILING. An EITC
      # expansion mechanically produces zero new filers here, so all induced
      # take-up among the non-filing population is missed, and the credit
      # accrues only to records already carrying filer == 1. Note the
      # asymmetry -- the CTC rule's `qual_ei == 0` was written for the 2021
      # fully-refundable credit, which needs no earnings, whereas the EITC
      # REQUIRES earned income and targets exactly the below-threshold earners
      # the ASEC non-filer pool now represents explicitly (Mok 2017 probits
      # below the filing threshold, IRS Pub 5785 hazard above it). Replacing
      # the coarse DINA append with that pool therefore WIDENS this gap rather
      # than narrowing it.
      #
      # Any run of a refundable-credit expansion should report this as a known
      # downward bias on participation, not as a modelled behavioural result.
      filer = filer + (become_filer_ctc == 1 | become_filer_rebate == 1),
      
      # Expanded income metric for distributional tables: gross realized income 
      # plus employer's share of payroll taxes
      expanded_inc = wages + trad_contr_er1 + trad_contr_er2 + txbl_int + 
                     exempt_int + div_ord + div_pref + state_ref + 
                     txbl_ira_dist + gross_pens_dist + kg_st + kg_lt + 
                     other_gains + alimony + sole_prop + sch_e + farm + 
                     gross_ss + ui + other_inc + salt_workaround_part + 
                     salt_workaround_scorp + liab_pr_er, 
      
      # Whether taxpayer is a "simple filer" -- one in which the IRS could 
      # plausibly pre-file a return on behalf of the tax unit. Criteria is:
      # non-itemizers whose income is derived solely from wages or OASDI. A
      # capital loss carryover alone requires a Schedule D
      simple_filer = as.integer(
        filer &
        !itemizing &
        txbl_int        == 0 &
        div_ord         == 0 &
        div_pref        == 0 &
        state_ref       == 0 &
        txbl_ira_dist   == 0 &
        gross_pens_dist == 0 &
        kg_st           == 0 &
        kg_lt           == 0 &
        kg_st_carryover == 0 &
        kg_lt_carryover == 0 &
        other_gains     == 0 &
        alimony         == 0 &
        sole_prop       == 0 &
        sch_e           == 0 &
        farm            == 0 &
        ui              == 0 &
        tip_ded         == 0 &
        ot_ded          == 0 &
        auto_int_ded    == 0
      )
    )
  
  # Set "corporate tax change", a variable used to measure the off-model 
  # corporate tax revenue changes owing to business entity shifting, to 0 if 
  # not running business entity shifting behavioral feedback
  if (!('corp_tax_change' %in% colnames(tax_units))) {
    tax_units %<>% 
      mutate(corp_tax_change = 0)
  }
  
  
  
  #----------------
  # Model payments
  #----------------
  
  tax_units %>% 
    remit_taxes() %>% 
    return()
}



do_payroll_taxes = function(tax_units, return_vars) {
  
  #----------------------------------------------------------------------------
  # Calculates payroll taxes for all tax units. Currently just a wrapper for 
  # calc_pr(), but written this way for consistency with do_1040().
  # 
  # Parameters:
  #   - tax_units (df)      : tibble of tax units
  #   - return_vars (str[]) : vector of (calculated) names of variables to 
  #                           return
  #
  # Returns: tibble of tax units with selected calculate variables to return.
  #----------------------------------------------------------------------------
  
  tax_units %>% 
    calc_pr() %>%
    select(all_of(return_vars)) %>% 
    return()
}



do_1040 = function(tax_units, return_vars, force_char = F, char_above = F) {
  
  #----------------------------------------------------------------------------
  # Calculates individual income taxes for all tax units. 
  # 
  # Parameters:
  #   - tax_units (df)      : tibble of tax units
  #   - return_vars (str[]) : vector of (calculated) names of variables to 
  #                           return
  #   - force_char (bool)   : whether the calculator forces filers to report 
  #                           their charitable contribution in a specific,
  #                           mutally exclusive place on the 1040
  #   - char_above (bool)   : if forcing charitable contribution reporting, 
  #                           whether to report as an above-the-line deduction 
  #                           (F indicates reporting as itemized deduction)
  #
  # Returns: tibble of tax units with columns for all calculated variables. 
  #----------------------------------------------------------------------------
  
  
  # Create tibble-length vectors for form-behavior booleans
  force_char = rep(force_char, nrow(tax_units))
  char_above = rep(char_above, nrow(tax_units))

  # Calculate a tax concept with charitable contributions masked to zero where
  # the forced form says they belong on the other side of the 1040, restoring
  # the original values afterward (from the *_ duplicates created below)
  with_char_masked = function(df, zero_when, calc_fn) {
    df %>%
      mutate(across(.cols = c(char_cash, char_noncash),
                    .fns  = ~ if_else(zero_when, 0, .))) %>%
      bind_cols(calc_fn(.)) %>%
      mutate(char_cash    = char_cash_,
             char_noncash = char_noncash_)
  }

  tax_units %>%
    
    # Create duplicates for variables affected by form-behavior optimization
    mutate(across(.cols  = c(char_cash, char_noncash), 
                  .fns   = ~ ., 
                  .names = '{col}_')) %>%  
    
    #-----------------------
    # Adjusted gross income
    #-----------------------
    
    # Net capital gain includable in AGI
    bind_cols(calc_kg(.)) %>% 
      
    # AGI, including taxable OASI benefits (charitable masked out of the
    # above-the-line deduction when forcing the itemized form)
    with_char_masked(force_char & !char_above, calc_agi) %>%



    #----------------
    # Taxable income 
    #----------------
    
    # Standard deduction
    bind_cols(calc_std_ded(.)) %>% 
      
    # Itemized deductions (charitable masked out of the itemized deduction
    # when forcing the above-the-line form)
    with_char_masked(force_char & char_above, calc_item_ded) %>%
    
    # Personal exemptions
    bind_cols(calc_pe_ded(.)) %>% 
    
    # Other below-the-line deductions (before QBI, whose taxable income
    # limit is net of them)
    bind_cols(calc_below_ded(.)) %>% 
    
    # QBI deduction
    bind_cols(calc_qbi_ded(.)) %>% 
    
    # Taxable income and itemizer status
    bind_cols(calc_txbl_inc(.)) %>%
    mutate(item_ded = item_ded_limited) %>%  # Update value of itemized deductions to reflect any tax value limitation 
    
    # Preserve as-if-itemizing Schedule A amounts before non-itemizer zeroing:
    # states with an independent itemization election (e.g. CA Schedule CA,
    # AZ Form 140 Schedule A, NY IT-196) let federal standard-deduction takers
    # itemize on the state return, so the state calculator needs the amounts
    # the unit COULD have claimed, not the zeroed as-claimed values
    mutate(across(.cols = c('med_item_ded', 'salt_item_ded', 'mort_int_item_ded',
                            'inv_int_item_ded', 'char_item_ded',
                            'casualty_item_ded', 'misc_item_ded',
                            'other_item_ded', 'item_ded_ex_limits', 'item_ded'),
                  .fns   = ~ .,
                  .names = '{.col}_potential')) %>%

    # Set itemized deduction variables to 0 for nonitemizers
    mutate(across(.cols = c('med_item_ded', 'salt_item_ded', 'mort_int_item_ded',
                            'inv_int_item_ded', 'int_item_ded', 'char_item_ded',
                            'casualty_item_ded', 'misc_item_ded', 'other_item_ded',
                            'item_ded_ex_limits', 'item_ded'),
                  .fns  = ~ if_else(itemizing, ., 0))) %>%
    
    # Set standard deduction to 0 for itemizers, keeping the pre-election
    # amount as std_ded_potential (the *_potential pattern above): state
    # worksheets that limit an addback "to the extent it does not reduce your
    # deduction below your federal standard deduction" need it for itemizers
    mutate(std_ded_potential = std_ded,
           std_ded = if_else(itemizing, 0, std_ded)) %>% 
      
      
    #--------------------------
    # Liability before credits
    #--------------------------
    
    # Liability
    bind_cols(calc_tax(.)) %>%

    # Alternative maximum tax (Sec. 1A cap for low/middle income)
    bind_cols(calc_alt_max(.)) %>%
    mutate(
      alt_max_rem  = if_else(alt_max_cap_binds, liab - alt_max_liab, 0),
      alt_max_ord  = pmin(alt_max_rem, liab_ord),
      alt_max_rem  = alt_max_rem - alt_max_ord,
      alt_max_pref = pmin(alt_max_rem, liab_pref),
      alt_max_rem  = alt_max_rem - alt_max_pref,
      alt_max_1250 = pmin(alt_max_rem, liab_1250),
      alt_max_rem  = alt_max_rem - alt_max_1250,
      alt_max_coll = pmin(alt_max_rem, liab_collect),
      liab_ord     = liab_ord     - alt_max_ord,
      liab_pref    = liab_pref    - alt_max_pref,
      liab_1250    = liab_1250    - alt_max_1250,
      liab_collect = liab_collect - alt_max_coll,
      liab         = if_else(alt_max_cap_binds, alt_max_liab, liab)
    ) %>%

    # Alternative minimum tax
    bind_cols(calc_amt(.)) %>%
    
      
    #---------
    # Credits
    #---------
    
    # CDCTC
    bind_cols(calc_cdctc(.)) %>% 
    
    # Education credits
    bind_cols(calc_ed_cred(.)) %>% 
    
    # Saver's credit
    bind_cols(calc_savers_cred(.)) %>% 
    
    # Caregiver credit
    # bind_cols(calc_caregiver_cred(.)) %>% 
    mutate(
      caregiver_cred_nonref = 0, 
      caregiver_cred_ref    = 0, 
    ) %>%
    
    # EITC
    bind_cols(calc_eitc(.)) %>% 
    
    # CTC
    bind_cols(calc_ctc(.)) %>% 
    
    # Rebates / UBI
    bind_cols(calc_rebate(.)) %>%
    
    # Wage subsidy
    bind_cols(calc_wage_subsidy(.)) %>%
    
      
    #----------------------
    # Liability allocation
    #----------------------
    
    # NIIT
    bind_cols(calc_niit(.)) %>% 
    
    # AGI surtax
    bind_cols(calc_agi_surtax(.)) %>%
      
    # Liability
    bind_cols(calc_liab(.)) %>% 
    
    # Select variables and return
    select(all_of(return_vars)) %>%
    return()
} 



remit_taxes = function(tax_units) { 
  
  #----------------------------------------------------------------------------
  # Models tax payments as a function of liability and income composition.
  # Splits payments into withheld or paid quarterly vs nonwithheld. Assumes 
  # tax on interest, dividends, and capital gains are paid during filing 
  # season. A simple heuristic that we can improve if intra-year receipts 
  # dynamics are ever a focus of analysis.
  # 
  # Note: the end-purpose of this function is to generate a level projection 
  # of aggregate receipts. For that reason, individual-level variables may not 
  # have an obvious interpretation. For example, refundable credits used to 
  # reduce "other taxes" are credited to individual income tax here, meaning
  # that a taxpayer's income tax payment might be negative. The reason for
  # this treatment is to reflect, at the aggregate level, general revenue
  # transfers from individual income taxes to OASI/HI trust funds -- even 
  # though, at the individual level, IRS treats refundable credits as reducing 
  # SECA.
  # 
  # Parameters:
  #   - tax_units (df) : tibble of tax units
  #
  # Returns: tibble of tax units with the following new columns:
  #   - pmt_iit_nonwithheld (dbl)    : income tax paid at time of filing
  #   - pmt_iit_withheld (dbl)       : income tax withheld or paid quarterly
  #   - pmt_refund_nonwithheld (dbl) : payments for refundable credits paid 
  #                                    during filing season
  #   - pmt_refund_withheld (dbl)    : advance credits paid throughout year
  #   - pmt_pr_nonwithheld (dbl)     : payroll tax paid at time of filing
  #   - pmt_pr_withheld (dbl)        : payroll tax withheld (FICA) or paid 
  #                                    quarterly (SECA) 
  #----------------------------------------------------------------------------
  
  tax_units %>% 
    mutate(
      
      # Calculate non-withheld share of AGI
      inc_nonwithheld       = txbl_int + div_ord + div_pref + txbl_kg,
      iit_share_nonwithheld = if_else(agi == 0, 
                                      0,  
                                      pmin(1, pmax(0, inc_nonwithheld / agi))),
      
      # Calculate income tax liability net of general revenue transfers 
      # (see function documentation) 
      pmt_iit = liab_iit - ref_other, 
      
      # Allocate income tax payments 
      pmt_iit_nonwithheld = pmt_iit * iit_share_nonwithheld,
      pmt_iit_withheld    = pmt_iit - pmt_iit_nonwithheld,
      
      # Allocate refund payments. Can use withheld to model advance credits
      # (a la 2021 CTC) in the future
      pmt_refund_nonwithheld = refund,
      pmt_refund_withheld    = 0,
      
      # Allocate payroll tax payments
      pmt_pr_nonwithheld = 0, 
      pmt_pr_withheld    = liab_pr
      
    ) %>% 
    
    # Remove intermediate calculation variables
    select(-inc_nonwithheld, -iit_share_nonwithheld, -pmt_iit) %>%
    return()
}



calc_mtrs = function(tax_units, actual_liab_iit, actual_liab_pr, var, pr = T,
                     type = 'nextdollar', actual_liab_wealth = NULL,
                     baseline_pr_er = NULL, actual_liab_estate = NULL,
                     actual_estate_p_dsue = NULL) {

  #----------------------------------------------------------------------------
  # Calculates MTR, either at the next-dollar or 0-actual extensive margin,
  # with respect to given variable. Includes employee-side payroll taxes.
  #
  # Note: for next-dollar MTRs, variable "wages" means non-tip, non-OT wages.
  # For extensive margin MTRs, variable "wages" means all wages, including
  # tips and OT.
  #
  # Always double-check whether the variable you want a tax rate for is handled
  # by the logic below!! It's not generalized to every variable due to
  # compositional issues (i.e. some variables are components of others).
  #
  # Parameters:
  #   - tax_units (df)             : tibble of tax units, exogenous variables only
  #   - actual_liab_iit (dbl[])    : vector of net income tax liability to compare
  #                                  against
  #   - actual_liab_pr (dbl[])     : vector of total payroll tax to compare
  #                                  against
  #   - var (str)                  : name of variable to increment
  #   - pr (bool)                  : whether to include payroll taxes in the MTR
  #                                  calculation
  #   - type (str)                 : "nextdollar" for next-dollar MTR, "extensive"
  #                                  for delta in tax when reducing the value to 0
  #   - actual_liab_wealth (dbl[]) : vector of annual wealth tax liability to
  #                                  compare against, read only for
  #                                  var == 'net_worth'. NULL for income and
  #                                  payroll MTRs, which do not move net worth
  #   - actual_liab_estate (dbl[]) : vector of expected estate liability, the
  #                                  blend over the two DSUE branches
  #
  #                                    E[liab] = p_dsue * liab_dsue +
  #                                              (1 - p_dsue) * liab_nodsue
  #
  #                                  read only for var == 'estate'. It must come
  #                                  from the frame the recompute runs on, never
  #                                  from the baseline
  #   - actual_estate_p_dsue (dbl[]) : the same frame's estate_p_dsue vector,
  #                                  required for var == 'estate'. The dollar bump
  #                                  cannot move the DSUE bin, whose lookup is on
  #                                  reported gross estate, so this is asserted
  #                                  equal to the recompute's. Since the actuals
  #                                  arrive as bare vectors, that assertion is
  #                                  also what catches a misaligned frame
  #   - baseline_pr_er (df)        : baseline employer-side payroll, passed to the
  #                                  internal do_taxes() recompute. do_taxes
  #                                  rescales wages by the employer payroll delta
  #                                  against baseline and bakes the rescaled wages
  #                                  into the frame it returns, so the recompute's
  #                                  total rescaling has to equal the actuals'.
  #                                  Which value does that depends on the frame:
  #                                  a frame that has not been through do_taxes
  #                                  takes the same value the actuals ran under,
  #                                  and one that has takes NULL. Threading the
  #                                  real value into the second case rescales
  #                                  twice and puts the income tax effect of that
  #                                  wage shift into the dollar numerator
  #
  # Returns: tibble of MTRs (df).
  #----------------------------------------------------------------------------

  # Set output variable name
  mtr_name = paste0('mtr_', var)

  # The wealth tax has one base, net worth, so recompute it in the bumped pass for
  # the net worth MTR and skip it for every other variable
  calc_wealth_flag = (var == 'net_worth')

  # Likewise reprice the estate tax only for the estate MTR. There is no estate
  # column: the perturbation is remapped below to estate_base_bump, a dollar on the
  # taxable base inside its pmax, so the delta is the derivative of liability with
  # respect to the base, positive by construction and not gated by the deductibility
  # switch. The emitted rate is a statutory price conditional on death, with no
  # mortality in it; that enters in the Bellman and the aggregation weights.
  calc_estate_flag = (var == 'estate')
  if (calc_estate_flag) {
    if (type != 'nextdollar') {
      stop('calc_mtrs: the estate MTR is defined only as a next-dollar ',
           'right-derivative (type = "nextdollar"); got type = "', type, '".')
    }
    # The actuals arrive as bare vectors, so check their length here and their
    # alignment through the DSUE identity below
    if (is.null(actual_liab_estate) || is.null(actual_estate_p_dsue)) {
      stop('calc_mtrs: var = "estate" requires same-frame actual_liab_estate ',
           '(the DSUE-blended expected liability) and actual_estate_p_dsue.')
    }
    stopifnot(length(actual_liab_estate)   == nrow(tax_units),
              length(actual_estate_p_dsue) == nrow(tax_units))
    # Add the bump input at zero if the frame lacks it, so the increment below
    # takes it to one
    if (!('estate_base_bump' %in% names(tax_units))) {
      tax_units$estate_base_bump = 0
    }
  }

  # Next-dollar calculation
  if (type == 'nextdollar') {

    # Deal with composite variables. Initialize list of variables to increment
    vars = c(var)

    # Remap the estate variable to its base-bump input. Unlike net worth it is not
    # a stored column, so incrementing it by name would error
    if (var == 'estate') {
      vars = c('estate_base_bump')
    }

    if (var %in% c('wages1', 'wages2')) {
      vars = c(var, 'wages')
    }
    if (var %in% c('sole_prop1', 'sole_prop2')) {
      vars = c(var, 'sole_prop')
    }
    if (var %in% c('farm1', 'farm2')) {
      vars = c(var, 'farm')
    }
    if (var == 'tips1') {
      vars = c('tips1', 'tips', 'wages1', 'wages')
    }
    if (var == 'tips2') {
      vars = c('tips2', 'tips', 'wages2', 'wages')
    }
    if (var == 'ot1') {
      vars = c('ot1', 'ot', 'wages1', 'wages')
    }
    if (var == 'ot2') {
      vars = c('ot2', 'ot', 'wages2', 'wages')
    }
    if (var %in% c('part_active', 'part_active_loss')) {
      vars = c(var, 'part_se1')
    }
    
    # Set new values
    new_values = tax_units %>% 
      mutate(
        across(.cols = all_of(vars), .fns  = ~ . + 1), 
        original_value = NA
      )
  }
  
  # Extensive-margin
  else if (type == 'extensive') {
    
    # Record initial value
    new_values = tax_units %>% 
      mutate(
        across(
          .cols  = all_of(var), 
          .fns   = ~ ., 
          .names = 'original_value'
        )
      )
    
    # Wages are funny because they contain sub-components
    if (var == 'wages1') { 
      new_values %<>%  
        mutate(
          wages  = wages - wages1,
          tips   = tips - tips1, 
          ot     = ot - ot1, 
          wages1 = 0,
          tips1  = 0, 
          ot1    = 0
        )
    } else if (var == 'wages2') {
      new_values %<>% 
        mutate(
          wages  = wages - wages2,
          tips   = tips - tips2, 
          ot     = ot - ot2, 
          wages2 = 0,
          tips2  = 0, 
          ot2    = 0
        )
    } else if (var == 'wages') {
      new_values %<>% 
        mutate(
          across(
            .cols = c(wages, wages1, wages2, tips, tips1, tips2, ot, ot1, ot2), 
            .fns  = ~ 0
          )
        )
      
    # For other variables that are subcomponents of other variables, record
    # other variables that need to be decrement
    } else {
      
      other_vars = c()
      if (var %in% c('sole_prop1', 'sole_prop2')) {
        other_vars = c('sole_prop')
      }
      if (var %in% c('farm1', 'farm2')) {
        other_vars = c('farm')
      }

      # Tips and overtime are components of wages and carry their own
      # household-level aggregate, so both are decremented, matching the columns
      # the next-dollar branch increments above. No calculator reads the bare
      # aggregates today -- the deductions in below_ded.R and payroll in pr.R read
      # the per-earner columns -- but a later one would.
      if (var == 'tips1') {
        other_vars = c('wages1', 'wages', 'tips')
      }
      if (var == 'tips2') {
        other_vars = c('wages2', 'wages', 'tips')
      }
      if (var == 'ot1') {
        other_vars = c('wages1', 'wages', 'ot')
      }
      if (var == 'ot2') {
        other_vars = c('wages2', 'wages', 'ot')
      }
      if (var %in% c('part_active', 'part_active_loss')) {
        other_vars = c('part_se1')
      }
      
      new_values %<>% 
        mutate(
          
          # Zero out variable
          across(
            .cols  = all_of(var), 
            .fns   = ~ 0
          ),
          
          # Decrement other variables
          across(
            .cols  = all_of(other_vars), 
            .fns   = ~ . - original_value
          )
        )
    }
  }
  
  # Invalid type
  else {
    stop('Invalid MTR type: ', type)
  }
  
  
  # Re-calculate taxes. Choose baseline_pr_er by the frame convention in the
  # parameter documentation above, so that the total wage rescaling is the same on
  # both sides of the difference.
  recomputed = new_values %>%
    do_taxes(
      baseline_pr_er   = baseline_pr_er,
      vars_payroll     = return_vars$calc_pr,
      vars_1040        = fed_calc_vars(incl_payroll = F),
      calc_estate_flag = calc_estate_flag,
      calc_wealth_flag = calc_wealth_flag
    )

  # The base bump cannot move the DSUE state probability, whose bin lookup is on
  # reported gross estate, which the bump does not enter. Assert it rather than
  # assume it: since the actuals arrive as bare vectors, this identity is also what
  # catches a shuffled or wrong frame.
  if (calc_estate_flag) {
    if (!isTRUE(all.equal(recomputed$estate_p_dsue,
                          as.numeric(actual_estate_p_dsue)))) {
      stop('calc_mtrs: bumped-frame estate_p_dsue differs from the supplied ',
           'actual_estate_p_dsue. Either the actuals were computed on a ',
           'different frame / row order than tax_units, or the base bump ',
           'moved the DSUE bin (it must not -- bin lookup is on ',
           'reported_gross).')
    }
  }

  recomputed %>%

    # Calculate MTR and return
    mutate(

      # Calculate numerator: change in taxes. The wealth and estate terms enter
      # only for their own MTR variable and are zero otherwise, where those
      # liabilities are not computed at all. The estate term differences expected
      # liability, taking the DSUE blend before the response formulas downstream
      # rather than after, which is an approximation.
      delta_taxes = liab_iit_net - actual_liab_iit + pr * (liab_pr - actual_liab_pr) +
                    (if (calc_wealth_flag) liab_wealth - actual_liab_wealth else 0) +
                    (if (calc_estate_flag)
                       estate_p_dsue * liab_estate_dsue +
                         (1 - estate_p_dsue) * liab_estate_nodsue -
                         actual_liab_estate
                     else 0),

      # Calculate denominator: change in variable value
      delta_var = case_when(
        type == 'nextdollar' ~ 1,
        type == 'extensive'  ~ if_else(original_value == 0, NA, -original_value), 
        TRUE                 ~ NA
      ), 
      
      # Calculate MTR
      !!mtr_name := delta_taxes / delta_var
      
    ) %>% 
    select(all_of(mtr_name)) %>% 
    return()
}



do_salt_workaround_baseline = function(tax_units) {
  
  #----------------------------------------------------------------------------
  # Adjusts baseline projected tax data values for SALT and pass-through 
  # income to reflect the so-called SALT cap workarounds in which pass-through
  # entities can elect to pay state income taxes at the entity level, which 
  # converts would-be SALT deductions into lower reported Schedule E net 
  # income. Conceptually, this function is tax calculation, not behavioral 
  # feedback. Whether states are allowed to offer this workaround is a policy
  # choice enshrined in law and regulation. This policy operates through what
  # ends up on tax returns. As such, it is applied to the baseline here rather
  # than in Tax-Data, and is accounted for in static runs, not just 
  # conventional runs.
  # 
  # Parameters: 
  #   - tax_units (df) : tibble of tax unit data  
  #
  # Returns: tibble of updated tax unit data (df).
  #----------------------------------------------------------------------------
  
  tax_units %>% 
    mutate(
      
      # Determine SALT attributable to pass-through activities 
      part  = part_active + part_passive - part_active_loss - 
              part_passive_loss - part_179,
      scorp = scorp_active + scorp_passive - scorp_active_loss - 
              scorp_passive_loss - scorp_179,
      
      # Measure capital gains as on Schedule D, net of prior-year loss 
      # carryovers
      inc = wages + trad_contr_er1 + trad_contr_er2 + txbl_int + exempt_int + 
            div_ord + div_pref + state_ref + txbl_ira_dist + gross_pens_dist + 
            (kg_st - kg_st_carryover) + (kg_lt - kg_lt_carryover) + 
            other_gains + alimony + sole_prop + part + scorp + 
            farm + gross_ss + ui + other_inc,
      
      part_share  = if_else(inc > 0, pmin(1, pmax(0, part / inc)),  0),
      scorp_share = if_else(inc > 0, pmin(1, pmax(0, scorp / inc)), 0),
      
      salt_part  = salt_inc_sales * part_share,
      salt_scorp = pmin(salt_inc_sales - salt_part, salt_inc_sales * scorp_share),
      
      # Simulate amount moved in workaround. Probability calibrated to hit 
      # $20B annual estimate from TPC 
      incentive_for_workaround = (!is.infinite(item.salt_limit) | !is.infinite(amt.exempt)),
      
      salt_workaround_part  = case_when(
        !incentive_for_workaround ~ 0,
        item.salt_workaround_allowed_part == 0 ~ 0,
        is.na(sstb_part) ~ 0,
        salt_part == 0   ~ 0,
        sstb_part == 1   ~ salt_part * as.integer(r.salt_workaround < item.salt_workaround_allowed_sstb),
        sstb_part == 0   ~ salt_part * as.integer(r.salt_workaround < item.salt_workaround_allowed_non_sstb),
        T ~ NA
      ), 
      
      salt_workaround_scorp  = case_when(
        !incentive_for_workaround ~ 0,
        is.na(sstb_scorp) ~ 0,
        salt_scorp == 0   ~ 0,
        sstb_scorp == 1   ~ salt_scorp * as.integer(r.salt_workaround < item.salt_workaround_allowed_sstb),
        sstb_scorp == 0   ~ salt_scorp * as.integer(r.salt_workaround < item.salt_workaround_allowed_non_sstb),
        T ~ NA
      ), 
      
      # Shift SALT
      salt_inc_sales    = salt_inc_sales - salt_workaround_part - salt_workaround_scorp,
      part_active_loss  = part_active_loss  + salt_workaround_part,
      scorp_active_loss = scorp_active_loss + salt_workaround_scorp
    ) %>%
    
    return()
  
}
