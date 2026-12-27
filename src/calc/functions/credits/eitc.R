#-----------------------------------------------------------
# Function to calculate Earned Income Tax Credit (EITC)
#-----------------------------------------------------------

# Set return variables for function
return_vars$calc_eitc = c('eitc')


calc_eitc = function(tax_unit, fill_missings = F) {
  
  #----------------------------------------------------------------------------
  # Calculates Earned Income Tax Credit (EITC).
  # 
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - eitc (dbl) : value of EITC
  #----------------------------------------------------------------------------
  
  req_vars = c(
    
    # Tax unit attributes
    'dep_status',    # (bool) whether tax filer is a dependent
    'filing_status', # (int)  filing status (1 = single, 2 = married filing jointly, 3 = married filing separately, 4 = head of household)
    'n_dep_eitc',    # (int)  number of EITC-qualifying children
    'age1',          # (int)  age of primary filer
    'age2',          # (int)  age of secondary filer
    'mfs_apart',     # (int)  whether a married filing separately filer lives apart from the spouse (IRC 32(d)(2)(B)(ii))
    'student1',      # (bool) whether primary filer is a specified student (IRC 32(n)(1))
    'student2',      # (bool) whether secondary filer is a specified student
    'ei1',           # (dbl)  earned income of primary filer
    'ei2',           # (dbl)  earned income of secondary filer
    'txbl_int',      # (dbl) taxable interest income 
    'exempt_int',    # (dbl) tax-exempt interest income
    'div_ord',       # (dbl) non-qualified dividend income
    'div_pref',      # (dbl) qualified dividend income
    'txbl_kg',       # (dbl) net capital gain included in AGI
    'net_rent',      # (dbl) net rental and royalty income
    'net_estate',    # (dbl) net estate and trust income

    # Tax law attributes
    'eitc.pi_rate_0',     # (dbl) credit phase-in rate for filers with no qualifying children
    'eitc.pi_rate_1',     # (dbl) credit phase-in rate for filers with 1 child
    'eitc.pi_rate_2',     # (dbl) credit phase-in rate for filers with 2 children
    'eitc.pi_rate_3',     # (dbl) credit phase-in rate for filers with 3+ children
    'eitc.po_rate_0',     # (dbl) credit phase-out rate for filers with no children
    'eitc.po_rate_1',     # (dbl) credit phase-out rate for filers with 1 child
    'eitc.po_rate_2',     # (dbl) credit phase-out rate for filers with 2 children
    'eitc.po_rate_3',     # (dbl) credit phase-out rate for filers with 3+ children
    'eitc.pi_end_0',      # (int) earned income threshold at which credit is maximized for filers with no children
    'eitc.pi_end_1',      # (int) earned income threshold at which credit is maximized for filers with 1 child
    'eitc.pi_end_2',      # (int) earned income threshold at which credit is maximized for filers with 2 children
    'eitc.pi_end_3',      # (int) earned income threshold at which credit is maximized for filers with 3+ children
    'eitc.po_thresh_0',   # (int) AGI threshold at which credit begins phasing out for filers with no children
    'eitc.po_thresh_1',   # (int) AGI threshold at which credit begins phasing out for filers with 1 child
    'eitc.po_thresh_2',   # (int) AGI threshold at which credit begins phasing out for filers with 2 children
    'eitc.po_thresh_3',   # (int) AGI threshold at which credit begins phasing out for filers with 3 children
    'eitc.inv_inc_limit', # (int) maximum allowable investment income for credit eligibility
    'eitc.min_age',       # (int) minimum age for credit eligibility for filers with 0 children
    'eitc.min_age_student', # (int) minimum age for a specified student with 0 children; applies where it exceeds eitc.min_age
    'eitc.max_age',       # (int) maximum age for credit eligibility for filers with 0 children
    'eitc.ei_prior_yr',   # (int) whether prior year earned income can be elected
    'eitc.mfs_eligible',  # (int) whether credit is available for married filing separately returns
    'eitc.mfs_apart_eligible', # (int) whether credit is available for married filing separately returns of filers living apart from the spouse with a qualifying child
    'eitc.parent_precert', # (int) whether parents are required to pre-certify their eligibility
    'r.eitc_precert', # (dbl) random number for the pre-certification check
    'ei_prior_yr'          # (dbl) prior year earned income (aggregate)
  )
  
  tax_unit %>% 
    
    # Parse tax unit object passed as argument
    parse_calc_fn_input(req_vars, fill_missings) %>% 
    mutate(
      
      # Determine qualifying earned income based on age. Without a qualifying
      # child, a joint return qualifies if either spouse meets the age test, and
      # the credit is then based on the couple's combined earned income (IRC
      # 32(c)(1)(A)(ii) and 32(c)(2)). A specified student faces the higher of
      # the general minimum age and the student one (IRC 32(n)(1)(B)(ii))
      min_age1 = if_else(student1 == 1, pmax(eitc.min_age, eitc.min_age_student), eitc.min_age),
      min_age2 = if_else(student2 == 1, pmax(eitc.min_age, eitc.min_age_student), eitc.min_age),
      qual1 = (n_dep_eitc > 0) | (age1 >= min_age1 & age1 <= eitc.max_age),
      qual2 = if_else(
        !is.na(age2),
        (n_dep_eitc > 0) | (age2 >= min_age2 & age2 <= eitc.max_age),
        F
      ),
      ei = (ei1 + if_else(filing_status == 2, ei2, 0)) * (qual1 | (filing_status == 2 & qual2)),

      # Potentially deny eligibility based on dependent and filing status. A
      # married filing separately return qualifies if the law admits all such
      # returns, or admits those of a filer who lives apart from the spouse
      # with a qualifying child and this is one (IRC 32(d)(2)(B))
      mfs_ok = (filing_status != 3) |
               (eitc.mfs_eligible == 1) |
               (eitc.mfs_apart_eligible == 1 & mfs_apart == 1 & n_dep_eitc > 0),
      ei = ei * (!dep_status & mfs_ok),
      
      # Potentially deny eligibility based on investment income. Net rental,
      # royalty, estate and trust income count; partnership and S corporation
      # income is left out of the test.
      inv_inc = txbl_int + 
                exempt_int + 
                div_ord + 
                div_pref + 
                pmax(0, txbl_kg) + 
                pmax(0, (net_rent + net_estate)),
      ei = ei * (inv_inc <= eitc.inv_inc_limit),
      
      # Record eligibility apart from earned income, for the prior-year election
      eligible = (qual1 | (filing_status == 2 & qual2)) &
                 !dep_status & mfs_ok &
                 (inv_inc <= eitc.inv_inc_limit),
            
      # Assign credit parameters based on number of children
      pi_rate = case_when(
        n_dep_eitc == 0 ~ eitc.pi_rate_0,
        n_dep_eitc == 1 ~ eitc.pi_rate_1,
        n_dep_eitc == 2 ~ eitc.pi_rate_2,
        T               ~ eitc.pi_rate_3
      ), 
      
      po_rate = case_when(
        n_dep_eitc == 0 ~ eitc.po_rate_0,
        n_dep_eitc == 1 ~ eitc.po_rate_1,
        n_dep_eitc == 2 ~ eitc.po_rate_2,
        T               ~ eitc.po_rate_3
      ), 
      
      pi_end = case_when(
        n_dep_eitc == 0 ~ eitc.pi_end_0,
        n_dep_eitc == 1 ~ eitc.pi_end_1,
        n_dep_eitc == 2 ~ eitc.pi_end_2,
        T               ~ eitc.pi_end_3
      ), 
      
      po_thresh = case_when(
        n_dep_eitc == 0 ~ eitc.po_thresh_0,
        n_dep_eitc == 1 ~ eitc.po_thresh_1,
        n_dep_eitc == 2 ~ eitc.po_thresh_2,
        T               ~ eitc.po_thresh_3
      ),
      
      # Calculate credit value with current-year EI: the smaller of the phase-in
      # amount and the maximum credit less the phase-out amount (IRC 32(a)(2))
      max_eitc = pi_end * pi_rate,
      eitc     = pmax(0, pmin(pmin(ei, pi_end) * pi_rate,
                              max_eitc - pmax(0, pmax(ei, agi) - po_thresh) * po_rate)),

      # Prior-year EI election: if enabled, compute EITC using prior-year EI
      # and take the larger of the two. An eligible filer may elect it with no
      # current-year earned income, as under the 2021 election (ARPA sec. 9626)
      ei_prior = ei_prior_yr * eligible,
      eitc_prior     = pmax(0, pmin(pmin(ei_prior, pi_end) * pi_rate,
                                    max_eitc - pmax(0, pmax(ei_prior, agi) - po_thresh) * po_rate)),
      eitc           = if_else(eitc.ei_prior_yr == 1, pmax(eitc, eitc_prior), eitc),
      
      # Adjust for pre-certification changes. r.eitc_precert is an id-keyed
      # column joined in run_one_year (the per-year id universe varies, so
      # indexing globals$random_numbers positionally would misalign)
      eitc     = if_else(eitc.parent_precert & n_dep_eitc > 0,
                         if_else(r.eitc_precert < 0.031, 0, eitc),
                         eitc)
      
    ) %>% 
    
    # Keep variables to return
    select(all_of(return_vars$calc_eitc)) %>% 
    return()
}
