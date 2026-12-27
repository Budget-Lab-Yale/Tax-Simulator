#-------------------------------------------------------
# Function to calculate capital gains includable in AGI
#-------------------------------------------------------

# Set return variables for function
return_vars$calc_kg = c('kg_lt_infl_adj', 'kg_pref', 'txbl_kg')


calc_kg = function(tax_unit, fill_missings = F) {
  
  #----------------------------------------------------------------------------
  # Calculates capital gains includable in AGI, i.e. implements Schedule D
  # form logic. 
  # 
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables 
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - kg_pref (dbl) : preferred-rate capital gains ("net capital gain" in the 
  #                     internal revenue code)
  #   - txbl_kg (dbl) : net capital gain includable in AGI
  #----------------------------------------------------------------------------
  
  req_vars = c(

    # Tax unit attributes
    'kg_st',              # (dbl) net short term capital gain ex carryover
    'kg_lt',              # (dbl) net long term capital gain ex carryover
    'kg_st_carryover',    # (dbl) short term capital loss carried over from prior years (positive)
    'kg_lt_carryover',    # (dbl) long term capital loss carried over from prior years (positive)
    'kg_lt_basis',        # (dbl) cost basis of long-term capital gains
    'kg_lt_years_held',   # (dbl) average holding period in years
    'kg_lt_cpi_ratio',    # (dbl) CPI ratio for basis indexation (from calc_kg_cpi_ratio)
    'year',               # (int) simulation year

    # Tax law attributes
    'agi.kg_loss_limit',            # (int) maximum deductible capital loss (positive number)
    'agi.kg_excl_rate',             # (dbl) share of capital gains excluded from AGI
    'pref.index_kg',                # (int) whether to index cost basis to inflation
    'pref.index_kg_min_years_held', # (int) minimum holding period for indexation
    'pref.index_kg_purchased_after', # (int) effective date: only assets acquired after this year
    'pref.index_kg_no_loss'          # (int) if 1, indexation cannot turn a gain into a loss
  )

  tax_unit %>%

    # Parse tax unit object passed as argument
    parse_calc_fn_input(req_vars, fill_missings) %>%
    mutate(

      # Determine inflation adjustment to long-term capital gains basis
      kg_lt_infl_adj = if_else(
        pref.index_kg == 1 &
          !is.na(kg_lt_basis) &
          !is.na(kg_lt_years_held) &
          kg_lt_years_held > pref.index_kg_min_years_held &
          (year - round(kg_lt_years_held)) > pref.index_kg_purchased_after,
        kg_lt_basis * pmax(0, kg_lt_cpi_ratio - 1),
        0
      ),

      # If no-loss flag is set, cap adjustment so it can't exceed the gain
      kg_lt_infl_adj = if_else(pref.index_kg_no_loss == 1 & kg_lt > 0,
                               pmin(kg_lt_infl_adj, kg_lt),
                               kg_lt_infl_adj),

      # Subtract each prior-year loss carryover from its own term (lines 7 and
      # 15 on Sch. D), using the adjusted long-term gain
      kg_st_net = kg_st - kg_st_carryover,
      kg_lt_adj = kg_lt - kg_lt_infl_adj - kg_lt_carryover,

      # Calculate preferred-rate capital gain ("net capital gain" in the code,
      # i.e. the non-negative smaller of line 15 or 16 on Sch. D)
      kg_pref = pmax(0, pmin(kg_lt_adj, kg_st_net + kg_lt_adj)),

      # Calculate taxable capital gain, limiting to maximum deductible loss
      txbl_kg = pmax(kg_st_net + kg_lt_adj, -agi.kg_loss_limit),

      # Exclude a policy-supplied fraction of capital gains from AGI
      txbl_kg = if_else(txbl_kg > 0, txbl_kg * (1 - agi.kg_excl_rate), txbl_kg)

    ) %>% 
    
    # Keep variables to return
    select(all_of(return_vars$calc_kg)) %>% 
    return()
}

