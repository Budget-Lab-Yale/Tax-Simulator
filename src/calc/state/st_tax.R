#-------------------------------------------------------------
# Function to calculate state tax before credits (rate
# schedule plus tax-benefit recapture where applicable,
# continuous NY-style or stepped CT-style)
#-------------------------------------------------------------

# Set return variables for function
return_vars$calc_st_tax = c('st_tax_pre_credit')
return_vars$calc_st_alt_table = c('st_alt_table_used', 'st_alt_table_blocked')


calc_st_tax = function(tax_unit, fill_missings = F) {

  #----------------------------------------------------------------------------
  # Calculates state tax before credits: the rate/bracket schedule applied to
  # state taxable income, plus the NY-style tax-benefit recapture
  # (supplemental tax) where st_ord.recapture_agi_start is finite.
  #
  # Recapture follows the IT-201-I tax computation worksheets (read for each of
  # 2017-2025). With S0 the state AGI at which recapture starts and T() the
  # schedule tax, a filer is in the bracket their taxable income falls in, or in
  # the bracket that contains S0 if that is higher. B is the bracket's lower
  # bound, m its rate and m_prev the rate of the bracket below:
  #   RB  = m_prev*B - T(B)                    if B > S0, else 0
  #   phi = clamp((st_agi - max(B, S0)) / width, 0, 1)
  #   tax = T(TI) + RB + (m*TI - T(TI) - RB) * phi
  # Once st_agi >= B + width, tax = m*TI (all lower-bracket benefit
  # recaptured). Where st_agi is above the lower bound of the TOP bracket, m
  # and B are the top bracket's even if taxable income is below it, and RB is
  # the full recapture of the filer's own bracket (worksheets 4, 7 and 10 of
  # 2019). Units with st_agi above $25 million (2022+) pay the top rate flat
  # with no phase-in; the 2021-only $50k phase above $25M is approximated by
  # the same flat rule (negligible). A schedule may repeat its top bracket to
  # keep one length over the years, so the bracket below is found by its bound.
  #
  # Independently, CT-style STEPPED recapture segments (CT-1040 TCS phase-out
  # add-back and tax recapture tables) add, for each encoded segment s with
  # st_agi above its start:
  #   min(ceil((st_agi - start_s) / incr_s) * amount_s, max_s)
  # The segment vectors (st_ord.step_recap_*) are filing-status mapped and
  # absent for states without the feature (gated on step_recap_start1).
  #
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - st_tax_pre_credit (dbl) : state tax before credits
  #----------------------------------------------------------------------------

  req_vars = c(
    'st_agi',                    # (dbl) state income base
    'st_txbl_inc',               # (dbl) state taxable income
    'st_bus_excess',             # (dbl) business income above the carve-out cap
    'kg_pref',                   # (dbl) net capital gain (alternative-rate base)
    'st_st_gains',               # (dbl) short-term capital gains taxed at the separate rate (from calc_st_agi)
    'wages1',                    # (dbl) primary wages (spouse tax adjustment)
    'wages2',                    # (dbl) secondary wages (spouse tax adjustment)
    'filing_status',             # (int) 1 single, 2 MFJ, 3 MFS, 4 HoH
    'age1',                      # (int) age of primary filer
    'age2',                      # (int) age of secondary filer (NA if none)
    'blind1',                    # (bool) whether primary filer is blind
    'blind2',                    # (bool) whether secondary filer is blind
    'st_ord.rates[]',            # (dbl) state marginal rates
    'st_ord.brackets[]',         # (dbl) state bracket lower bounds
    'st_ord.kg_alt_rate',        # (dbl) alternative max rate on net capital gain (HI; Inf = none)
    'st_ord.kg_alt_floor',       # (dbl) ordinary-income floor for the alternative rate (mapped)
    'st_ord.recapture_agi_start', # (dbl) recapture trigger (Inf = none)
    'st_ord.recapture_width',    # (dbl) recapture phase-in width
    'st_ord.sta_max',            # (dbl) spouse tax adjustment cap (VA; 0 = none)
    'st_ord.combined_sep',       # (int) combined-return separate filing (KY)
    'st_ord.combined_sep_std_share', # (dbl) share of the mapped std deduction per column (1 = per-person std, KY; 0.5 = joint is twice the column amount, DE)
    'st_ord.combined_sep_std_amount', # (dbl) per-column std stated outright (IA); 0 = use the share
    'st_ord.combined_split',     # (int) pooled deductions, taxable income split by income share (MO)
    'st_ord.combined_pool',      # (int) two single-schedule columns, deductions allocated freely (MS)
    'st_ord.combined_split_round', # (dbl) rounding increment for the income shares (MO 0.01)
    'st_ord.bus_rate',           # (dbl) flat rate on carve-out excess (OH 3%)
    'st_ord.st_gains_rate',      # (dbl) separate rate on short-term capital gains (MA)
    'st_ord.kg_pref_rate_low',   # (dbl) preferential LTCG rate below the threshold (MT 3.0%)
    'st_ord.kg_pref_rate_high',  # (dbl) preferential LTCG rate above it (MT 4.1%)
    'st_ord.kg_pref_thresh',     # (dbl) stacking threshold (mapped; MT = its own low-bracket top)
    'kg_lt',                     # (dbl) net long-term capital gain (preferential base)
    'st_itemizing',              # (bool) state itemization election (calc_st_ded)
    'st_ded',                    # (dbl) state deduction taken (calc_st_ded)
    'st_item_ded',                # (dbl) state itemized deduction (calc_st_ded)
    'st_std_ded',                # (dbl) state standard deduction (calc_st_ded)
    'st_exempt',                 # (dbl) state exemption allowance (calc_st_exempt)
    'st_ord.exempt_from_bottom', # (int) exemption relieved at the LOWEST brackets (LA)
    'st_exempt.personal_amount', # (dbl) per-taxpayer exemption (STA feeder)
    'st_exempt.aged_addl',       # (dbl) aged exemption add-on (STA feeder)
    'st_exempt.blind_addl'       # (dbl) blind exemption add-on (STA feeder)
  )

  tax_unit %<>%
    parse_calc_fn_input(req_vars, fill_missings)

  # Business carve-out split (OH): taxable income already nets exemptions
  # against the whole base, so capping the carve-out at taxable income
  # implements the ORC 5747.02(A)(4)(b) rule that unused exemptions offset
  # business income; the schedule applies to the nonbusiness remainder and
  # the excess is taxed flat at bus_rate below
  tax_unit %<>%
    mutate(
      st_txbl_bus    = pmin(st_bus_excess, st_txbl_inc),
      st_txbl_nonbus = st_txbl_inc - st_txbl_bus
    )

  # Schedule tax on (nonbusiness) taxable income
  tax_unit %<>%
    bind_cols(
      integrate_rates_brackets(
        df              = .,
        n_brackets      = NULL,
        prefix_brackets = 'st_ord.brackets',
        prefix_rates    = 'st_ord.rates',
        y               = 'st_txbl_nonbus',
        output_name     = 'st_tax_sched',
        by_bracket      = F
      )
    )

  # Recapture via bracket matrices
  br = st_family_matrix(tax_unit, 'st_ord.brackets', require_sentinel = FALSE)
  rt = st_family_matrix(tax_unit, 'st_ord.rates', elements = 1:ncol(br),
                        require_sentinel = FALSE)
  n_br = ncol(br)

  # Published base-amount schedule (OH 5747.02; MO-1040 tax chart), where
  # encoded: tax = base_j + rate_j x (y - bracket_j) with the statutory base
  # amounts transcribed as published. This preserves form discontinuities
  # that a smooth marginal schedule cannot represent -- OH's zero-bracket
  # cliff and 2025 $100,000 jump, and the MO chart's whole-dollar base
  # amounts (2023: $180 at $7,242 where continuous integration gives
  # $181.05)
  base_amt = st_family_matrix(tax_unit, 'st_ord.base_amounts')

  # Schedule tax at an arbitrary income vector. A state with fewer brackets
  # than the widest state in the law slice carries trailing NA bracket
  # columns; the NA upper bound would silently drop the top bracket's tax,
  # so treat it as Inf (the NA brackets' own terms still drop via na.rm).
  # Rows of a base-amount state take the published schedule; every other row
  # (including every row of a mixed law slice whose state has no base-amount
  # family) keeps the smooth integration unchanged
  sched_tax_at = function(y) {
    upper = cbind(br[, -1, drop = F], Inf)
    upper[is.na(upper)] = Inf
    smooth = rowSums(rt * pmax(0, pmin(y, upper) - br), na.rm = T)
    if (is.null(base_amt)) {
      return(smooth)
    }
    jy = st_band_index_lower(y, br)
    published = st_pick_slot(base_amt, jy) +
                st_pick_slot(rt, jy) * (y - st_pick_slot(br, jy))
    if_else(is.na(published), smooth, published)
  }

  # Stepped recapture segments (CT-style), zero when not encoded: for each
  # segment, per-step add-back of st_agi above the segment start, capped at
  # the segment maximum
  step_recap = rep(0, nrow(tax_unit))
  s_strt = st_family_matrix(tax_unit, 'st_ord.step_recap_start')
  if (!is.null(s_strt)) {
    seg    = 1:ncol(s_strt)
    s_incr = st_family_matrix(tax_unit, 'st_ord.step_recap_incr',   seg, F)
    s_amt  = st_family_matrix(tax_unit, 'st_ord.step_recap_amount', seg, F)
    s_max  = st_family_matrix(tax_unit, 'st_ord.step_recap_max',    seg, F)
    step_recap = rowSums(
      pmin(st_step_reduction(tax_unit$st_agi, s_strt, s_incr, s_amt), s_max),
      na.rm = T
    )
  }

  ti = tax_unit$st_txbl_nonbus
  j  = st_band_index_lower(ti, br)             # taxpayer's bracket index
  m      = st_pick_slot(rt, j)
  B      = st_pick_slot(br, j)

  # The bracket recapture works from, and the recapture of the brackets below
  # it that is complete before its own phase-in starts (see the header)
  recap_S0  = tax_unit$st_ord.recapture_agi_start
  recap_j   = pmax(j, st_band_index_lower(recap_S0, br))
  recap_B   = st_pick_slot(br, recap_j)
  recap_m   = st_pick_slot(rt, recap_j)
  j_below   = pmax(1, rowSums(br < recap_B, na.rm = T))
  recap_RB  = if_else(recap_B > recap_S0,
                      pmax(0, st_pick_slot(rt, j_below) * recap_B -
                                sched_tax_at(recap_B)),
                      0)

  # State AGI above the top bracket's lower bound brings in the top rate for a
  # filer whose taxable income is below it. The recapture already complete is
  # then their own bracket's, a constant within the bracket
  top_B     = do.call(pmax, c(as.data.frame(br), na.rm = T))
  recap_top = is.finite(recap_S0) & top_B > recap_S0 &
              tax_unit$st_agi > top_B & recap_B < top_B
  recap_RB  = if_else(recap_top,
                      pmax(0, recap_m * recap_B - sched_tax_at(recap_B)),
                      recap_RB)
  recap_m   = if_else(recap_top, st_pick_slot(rt, st_band_index_lower(top_B, br)),
                      recap_m)
  recap_B   = if_else(recap_top, top_B, recap_B)

  # Apply the published base-amount schedule to taxable income itself. Kept
  # as an explicit override of the integrate_rates_brackets result (rather
  # than a sched_tax_at call) so that rows of a mixed law slice whose state
  # has no base-amount family keep that function's value untouched
  if (!is.null(base_amt)) {
    sched_published = st_pick_slot(base_amt, j) + m * (ti - B)
    tax_unit$st_tax_sched = if_else(is.na(sched_published),
                                    tax_unit$st_tax_sched, sched_published)
  }

  # Exemption relieved at the BOTTOM of the schedule rather than subtracted
  # before it (LA R.S. 47:32(A)(1), 47:294, 47:295(B), as LDR states them in
  # RIB 21-032 fn.5: the combined personal exemption and standard deduction
  # "must be deducted from the lowest tax bracket first and then the
  # remaining brackets in increasing order"). That rule is exactly
  #     tax = sched(tax table income) - sched(exemption)
  # with the bracket boundaries anchored to UNREDUCED income, which differs
  # from sched(income - exemption) whenever more than one rate is in play --
  # a TY2021 Louisiana single filer with one exemption and $27,625 of tax
  # table income owes $765, not the $675 the naive form gives. It matters
  # only for a graduated schedule: under Louisiana's TY2025 flat rate the
  # two forms coincide identically
  if (any(tax_unit$st_ord.exempt_from_bottom == 1)) {
    exempt_bottom = pmax(0, sched_tax_at(ti + pmax(0, tax_unit$st_exempt)) -
                            sched_tax_at(pmax(0, tax_unit$st_exempt)))
    tax_unit$st_tax_sched = if_else(tax_unit$st_ord.exempt_from_bottom == 1,
                                    exempt_bottom, tax_unit$st_tax_sched)
  }

  # Preferential rate schedule on net LONG-TERM capital gain, STACKED on top
  # of ordinary income (MT Form 2 page 2, HB 221 of 2023, from TY2024). The
  # construction mirrors the federal 0/15/20% pattern: ordinary income fills
  # the low bracket first, long-term gain occupies whatever room is left at
  # the low preferential rate, and the excess takes the high one. The gain is
  # first capped at taxable income, because a gain larger than the base cannot
  # all be in the base.
  #
  # Where this is active the schedule tax is recomputed on ORDINARY income
  # alone -- the whole point is that the gain leaves the ordinary ladder.
  # Assumes no recapture, base-amount or combined-separate machinery in the
  # same state, like the kg_alt_rate feature below
  if (any(tax_unit$st_ord.kg_pref_rate_low > 0)) {
    kg_pref_on  = tax_unit$st_ord.kg_pref_rate_low > 0
    kg_in_base  = pmin(pmax(0, ti), pmax(0, tax_unit$kg_lt))
    kg_ordinary = ti - kg_in_base
    kg_room     = pmax(0, tax_unit$st_ord.kg_pref_thresh - kg_ordinary)
    kg_low      = pmin(kg_in_base, kg_room)
    kg_high     = pmax(0, kg_in_base - kg_room)
    tax_unit$st_tax_sched = if_else(
      kg_pref_on,
      sched_tax_at(kg_ordinary) +
        tax_unit$st_ord.kg_pref_rate_low  * kg_low +
        tax_unit$st_ord.kg_pref_rate_high * kg_high,
      tax_unit$st_tax_sched
    )
  }

  # Alternative maximum rate on net capital gain (HI 235-51(f), Tax on
  # Capital Gains Worksheet): ordinary-taxed income is the GREATER of
  # (TI - net capital gain) and the filing-status floor; the remainder is
  # taxed at kg_alt_rate, and the unit pays the smaller of that and the
  # regular schedule tax. kg_pref is the IRC 1222 net capital gain
  # (qualified dividends excluded), matching the worksheet's smaller-of
  # LTCG/total-gain construction. Assumes no recapture/base-amount/
  # combined-separate machinery in the same state (params_schema.yaml)
  if (any(is.finite(tax_unit$st_ord.kg_alt_rate))) {
    kg_alt_ord = pmin(ti, pmax(ti - pmax(0, tax_unit$kg_pref),
                               tax_unit$st_ord.kg_alt_floor))
    kg_alt_tax = sched_tax_at(kg_alt_ord) +
                 tax_unit$st_ord.kg_alt_rate * (ti - kg_alt_ord)
    tax_unit$st_tax_sched = if_else(is.finite(tax_unit$st_ord.kg_alt_rate),
                                    pmin(tax_unit$st_tax_sched, kg_alt_tax),
                                    tax_unit$st_tax_sched)
  }

  tax_unit %>%
    mutate(
      recap_on  = is.finite(recap_S0) & st_agi > recap_S0,
      recap_phi = pmin(1, pmax(0, (st_agi - pmax(recap_B, recap_S0)) /
                                   st_ord.recapture_width)),
      flat_top  = recap_on & st_agi > br[, n_br] & br[, n_br] >= 5e6,

      # Spouse tax adjustment (VA Form 760 Line 17 worksheet): MFJ couples
      # recompute the schedule tax as if each spouse's share of taxable
      # income were taxed separately, capped at sta_max. Each spouse's
      # separate VAGI is own wages plus half of non-wage VAGI (joint asset
      # ownership unobserved; documented approximation), less own personal
      # and aged/blind exemptions; both nets must be positive. The notional
      # split is capped at 50/50 per the worksheet's min/max against half of
      # joint taxable income. Booklet tax-table rounding (the published $259
      # vs the continuous $257.50 maximum) is a documented known-difference
      sta_other = (st_agi - wages1 - wages2) / 2,
      sta_pe1   = st_exempt.personal_amount +
                  st_exempt.aged_addl * (age1 >= 65) +
                  st_exempt.blind_addl * coalesce(blind1, 0),
      sta_pe2   = st_exempt.personal_amount +
                  st_exempt.aged_addl * (!is.na(age2) & age2 >= 65) +
                  st_exempt.blind_addl * (!is.na(blind2) & blind2),
      sta_net1  = wages1 + sta_other - sta_pe1,
      sta_net2  = wages2 + sta_other - sta_pe2,
      sta_low   = pmin(sta_net1, sta_net2),
      sta_high  = st_txbl_inc - sta_low,
      st_sta    = if_else(
        st_ord.sta_max > 0 & filing_status == 2 &
          sta_net1 > 0 & sta_net2 > 0,
        pmin(st_ord.sta_max,
             pmax(0, st_tax_sched -
                     sched_tax_at(pmin(sta_low,  st_txbl_inc / 2)) -
                     sched_tax_at(pmax(sta_high, st_txbl_inc / 2)))),
        0
      ),

      st_tax_pre_credit = case_when(
        flat_top ~ rt[, n_br] * st_txbl_nonbus,
        recap_on ~ st_tax_sched + recap_RB +
                   pmax(0, recap_m * st_txbl_nonbus - st_tax_sched - recap_RB) * recap_phi,
        TRUE     ~ st_tax_sched
      ) + step_recap - st_sta +

        # Flat tax on business income above the carve-out cap (OH 3%)
        st_ord.bus_rate * st_txbl_bus +

        # Separate rate on SHORT-TERM capital gains (MA Part A: 12% through
        # TY2022, 8.5% from TY2023). Those gains are held out of the ordinary
        # base by st_agi.ob_st_gains_share, so this is the whole tax on them,
        # not a supplement. st_st_gains is net of a long-term loss where the
        # state nets the classes (st_agi.ob_cg_class_net)
        st_ord.st_gains_rate * st_st_gains,

      # Married filing separately on a combined return (KY Form 740 filing
      # status 2): each spouse's column applies the schedule to own income
      # less own deduction and exemptions, floored at zero per column, and
      # the couple takes the lower of joint and combined tax. Column income
      # is own wages plus half of non-wage state AGI (asset ownership
      # unobserved; VA STA precedent, documented approximation). Itemized
      # deductions divide by each spouse's income share (Form 740 Schedule
      # A: "based on the percentage of each spouse's income to total
      # income"); each column takes combined_sep_std_share of the mapped
      # standard deduction -- the whole amount where the state's std is per
      # person (KY), half where the joint amount is twice the per-column
      # amount (DE). Where only one spouse is aged/blind the split of the
      # add-ons between columns is approximate, though their total is right.
      # Assumes no recapture, base-amount, or business carve-out machinery
      # in combined_sep states (see params_schema.yaml)
      cs_share1 = wages1 + sta_other,
      cs_share2 = wages2 + sta_other,
      cs_item_shr1 = if_else(st_agi > 0, pmax(0, pmin(1, cs_share1 / st_agi)), 0.5),
      # Per-column standard deduction. Where the state prints a separate
      # amount for its married-separate filers that is not a clean fraction
      # of the joint one (IA: $2,210 each against a $5,450 joint figure in
      # TY2022), that amount is stated outright; 0 falls back to the share
      cs_std_col = if_else(st_ord.combined_sep_std_amount > 0,
                           st_ord.combined_sep_std_amount,
                           st_std_ded * st_ord.combined_sep_std_share),
      # Deductions BEYOND the standard or itemized amount -- Iowa's federal
      # income tax deduction above all, which the form prorates between the
      # columns by income share. Zero for a state whose st_ded is just the
      # standard or itemized amount (KY, DE)
      cs_extra = pmax(0, st_ded - if_else(st_itemizing, st_item_ded, st_std_ded)),
      cs_ded1 = if_else(st_itemizing, st_item_ded * cs_item_shr1, cs_std_col) +
                cs_extra * cs_item_shr1,
      cs_ded2 = if_else(st_itemizing, st_item_ded * (1 - cs_item_shr1), cs_std_col) +
                cs_extra * (1 - cs_item_shr1),
      # Column exemptions: each spouse's own personal (and aged/blind)
      # amount plus half of everything else the return claims -- above all
      # the dependents' exemptions, which the couple allocates between the
      # columns (DC Calculation J). The two columns sum to st_exempt exactly,
      # so a phase-out that has trimmed the joint total is shared evenly.
      # Zero remainder where st_exempt is just the two personal amounts
      cs_ex_rem = st_exempt - sta_pe1 - sta_pe2,
      cs_tax  = sched_tax_at(pmax(0, cs_share1 - cs_ded1 - sta_pe1 - cs_ex_rem / 2)) +
                sched_tax_at(pmax(0, cs_share2 - cs_ded2 - sta_pe2 - cs_ex_rem / 2)),
      st_tax_pre_credit = if_else(
        st_ord.combined_sep == 1 & filing_status == 2,
        pmin(st_tax_pre_credit, cs_tax),
        st_tax_pre_credit
      ),

      # Married filing COMBINED (MO-1040 filing status 2), a different
      # construction from KY's combined-separate columns above: Missouri
      # pools every deduction at the return level (Line 25), subtracts them
      # from combined Missouri AGI (Line 26), then splits the resulting
      # TAXABLE income between spouses by their shares of Missouri AGI
      # (Lines 7Y/7S x Line 26 = Lines 27Y/27S) and runs the same schedule on
      # each share (Lines 30Y/30S, "A separate tax must be computed for you
      # and your spouse"). There is no better-of election -- the combined
      # return is mandatory for couples filing jointly federally.
      #
      # Each spouse's Missouri AGI is own wages plus half of non-wage state
      # AGI (asset ownership unobserved; the VA STA / KY combined-separate
      # convention). The form rounds the shares to whole percent and requires
      # them to sum to 100%, so share2 is the complement of the rounded
      # share1; where one spouse's income is negative and the other's is
      # positive the form assigns 0%/100%, which the clamp reproduces
      csp_share1 = if_else(st_agi > 0,
                           pmin(1, pmax(0, cs_share1 / st_agi)),
                           0.5),
      # Rounded with floor(x + 0.5), NOT R's round(): the form rounds a half
      # UP ("97.5 percent would be shown as 98 percent") while round() would
      # send it to the even neighbour, 98 here but 96 at 96.5
      csp_share1 = if_else(is.finite(st_ord.combined_split_round) &
                             st_ord.combined_split_round > 0,
                           floor(csp_share1 / st_ord.combined_split_round + 0.5) *
                             st_ord.combined_split_round,
                           csp_share1),
      csp_tax = sched_tax_at(st_txbl_inc * csp_share1) +
                sched_tax_at(st_txbl_inc * (1 - csp_share1)),
      st_tax_pre_credit = if_else(
        st_ord.combined_split == 1 & filing_status == 2,
        csp_tax,
        st_tax_pre_credit
      ),

      # Combined return with FREELY allocated deductions (MS Form 80-105
      # married filing joint or combined: two columns, each on the single
      # schedule, and the exemption and standard or itemized deduction "may
      # be divided between spouses in any manner"). Column income is the
      # combined_sep convention (own wages plus half of non-wage state AGI).
      # With a rising schedule the cheapest allocation evens the columns'
      # taxable income out as far as the pooled deductions allow, and
      # otherwise gives all of them to the larger column
      cp_ded  = pmax(0, st_agi - st_txbl_inc),
      cp_hi   = pmax(cs_share1, cs_share2),
      cp_lo   = pmin(cs_share1, cs_share2),
      cp_even = cp_hi - cp_lo <= cp_ded,
      cp_t_hi = if_else(cp_even, (cp_hi + cp_lo - cp_ded) / 2, cp_hi - cp_ded),
      cp_t_lo = if_else(cp_even, (cp_hi + cp_lo - cp_ded) / 2, cp_lo),
      cp_tax  = sched_tax_at(pmax(0, cp_t_hi)) + sched_tax_at(pmax(0, cp_t_lo)),
      st_tax_pre_credit = if_else(
        st_ord.combined_pool == 1 & filing_status == 2,
        pmin(st_tax_pre_credit, cp_tax),
        st_tax_pre_credit
      )
    ) %>%
    select(all_of(return_vars$calc_st_tax)) %>%
    return()
}



calc_st_alt_table = function(tax_unit, credit_tables = NULL) {

  #----------------------------------------------------------------------------
  # The ALTERNATIVE TAX TABLE election: a published whole-income table used
  # INSTEAD of the rate schedule and INSTEAD of any deduction, taken when it
  # gives less tax. Arkansas's five Low Income Tax Tables are the case
  # (AR1000F line 26-29 instructions): looked up on Arkansas AGI by filing
  # status and dependents (0-1 or 2+), joint filers only among married
  # couples, and zero below an indexed threshold (Ark. Code Ann. 26-51-301).
  #
  # A filer who takes the employer-pension or IRA exemption does not
  # qualify, but "may elect NOT TO USE the exclusion" -- so the table is
  # looked up on AGI with that exemption added back. Qualification is on
  # "total income from all sources (regardless of whether the income is
  # taxable to Arkansas)": the add-back plus exempt Social Security and the
  # excluded half of long-term gains is tested against the table's ceiling.
  # Military pay and military retirement exemptions also disqualify but are
  # not model inputs. Where the table is used, net taxable income equals AGI
  # (line 27 is zero), which the Inflationary Relief worksheet reads.
  #
  # Unlike the split election this is a different computation, not a split
  # unit, so it runs on whatever unit it is given: the per-spouse columns of
  # st_split.R are filing status 3, which has no table and never elects.
  #
  # Parameters:
  #   - tax_unit (df)      : tibble after calc_st_tax
  #   - credit_tables (df) : dense schedules (low_income_tax_table[_max])
  #
  # Returns: tax_unit with st_tax_pre_credit and st_txbl_inc replaced where
  #          the table is taken, plus st_alt_table_used and
  #          st_alt_table_blocked (cheaper table refused only by the
  #          total-income test, which neither TAXSIM nor PolicyEngine
  #          applies) (df).
  #----------------------------------------------------------------------------

  tax_unit$st_alt_table_used    = FALSE
  tax_unit$st_alt_table_blocked = FALSE
  electing = tax_unit$st_ord.alt_table_election == 1
  if (!any(electing)) {
    return(tax_unit)
  }

  table_key   = if_else(tax_unit$n_dep >= 2, 2L, 0L)
  table_agi   = round(tax_unit$st_agi + tax_unit$st_sub_pens)
  table_total = table_agi + tax_unit$gross_ss + tax_unit$st_sub_capgain
  table_tax = lookup_state_credit_table(table_agi, table_key, credit_tables,
                                        'low_income_tax_table',
                                        tax_unit$filing_status)
  table_max = lookup_state_credit_table(table_agi, table_key, credit_tables,
                                        'low_income_tax_table_max',
                                        tax_unit$filing_status)

  cheaper = electing & table_max > 0 & table_agi <= table_max &
            table_tax < tax_unit$st_tax_pre_credit
  use = cheaper & table_total <= table_max
  tax_unit %>%
    mutate(
      st_tax_pre_credit = if_else(use, table_tax, st_tax_pre_credit),
      st_txbl_inc       = if_else(use, table_agi, st_txbl_inc),
      st_alt_table_used    = use,
      st_alt_table_blocked = cheaper & !use
    ) %>%
    return()
}
