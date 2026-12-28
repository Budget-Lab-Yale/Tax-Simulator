#---------------------------------------------------------------------------
# Earned-income / low-income credit family (called by calc_st_credits):
# federal-EITC matches (with the NY minus-household-credit mechanic and the
# VA nonrefundable-vs-refundable option choice), independent earned-income
# credits (CalEITC-style curves and dense tables), refundable young-child
# credits, the VA CLI, the VA age-package exclusivity gate, and the
# poverty-based forgiveness credit (PA Schedule SP).
#---------------------------------------------------------------------------

# Law parameters this family reads (assembled into calc_st_credits req_vars)
st_credits_earned_req_vars = c(
  'st_credits.eitc_match',
  'st_credits.eitc_match_young',
  'st_credits.eitc_match_young_max_age',
  'st_credits.eitc_refundable',
  'st_credits.eitc_match_alt',
  'st_credits.eitc_refundable_alt',
  'st_credits.eitc_alt_excess',
  'st_credits.eitc_less_household_credit',
  'st_credits.eitc_wage_cap',
  'st_credits.eitc_cap',
  'st_credits.eitc_child_bonus',
  'st_credits.cli_amount',
  'st_credits.cli_poverty_addl',
  'st_credits.pov_credit_rate',
  'st_credits.pov_credit_income_base',
  'st_credits.eitc_cli_excl_age_package',
  'st_credits.earned_credit_style',
  'st_credits.earned_credit_age_min',
  'st_credits.earned_credit_age_max',
  'st_credits.earned_credit_agi_limit',
  'st_credits.earned_credit_earned_limit',
  'st_credits.earned_credit_inv_inc_limit',
  'st_credits.earned_credit_round',
  'st_credits.earned_credit_refundable',
  'st_credits.young_child_credit_style',
  'st_credits.young_child_credit_amount',
  'st_credits.young_child_credit_max_age',
  'st_credits.young_child_credit_phaseout_start',
  'st_credits.young_child_credit_phaseout_per_100',
  'st_credits.young_child_credit_zero_income_enabled',
  'st_credits.young_child_credit_zero_income_wage_limit',
  'st_credits.young_child_credit_zero_income_loss_limit',
  'st_credits.young_child_credit_zero_income_agi_limit',
  'st_credits.forgive_style',
  'st_credits.forgive_base',
  'st_credits.forgive_dep_amount',
  'st_credits.forgive_step',
  'st_credits.forgive_step_share',
  'st_credits.forgive_income_base',
  'st_credits.forgive_add_exempt_int',
  'st_credits.forgive_add_alimony',
  'st_credits.forgive_add_nontax_support',
  'st_credits.forgive_add_spouse_mfs',
  'st_credits.eitc_childless_match',
  'st_credits.eitc_childless_cap',
  'st_credits.eitc_ageband_style',
  'st_credits.eitc_ageband_min_age',
  'st_credits.eitc_ageband_max_age',
  'st_credits.eitc_ageband_share',
  'st_credits.eitc_childless_min_age_disregard',
  'st_credits.eitc_childless_min_age',
  'st_credits.eitc_childless_max_age',
  'st_credits.eitc_mfs_barred',
  'st_credits.eitc_rc',
  'st_credits.eitc_rc_max_kids',
  'st_credits.eitc_rc_po_thresh_0',
  'st_credits.eitc_rc_po_thresh_kids',
  'st_credits.eitc_rc_childless_pi_rate',
  'st_credits.eitc_rc_childless_pi_end',
  'st_credits.eitc_rc_childless_po_rate',
  'eitc.pi_rate_0', 'eitc.pi_end_0', 'eitc.po_rate_0', 'eitc.po_thresh_0',
  'eitc.pi_rate_1', 'eitc.pi_end_1', 'eitc.po_rate_1',
  'eitc.pi_rate_2', 'eitc.pi_end_2', 'eitc.po_rate_2',
  'eitc.pi_rate_3', 'eitc.pi_end_3', 'eitc.po_rate_3',
  'eitc.min_age', 'eitc.max_age', 'eitc.inv_inc_limit'
)


st_credits_earned = function(tax_unit, st_hh_credit, credit_tables = NULL,
                             st_exempt_credit = 0) {

  #----------------------------------------------------------------------------
  # Calculates the earned-income credit family on a parsed tax unit tibble.
  # The household credit feeds the NY EITC offset; the exclusive CLI/EITC
  # choice and the age-package gate resolve here.
  #
  # Parameters:
  #   - tax_unit (df)        : parsed tax unit tibble (see calc_st_credits)
  #   - st_hh_credit (dbl[]) : household credit (st_credits_household)
  #   - credit_tables (df)   : dense schedules (see build_state_credit_tables)
  #   - st_exempt_credit (dbl[]) : personal/exemption credits already applied
  #                          against the tax (caps the nonrefundable EITC
  #                          option's benefit in the alternative-option choice)
  #
  # Returns: list of per-row vectors --
  #   - st_earned_credit (dbl)  : independent earned-income credit
  #   - st_yctc (dbl)           : refundable young-child credit
  #   - st_eitc (dbl)           : state EITC (chosen option)
  #   - st_eitc_ref_share (dbl) : refundability of the chosen option (0/1)
  #   - st_cli (dbl)            : credit for low-income individuals (VA)
  #   - st_forgive_credit (dbl) : poverty-based forgiveness credit (PA)
  #   - st_pov_credit (dbl)     : poverty level credit (MD)
  #----------------------------------------------------------------------------

  n   = nrow(tax_unit)
  agi = tax_unit$agi

  # Generic independent earned-income credit. Style 1 uses the existing
  # triangular schedule; style 2 uses a dense row-based table for schedules
  # such as CalEITC.
  pick_earned_param = function(prefix) {
    values = st_family_matrix(tax_unit, paste0('st_credits.', prefix), 1:4,
                              require_sentinel = FALSE)
    if (is.null(values)) {
      return(rep(0, n))
    }
    st_pick_slot(values, pmin(4L, 1L + tax_unit$n_dep_eitc))
  }
  earned_income_raw = tax_unit$ei1 + tax_unit$ei2
  earned_income = pmax(0, earned_income_raw)
  earned_credit_curve = function(income) {
    phasein_rate  = pick_earned_param('earned_credit_phasein_rate')
    maximum       = pick_earned_param('earned_credit_max')
    phaseout_at   = pick_earned_param('earned_credit_phaseout_start')
    phaseout_rate = pick_earned_param('earned_credit_phaseout_rate')
    if_else(income > phaseout_at,
            pmax(0, maximum - (income - phaseout_at) * phaseout_rate),
            pmin(maximum, income * phasein_rate))
  }
  # Phase-in on earned income, phase-out on the greater of earned income
  # and AGI (290.0671 subd. 1; the federal EITC rule, eitc.R): AGI below
  # earned income never reduces the credit
  earned_credit_earned = earned_credit_curve(earned_income)
  earned_credit_agi    = earned_credit_curve(pmax(earned_income, agi))
  # The age test applies only to filers WITHOUT qualifying children, mirroring
  # the federal childless-EITC rule. States may gate on a band rather than a
  # floor (DC's worksheet: "at least age 25, but not age 65 at the end of the
  # year"; MN's packet flags the same ceiling); earned_credit_age_max defaults
  # to Inf, so states gating only on a minimum are unaffected
  earned_credit_age_ok = tax_unit$n_dep_eitc > 0 |
    st_head_or_spouse_in_age_band(tax_unit,
                                  tax_unit$st_credits.earned_credit_age_min,
                                  tax_unit$st_credits.earned_credit_age_max)
  # Dependents of another taxpayer are ineligible for the independent
  # earned-income credit, mirroring the federal EITC (eitc.R) and the state
  # exempt/household/WFTC credits; ei1/ei2 are never dependent-zeroed upstream.
  # MFS filers are barred unless the state opts them in (earned_credit_mfs_
  # eligible == 1), and even then need a qualifying child: the IRC 32(d)(2)
  # separated-spouse rule the federal EITC applies from 2021 (eitc.R), which
  # conforming states adopt (FTB 3514). Its living-apart condition is
  # unobserved and assumed met.
  # Disqualifying investment income, mirroring the federal EITC composition
  # (net rent and net estate and trust income, but not pass-through income)
  # (eitc.R) -- states with their own ceiling (FTB 3514) set the limit;
  # default .inf imposes no state-side test
  earned_credit_inv_inc = st_eitc_inv_inc(tax_unit)
  earned_credit_eligible = tax_unit$dep_status != 1 &
    (tax_unit$filing_status != 3 |
       (tax_unit$st_credits.earned_credit_mfs_eligible == 1 &
          tax_unit$n_dep_eitc > 0)) &
    earned_income > 0 &
    earned_income < tax_unit$st_credits.earned_credit_earned_limit &
    agi < tax_unit$st_credits.earned_credit_agi_limit &
    earned_credit_inv_inc <= tax_unit$st_credits.earned_credit_inv_inc_limit &
    earned_credit_age_ok
  # Income rounded to whole dollars per the form before the lookup (the
  # FTB 3514 table bins are whole-dollar ranges; an unrounded fractional
  # income falls in the one-dollar crack between bins and wrongly returns
  # zero -- 2026-08-15 CA triage, ~20-45 records/yr)
  earned_credit_table_earned = lookup_state_credit_table(
    floor(earned_income + 0.5), tax_unit$n_dep_eitc, credit_tables,
    'independent_earned_income'
  )
  earned_credit_table_agi = lookup_state_credit_table(
    floor(pmax(0, agi) + 0.5), tax_unit$n_dep_eitc, credit_tables,
    'independent_earned_income'
  )
  earned_credit_table = if_else(
    pmax(0, agi) > pick_earned_param('earned_credit_agi_safe_harbor'),
    pmin(earned_credit_table_earned, earned_credit_table_agi),
    earned_credit_table_earned
  )
  st_earned_credit = case_when(
    tax_unit$st_credits.earned_credit_style == 1 & earned_credit_eligible ~
      pmin(earned_credit_earned, earned_credit_agi),
    tax_unit$st_credits.earned_credit_style == 2 & earned_credit_eligible ~
      earned_credit_table,
    TRUE ~ 0
  )
  st_earned_credit = if_else(tax_unit$st_credits.earned_credit_round == 1,
                             round(st_earned_credit), st_earned_credit)

  # Refundable young-child credits can depend on an independent earned-income
  # credit. The zero-income path uses the available current-year loss proxy;
  # state data contracts can supply a more complete loss measure later.
  n_young_child = st_n_dep_in(tax_unit, 0,
                              tax_unit$st_credits.young_child_credit_max_age)
  yctc_wages = tax_unit$wages1 + tax_unit$wages2
  yctc_current_loss = pmax(0, -tax_unit$sole_prop) +
                      pmax(0, -tax_unit$sch_e) +
                      pmax(0, -tax_unit$farm)
  yctc_zero_income_eligible =
    tax_unit$st_credits.young_child_credit_zero_income_enabled == 1 &
    # The qualifying child is the young dependent itself (n_young_child,
    # required below). Not n_dep_eitc: Tax-Data assigns zero EITC children
    # to every filer without earnings, which silently disabled this whole
    # path (2026-10-09, PolicyEngine 2025 records 338706 and 303231)
    earned_income_raw <= 0 &
    agi < tax_unit$st_credits.young_child_credit_zero_income_agi_limit &
    yctc_wages <= tax_unit$st_credits.young_child_credit_zero_income_wage_limit &
    yctc_current_loss <= tax_unit$st_credits.young_child_credit_zero_income_loss_limit
  yctc_unrounded = tax_unit$st_credits.young_child_credit_amount -
    pmax(0, earned_income -
           tax_unit$st_credits.young_child_credit_phaseout_start) / 100 *
    tax_unit$st_credits.young_child_credit_phaseout_per_100
  yctc_amount = case_when(
    yctc_unrounded > 0 & yctc_unrounded < 1 ~ 1,
    yctc_unrounded >= 1 ~ floor(yctc_unrounded + 0.5),
    TRUE ~ 0
  )
  # FTB conditions the YCTC on CalEITC ELIGIBILITY, not on a strictly positive
  # computed CalEITC amount, so a filer at the very top of the phase-out band
  # (credit rounds to zero) with a young child still qualifies.
  st_yctc = if_else(
    tax_unit$st_credits.young_child_credit_style == 1 & n_young_child > 0 &
      (earned_credit_eligible | yctc_zero_income_eligible),
    yctc_amount, 0
  )

  #--------------------------------------------------------
  # CLI poverty guideline (VA): dense table keyed by family size
  # (credit_tables id cli_poverty_guideline; HHS guidelines publish sizes
  # 1-8 plus a per-additional-person increment, which stays in YAML as
  # cli_poverty_addl). A state without the table gets -Inf (ineligible)
  #--------------------------------------------------------

  cli_fam = 1 + (tax_unit$filing_status == 2) + tax_unit$n_dep
  cli_base = lookup_state_credit_table(rep(0, n), cli_fam, credit_tables,
                                       'cli_poverty_guideline')
  cli_guideline = if_else(
    cli_base > 0,
    cli_base + pmax(0, cli_fam - 8) * tax_unit$st_credits.cli_poverty_addl,
    -Inf
  )

  # Child-count-keyed EITC match (WI 4/11/34% by children; MD childless
  # match): where the by-kids family is encoded, it overrides the scalar
  # match per row; slots are 0/1/2/3+ federal qualifying children
  eitc_match_v = tax_unit$st_credits.eitc_match

  # Higher match where a dependent is under a stated age (OR: 12% rather than
  # 9% "if you have a qualifying dependent who was younger than 3 years old at
  # the end of the tax year"). A rate switch keyed on the YOUNGEST tracked
  # dependent, distinct from the child-COUNT-keyed family below
  eitc_match_v = if_else(
    tax_unit$st_credits.eitc_match_young > 0 &
      st_n_dep_in(tax_unit, 0, tax_unit$st_credits.eitc_match_young_max_age) > 0,
    tax_unit$st_credits.eitc_match_young,
    eitc_match_v
  )

  match_kids = st_family_matrix(tax_unit, 'st_credits.eitc_match_by_kids')
  if (!is.null(match_kids)) {
    kid_slot = pmin(4L, 1L + coalesce(tax_unit$n_dep_eitc, 0L))
    eitc_match_v = if_else(!is.na(match_kids[, 1]),
                           st_pick_slot(match_kids, kid_slot),
                           eitc_match_v)
  }

  # The federal childless credit recomputed with the age test dropped, for
  # states that extend their EITC to childless filers the federal credit
  # excludes on age (NJ-1040 line 58 age band; MD 10-704(b)(3) minimum-age
  # disregard). Earned income and the phase-out follow eitc.R
  childless_ei = pmax(0, tax_unit$ei1) +
                 if_else(tax_unit$filing_status == 2, pmax(0, tax_unit$ei2), 0)
  childless_fed_credit_no_age = pmax(0,
    tax_unit$eitc.pi_rate_0 * pmin(childless_ei, tax_unit$eitc.pi_end_0) -
    tax_unit$eitc.po_rate_0 * pmax(0, pmax(childless_ei, tax_unit$agi) -
                                     tax_unit$eitc.po_thresh_0))

  # The federal credit as the state counts it. MD Tax-General 10-704(b)(3)
  # (Laws 2018 ch. 612, TY2018+): for a filer without a qualifying child the
  # IRC 32 credit is "calculated without regard to the minimum age
  # requirement" -- every other federal test stands (not a dependent, not
  # separate, head or spouse under the federal maximum age, investment
  # income within the federal limit). Illinois from TY2023 drops the maximum
  # age as well (35 ILCS 5/212(b-5))
  # Decoupled recomputation (IN 2011-2022, IC 6-3.1-21 with the IRC frozen
  # by IC 6-3-1-11; Schedule IN-EIC Worksheets A/B): the federal formula
  # with qualifying children capped at eitc_rc_max_kids, the phase-out
  # starting at the state's (single-filer, no joint bonus) thresholds, and,
  # where set (>= 0), the childless phase-in/out parameters overridden (TY2021
  # pre-ARPA values). Paid only to filers with a federal credit ("You must be
  # eligible for and have claimed an EIC on your federal tax return")
  rc_kids = pmin(coalesce(tax_unit$n_dep_eitc, 0L), tax_unit$st_credits.eitc_rc_max_kids)
  rc_pick = function(stem) case_when(
    rc_kids <= 0 ~ tax_unit[[paste0(stem, '_0')]],
    rc_kids == 1 ~ tax_unit[[paste0(stem, '_1')]],
    rc_kids == 2 ~ tax_unit[[paste0(stem, '_2')]],
    TRUE         ~ tax_unit[[paste0(stem, '_3')]]
  )
  rc_childless_override = function(fed, st) if_else(rc_kids <= 0 & st >= 0, st, fed)
  rc_pi_rate = rc_childless_override(rc_pick('eitc.pi_rate'), tax_unit$st_credits.eitc_rc_childless_pi_rate)
  rc_pi_end  = rc_childless_override(rc_pick('eitc.pi_end'),  tax_unit$st_credits.eitc_rc_childless_pi_end)
  rc_po_rate = rc_childless_override(rc_pick('eitc.po_rate'), tax_unit$st_credits.eitc_rc_childless_po_rate)
  rc_po_thresh = if_else(rc_kids <= 0, tax_unit$st_credits.eitc_rc_po_thresh_0,
                         tax_unit$st_credits.eitc_rc_po_thresh_kids)
  rc_credit = pmax(0, pmin(rc_pi_rate * pmin(childless_ei, rc_pi_end),
                           rc_pi_rate * rc_pi_end -
                             rc_po_rate * pmax(0, pmax(childless_ei, tax_unit$agi) - rc_po_thresh)))

  eitc_state_base = if_else(
    tax_unit$st_credits.eitc_rc == 1,
    if_else(tax_unit$eitc > 0, rc_credit, 0),
    tax_unit$eitc
  )
  eitc_state_base = if_else(
    tax_unit$st_credits.eitc_childless_min_age_disregard == 1 &
      coalesce(tax_unit$n_dep_eitc, 0L) == 0 & tax_unit$eitc <= 0 &
      tax_unit$dep_status != 1 & tax_unit$filing_status != 3 &
      st_head_or_spouse_in_age_band(tax_unit, tax_unit$st_credits.eitc_childless_min_age,
                                    if_else(tax_unit$st_credits.eitc_childless_max_age < 0,
                                            tax_unit$eitc.max_age,
                                            tax_unit$st_credits.eitc_childless_max_age)) &
      earned_credit_inv_inc <= tax_unit$eitc.inv_inc_limit,
    childless_fed_credit_no_age,
    eitc_state_base
  )

  # State EITC: match on the federal credit, less the household credit
  # (capped at remaining tax) where flagged (NY IT-215 lines 13-16),
  # plus a flat per-return bonus for filers with a federal qualifying
  # child (CT Schedule CT-EITC line 15a, 2025+), capped at W-2 wages
  # where flagged (UT 59-10-1044 2023+ "earn income in Utah reported on
  # a W-2"; total wages proxy Utah-source wages -- known-difference)
  st_eitc_main = pmax(0, eitc_match_v * eitc_state_base -
                         tax_unit$st_credits.eitc_less_household_credit *
                         pmin(st_hh_credit, pmax(0, tax_unit$st_tax_pre_credit))) +
                 tax_unit$st_credits.eitc_child_bonus *
                   (eitc_state_base > 0 & tax_unit$n_dep_eitc > 0)
  st_eitc_main = if_else(
    tax_unit$st_credits.eitc_wage_cap == 1,
    pmin(st_eitc_main, pmax(0, tax_unit$wages1 + tax_unit$wages2)),
    st_eitc_main
  )
  # and at a flat dollar amount per return (SC 12-6-3632 from TY2026)
  st_eitc_main = pmin(st_eitc_main, tax_unit$st_credits.eitc_cap)

  # Alternative state EITC option (VA: taxpayer claims the greater of a
  # nonrefundable match or, 2022+, a lower refundable match). Realized
  # benefit of a nonrefundable credit is capped at pre-credit tax; the
  # unit takes whichever option yields the larger benefit, keeping the
  # main option on ties. Per-unit refundability follows the chosen option
  st_eitc_alt_amt = tax_unit$st_credits.eitc_match_alt * eitc_state_base
  # The nonrefundable option can only absorb the tax LEFT after the
  # personal credits that precede it on the form (DE PIT-RES: the $110
  # personal credits on Line 27 before the Line 34 EITC choice) -- valuing
  # it against the whole pre-credit tax picked the 20% option for filers
  # whose tax the personal credit had already nearly cleared
  st_eitc_benefit_main = if_else(tax_unit$st_credits.eitc_refundable == 1,
                                 st_eitc_main,
                                 pmin(st_eitc_main,
                                      pmax(0, tax_unit$st_tax_pre_credit -
                                              st_exempt_credit)))
  st_eitc_benefit_alt  = if_else(tax_unit$st_credits.eitc_refundable_alt == 1,
                                 st_eitc_alt_amt,
                                 pmin(st_eitc_alt_amt,
                                      pmax(0, tax_unit$st_tax_pre_credit)))
  st_eitc_use_alt = tax_unit$st_credits.eitc_match_alt > 0 &
                    st_eitc_benefit_alt > st_eitc_benefit_main
  st_eitc = if_else(st_eitc_use_alt, st_eitc_alt_amt, st_eitc_main)
  st_eitc_ref_share = if_else(st_eitc_use_alt,
                              tax_unit$st_credits.eitc_refundable_alt,
                              tax_unit$st_credits.eitc_refundable)

  # Maryland does not offer a choice: the nonrefundable match (Form 502
  # line 22) stacks with the other nonrefundable credits against the tax,
  # and the refundable credit is the alternative match LESS the Maryland tax
  # before credits (Worksheet 18A; Form 502 line 42), paid on top. The two
  # options give the same EIC benefit, but under the choice representation
  # the refundable option left the tax free for the care and senior
  # credits, which the form has already used up (eitc_alt_excess = 1)
  alt_excess = pmax(0, st_eitc_alt_amt - pmax(0, tax_unit$st_tax_pre_credit))
  excess_style = tax_unit$st_credits.eitc_alt_excess == 1
  st_eitc_use_alt = st_eitc_use_alt & !excess_style
  st_eitc = if_else(excess_style, st_eitc_main + alt_excess, st_eitc)
  st_eitc_ref_share = if_else(excess_style,
                              if_else(st_eitc > 0, alt_excess / st_eitc, 0),
                              st_eitc_ref_share)

  # Childless-filer EITC override (MD Worksheet 18A.1, 2021+): a separate
  # match of the federal EIC, capped, fully refundable, REPLACING both
  # regular options for non-joint filers without qualifying children
  childless_gate = tax_unit$st_credits.eitc_childless_match > 0 &
                   coalesce(tax_unit$n_dep_eitc, 0L) == 0 &
                   eitc_state_base > 0 & tax_unit$filing_status != 2
  st_eitc = if_else(
    childless_gate,
    pmin(tax_unit$st_credits.eitc_childless_match * eitc_state_base,
         tax_unit$st_credits.eitc_childless_cap),
    st_eitc
  )
  # Under the MD stacking rule (eitc_alt_excess) the childless credit is
  # also refundable only above the Maryland tax before credits (Worksheet
  # 18A.1 nets the tax as 18A does); the rest is a line-22 nonrefundable
  # credit, so it cannot leave the tax free for the poverty, care or
  # senior credits (2026-10-09, PolicyEngine record 11515, 2021)
  childless_ref = if_else(
    excess_style,
    if_else(st_eitc > 0,
            pmax(0, st_eitc - pmax(0, tax_unit$st_tax_pre_credit)) / st_eitc, 0),
    1
  )
  st_eitc_ref_share = if_else(childless_gate, childless_ref, st_eitc_ref_share)

  # Flat credit for childless filers outside the FEDERAL age band but inside
  # the state's (NJ-1040 line 58: "at least 18 ... met all federal EIC
  # requirements except the age requirement"; 21-24 in TY2020). The amount is
  # a share of the federal childless maximum ($260 = 40% of $649 in 2025). The
  # other federal tests are applied by recomputing the federal childless
  # credit with the age test dropped: it must be positive, and investment
  # income must be within the federal limit
  ageband_in = function(age, lo, hi) !is.na(age) & age >= lo & age <= hi
  ageband_state_age = ageband_in(tax_unit$age1, tax_unit$st_credits.eitc_ageband_min_age,
                                 tax_unit$st_credits.eitc_ageband_max_age) |
    (tax_unit$filing_status == 2 &
       ageband_in(tax_unit$age2, tax_unit$st_credits.eitc_ageband_min_age,
                  tax_unit$st_credits.eitc_ageband_max_age))
  ageband_fed_age = ageband_in(tax_unit$age1, tax_unit$eitc.min_age, tax_unit$eitc.max_age) |
    (tax_unit$filing_status == 2 &
       ageband_in(tax_unit$age2, tax_unit$eitc.min_age, tax_unit$eitc.max_age))
  ageband_gate = tax_unit$st_credits.eitc_ageband_style == 1 &
    coalesce(tax_unit$n_dep_eitc, 0L) == 0 & tax_unit$eitc <= 0 &
    tax_unit$dep_status != 1 & tax_unit$filing_status != 3 &
    ageband_state_age & !ageband_fed_age & childless_fed_credit_no_age > 0 &
    earned_credit_inv_inc <= tax_unit$eitc.inv_inc_limit
  st_eitc = if_else(
    ageband_gate,
    round(tax_unit$st_credits.eitc_ageband_share *
            tax_unit$eitc.pi_rate_0 * tax_unit$eitc.pi_end_0),
    st_eitc
  )
  st_eitc_ref_share = if_else(ageband_gate, 1, st_eitc_ref_share)

  # States that bar separate filers from a credit matching the federal EITC
  # even where the federal credit reaches them (IRC 32(d)(2), 2021+: a
  # separated spouse with a qualifying child): NJ-1040 TY2018-2021, Form
  # MO-WFTC. 0 = follow the federal credit
  st_eitc = if_else(tax_unit$st_credits.eitc_mfs_barred == 1 &
                      tax_unit$filing_status == 3, 0, st_eitc)

  # Credit for low-income individuals (VA Schedule ADJ Lines 10-17): a
  # flat amount per personal + dependent exemption (65+/blind add-ons
  # excluded) for families with VAGI at or below the poverty guideline
  # for their family size. Nonrefundable, and exclusive with the state
  # EITC options -- the household claims whichever benefit is larger.
  # Dependent income in family VAGI is unobserved (known-difference);
  # dependent filers are ineligible
  st_cli_amt = if_else(
    tax_unit$st_credits.cli_amount > 0 & tax_unit$dep_status != 1 &
      tax_unit$st_agi <= cli_guideline,
    tax_unit$st_credits.cli_amount *
      (1 + (tax_unit$filing_status == 2) + tax_unit$n_dep),
    0
  )
  st_cli_benefit = pmin(st_cli_amt, pmax(0, tax_unit$st_tax_pre_credit))
  st_eitc_benefit_chosen = if_else(st_eitc_use_alt, st_eitc_benefit_alt,
                                   st_eitc_benefit_main)
  st_cli  = if_else(st_cli_benefit > st_eitc_benefit_chosen, st_cli_amt, 0)
  st_eitc = if_else(st_cli > 0, 0, st_eitc)

  # Age-package exclusivity (VA): a household claiming the aged
  # deduction or aged/blind exemption add-ons may claim neither the CLI
  # nor the state EITC (choice made in calc_st_agi)
  st_age_excl = tax_unit$st_credits.eitc_cli_excl_age_package == 1 &
                tax_unit$st_age_package_taken == 1
  st_cli  = st_cli * !st_age_excl
  st_eitc = st_eitc * !st_age_excl

  # Poverty-based forgiveness credit (PA Schedule SP): a share of
  # pre-credit tax, 100% at or below the family-size eligibility-income
  # limit (per-return base, filing-status mapped, plus a per-dependent
  # amount), dropping forgive_step_share for each forgive_step -- or
  # fraction thereof -- above it (PA: 10pp per $250). Eligibility income
  # is the enum base plus configured shares of tax-exempt interest and
  # alimony received -- the observable slice of the form's nontaxable
  # additions; gifts, support received, and inheritances are unobserved,
  # and MFS units use own rather than combined-spouse income (documented
  # known-differences).
  # Dependent filers are ineligible (a dependent's forgiveness follows the
  # parents' eligibility, unobservable across units). Nonrefundable
  # The unobserved SP additions read the nontax_support_inc optional data
  # column (gifts, inheritances, insurance proceeds, educational assistance,
  # nontaxable military pay, outside-household support -- NOT SS, UC, public
  # assistance or child support, which SP excludes) and the spouse's
  # federal AGI for married-separate units (72 P.S. 7304(d)(1) joint
  # poverty income), both S43 overlays inert at their defaults
  forgive_income = st_income_base(
    tax_unit, tax_unit$st_credits.forgive_income_base
  ) + tax_unit$st_credits.forgive_add_exempt_int * tax_unit$exempt_int +
      tax_unit$st_credits.forgive_add_alimony * tax_unit$alimony +
      tax_unit$st_credits.forgive_add_nontax_support *
        pmax(0, tax_unit$nontax_support_inc) +
      (tax_unit$filing_status == 3) * tax_unit$st_credits.forgive_add_spouse_mfs *
        pmax(0, tax_unit$spouse_agi_mfs)
  forgive_limit = tax_unit$st_credits.forgive_base +
                  tax_unit$st_credits.forgive_dep_amount * tax_unit$n_dep
  forgive_share = pmax(
    0, 1 - st_step_reduction(forgive_income, forgive_limit,
                             tax_unit$st_credits.forgive_step,
                             tax_unit$st_credits.forgive_step_share)
  )
  st_forgive_credit = if_else(
    tax_unit$st_credits.forgive_style == 1 & tax_unit$dep_status != 1,
    forgive_share * pmax(0, tax_unit$st_tax_pre_credit),
    0
  )

  # Poverty level credit (MD Tax-Gen 10-709; Form 502 line 23, Worksheet
  # 18B): pov_credit_rate (5%) of earned income -- wages and net
  # self-employment profit, losses excluded -- when the LARGER of earned
  # income and the income base (MD: federal AGI plus additions, Form 502
  # line 7) is below the poverty guideline for the persons on the federal
  # return (the cli_poverty_guideline table; strict "Line 3 is greater than
  # Line 4"). Nonrefundable, stacking after the EIC on line 22; dependent
  # filers ineligible
  # Each business is floored at zero on its own, so a Schedule C or farm loss
  # never nets against wages
  pov_earned = tax_unit$wages1 + coalesce(tax_unit$wages2, 0) +
    pmax(0, tax_unit$sole_prop1) + pmax(0, coalesce(tax_unit$sole_prop2, 0)) +
    pmax(0, tax_unit$farm1)      + pmax(0, coalesce(tax_unit$farm2, 0)) +
    pmax(0, tax_unit$part_se1)   + pmax(0, coalesce(tax_unit$part_se2, 0))
  pov_income = pmax(pov_earned,
                    st_income_base(tax_unit, tax_unit$st_credits.pov_credit_income_base))
  st_pov_credit = if_else(
    tax_unit$st_credits.pov_credit_rate > 0 & tax_unit$dep_status != 1 &
      pov_income < cli_guideline,
    tax_unit$st_credits.pov_credit_rate * pov_earned,
    0
  )

  list(
    st_pov_credit     = st_pov_credit,
    st_earned_credit  = st_earned_credit,
    st_yctc           = st_yctc,
    st_eitc           = st_eitc,
    st_eitc_ref_share = st_eitc_ref_share,
    st_cli            = st_cli,
    st_forgive_credit = st_forgive_credit
  )
}
