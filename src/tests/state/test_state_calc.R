#---------------------------------------------------------------
# Form-worksheet unit tests for the state calculator (Phase 3)
#
# Each case is a hand-computed return from the state's published
# forms/worksheets (arithmetic documented inline), run through
# do_state_taxes() on a synthetic post-federal tax unit joined to
# the parsed baseline state law.
#
# Defines functions only (sourced by main.R's recursive walk).
# Run manually after sourcing ./src (see test_state_tax_law.R).
#---------------------------------------------------------------


test_state_calc = function() {

  #----------------------------------------------------------------------------
  # Runs all state calculator form-worksheet tests.
  #
  # Returns: TRUE invisibly if all tests pass (throws otherwise).
  #----------------------------------------------------------------------------

  law = build_state_tax_law(
    states  = c('IL', 'CO', 'NY', 'NH', 'TN', 'WA', 'AZ', 'GA', 'NC',
                'IN', 'KY', 'MI', 'CA', 'ND', 'SC', 'CT', 'VA', 'UT', 'OH',
                'PA', 'ID', 'MN', 'MD', 'WI', 'KS', 'DE', 'RI', 'WV', 'NM',
                'VT', 'OK', 'DC', 'NE', 'HI', 'ME', 'MO', 'AL', 'OR', 'MA', 'NJ',
                'AR', 'MS', 'MT', 'LA', 'IA'),
    years   = 2017:2035,
    indexes = expand_grid(series = c('cpi', 'chained_cpi'), year = 1980:2036) %>%
              mutate(growth = 0.025)
  )
  credit_tables = attr(law, 'credit_tables')

  # Credit-family output columns for the worksheet-coverage layer (code
  # review 2026-07-17 item #9a): run_case records which of these each
  # state's hand-computed cases actually move
  coverage_outputs = c(
    'st_hh_credit', 'st_eitc', 'st_ctc', 'st_dep_credit', 'st_cdctc',
    'st_family_credit', 'st_exempt_credit', 'st_earned_credit', 'st_yctc',
    'st_pct_credit', 'st_cli', 'st_ded_credit', 'st_age_credit',
    'st_retire_credit', 'st_senior_credit', 'st_jfc', 'st_forgive_credit',
    'st_percap_credit', 'st_marriage_credit', 'st_twoearner_credit',
    'st_item_credit', 'st_stfc', 'st_lic', 'st_kg_credit', 'st_pov_credit',
    'st_elderly_credit'
  )
  case_exercised = new.env()
  case_exercised$sets = list()

  # law_overrides sets named law parameters on top of the state's own row. It
  # exists to exercise GENERIC machinery that no encoded state uses yet: a new
  # parameter is only proved neutral by the rest of the suite, and proving it
  # WORKS otherwise has to wait for the first state that consumes it. Every
  # overridden name must be a legal parameter name (scalar or vector-family
  # member), so a typo or a renamed parameter fails loudly rather than
  # silently testing nothing.
  run_case = function(st, yr, unit_overrides, expect, tol = 0.01, label = '',
                      law_overrides = list()) {

    unit = st_test_unit(unit_overrides)
    law_row = law %>%
      filter(state == st, year == yr,
             filing_status == unit$filing_status) %>%
      select(-state, -year, -filing_status)
    stopifnot('law row missing' = nrow(law_row) == 1)

    if (length(law_overrides) > 0) {
      # Validate against the schema registry rather than the law row: a
      # parameter no state encodes yet is legitimately absent from the row
      # (ensure_st_params supplies it downstream), but a name that is not in
      # the registry at all is a typo or a rename and must fail loudly
      registry = st_param_name_registry()
      unknown  = keep(names(law_overrides),
                      ~ !(.x %in% registry$scalars) &&
                        !any(str_detect(.x, registry$families)))
      if (length(unknown) > 0) {
        stop(sprintf('%s: law_overrides names not in params_schema: %s',
                     label, paste(unknown, collapse = ' ')))
      }
      for (p in names(law_overrides)) {
        law_row[[p]] = law_overrides[[p]]
      }
    }

    # Married-separate row for the split election (st_split.R). Supplied for
    # every case, not just electing states, so the harness never silently
    # exercises the election on joint-resolved parameters
    law_mfs = law %>%
      filter(state == st, year == yr, filing_status == 3) %>%
      select(-state, -year, -filing_status)
    if (length(law_overrides) > 0) {
      for (p in names(law_overrides)) {
        law_mfs[[p]] = law_overrides[[p]]
      }
    }

    result = unit %>%
      bind_cols(law_row) %>%
      do_state_taxes(
        credit_tables = state_credit_tables_for_year(credit_tables, st, yr),
        law_mfs       = law_mfs
      )

    nz = coverage_outputs[map_lgl(coverage_outputs,
                                  ~ isTRUE(abs(result[[.x]][1]) > 1e-9))]
    case_exercised$sets[[st]] = union(case_exercised$sets[[st]], nz)

    for (v in names(expect)) {
      got = result[[v]][1]
      if (abs(got - expect[[v]]) > tol) {
        stop(sprintf('%s [%s %s]: %s = %.4f, expected %.4f',
                     label, st, yr, v, got, expect[[v]]))
      }
    }
    invisible(TRUE)
  }

  #--------------------------------------------------------------------------
  # Illinois (IL-1040)
  #--------------------------------------------------------------------------

  # IL-1: 2024 single, AGI 50,000. Exemption 2,775 -> net 47,225 x 4.95%
  run_case('IL', 2024, list(agi = 50000),
           expect = list(st_agi = 50000, st_exempt = 2775,
                         liab_st_iit = 47225 * 0.0495,
                         liab_st_individual_net = 47225 * 0.0495),
           label = 'IL-1 basic single')

  # IL-2: 2017 blended rate. (100,000 - 2,175) x 4.3549%
  run_case('IL', 2017, list(agi = 100000),
           expect = list(liab_st_iit = 97825 * 0.043549),
           label = 'IL-2 2017 blended rate')

  # IL-3: 2023 MFJ, AGI 100,000 incl. SS 20,000 + pensions 30,000 (both
  # fully subtracted, Line 5); 2 deps; ages 67/65. Exemptions: 4 x 2,425
  # + 2 x 1,000 aged = 11,700. Base 50,000 - 11,700 = 38,300 x 4.95% =
  # 1,895.85. Property tax credit 5% x 8,000 = 400 (nonref). IL EITC 20%
  # x 3,000 = 600 (ref). Liab = 1,895.85 - 400 - 600 = 895.85
  run_case('IL', 2023,
           list(agi = 100000, filing_status = 2, age1 = 67, age2 = 65,
                txbl_ss = 20000, txbl_pens_dist = 30000, n_dep = 2,
                dep_age1 = 8, dep_age2 = 10, salt_prop = 8000, eitc = 3000),
           expect = list(st_agi = 50000, st_exempt = 11700,
                         st_eitc = 600, liab_st_iit = 895.85),
           label = 'IL-3 retirement/exemptions/credits')

  # IL-4: 2024 single, AGI 300,000: exemption AND property credit denied
  # (cliff at 250k). 300,000 x 4.95% = 14,850
  run_case('IL', 2024,
           list(agi = 300000, salt_prop = 8000),
           expect = list(st_exempt = 0, liab_st_iit = 14850),
           label = 'IL-4 high-income cliffs')

  # IL-5: 2025 child tax credit (P.A. 103-0592): 40% of the IL EITC with a
  # qualifying child under 12. Federal EITC 3,000 -> IL EITC 20% = 600 ->
  # IL CTC 0.40 x 600 = 240
  run_case('IL', 2025,
           list(agi = 20000, n_dep = 1, dep_age1 = 5, eitc = 3000),
           expect = list(st_eitc = 600, st_ctc = 240),
           label = 'IL-5 child credit as share of EITC')

  # IL-6: from TY2023 workers without children aged 18-24 or 65 and over get
  # the credit (35 ILCS 5/212(b-5)). Federal credit without an age test:
  # 7.65% x 6,000 = 459 -> 20% = 91.80
  run_case('IL', 2023,
           list(age1 = 70, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 91.80),
           label = 'IL-6a childless credit at 70')
  run_case('IL', 2023,
           list(age1 = 18, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 91.80),
           label = 'IL-6b childless credit at 18')
  run_case('IL', 2023,
           list(age1 = 17, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 0),
           label = 'IL-6c childless credit barred at 17')
  run_case('IL', 2022,
           list(age1 = 70, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 0),
           label = 'IL-6d childless credit at 70 barred before 2023')

  #--------------------------------------------------------------------------
  # New York (IT-201)
  #--------------------------------------------------------------------------

  # NY-1: 2025 MFJ, AGI 200,000, standard deduction. TI = 183,950.
  # Schedule: 686 + 290.25 + 225.75 + 5.5%x133,650 + 6%x22,400 = 9,896.75.
  # Recapture WS2: RB = 5.5%x161,550 - T(161,550) = 8,885.25 - 8,552.75 =
  # 332.50; IB = 6%x183,950 - 9,896.75 - 332.50 = 807.75; phi = 38,450 /
  # 50,000 = 0.769. Tax = 9,896.75 + 332.50 + 807.75x0.769 = 10,850.41
  run_case('NY', 2025,
           list(agi = 200000, filing_status = 2),
           expect = list(st_ded = 16050, st_txbl_inc = 183950,
                         st_tax_pre_credit = 9896.75 + 332.5 + 807.75 * 0.769),
           tol = 0.02, label = 'NY-1 recapture phase-in')

  # NY-2: 2024 MFJ, AGI 20,000, 2 deps (ages 5, 8), federal EITC 5,000.
  # TI = 20,000 - 16,050 std - 2x1,000 dep exemptions = 1,950 -> T = 78.
  # Household credit (Table 2, 7k-20k row, 4 exemptions): 60 + 15x3 = 105.
  # NYS EITC = 30%x5,000 - min(105, 78) = 1,422 (IT-215 line 15 caps the
  # household-credit reduction at remaining tax). ESCC (style 1, 2023+ ages
  # 0-16): 33% x (1,000x2) = 660 (no phase-out; > $100x2 floor). The
  # pre-TCJA federal credit is allowed in full: no federal tax, so all of it
  # is additional child tax credit, capped at 15% x (20,000 - 3,000) = 2,550
  # (IT-213 Worksheet C) -- hence the 20,000 of wages.
  # Liab = max(0, 78-105) - (1,422+660) = -2,082
  run_case('NY', 2024,
           list(agi = 20000, filing_status = 2, n_dep = 2,
                wages1 = 20000, ei1 = 20000,
                dep_age1 = 5, dep_age2 = 8, eitc = 5000),
           expect = list(st_txbl_inc = 1950, st_hh_credit = 105,
                         st_eitc = 1422, st_ctc = 660,
                         liab_st_iit = -2082),
           label = 'NY-2 household credit / EITC / ESCC')

  # NY-3: 2024 single itemizer, AGI 2,000,000. Federal pre-limitation
  # itemized 150,000 (SALT capped 10,000; property 60,000; charitable
  # 100,000). NY base = 150,000 - 10,000 + 60,000 = 200,000; Pease and
  # 615(f) apply but NYAGI > 1M -> charitable-only: 50% x 100,000 = 50,000.
  # TI = 1,950,000. T = 155,604.45; recapture: NYAGI - 1,077,550 > 50,000
  # -> fully recaptured: tax = 9.65% x 1,950,000 = 188,175
  run_case('NY', 2024,
           list(agi = 2000000, itemizing = TRUE, item_ded = 150000,
                item_ded_ex_limits = 150000, salt_item_ded = 10000,
                salt_prop = 60000, salt_inc_sales = 130000,
                char_item_ded = 100000, std_ded = 14600),
           expect = list(st_item_ded = 50000, st_txbl_inc = 1950000,
                         st_tax_pre_credit = 0.0965 * 1950000,
                         liab_st_iit = 188175),
           label = 'NY-3 charitable-only limitation + full recapture')

  # NY-10..13: the 2019 IT-201-I tax computation worksheets (pages 58-60),
  # with the instructions' whole-dollar base amounts (hence the $1 tolerance).
  #
  # NY-10: single, AGI 1,085,550, TI 1,077,550 (worksheet 7). Tax on the rate
  # schedule 72,524; line 6 is 1,288, the recapture at 6.85%, although the law
  # table repeats the 8.82% bracket; 16% phased in
  run_case('NY', 2019, list(agi = 1085550),
           expect = list(st_txbl_inc = 1077550,
                         st_tax_pre_credit = 72524 + 1288 +
                           (0.0882 * 1077550 - 72524 - 1288) * 0.16),
           tol = 1, label = 'NY-10 recapture in the top bracket')

  # NY-11: joint, AGI 2,171,400, TI 2,155,350 (worksheet 4), line 6 = 2,193
  run_case('NY', 2019, list(agi = 2171400, filing_status = 2),
           expect = list(st_txbl_inc = 2155350,
                         st_tax_pre_credit = 145448 + 2193 +
                           (0.0882 * 2155350 - 145448 - 2193) * 0.321),
           tol = 1, label = 'NY-11 joint recapture in the top bracket')

  # NY-12: head of household, AGI 117,650, TI 106,450 (worksheet 8): the line
  # 3 rate is 6.49% although taxable income is still in the 6.21% bracket
  run_case('NY', 2019, list(agi = 117650, filing_status = 4),
           expect = list(st_txbl_inc = 106450,
                         st_tax_pre_credit = 1568 + 0.0621 * 74250 +
                           (0.0649 * 106450 - 1568 - 0.0621 * 74250) * 0.2),
           tol = 1, label = 'NY-12 taxable income below the recapture bracket')

  # NY-13: single, AGI 1,080,000, TI 1,072,000 (worksheet 7): AGI over
  # 1,077,550 brings in 8.82% although taxable income is below it
  run_case('NY', 2019, list(agi = 1080000),
           expect = list(st_txbl_inc = 1072000,
                         st_tax_pre_credit = 13467 + 0.0685 * 856600 + 1288 +
                           (0.0882 * 1072000 - 13467 - 0.0685 * 856600 - 1288) *
                             0.049),
           tol = 1, label = 'NY-13 AGI above the top bracket, taxable income below')

  # NY-14: single, AGI 25,010,000, TI 25,002,000 in 2023: over $25 million of AGI
  # the top rate applies to all income. This law table holds states with more
  # brackets than New York, whose last bracket columns are empty for New York
  run_case('NY', 2023, list(agi = 25010000),
           expect = list(st_tax_pre_credit = 0.109 * 25002000),
           label = 'NY-14 top rate on all income above $25 million')

  # ME-IDX, LA-IDX: Maine's and Louisiana's amounts are entered through 2026 and
  # indexed from 2027, on prices that grow 2.5 percent a year here. An index chain
  # cannot start late, so i_measure runs from 2017 and only i_base_year waits.
  # Maine rounds down to $50; its standard deduction is the federal one from 2027
  indexed = function(st, name, years, status = 1) {
    law %>%
      filter(state == st, filing_status == status, year %in% years) %>%
      arrange(year) %>%
      pull(all_of(name))
  }
  stopifnot(
    'ME-IDX exemption' =
      all.equal(indexed('ME', 'st_exempt.personal_amount', 2025:2027),
                c(5150, 5300, 5400)),
    'ME-IDX standard deduction' =
      all.equal(indexed('ME', 'st_ded.std_amount', 2025:2026), c(15000, 15700)),
    'ME-IDX federal standard deduction from 2027' =
      all.equal(as.numeric(indexed('ME', 'st_ded.std_equals_federal', 2025:2028)),
                c(0, 0, 1, 1)),
    'ME-IDX surcharge threshold' =
      all.equal(indexed('ME', 'st_surtax.taxable_income_threshold', c(2026, 2028)),
                c(1000000, 1050600)),
    'ME-IDX surcharge threshold, separate is half of joint' =
      all.equal(indexed('ME', 'st_surtax.taxable_income_threshold', 2026, status = 3),
                750000),
    'ME-IDX child credit under 6 is twice the other' =
      all.equal(indexed('ME', 'st_credits.ctc_young_amount', 2026:2035),
                2 * indexed('ME', 'st_credits.ctc_old_amount', 2026:2035)),
    'LA-IDX exemption' =
      all.equal(indexed('LA', 'st_exempt.personal_amount', 2025:2027),
                c(12500, 12838, 13159)),
    'LA-IDX joint exemption is twice the single one' =
      all.equal(indexed('LA', 'st_exempt.personal_amount', 2024:2035, status = 2),
                2 * indexed('LA', 'st_exempt.personal_amount', 2024:2035)),
    'LA-IDX retirement exclusion' =
      all.equal(indexed('LA', 'st_agi.pension_excl_65plus', 2025:2027),
                c(12000, 12324, 12632))
  )

  # NY-4: 2026 ESCC style 2: MFJ AGI 113,000, deps ages 2 and 6.
  # 1,000 + 500 = 1,500 minus 16.50 x floor(3,000/1,000) = 49.50 -> 1,450.50
  run_case('NY', 2026,
           list(agi = 113000, filing_status = 2, n_dep = 2,
                dep_age1 = 2, dep_age2 = 6),
           expect = list(st_ctc = 1500 - 16.5 * 3),
           label = 'NY-4 2026 decoupled ESCC')

  # NY-5: 2024 dependent-care credit (IT-216 Worksheet 1 share table): at
  # NYAGI 45,000 the share segment [40,000, 50,000) is flat at 1.00, so the
  # NY credit equals its own federal-formula base, .20 x 2,500 = 500 (IT-216
  # line 11, before any federal limitation)
  run_case('NY', 2024,
           list(agi = 45000, n_dep = 1, dep_age1 = 4, cdctc_nonref = 500,
                wages1 = 45000, ei1 = 45000, care_exp = 2500),
           expect = list(st_cdctc = 500),
           label = 'NY-5 dependent-care share table')

  # NY-6..9: ESCC style 1 with the IT-213 worksheet limits (ctc_fed_limit).
  # NY-6: 2019 HoH, no income, one child aged 8: the pre-TCJA federal credit
  # allowed is 0 (no tax, no earned income), so the $100 floor pays (line 15)
  run_case('NY', 2019,
           list(filing_status = 4, n_dep = 1, n_dep_ctc = 1, dep_age1 = 8),
           expect = list(st_ctc = 100),
           label = 'NY-6 ESCC floor at zero earnings')

  # NY-7: 2017 HoH, wages 5,000, child aged 8, no federal tax: Worksheet C
  # 15% x (5,000 - 3,000) = 300; 33% x 300 = 99 < $100 floor -> 100 (TAXSIM
  # probe 2026-10-22: siitax -610 = EITC 510 + 100)
  run_case('NY', 2017,
           list(filing_status = 4, agi = 5000, wages1 = 5000, ei1 = 5000,
                n_dep = 1, n_dep_ctc = 1, dep_age1 = 8),
           expect = list(st_ctc = 100),
           label = 'NY-7 ESCC earned-income limit')

  # NY-8: 2019 MFJ, wages 10,000, children 2 and 8, no federal tax. Line 4
  # counts both (federal CTC children under 17): 2,000, all refundable-side,
  # capped at 15% x 7,000 = 1,050; prorated to the one child aged 4-16
  # (lines 9-12): 525; x 33% = 173.25 (> $100 floor)
  run_case('NY', 2019,
           list(filing_status = 2, age2 = 40, agi = 10000, wages1 = 10000,
                ei1 = 10000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 2,
                dep_age2 = 8),
           expect = list(st_ctc = 0.33 * 1050 / 2),
           label = 'NY-8 ESCC proration to children aged 4-16')

  # NY-9: 2018 MFJ, earned income 20,000, three children 5/8/10, no federal
  # tax: 15% x 17,000 = 2,550 < Schedule 8812 line 13 alternative (employee
  # payroll tax 4,000 - EITC 500 = 3,500), so the full 3,000 is allowed:
  # 33% x 3,000 = 990
  run_case('NY', 2018,
           list(filing_status = 2, age2 = 40, agi = 20000, wages1 = 20000,
                ei1 = 20000, n_dep = 3, n_dep_ctc = 3, dep_age1 = 5,
                dep_age2 = 8, dep_age3 = 10, liab_pr_ee = 4000, eitc = 500),
           expect = list(st_ctc = 990),
           label = 'NY-9 ESCC three-child payroll alternative')

  #--------------------------------------------------------------------------
  # Colorado (DR 0104)
  #--------------------------------------------------------------------------

  # CO-1: 2024 single, fed taxable income 45,400, non-itemizer with 1,000
  # cash charity: subtraction 500. (45,400 - 500) x 4.25% = 1,908.25
  run_case('CO', 2024,
           list(agi = 60000, txbl_inc = 45400, char_cash = 1000),
           expect = list(st_agi = 44900, liab_st_iit = 44900 * 0.0425),
           label = 'CO-1 charitable subtraction + 2024 TABOR rate')

  # CO-C1..C3 (2026-10-14): child care expenses credits, DR 0347.
  # C1: 2019 HoH, federal AGI 30,000, federal credit as claimed 600 ->
  # line 7 .50 (flat from 2019) -> 300, refundable
  run_case('CO', 2019,
           list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                n_dep = 1, dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600,
                liab_bc = 1500),
           expect = list(st_cdctc = 300),
           label = 'CO-C1 child care credit, 50% of the federal credit')
  # C2: the same unit in 2018 sits in the 2017-2018 Table A band
  # $25,001-35,000 -> .30 -> 180
  run_case('CO', 2018,
           list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                n_dep = 1, dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600,
                liab_bc = 1500),
           expect = list(st_cdctc = 180),
           label = 'CO-C2 child care credit, 2018 Table A .30 band')
  # C3: low-income credit (Part IV): 2019 HoH, AGI 15,000, no federal tax, one
  # child, expenses 3,000 -> 25% x min(3,000, 15,000) = 750 -> Table A $500
  run_case('CO', 2019,
           list(filing_status = 4, agi = 15000, wages1 = 15000, ei1 = 15000,
                n_dep = 1, dep_age1 = 5, care_exp = 3000, cdctc_nonref = 0,
                liab_bc = 0),
           expect = list(st_cdctc = 500),
           label = 'CO-C3 low-income child care credit, one-child cap')
  # CO-F1 (2026-10-14): Family Affordability credit steps down 6.875% of the
  # full amount per started $5,000 band over $15,000 (DOR ITT FATC 2025
  # table: $20,001-25,000 -> $2,117 for a child 6-16). 2025 HoH, AGI
  # 20,452, one child aged 10 (no CO CTC above age 5): 2,455 x (1 - 2 x
  # 0.06875) = 2,117.44
  run_case('CO', 2025,
           list(filing_status = 4, agi = 20452, wages1 = 20452, ei1 = 20452,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_ctc = 2455 * (1 - 2 * 0.06875)),
           label = 'CO-F1 family affordability credit stepped phase-out')

  # CO-F2: the expanded credit of HB26-1223 from TY2027, at the projected 195
  # for a child 6-16. One started 5,000 over 16,000; nothing above 86,000
  run_case('CO', 2027,
           list(filing_status = 4, agi = 20452, wages1 = 20452, ei1 = 20452,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_ctc = 195 * (1 - 0.06875)),
           label = 'CO-F2a expanded family affordability credit')
  run_case('CO', 2027,
           list(filing_status = 4, agi = 86001, wages1 = 86001, ei1 = 86001,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_ctc = 0),
           label = 'CO-F2b expanded credit fully phased out')

  # CO-2: 2023 MFJ itemizer, AGI 500,000, fed taxable 460,000, itemized
  # 40,000 (SALT 10,000 = 3,000 income + 7,000 property), fed std 27,700.
  # Line 2 addback: min(3,000, 12,300) = 3,000. Line 4 (Prop FF): 40,000 -
  # 16,000 - 3,000 = 21,000. Base = 460,000 + 24,000 = 484,000 x 4.4% = 21,296
  run_case('CO', 2023,
           list(agi = 500000, txbl_inc = 460000, filing_status = 2,
                itemizing = TRUE, item_ded = 40000, salt_item_ded = 10000,
                salt_prop = 7000, std_ded = 27700),
           expect = list(st_addback = 24000, liab_st_iit = 484000 * 0.044),
           label = 'CO-2 SALT addback + Prop FF cap')

  # CO-3: SS/pension, single age 70, fed taxable 50,000 incl. SS 20,000 +
  # pensions 30,000.
  #  2023: full SS sub + pension min(30,000, 24,000-20,000) -> base 26,000
  #        x 4.4% = 1,144
  #  2020: SS inside the 24,000 cap: 20,000 SS + 4,000 pension -> base
  #        26,000 x 4.55% = 1,183
  run_case('CO', 2023,
           list(agi = 55000, txbl_inc = 50000, age1 = 70,
                txbl_ss = 20000, txbl_pens_dist = 30000),
           expect = list(st_agi = 26000, liab_st_iit = 26000 * 0.044),
           label = 'CO-3a post-2022 SS')
  run_case('CO', 2020,
           list(agi = 55000, txbl_inc = 50000, age1 = 70,
                txbl_ss = 20000, txbl_pens_dist = 30000),
           expect = list(st_agi = 26000, liab_st_iit = 26000 * 0.0455),
           label = 'CO-3b pre-2022 SS inside cap')

  # CO-4: 2024 MFJ, AGI 30,000, fed taxable 8,800, deps ages 3 and 7,
  # federal EITC 6,000. Tax = 8,800 x 4.25% = 374. EITC = 50% x 6,000 =
  # 3,000. CTC (style 2, tier 1 joint <= 35,000): 1,200 x 1 under-6.
  # FATC: the DR 0104CN joint table's $25,001-30,000 band, one started
  # $5,000 step over $25,000: 2,980 (under 6) + 2,235 (6-16) = 5,215
  # (corrected 2026-10-14 from a linear 5,200).
  # Liab = 374 - (3,000 + 1,200 + 5,215) = -9,041
  run_case('CO', 2024,
           list(agi = 30000, txbl_inc = 8800, filing_status = 2, n_dep = 2,
                dep_age1 = 3, dep_age2 = 7, eitc = 6000),
           expect = list(st_eitc = 3000, st_ctc = 1200 + 2980 + 2235,
                         liab_st_iit = 8800 * 0.0425 - 9415),
           label = 'CO-4 EITC/CTC/FATC')

  #--------------------------------------------------------------------------
  # First broad-IIT rollout states
  #--------------------------------------------------------------------------

  # AZ-X1 (2026-10-15): the age-65 exemption ($2,100 per taxpayer/spouse,
  # Form 140 line 8) survives the TY2019 repeal of personal exemptions.
  # TY2019 MFJ both 70, no other exemptions: st_exempt = 2 x 2,100
  run_case('AZ', 2019,
           list(filing_status = 2, age1 = 70, age2 = 70, agi = 60000,
                txbl_pens_dist = 60000),
           expect = list(st_exempt = 4200),
           label = 'AZ-X1 age-65 exemption after the personal-exemption repeal')
  # AZ-X2 (2026-10-15): TY2018 joint return with two dependents: personal
  # exemption $6,600 (the with-dependents tier) + 2 x $2,300 (Form 140 line
  # 41) = 11,200, TAXSIM's v33 exactly
  run_case('AZ', 2018,
           list(filing_status = 2, age1 = 40, age2 = 40, agi = 60000,
                wages1 = 60000, ei1 = 60000, n_dep = 2, dep_age1 = 5, dep_age2 = 8),
           expect = list(st_exempt = 11200),
           label = 'AZ-X2 joint-with-dependents personal exemption + $2,300 dependents')
  # AZ-X3 (2026-10-20): TY2021 single, taxable income 350,000 -- the 2021
  # Form 140 booklet's own Table X example: regular tax 10,029 + 1% x 100,000
  # = 11,029 (line 46a) plus the Prop. 208 surcharge 3.5% x 100,000 = 3,500
  # (line 46b). The table's base 10,029 is the unrounded 10,029.25.
  # AGI = 350,000 + the 12,550 standard deduction
  run_case('AZ', 2021, list(agi = 362550),
           expect = list(st_txbl_inc = 350000,
                         liab_st_iit = 10029.25 + 1000 + 3500),
           label = 'AZ-X3 TY2021 regular 1% + Prop. 208 surcharge = 4.5% top rate')
  # AZ-X4 (2026-10-20): TY2023 single, AGI 200,000 including 40,000 net
  # long-term gain (Form 140 lines 23-24: 25% x 40,000 = 10,000 subtracted,
  # every gain treated as post-2011). Taxable = 200,000 - 10,000 - 13,850
  # = 176,150 at 2.5%
  run_case('AZ', 2023, list(agi = 200000, kg_lt = 40000),
           expect = list(st_sub_capgain = 10000, st_txbl_inc = 176150,
                         liab_st_iit = 176150 * 0.025),
           label = 'AZ-X4 25% net long-term capital gain subtraction')
  # AZ-X4b: the worksheet ignores short-term items. 40,000 LT gain with a
  # 10,000 ST loss: the subtraction is still 25% x 40,000 = 10,000 (the ND/SC
  # base would give 25% x 30,000). AGI 190,000; taxable 190,000 - 10,000 -
  # 13,850 = 166,150
  run_case('AZ', 2023, list(agi = 190000, kg_lt = 40000, kg_st = -10000),
           expect = list(st_sub_capgain = 10000, st_txbl_inc = 166150),
           label = 'AZ-X4b LT gain subtraction ignores a short-term loss')
  # AZ-X5 (2026-10-20): the $100 amount is an age test. Two dependents aged 6
  # and 10 with n_dep_ctc = 0 (as on some Tax-Data records): 2 x 100 = 200,
  # not 2 x 25
  run_case('AZ', 2023,
           list(agi = 80000, n_dep = 2, n_dep_ctc = 0, dep_age1 = 6, dep_age2 = 10),
           expect = list(st_dep_credit = 200),
           label = 'AZ-X5 dependent credit young amount by age, not n_dep_ctc')
  # AZ-X5b: from TY2026, 125 for a dependent under 17 and still 25 for others
  run_case('AZ', 2026,
           list(agi = 80000, n_dep = 2, dep_age1 = 6, dep_age2 = 18),
           expect = list(st_dep_credit = 150),
           label = 'AZ-X5b dependent credit from TY2026')
  # AZ-X6 (2026-10-20): TY2025 MCTCP worksheet line 5 -- a single filer aged
  # 70 subtracts the federal enhanced senior deduction (6,000) on item V.
  # Taxable = 50,000 - 6,000 - 15,750 - the 2,100 age-65 exemption = 26,150;
  # TY2024 has no such subtraction
  run_case('AZ', 2025, list(agi = 50000, age1 = 70, senior_ded = 6000),
           expect = list(st_subtractions = 6000, st_txbl_inc = 26150),
           label = 'AZ-X6 TY2025 federal senior deduction subtracted')
  run_case('AZ', 2024, list(agi = 50000, age1 = 70, senior_ded = 6000),
           expect = list(st_subtractions = 0),
           label = 'AZ-X6b no senior-deduction subtraction before TY2025')
  # AZ-X6c: MCTCP lines 2-3 -- federal tips (4,000) and overtime (3,000)
  # deductions subtracted in TY2025
  run_case('AZ', 2025, list(agi = 60000, tip_ded = 4000, ot_ded = 3000),
           expect = list(st_subtractions = 7000),
           label = 'AZ-X6c TY2025 federal tips and overtime deductions subtracted')
  # AZ-X6d (2026-10-22): MCTCP line 4 -- the federal vehicle-loan interest
  # deduction (2,500), below the federal line since the PR #132 fix
  run_case('AZ', 2025, list(agi = 60000, auto_int_ded = 2500),
           expect = list(st_subtractions = 2500),
           label = 'AZ-X6d TY2025 federal vehicle-loan interest deduction subtracted')
  # S1A (2026-12-26): each state's treatment of the four federal Schedule 1-A
  # deductions -- tips 4,000, overtime 3,000, vehicle-loan interest 1,000,
  # senior 6,000 -- on either side of every start and end date
  s1a = list(agi = 60000, tip_ded = 4000, ot_ded = 3000, auto_int_ded = 1000, senior_ded = 6000)
  run_case('AZ', 2024, s1a, expect = list(st_subtractions = 0),
           label = 'S1A AZ TY2024 Schedule 1-A deductions allowed')
  run_case('AZ', 2025, s1a, expect = list(st_subtractions = 14000),
           label = 'S1A AZ TY2025 Schedule 1-A deductions allowed')
  run_case('AZ', 2026, s1a, expect = list(st_subtractions = 13000),
           label = 'S1A AZ TY2026 Schedule 1-A deductions allowed')
  run_case('DC', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A DC TY2025 Schedule 1-A deductions allowed')
  run_case('DC', 2026, s1a, expect = list(st_subtractions = 14000),
           label = 'S1A DC TY2026 Schedule 1-A deductions allowed')
  run_case('HI', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A HI TY2025 Schedule 1-A deductions allowed')
  run_case('HI', 2026, s1a, expect = list(st_subtractions = 4000),
           label = 'S1A HI TY2026 Schedule 1-A deductions allowed')
  run_case('IN', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A IN TY2025 Schedule 1-A deductions allowed')
  run_case('IN', 2026, s1a, expect = list(st_subtractions = 8000),
           label = 'S1A IN TY2026 Schedule 1-A deductions allowed')
  run_case('IN', 2027, s1a, expect = list(st_subtractions = 0),
           label = 'S1A IN TY2027 Schedule 1-A deductions allowed')
  run_case('NY', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A NY TY2025 Schedule 1-A deductions allowed')
  run_case('NY', 2026, s1a, expect = list(st_subtractions = 4000),
           label = 'S1A NY TY2026 Schedule 1-A deductions allowed')
  run_case('MI', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A MI TY2025 Schedule 1-A deductions allowed')
  run_case('MI', 2026, s1a, expect = list(st_subtractions = 7000),
           label = 'S1A MI TY2026 Schedule 1-A deductions allowed')
  run_case('MI', 2028, s1a, expect = list(st_subtractions = 7000),
           label = 'S1A MI TY2028 Schedule 1-A deductions allowed')
  run_case('MI', 2029, s1a, expect = list(st_subtractions = 0),
           label = 'S1A MI TY2029 Schedule 1-A deductions allowed')
  run_case('MT', 2024, s1a, expect = list(st_subtractions = 0),
           label = 'S1A MT TY2024 Schedule 1-A deductions allowed')
  run_case('MT', 2025, s1a, expect = list(st_subtractions = 14000),
           label = 'S1A MT TY2025 Schedule 1-A deductions allowed')
  run_case('MT', 2026, s1a, expect = list(st_subtractions = 14000),
           label = 'S1A MT TY2026 Schedule 1-A deductions allowed')
  run_case('OR', 2024, s1a, expect = list(st_subtractions = 0),
           label = 'S1A OR TY2024 Schedule 1-A deductions allowed')
  run_case('OR', 2025, s1a, expect = list(st_subtractions = 8000),
           label = 'S1A OR TY2025 Schedule 1-A deductions allowed')
  run_case('OR', 2026, s1a, expect = list(st_subtractions = 7000),
           label = 'S1A OR TY2026 Schedule 1-A deductions allowed')
  run_case('GA', 2025, s1a, expect = list(st_subtractions = 0),
           label = 'S1A GA TY2025 Schedule 1-A deductions allowed')
  run_case('GA', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A GA TY2026 Schedule 1-A deductions allowed')
  run_case('AL', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A AL TY2026 Schedule 1-A deductions allowed')
  run_case('MN', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A MN TY2026 Schedule 1-A deductions allowed')
  run_case('ME', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A ME TY2026 Schedule 1-A deductions allowed')
  run_case('WI', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A WI TY2026 Schedule 1-A deductions allowed')
  run_case('VA', 2026, s1a, expect = list(st_subtractions = 0),
           label = 'S1A VA TY2026 Schedule 1-A deductions allowed')
  # Georgia, HB 463: per person, 1,750 of tips and 1,750 of overtime premium.
  # Tips 5,000 and 1,000 -> 1,750 + 1,000; overtime pay 9,000 and 3,000 is a
  # premium of 3,000 and 1,000 -> 1,750 + 1,000. Total 5,500
  ga_own = list(filing_status = 2, age1 = 40, age2 = 40, agi = 400000,
                tips1 = 5000, tips2 = 1000, ot1 = 9000, ot2 = 3000)
  run_case('GA', 2025, ga_own, expect = list(st_subtractions = 0),
           label = 'S1A GA TY2025 no own tips or overtime subtraction')
  run_case('GA', 2026, ga_own, expect = list(st_subtractions = 5500),
           label = 'S1A GA TY2026 own caps per person, no income phase-out')
  run_case('GA', 2029, ga_own, expect = list(st_subtractions = 0),
           label = 'S1A GA TY2029 own subtractions ended')
  # Alabama: the whole 6,000 of overtime pay exempt in TY2024 and half of it
  # in TY2025; in TY2026 the premium of 2,000 is capped at 1,000 and comes off
  # below AGI on top of the 2,500 standard deduction
  al_own = list(agi = 50000, wages1 = 50000, ei1 = 50000, ot1 = 6000)
  run_case('AL', 2023, al_own, expect = list(st_agi = 50000),
           label = 'S1A AL TY2023 overtime taxable')
  run_case('AL', 2024, al_own, expect = list(st_agi = 44000),
           label = 'S1A AL TY2024 overtime exempt')
  run_case('AL', 2025, al_own, expect = list(st_agi = 47000),
           label = 'S1A AL TY2025 overtime exempt to June 30')
  run_case('AL', 2026, al_own, expect = list(st_agi = 50000, st_ded = 3500),
           label = 'S1A AL TY2026 overtime premium deduction with the standard deduction')
  run_case('AL', 2029, al_own, expect = list(st_agi = 50000, st_ded = 2500),
           label = 'S1A AL TY2029 overtime premium deduction ended')
  # Alabama Schedule A line 11: a couple with 8,000 of mortgage interest and
  # 3,000 of vehicle-loan interest itemizes 11,000, whether it files jointly
  # or the two columns each claim half
  al_auto = list(filing_status = 2, age1 = 40, age2 = 40, agi = 90000,
                 wages1 = 50000, wages2 = 40000, ei1 = 50000, ei2 = 40000,
                 mort_int_item_ded = 8000, auto_int_ded = 3000)
  run_case('AL', 2024, al_auto, expect = list(st_item_ded = 8000),
           label = 'S1A AL TY2024 vehicle-loan interest not itemized')
  run_case('AL', 2025, al_auto, expect = list(st_item_ded = 11000),
           label = 'S1A AL TY2025 vehicle-loan interest itemized')
  # Montana to TY2023: the first spouse's 10,000 of restaurant tips come off,
  # the second spouse's 2,000 earned elsewhere do not
  mt_own = list(filing_status = 2, age1 = 40, age2 = 40, agi = 80000,
                wages1 = 40000, wages2 = 40000, ei1 = 40000, ei2 = 40000,
                tips1 = 10000, tips_lh1 = 1, tips2 = 2000, tips_lh2 = 0)
  run_case('MT', 2023, mt_own, expect = list(st_subtractions = 10000),
           label = 'S1A MT TY2023 hospitality tips exempt')
  run_case('MT', 2024, mt_own, expect = list(st_subtractions = 0),
           label = 'S1A MT TY2024 tip exemption repealed')
  # Oregon SB 1507: earned income credit match 9% to 14%, and 12% to 17% with
  # a child under 3
  run_case('OR', 2025, list(agi = 15000, eitc = 1000, n_dep = 1, n_dep_ctc = 1, dep_age1 = 8),
           expect = list(st_eitc = 90), label = 'S1A OR TY2025 EITC match')
  run_case('OR', 2026, list(agi = 15000, eitc = 1000, n_dep = 1, n_dep_ctc = 1, dep_age1 = 8),
           expect = list(st_eitc = 140), label = 'S1A OR TY2026 EITC match')
  run_case('OR', 2026, list(agi = 15000, eitc = 1000, n_dep = 1, n_dep_ctc = 1, dep_age1 = 1),
           expect = list(st_eitc = 170), label = 'S1A OR TY2026 EITC match, child under 3')
  # AZ-X7 (2026-10-20): Increased Excise Tax Credit worksheet, TY2023.
  # Joint, three dependents, AGI 20,000: 25 x (2 + 3) = 125, capped at 100.
  # Single at AGI 12,000: 25; at 13,000: over the $12,500 limit, nothing
  run_case('AZ', 2023,
           list(filing_status = 2, age1 = 40, age2 = 40, agi = 20000, n_dep = 3,
                dep_age1 = 3, dep_age2 = 6, dep_age3 = 9),
           expect = list(st_percap_credit = 100),
           label = 'AZ-X7 excise credit capped at $100 per household')
  run_case('AZ', 2023, list(agi = 12000),
           expect = list(st_percap_credit = 25, liab_st_iit = -25),
           label = 'AZ-X7b excise credit, single under $12,500')
  run_case('AZ', 2023, list(agi = 13000),
           expect = list(st_percap_credit = 0),
           label = 'AZ-X7c excise credit, single over $12,500')

  # AZ-1: 2025 single, AGI 100,000. Standard deduction is 15,750, leaving
  # 84,250 at the 2.5% flat rate.
  run_case('AZ', 2025, list(agi = 100000),
           expect = list(st_ded = 15750, st_txbl_inc = 84250,
                         liab_st_iit = 84250 * 0.025),
           label = 'AZ-1 2025 flat rate and standard deduction')

  # AZ-2: a non-itemizer adds 34% of $1,000 charitable contributions to the
  # 2025 standard deduction: 15,750 + 340.
  run_case('AZ', 2025, list(agi = 100000, char_cash = 1000),
           expect = list(st_std_char_add = 340, st_ded = 16090,
                         liab_st_iit = (100000 - 16090) * 0.025),
           label = 'AZ-2 charitable standard deduction add-on')

  # AZ-3: two dependents, one under 17, at AGI 201,000. The $125 credit is
  # reduced five percentage points for the first $1,000 over the threshold.
  run_case('AZ', 2025,
           list(agi = 201000, n_dep = 2, n_dep_ctc = 1),
           expect = list(st_dep_credit = 118.75,
                         liab_st_iit = (201000 - 15750) * 0.025 - 118.75),
           label = 'AZ-3 dependent-credit phaseout')

  # GA-IT1 (2026-10-15): Resident Itemizer Tax Credit, $300 per taxpayer for a
  # Georgia itemizer from TY2024 (Form 500 line 19). TY2024 MFJ itemizing ->
  # st_item_credit 600
  run_case('GA', 2024,
           list(filing_status = 2, agi = 300000, wages1 = 300000, ei1 = 300000,
                itemizing = 1, item_ded = 40000, item_ded_ex_limits = 40000,
                mort_int_item_ded = 30000, char_item_ded = 10000, char_cash = 10000),
           expect = list(st_item_credit = 600),
           label = 'GA-IT1 Resident Itemizer Tax Credit, two taxpayers')

  # GA-1: age-66 single with $5,000 wages and $60,000 pension income. The
  # $65,000 exclusion takes earned income first, then pension income. Taxable
  # income is 100,000 - 65,000 - 12,000 = 23,000.
  run_case('GA', 2025,
           list(agi = 100000, age1 = 66, wages1 = 5000,
                txbl_pens_dist = 60000),
           expect = list(st_retirement_excl = 65000, st_agi = 35000,
                         st_ded = 12000, liab_st_iit = 23000 * 0.0519),
           label = 'GA-1 retirement exclusion ordering')

  # GA-2: the 2025 child/dependent-care credit equals 50% of the $300 federal
  # credit but is nonrefundable.  It lowers, rather than exceeds, $415.20 tax.
  run_case('GA', 2025,
           list(agi = 20000, cdctc_nonref = 300),
           expect = list(st_cdctc = 150, st_credits_nonref = 150,
                         liab_st_iit = 8000 * 0.0519 - 150),
           label = 'GA-2 nonrefundable care credit')

  # GA-3: the pre-2024 standard deduction adds $1,300 each for age and
  # blindness.  The $2,700 personal exemption remains in 2023.
  run_case('GA', 2023, list(agi = 50000, age1 = 66, blind1 = 1),
           expect = list(st_std_ded = 8000, st_exempt = 2700,
                         liab_st_iit = 2087.25),
           label = 'GA-3 2023 age and blind standard deduction')

  # GA-4: the married-filing-joint personal exemption is $7,400 TOTAL
  # (O.C.G.A. 48-7-26, HB 386 of 2012, through the 2024 elimination).
  # 2019 MFJ wages 60,000/40,000: taxable 100,000 - 6,000 - 7,400 =
  # 86,600 -> 340 + 5.75% x 76,600 = 4,744.50. TAXSIM agrees exactly
  run_case('GA', 2019,
           list(agi = 100000, filing_status = 2, age2 = 40,
                wages1 = 60000, wages2 = 40000, ei1 = 60000, ei2 = 40000),
           expect = list(st_exempt = 7400, liab_st_iit = 4744.50),
           label = 'GA-4 $7,400 joint exemption')

  # GA-5: the HB 593 standard deduction increase (4,600 -> 5,400 single) is
  # effective for taxable years beginning on or after 1/1/2022 -- TY2021
  # keeps the 2018 amounts. Taxable 50,000 - 4,600 - 2,700 = 42,700 ->
  # 230 + 5.75% x 35,700 = 2,282.75. PE 1.775.7 agrees on the 2021 vintage.
  run_case('GA', 2021, list(agi = 50000),
           expect = list(st_std_ded = 4600, liab_st_iit = 2282.75),
           label = 'GA-5 2021 pre-HB593 standard deduction')

  # GA-6: from TY2026, $250 for each child under 6, no more than the tax
  # (O.C.G.A. 48-7-29.27). Joint, children 3 and 8: one credit
  run_case('GA', 2026,
           list(agi = 90000, filing_status = 2, age2 = 40, n_dep = 2,
                dep_age1 = 3, dep_age2 = 8),
           expect = list(st_ctc = 250, st_credits_nonref = 250),
           label = 'GA-6a 2026 child credit under 6')
  run_case('GA', 2026,
           list(agi = 9000, filing_status = 4, n_dep = 1, dep_age1 = 3),
           expect = list(st_ctc = 250, liab_st_iit = 0),
           label = 'GA-6b child credit is not refundable')
  run_case('GA', 2025,
           list(agi = 90000, filing_status = 2, age2 = 40, n_dep = 1,
                dep_age1 = 3),
           expect = list(st_ctc = 0),
           label = 'GA-6c no child credit before 2026')

  # NC-1: at exactly $30,000 AGI in 2025, two qualifying children receive the
  # $2,500 table amount each. TI = 30,000 - 12,750 - 5,000 = 12,250.
  run_case('NC', 2025, list(agi = 30000, n_dep_ctc = 2),
           expect = list(st_child_ded = 5000, st_txbl_inc = 12250,
                         liab_st_iit = 12250 * 0.0425),
           label = 'NC-1 child deduction boundary')

  # NC-2: state itemization is independent.  Even without federal itemizing,
  # allowed components are 1,000 medical + 10,000 mortgage + 3,000 charity +
  # 10,000 of the 12,000 property tax amount.
  run_case('NC', 2025,
           list(agi = 50000, med_item_ded = 1000, mort_int_item_ded = 10000,
                char_item_ded = 3000, salt_prop = 12000),
           expect = list(st_item_ded = 24000, st_ded = 24000,
                         liab_st_iit = 26000 * 0.0425),
           label = 'NC-2 independent component itemization')

  # NC-3: 2026 enacted flat rate is 3.99% (later revenue-trigger reductions
  # are not assumed in this baseline).
  run_case('NC', 2026, list(agi = 50000),
           expect = list(liab_st_iit = (50000 - 12750) * 0.0399),
           label = 'NC-3 enacted 2026 rate')

  # NC-4: taxable Social Security fully deducted (G.S. 105-153.5(b)(6);
  # regression for the 2026-07-23 survey finding). Single 68, AGI 50,000
  # incl. taxable SS 20,000: NC AGI 30,000 - std 12,750 = 17,250 x 4.5%
  run_case('NC', 2024,
           list(agi = 50000, age1 = 68, txbl_ss = 20000, gross_ss = 24000),
           expect = list(st_agi = 30000, liab_st_iit = 17250 * 0.045),
           label = 'NC-4 Social Security deduction')

  # NC-5: TY2017 credit for children (105-153.10, repealed TY2018+): MFJ
  # AGI 50,000 (above the $40k additional-credit band, below the $100k
  # cutoff) with two CTC-qualifying children -> $100 x 2. Taxable
  # 50,000 - 17,500 = 32,500 x 5.499% = 1,787.175 - 200
  run_case('NC', 2017,
           list(agi = 50000, filing_status = 2, age2 = 40, n_dep = 2,
                dep_age1 = 5, dep_age2 = 8, std_ded = 12700),
           expect = list(st_ctc = 200, liab_st_iit = 1587.175),
           label = 'NC-5 2017 child credit tiers')

  # NC-5c: the 2017 child credit is NONREFUNDABLE. G.S. 105-153.10(a)
  # allows "a credit against the tax imposed by this Part" and, unlike the
  # repealed NC EITC (105-151.31, "This credit is refundable"), never
  # declares it refundable; TAXSIM agrees, reporting the credit in v40 while
  # holding siitax at zero. The params_schema default is refundable, so
  # without nc/credits.yaml ctc_refundable = 0 this filer is paid $125.
  # MFJ AGI 10,000, one child: 10,000 - 17,500 -> zero taxable, zero tax,
  # and the credit cannot take liability below it
  run_case('NC', 2017,
           list(agi = 10000, filing_status = 2, age2 = 40, n_dep = 1,
                dep_age1 = 5, std_ded = 12700),
           expect = list(st_ctc = 125, liab_st_iit = 0),
           label = 'NC-5c 2017 child credit is nonrefundable')

  # NC-5b: the 2018+ standard deduction stays at the 2017 amounts (the
  # S.L. 2018-5 increase is effective TY2019). MFJ 2018: std 17,500
  run_case('NC', 2018,
           list(agi = 50000, filing_status = 2, age2 = 40, std_ded = 24000),
           expect = list(st_std_ded = 17500,
                         liab_st_iit = (50000 - 17500) * 0.05499),
           label = 'NC-5b 2018 pre-SB99 standard deduction')

  # NC-6: mortgage interest plus property tax capped at $20,000 together
  # (G.S. 105-153.5(a)(2)). 2025 single: mortgage interest 30,000, property
  # tax 12,000 (itself capped at 10,000), charity 2,000 -> 20,000 + 2,000
  run_case('NC', 2025,
           list(agi = 200000, mort_int_item_ded = 30000,
                char_item_ded = 2000, salt_prop = 12000),
           expect = list(st_ded = 22000),
           label = 'NC-6 combined mortgage and property tax cap')

  #--------------------------------------------------------------------------
  # Second broad-IIT rollout states
  #--------------------------------------------------------------------------

  # IN-1: 2025 single, AGI $50,000, one $1,000 personal exemption, and a
  # $1,000 federal EITC. Indiana's 10% refundable match is $100.
  run_case('IN', 2025, list(agi = 50000, eitc = 1000),
           expect = list(st_exempt = 1000, st_eitc = 100,
                         liab_st_iit = 49000 * 0.03 - 100),
           label = 'IN-1 exemptions and refundable EITC')

  # IN-2: dependent-child exemption stack (IC 6-3-1-3.5(a)): $1,000 per
  # exemption (2 taxpayers + 2 dependents) + $1,500 additional per
  # dependent child = 7,000. 2019 MFJ AGI 100,000 ->
  # (100,000 - 7,000) x 3.23% = 3,003.90. TAXSIM agrees exactly
  run_case('IN', 2019,
           list(agi = 100000, filing_status = 2, age2 = 40,
                wages1 = 60000, wages2 = 40000, ei1 = 60000, ei2 = 40000,
                n_dep = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_exempt = 7000,
                         liab_st_iit = 93000 * 0.0323),
           label = 'IN-2 dependent-child exemption stack')

  # IN-3: the $1,000 65+ exemption is universal (only the extra $500
  # under $40,000 AGI is income-tested and remains omitted): 2019 single
  # 70, AGI 50,000 -> (50,000 - 2,000) x 3.23% = 1,550.40. TAXSIM agrees
  run_case('IN', 2019, list(agi = 50000, age1 = 70),
           expect = list(st_exempt = 2000,
                         liab_st_iit = 48000 * 0.0323),
           label = 'IN-3 universal aged exemption')

  # IN-4: unemployment compensation deduction (IC 6-3-2-10, Schedule 2 line
  # 10 worksheet). 2021 head of household (single base $12,000), federal AGI
  # 217,854 of which 206,047 is unemployment: taxable = min(206,047,
  # 0.5 x (217,854 - 12,000) = 102,927) -> deduction 103,120 (PolicyEngine
  # record 57026)
  run_case('IN', 2021,
           list(agi = 217854, filing_status = 4, n_dep = 1, dep_age1 = 10,
                wages1 = 11807, ei1 = 11807, ui = 206047),
           expect = list(st_agi = 217854 - 103120),
           label = 'IN-4 unemployment compensation deduction')
  # IN-5: TY2017-2022 decoupled EIC (Schedule IN-EIC): at most two children
  # and the single phase-out start for every status. 2022 joint, three
  # children, earned income = AGI = 40,000, federal EIC 3,000 (claimed):
  # Indiana recomputes with two children: 6,164 - 0.2106 x (40,000 -
  # 20,130) = 1,979.38 -> 10% = 197.94 (9% before 2022)
  run_case('IN', 2022,
           list(agi = 40000, filing_status = 2, age2 = 35, wages1 = 40000,
                ei1 = 40000, n_dep = 3, n_dep_eitc = 3, dep_age1 = 4,
                dep_age2 = 7, dep_age3 = 10, eitc = 3000),
           expect = list(st_eitc = 0.10 * (6164 - 0.2106 * (40000 - 20130))),
           label = 'IN-5 decoupled EIC: two children, no joint bonus')
  # IN-6: unified tax credit for the elderly, joint both 65+, line 1 income
  # 5,373 (Table A, $3,000-$9,999 band) -> $80, refundable
  run_case('IN', 2025,
           list(agi = 5373, filing_status = 2, age1 = 67, age2 = 71,
                txbl_pens_dist = 5373),
           expect = list(st_elderly_credit = 80),
           label = 'IN-6 unified tax credit for the elderly')

  # KY-15 (2026-10-15): from TY2018 Schedule A is mortgage/investment
  # interest, contributions and gambling/other -- no taxes, no medical -- and
  # a federal NON-itemizer may itemize. TY2023 single, AGI 60,000, mortgage
  # interest 6,000 + charity 1,000 + property tax 4,000 (not deductible):
  # itemized 7,000 > the 2,980 standard deduction
  run_case('KY', 2023,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, itemizing = 0,
                mort_int_item_ded = 6000, char_item_ded = 1000, char_cash = 1000,
                salt_prop = 4000),
           expect = list(st_itemizing = 1, st_item_ded = 7000),
           label = 'KY-15 post-2018 Schedule A components and independent election')

  # KY-1: 2025 single at MGI $16,000 is in the 90% family-size-credit band.
  # Tax is ($16,000 - $3,270) x 4% = $509.20; the credit is $458.28.
  run_case('KY', 2025, list(agi = 16000),
           expect = list(st_family_credit = 509.2 * 0.9,
                         liab_st_iit = 509.2 * 0.1),
           label = 'KY-1 family-size percentage-of-tax credit')
  # KY-13a..c (2026-10-13): family size counts qualifying children only
  # (KRS 141.066(1)(b)). A 72-year-old dependent parent does not count (size
  # 1 -> 90% band, liab 50.92); a 10-year-old does (size 2 -> 100%, liab 0);
  # a 22-year-old counts under the student proxy
  run_case('KY', 2025, list(agi = 16000, n_dep = 1, dep_age1 = 72),
           expect = list(liab_st_iit = 509.2 * 0.1),
           label = 'KY-13a family size excludes a dependent parent')
  run_case('KY', 2025, list(agi = 16000, n_dep = 1, dep_age1 = 10),
           expect = list(liab_st_iit = 0),
           label = 'KY-13b family size counts a qualifying child')
  run_case('KY', 2025, list(agi = 16000, n_dep = 1, dep_age1 = 22),
           expect = list(liab_st_iit = 0),
           label = 'KY-13c family size counts a student-age child')
  # KY-14a..d: married-separate living together (KRS 141.066(4)). TY2025 MFS
  # AGI 12,000, std 3,270, 4% -> tax 349.20. Inert: size 1, 100% -> 0. Live
  # with spouse AGI 12,000: size 2, MGI 24,000 in the 60% band -> credit
  # 209.52, liab 139.68. Apart: back to 0. Spouse with no income: size 2 on
  # MGI 12,000 -> 100% -> 0 (the has_ gate is what makes 14d differ in path)
  run_case('KY', 2025, list(filing_status = 3, agi = 12000),
           expect = list(liab_st_iit = 0),
           label = 'KY-14a MFS family-size credit, overlay absent')
  run_case('KY', 2025, list(filing_status = 3, agi = 12000, spouse_agi_mfs = 12000),
           expect = list(st_family_credit = 349.20 * 0.6, liab_st_iit = 139.68),
           label = 'KY-14b MFS living together combines spouse AGI (overlay live)')
  run_case('KY', 2025, list(filing_status = 3, agi = 12000, spouse_agi_mfs = 12000,
                            living_apart = TRUE),
           expect = list(liab_st_iit = 0),
           label = 'KY-14c MFS living apart keeps own income')
  run_case('KY', 2025, list(filing_status = 3, agi = 12000, spouse_agi_mfs = 0),
           expect = list(liab_st_iit = 0),
           label = 'KY-14d MFS spouse with no income still counts in family size')

  # KY-2: 2017 graduated schedule (2/3/4/5/5.8/6%), single, AGI 50,000.
  # Std ded 2,480 -> taxable 47,520 -> $280 + 5.8% x 39,520 = 2,572.16;
  # less the $10 Section B personal credit. TAXSIM-35 reproduces this
  # exactly (siitax 2,562.16)
  run_case('KY', 2017, list(agi = 50000),
           expect = list(st_exempt_credit = 10,
                         liab_st_iit = 2572.16 - 10),
           label = 'KY-2 2017 graduated schedule')

  # KY-3: 2017 top bracket: single, AGI 100,000 -> taxable 97,520 ->
  # $4,166 + 6% x 22,520 = 5,517.20, less $10
  run_case('KY', 2017, list(agi = 100000),
           expect = list(liab_st_iit = 5517.2 - 10),
           label = 'KY-3 2017 6% top bracket')

  # KY-4: 2017 married filing separately on a combined return: wages
  # 40,000/30,000. Each column takes its own 2,480 std ded on the
  # graduated schedule: tax(37,520) + tax(27,520) = 1,992.16 + 1,412.16 =
  # 3,404.32 < joint tax(67,520) = 3,732.16. Less 2 x $10 credits.
  # (TAXSIM shows 3,096.64 here: it deducts twice the 2017 std ded per
  # spouse -- a pre-registered TAXSIM difference, not our target)
  run_case('KY', 2017,
           list(filing_status = 2, age2 = 40, agi = 70000,
                wages1 = 40000, wages2 = 30000),
           expect = list(st_exempt_credit = 20,
                         liab_st_iit = 3404.32 - 20),
           label = 'KY-4 2017 combined-return split')

  # KY-5: 2019 standard deduction vintage (2,590, DOR announcement):
  # single, AGI 30,000 -> (30,000 - 2,590) x 5% = 1,370.50
  run_case('KY', 2019, list(agi = 30000),
           expect = list(st_std_ded = 2590, liab_st_iit = 1370.50),
           label = 'KY-5 2019 std deduction vintage')

  # KY-6: 2020 combined return, flat rate: wages 30,000/20,000, std
  # 2,650 per column: (27,350 + 17,350) x 5% = 2,235.00 < joint
  # (50,000 - 2,650) x 5% = 2,367.50. TAXSIM agrees (2 x std)
  run_case('KY', 2020,
           list(filing_status = 2, age2 = 40, agi = 50000,
                wages1 = 30000, wages2 = 20000),
           expect = list(liab_st_iit = 2235.00),
           label = 'KY-6 combined return two-earner 2x std')

  # KY-7: 2021 one-earner couple: the zero-income spouse's column floors
  # at zero, so the second std ded (2,690) is wasted and combined equals
  # joint: (50,000 - 2,690) x 5% = 2,365.50. (TAXSIM gives the couple
  # both std deductions unconditionally -- pre-registered difference)
  run_case('KY', 2021,
           list(filing_status = 2, age2 = 40, agi = 50000, wages1 = 50000),
           expect = list(liab_st_iit = 2365.50),
           label = 'KY-7 one-earner column floor')

  # KY-8: 2018 pension exclusion: single, AGI 60,000 incl. 40,000
  # pension capped at 31,110 -> state AGI 28,890; (28,890 - 2,530) x 5%
  run_case('KY', 2018, list(agi = 60000, txbl_pens_dist = 40000),
           expect = list(st_agi = 28890,
                         liab_st_iit = (28890 - 2530) * 0.05),
           label = 'KY-8 pension exclusion cap')
  # KY-12a..c (2026-10-13): Schedule P Part I pre-1998 government service is
  # excluded in full outside the $31,110 cap, from the pension_public and
  # pension_public_pre1998_share overlays. 12a: 40,000 public, 25% pre-1998
  # -> 10,000 exempt + min(30,000, 31,110) -> st_agi 20,000, liab 873.50.
  # 12b: no pre-1998 service -> the cap only (= KY-8). 12c: plus a 5,000 IRA
  # -> Part II 35,000 -> 31,110; total 41,110 -> st_agi 23,890, liab 1,068
  run_case('KY', 2018, list(agi = 60000, txbl_pens_dist = 40000,
                            pension_public = 40000, pension_public_pre1998_share = 0.25),
           expect = list(st_agi = 20000, st_sub_pens = 40000,
                         liab_st_iit = (20000 - 2530) * 0.05),
           label = 'KY-12a pre-1998 government pension excluded outside the cap (overlay live)')
  run_case('KY', 2018, list(agi = 60000, txbl_pens_dist = 40000,
                            pension_public = 40000, pension_public_pre1998_share = 0),
           expect = list(st_agi = 28890, liab_st_iit = (28890 - 2530) * 0.05),
           label = 'KY-12b post-1998 government pension takes the cap only')
  run_case('KY', 2018, list(agi = 65000, txbl_pens_dist = 40000, txbl_ira_dist = 5000,
                            pension_public = 40000, pension_public_pre1998_share = 0.25),
           expect = list(st_agi = 23890, liab_st_iit = (23890 - 2530) * 0.05),
           label = 'KY-12c pre-1998 exemption with an IRA in the capped pool')

  # KY-9: 2023 aged credit ($40, Schedule ITC Section B, unchanged from
  # the 2017 four-box system): single 70, AGI 30,000 ->
  # (30,000 - 2,980) x 4.5% = 1,215.90 - 40
  run_case('KY', 2023, list(agi = 30000, age1 = 70),
           expect = list(st_exempt_credit = 40,
                         liab_st_iit = 1215.90 - 40),
           label = 'KY-9 aged $40 credit')

  # KY-10: 2024 CDCTC match: single, AGI 40,000, federal credit 600 ->
  # (40,000 - 3,160) x 4% = 1,473.60 less 20% x 600 = 120
  run_case('KY', 2024, list(agi = 40000, cdctc_nonref = 600),
           expect = list(st_cdctc = 120, liab_st_iit = 1473.60 - 120),
           label = 'KY-10 CDCTC 20% match')

  # KY-11: TY2021 Form 2441-K: pre-ARPA recomputation limited by federal tax.
  # Single, one child, wages = AGI = 30,000, expenses 3,000, ARPA federal
  # credit 1,500, federal tax 500: min(.27 x 3,000 = 810, 500) x 20% = 100
  run_case('KY', 2021,
           list(agi = 30000, wages1 = 30000, ei1 = 30000, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_ref = 1500,
                liab_bc = 500),
           expect = list(st_cdctc = 100),
           label = 'KY-11 TY2021 Form 2441-K pre-ARPA, liability-limited')

  # KY-11: 2017 combined-return itemizers: wages 60,000/40,000, federal
  # itemized 20,000 divided by income share (Schedule A rule): columns
  # (60,000 - 12,000) and (40,000 - 8,000) -> 2,600 + 1,672 = 4,272 <
  # joint tax(80,000) = 4,466. Less 2 x $10 credits
  run_case('KY', 2017,
           list(filing_status = 2, age2 = 40, agi = 100000,
                wages1 = 60000, wages2 = 40000, itemizing = 1,
                item_ded = 20000, item_ded_ex_limits = 20000),
           expect = list(st_ded = 20000,
                         liab_st_iit = 4272 - 20),
           label = 'KY-11 combined-return itemized split')

  # MI-1: 2025 single with a $5,800 personal exemption and $1,000 federal
  # EITC. Michigan's refundable EITC is 30% of the federal amount.
  run_case('MI', 2025, list(agi = 50000, eitc = 1000),
           expect = list(st_exempt = 5800, st_eitc = 300,
                         liab_st_iit = (50000 - 5800) * 0.0425 - 300),
           label = 'MI-1 exemption and refundable EITC')
  # MI-12 (2026-10-13): blind special exemption (MI-1040 line 9b, $3,400 in
  # 2025) from the Tax-Data blind1 column: exemption 5,800 + 3,400 = 9,200
  run_case('MI', 2025, list(agi = 50000, eitc = 1000, blind1 = 1),
           expect = list(st_exempt = 9200,
                         liab_st_iit = (50000 - 9200) * 0.0425 - 300),
           label = 'MI-12 blind special exemption')
  # MI-13 (2026-10-22): Schedule 1 line 2 adds back the federal deduction
  # for half of self-employment tax. 2025 single, AGI 46,468 after a 3,532
  # deduction: Michigan income 50,000, less the 5,800 exemption
  run_case('MI', 2025, list(agi = 46468, liab_seca_er = 3532),
           expect = list(st_additions = 3532,
                         liab_st_iit = (50000 - 5800) * 0.0425),
           label = 'MI-13 half of SE tax added back')

  # MI-2: 2019 Tier 1 (born before 1946 = age 74+): single 75, pension
  # 60,000 capped at the Form 4884 maximum 52,808; senior investment cap
  # (11,771) fully absorbed by the retirement subtraction. AGI 65,000 less
  # the cap and the 15% US-obligation share of 5,000 interest (750);
  # exemption 4,400
  run_case('MI', 2019,
           list(agi = 65000, age1 = 75, txbl_pens_dist = 60000,
                txbl_int = 5000),
           expect = list(st_agi = 65000 - 52808 - 750,
                         liab_st_iit = (65000 - 52808 - 750 - 4400) * 0.0425),
           label = 'MI-2 Tier 1 pension cap')
  # MI-11a/b (2026-10-13): Tier 1 public pensions are unlimited (MCL
  # 206.30(9)(a); Form 4884 Section A) from the pension_public overlay. 11a:
  # all 60,000 public -> subtracted in full -> st_agi 4,250 -> no tax. 11b:
  # 30,000 public + private up to the cap less public = 52,808 (= MI-2)
  run_case('MI', 2019,
           list(agi = 65000, age1 = 75, txbl_pens_dist = 60000,
                txbl_int = 5000, pension_public = 60000),
           expect = list(st_sub_pens = 60000, st_agi = 4250, liab_st_iit = 0),
           label = 'MI-11a Tier 1 all-public pension unlimited (overlay live)')
  run_case('MI', 2019,
           list(agi = 65000, age1 = 75, txbl_pens_dist = 60000,
                txbl_int = 5000, pension_public = 30000),
           expect = list(st_agi = 65000 - 52808 - 750,
                         liab_st_iit = (65000 - 52808 - 750 - 4400) * 0.0425),
           label = 'MI-11b Tier 1 mixed pension: the cap bounds public plus private')

  # MI-3: 2019 Tier 2 (born 1946-1952 = ages 67-73): single 68, pension
  # 30,000 capped at 20,000 (the 67+ Michigan Standard Deduction amount,
  # modeled as a pension-only subtraction)
  run_case('MI', 2019, list(agi = 40000, age1 = 68, txbl_pens_dist = 30000),
           expect = list(st_agi = 20000),
           label = 'MI-3 Tier 2 $20k cap')
  run_case('MI', 2019, list(agi = 40000, age1 = 68, txbl_pens_dist = 30000,
                            pension_public = 30000),
           expect = list(st_agi = 20000),
           label = 'MI-11c Tier 2 gets no unlimited public pension')

  # MI-4: 2019 Tier 3 (born after 1952, under 67): no retirement
  # subtraction at all
  run_case('MI', 2019, list(agi = 40000, age1 = 60, txbl_pens_dist = 20000),
           expect = list(st_agi = 40000),
           label = 'MI-4 Tier 3 no subtraction')

  # MI-5: 2024 phase-in (50%, born 1946-1962 = ages 62-78; older spouse
  # controls per return): MFJ 66/64, pensions 80,000 capped at the printed
  # joint maximum 64,040. Exemptions 2 x 5,600
  run_case('MI', 2024,
           list(agi = 100000, filing_status = 2, age1 = 66, age2 = 64,
                txbl_pens_dist = 80000),
           expect = list(st_agi = 100000 - 64040,
                         liab_st_iit = (100000 - 64040 - 11200) * 0.0425),
           label = 'MI-5 2024 phase-in, older-spouse joint cap')

  # MI-6: 2026 fully phased in (everyone 59+): single 60, pension 70,000
  # capped at the carried 2025 maximum 65,897
  run_case('MI', 2026, list(agi = 75000, age1 = 60, txbl_pens_dist = 70000),
           expect = list(st_agi = 75000 - 65897),
           label = 'MI-6 2026 full restoration')

  # MI-7: 2024 senior investment income subtraction (born before 1946 =
  # age 79+): MFJ 80/78, pension 20,000 (fully subtracted, Tier 1 joint
  # cap 128,080), investment income 10,000 int + 8,000 div + 20,000 LTCG;
  # cap 28,548 less the 20,000 retirement subtraction -> 8,548 (still
  # binding). The 15% US-obligation share of interest (1,500) also comes out
  run_case('MI', 2024,
           list(agi = 60000, filing_status = 2, age1 = 80, age2 = 78,
                wages1 = 2000, txbl_pens_dist = 20000, txbl_int = 10000,
                div_ord = 8000, kg_lt = 20000),
           expect = list(st_agi = 60000 - 20000 - 8548 - 1500),
           label = 'MI-7 senior investment income subtraction')

  # MI-8: Tier 2 Michigan Standard Deduction against ALL income: 2019
  # single 68 (born 1951), wages 40,000, NO pension -> full 20,000 off the
  # base (Schedule 1 line 23); taxable = 20,000 - 4,400 exemption
  run_case('MI', 2019, list(agi = 40000, age1 = 68, wages1 = 40000),
           expect = list(st_agi = 20000,
                         liab_st_iit = (20000 - 4400) * 0.0425),
           label = 'MI-8 Tier 2 standard deduction, no pension')

  # MI-9: Tier 3 netted standard deduction: 2021 single 68 (born 1953,
  # below the no-net age 69), wages 30,000 + taxable SS 8,000. Worksheet 2:
  # 20,000 - 8,000 SS - 4,900 exemption = 7,100, claimed alongside the
  # normal SS subtraction and exemption. Base = 38,000 - 8,000 - 7,100
  run_case('MI', 2021,
           list(agi = 38000, age1 = 68, wages1 = 30000, txbl_ss = 8000,
                gross_ss = 10000),
           expect = list(st_agi = 38000 - 8000 - 7100,
                         liab_st_iit = (22900 - 4900) * 0.0425),
           label = 'MI-9 Tier 3 netted standard deduction')

  # MI-10: Tier 1 (born before 1946) is INELIGIBLE for the standard
  # deduction: 2019 single 75, wages 50,000, pension 1,000 -> only the
  # 1,000 pension subtraction (guards the std-deduction overgrant)
  run_case('MI', 2019,
           list(agi = 51000, age1 = 75, wages1 = 50000,
                txbl_pens_dist = 1000),
           expect = list(st_agi = 50000),
           label = 'MI-10 Tier 1 std-deduction ineligibility')

  # CA-1: the $9,825 row of FTB 3514's 2025 EITC table gives a two-child
  # credit of $3,339. Exemption credits (153 + 2 x 475) are nonrefundable,
  # so the broad-IIT liability is the refundable CalEITC only. Neither child
  # is under six, isolating CalEITC from the separately tested YCTC.
  run_case('CA', 2025,
           list(agi = 9825, ei1 = 9825, n_dep = 2, n_dep_eitc = 2,
                dep_age1 = 7, dep_age2 = 8),
           expect = list(st_exempt_credit = 153 + 2 * 475,
                         st_earned_credit = 3339, liab_st_iit = -3339),
           label = 'CA-1 exemption credits and independent CalEITC')

  # CA-2: historical scalar parameters use the 2018 Form 540 amounts, not
  # a carry-forward from 2017.
  run_case('CA', 2018, list(agi = 0, n_dep = 1),
           expect = list(st_std_ded = 4401, st_exempt_credit = 118 + 367),
           label = 'CA-2 2018 standard deduction and exemption credits')

  # CA-3: Schedule CA subtracts federally taxable Social Security and state
  # income-tax refunds from the federal AGI starting point.
  run_case('CA', 2025, list(agi = 2000, txbl_ss = 1200, state_ref = 500),
           expect = list(st_subtractions = 1700, st_agi = 300),
           label = 'CA-3 Social Security and state-refund subtractions')

  # CA-4: Above the one-child $6,998 safe harbor, Form 3514 requires both
  # the earned-income ($2,016) and AGI ($1,162) lookups, using the lower one.
  run_case('CA', 2025,
           list(agi = 10000, ei1 = 7000, n_dep = 1, n_dep_eitc = 1,
                dep_age1 = 8),
           expect = list(st_earned_credit = 1162),
           label = 'CA-4 CalEITC federal-AGI second lookup')

  # CA-5: YCTC is a $1,189 per-return credit for a CalEITC claimant with a
  # qualifying child under six. At $30,000 earnings the linear worksheet
  # reduction gives $629.9675, which Form 3514 rounds to $630.
  run_case('CA', 2025,
           list(agi = 30000, ei1 = 30000, n_dep = 1, n_dep_eitc = 1,
                dep_age1 = 3),
           expect = list(st_yctc = 630),
           label = 'CA-5 YCTC annual phaseout')

  # CA-6: Beginning in 2022, a claimant with zero/negative earned income can
  # receive YCTC when the FTB wage and current-year-loss gates are satisfied.
  run_case('CA', 2022,
           list(agi = 0, n_dep = 1, n_dep_eitc = 1, dep_age1 = 3),
           expect = list(st_earned_credit = 0, st_yctc = 1083,
                         liab_st_iit = -1083),
           label = 'CA-6 YCTC zero-income expansion')
  # CA-6b: the same claimant as Tax-Data supplies it -- zero EITC children,
  # since the federal credit needs earnings. The young dependent itself
  # qualifies (PolicyEngine 2025 record 338706: $1,189)
  run_case('CA', 2025,
           list(agi = 214, filing_status = 2, age2 = 40, n_dep = 2,
                n_dep_eitc = 0, dep_age1 = 5, dep_age2 = 12),
           expect = list(st_yctc = 1189, liab_st_iit = -1189),
           label = 'CA-6b YCTC zero-income path without an EITC child count')

  # CA-7: the state aggregate path must retain the table attribute and pass
  # the selected schedule into the per-state calculator.
  ca_law = law %>% filter(state == 'CA')
  attr(ca_law, 'credit_tables') = credit_tables
  ca_unit = st_test_unit(list(
    id = 1, year = 2025, agi = 9825, ei1 = 9825, n_dep = 2,
    n_dep_eitc = 2, dep_age1 = 7, dep_age2 = 8
  ))
  # CA's conformity group 2 is ready (S44) and references the enacted
  # federal baseline, so under baseline law its reference context IS the
  # scenario context: hand the unit in as the group-2 context, as run.R
  # would after build_state_reference_contexts()
  ca_total = get_state_totals(
    tax_units_calc = ca_unit,
    state_tax_law = ca_law,
    state_weights = tibble(id = 1, state = 'CA', weight = 1),
    yr = 2025,
    state_tax_contexts = list('2' = ca_unit)
  )
  stopifnot(
    'CA-7 aggregate table integration failed' =
      ca_total %>%
      filter(variable == 'st_earned_credit') %>%
      pull(value) == 3339
  )

  # CA-8: a dependent with $3,000 of earned income receives the smaller of
  # the regular $5,706 deduction and max($1,350, $3,000 + $450) = $3,450.
  run_case('CA', 2025, list(agi = 10000, dep_status = 1, ei1 = 3000),
           expect = list(st_std_ded = 3450, st_txbl_inc = 6550),
           label = 'CA-8 dependent standard deduction worksheet')

  # CA-8b: a dependent of another taxpayer is ineligible for the refundable
  # CalEITC (and hence YCTC), mirroring the federal EITC. Pre-fix this filer
  # wrongly received a childless CalEITC and a negative (refund) liability;
  # post-fix they owe the ordinary tax on $6,550 taxable income (1% = $65.50)
  # with no refundable credit.
  run_case('CA', 2025, list(agi = 10000, dep_status = 1, ei1 = 3000),
           expect = list(st_earned_credit = 0, st_yctc = 0,
                         liab_st_individual_net = 65.5),
           label = 'CA-8b dependent filer excluded from CalEITC')

  # CA-8c: a married-filing-separately filer WITHOUT a qualifying child is
  # barred from the refundable CalEITC in every year: the separated-spouse
  # rule (FTB 3514, TY2021+) requires a qualifying child.
  run_case('CA', 2025, list(filing_status = 3, agi = 10000, ei1 = 3000),
           expect = list(st_earned_credit = 0),
           label = 'CA-8c childless MFS filer barred from CalEITC')

  # CA-8d: from TY2021 a separate filer WITH a qualifying child qualifies
  # under the separated-spouse rule (living apart assumed). The FTB 3514
  # table does not vary by filing status, so the credit equals CA-4's
  # single-filer amount on the same income: $1,162.
  run_case('CA', 2025,
           list(filing_status = 3, agi = 10000, ei1 = 7000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 8),
           expect = list(st_earned_credit = 1162),
           label = 'CA-8d MFS filer with a qualifying child, TY2025')

  # CA-8e: through TY2020 FTB 3514 bars separate filers outright ("Is your
  # filing status married filing separately? Yes, stop here"), child or not.
  run_case('CA', 2020,
           list(filing_status = 3, agi = 10000, ei1 = 7000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 8),
           expect = list(st_earned_credit = 0),
           label = 'CA-8e MFS filer barred from CalEITC, TY2020')

  # CA-9: the Schedule CA limitation protects $20,000 medical, $10,000
  # investment interest, and $5,000 casualty deductions. The reduction is
  # the lesser of 80% of $160,000 unprotected deductions and 6% of the
  # $47,797 excess over the $252,203 single threshold: $2,867.82.
  run_case('CA', 2025,
           list(agi = 300000, med_item_ded = 20000,
                inv_int_item_ded = 10000, casualty_item_ded = 5000,
                mort_int_item_ded = 100000, char_item_ded = 50000,
                salt_prop = 10000),
           expect = list(st_item_ded = 195000 - 0.06 * (300000 - 252203)),
           label = 'CA-9 protected itemized deduction limitation')

  # CA-10: Form 540 line 62 applies 1% to taxable income over $1 million,
  # after the regular $5,706 standard deduction. The threshold itself owes no
  # surcharge; this return has $1,004,294 of taxable income and owes $42.94.
  run_case('CA', 2025, list(agi = 1010000),
           expect = list(st_taxable_income_surtax = 42.94),
           label = 'CA-10 Behavioral Health Services Tax')

  # CA-11: California's itemization election is independent of the federal
  # one, so a federal standard-deduction taker itemizes for CA from the
  # as-if-itemizing amounts (production shape: as-claimed components zeroed
  # by do_taxes.R, _potential preserved). 2023 MFJ, AGI 500,000: base
  # 8,000 mortgage + 4,000 charity + 6,000 uncapped property tax = 18,000;
  # limitation = lesser of 6% x (500,000 - 474,075) = 1,555.50 and 80% x
  # 18,000 -> itemized 16,444.50 beats the 10,726 standard deduction.
  # Schedule Y tax on 483,555.50 = 38,276.3615; exemption credits 2 x 144
  # phase out by $6 x ceil(25,925/2,500) = 66 each -> 156.
  run_case('CA', 2023,
           list(agi = 500000, filing_status = 2, itemizing = 0,
                mort_int_item_ded_potential = 8000,
                char_item_ded_potential = 4000, salt_prop = 6000),
           expect = list(st_item_ded = 16444.50, st_txbl_inc = 483555.50,
                         liab_st_iit = 38120.36),
           label = 'CA-11 state-only itemization for a federal std-taker')

  # CA-12: unemployment compensation is not taxable in California (Schedule
  # CA Section B line 7 subtraction; R&TC does not conform to IRC 85).
  # 2019 single, AGI 30,000 including 4,000 UI: CA AGI 26,000, standard
  # deduction 4,537, Schedule X tax on 21,463 = 352.77, exemption credit 122.
  run_case('CA', 2019,
           list(agi = 30000, ui = 4000),
           expect = list(st_agi = 26000, st_txbl_inc = 21463,
                         liab_st_iit = 230.77),
           label = 'CA-12 unemployment compensation subtraction')

  # CA-13: fractional income at a table-bin edge. FTB 3514 amounts are
  # entered in whole dollars, so 18,350.63 rounds to 18,351 and lands in
  # the childless 18,351-18,400 bin ($90); the unrounded value falls in the
  # one-dollar crack between bins and wrongly returned zero (2026-08-15).
  run_case('CA', 2019,
           list(agi = 18350.63, wages1 = 18350.63, ei1 = 18350.63),
           expect = list(st_earned_credit = 90),
           label = 'CA-13 CalEITC table lookup rounds income to the bin')

  # CA-14: California does not conform to IRC 223, so the federal HSA
  # deduction is reversed on Schedule CA (column C addition). 2019 single,
  # AGI 50,000 + 3,000 HSA: CA AGI 53,000, std 4,537, Schedule X tax on
  # 48,463 = 1,797.03, exemption credit 122.
  run_case('CA', 2019,
           list(agi = 50000, hsa_contr = 3000),
           expect = list(st_agi = 53000, liab_st_iit = 1675.03),
           label = 'CA-14 HSA deduction added back')

  # CA-15: US-obligation interest is exempt (31 U.S.C. 3124); the model
  # subtracts US_OBLIGATION_INT_SHARE (0.15) of taxable interest. 2019
  # single, AGI 50,000 including 10,000 taxable interest: subtraction
  # 1,500, CA AGI 48,500, Schedule X tax on 43,963 = 1,472.83, credit 122.
  run_case('CA', 2019,
           list(agi = 50000, txbl_int = 10000),
           expect = list(st_agi = 48500, liab_st_iit = 1350.83),
           label = 'CA-15 US-obligation interest share subtracted')

  # CA-16: FTB 3514 Worksheet 1 bars the CalEITC when investment income
  # exceeds the year ceiling ($3,828 in 2019). One-child filer, earned
  # 10,000, ordinary dividends 4,000: credit denied.
  run_case('CA', 2019,
           list(agi = 14000, wages1 = 10000, ei1 = 10000, n_dep = 1,
                n_dep_eitc = 1, div_ord = 4000),
           expect = list(st_earned_credit = 0),
           label = 'CA-16 CalEITC investment-income ceiling')

  # CA-17: FTB 3506 child/dependent care credit: 43% of the federal CDCTC
  # in the $40,001-70,000 federal-AGI tier, nonrefundable. 2023 single,
  # AGI 67,868: the FTB 3506 base .20 x 3,000 = 600, x 43% = 258. Schedule X tax on
  # 62,505 (std 5,363) = 2,541.80, less exemption credits (144 personal +
  # 446 dependent) and the 258 care credit.
  run_case('CA', 2023,
           list(agi = 67868, wages1 = 67868, ei1 = 67868, n_dep = 1, dep_age1 = 6,
                care_exp = 5000,
                cdctc_nonref = 600),
           expect = list(st_cdctc = 258, liab_st_iit = 1693.80),
           label = 'CA-17 CDCTC 43% tier, nonrefundable')

  # CA-17d: FTB 3506 builds its own base, so a family with no federal tax
  # still gets the credit. 2023 single, one child aged 6, wages = AGI =
  # 20,000, expenses 3,000, no federal credit claimed: .32 x 3,000 = 960
  # (19,000-21,000 band), x 50% = 480
  run_case('CA', 2023,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                dep_age1 = 6, care_exp = 3000, cdctc_nonref = 0),
           expect = list(st_cdctc = 480),
           label = 'CA-17d CDCTC with no federal tax')
  # CA-17e: CA did not conform to ARPA in TY2021 (FTB 3506 instructions).
  # AGI 30,000, expenses 8,000, ARPA federal credit 4,000: the pre-ARPA base
  # .27 x 3,000 = 810, x 50% = 405
  run_case('CA', 2021,
           list(agi = 30000, wages1 = 30000, ei1 = 30000, n_dep = 1,
                dep_age1 = 6, care_exp = 8000, cdctc_ref = 4000),
           expect = list(st_cdctc = 405),
           label = 'CA-17e CDCTC pre-ARPA in TY2021')

  # CA-17b: tier edges -- 34% through exactly $100,000 of federal AGI,
  # zero above.
  run_case('CA', 2023,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, n_dep = 1, dep_age1 = 6,
                care_exp = 5000,
                cdctc_nonref = 600),
           expect = list(st_cdctc = 204),
           label = 'CA-17b CDCTC 34% tier upper edge')
  run_case('CA', 2023,
           list(agi = 100001, wages1 = 100001, ei1 = 100001, n_dep = 1, dep_age1 = 6,
                care_exp = 5000,
                cdctc_nonref = 600),
           expect = list(st_cdctc = 0),
           label = 'CA-17c CDCTC zero above $100,000')

  #--------------------------------------------------------------------------
  # Narrow and partial-IIT jurisdictions
  #--------------------------------------------------------------------------

  # NH-1: TY2024 single, $4,800 interest/dividends. $2,400 exemption leaves
  # $2,400 x 3% = $72. The broad-IIT component remains zero.
  run_case('NH', 2024, list(txbl_int = 3000, div_ord = 1800),
           expect = list(liab_st_iit = 0, liab_st_narrow_iit = 72,
                         liab_st_individual_net = 72),
           label = 'NH-1 2024 interest/dividends tax')

  # NH-2: age-70 filer gets an additional $1,200 exemption: $1,200 x 3% = $36.
  run_case('NH', 2024, list(txbl_int = 3000, div_ord = 1800, age1 = 70),
           expect = list(liab_st_narrow_iit = 36),
           label = 'NH-2 age exemption')

  # NH-3: full repeal for taxable years beginning in 2025.
  run_case('NH', 2025, list(txbl_int = 3000, div_ord = 1800),
           expect = list(liab_st_narrow_iit = 0, liab_st_individual_net = 0),
           label = 'NH-3 repeal')

  # TN-1: TY2017 single, ($3,000 - $1,250) x 4% = $70.
  run_case('TN', 2017, list(txbl_int = 3000),
           expect = list(liab_st_narrow_iit = 70),
           label = 'TN-1 2017 Hall tax')

  # TN-2: TY2020 MFJ, ($6,000 - $2,500) x 1% = $35.
  run_case('TN', 2020, list(filing_status = 2, txbl_int = 6000),
           expect = list(liab_st_narrow_iit = 35),
           label = 'TN-2 2020 phase-down')

  # TN-2b: for a jointly filed return with one blind spouse, the unavailable
  # ownership split is approximated as one-half of the Hall-tax base.
  run_case('TN', 2020,
           list(filing_status = 2, txbl_int = 6000, blind1 = 1),
           expect = list(liab_st_narrow_iit = 17.5),
           label = 'TN-2b joint blind-spouse allocation proxy')

  # TN-3: age-65 low-income exemption applies to a $36,000 all-source-income
  # proxy. TY2021 onward is fully repealed in any case.
  run_case('TN', 2019, list(age1 = 67, agi = 36000, txbl_int = 3000),
           expect = list(liab_st_narrow_iit = 0),
           label = 'TN-3 age-65 low-income exemption')

  # TN-3b: joint return where only the SECONDARY filer is 65+ and combined
  # income ($50,000) is under the $68,000 joint limit. Either spouse's age
  # qualifies (Hall Income Tax Manual), so the return is fully exempt. Under
  # the pre-fix single-filer age test this wrongly owed (6,000-2,500) x 2%.
  run_case('TN', 2019,
           list(filing_status = 2, age1 = 60, age2 = 67, agi = 50000,
                txbl_int = 6000),
           expect = list(liab_st_narrow_iit = 0),
           label = 'TN-3b joint age-65 exemption via secondary filer')

  # TN-3c: same joint return but combined income ($70,000) exceeds the
  # $68,000 joint limit, so the age-65 exemption does NOT apply and the Hall
  # tax is owed: (6,000 - 2,500) x 2% = $70. Confirms the income test binds
  # on the secondary-filer path.
  run_case('TN', 2019,
           list(filing_status = 2, age1 = 60, age2 = 67, agi = 70000,
                txbl_int = 6000),
           expect = list(liab_st_narrow_iit = 70),
           label = 'TN-3c joint age-65 exemption denied above income limit')

  # TN-3d: joint return with a 100-year-old secondary filer (age-100
  # exemption begins TY2018). Income is above the age-65 limit, isolating the
  # age-100 rule. Either spouse at 100+ exempts the return; pre-fix this
  # tested only the primary filer and wrongly owed (6,000-2,500) x 3%.
  run_case('TN', 2018,
           list(filing_status = 2, age1 = 50, age2 = 100, agi = 200000,
                txbl_int = 6000),
           expect = list(liab_st_narrow_iit = 0),
           label = 'TN-3d joint age-100 exemption via secondary filer')

  run_case('TN', 2021, list(txbl_int = 3000),
           expect = list(liab_st_narrow_iit = 0),
           label = 'TN-4 repeal')

  # WA-1: TY2024, $400,000 long-term gains less $270,000 deduction leaves
  # $130,000 x 7% = $9,100.
  run_case('WA', 2024, list(kg_lt = 400000),
           expect = list(liab_st_iit = 0, liab_st_ltcg_excise = 9100,
                         liab_st_individual_net = 9100),
           label = 'WA-1 capital gains excise')

  # WA-2: TY2025 base tax is $1,222,000 x 7%; surcharge is $222,000 x 2.9%.
  run_case('WA', 2025, list(kg_lt = 1500000),
           expect = list(liab_st_ltcg_excise = 91978),
           label = 'WA-2 2025 capital gains surcharge')

  # WA-3: TY2022, one-child WFTC maximum is $600. At income $40,000, the
  # reduction is ($40,000 - $38,492) x 12% = $180.96, so the rounded refund
  # is $419 and net fiscal liability is -$419.
  run_case('WA', 2022,
           list(agi = 40000, ei1 = 40000, n_dep_eitc = 1),
           expect = list(st_refund_wftc = 419, liab_st_individual_net = -419),
           label = 'WA-3 WFTC phaseout')

  # WA-4: TY2025 childless filer: $335 - ($396 x $335 / $2,500) = $281.94,
  # rounded to $282. A claimant over age 64 is not eligible without a child.
  run_case('WA', 2025, list(agi = 17000, ei1 = 17000),
           expect = list(st_refund_wftc = 282),
           label = 'WA-4 childless WFTC')
  run_case('WA', 2025, list(agi = 17000, ei1 = 17000, age1 = 65),
           expect = list(st_refund_wftc = 0),
           label = 'WA-5 childless age limit')

  #--------------------------------------------------------------------------
  # North Dakota (Form ND-1) -- federal-taxable-income start, graduated rates
  #--------------------------------------------------------------------------

  # ND-1: TY2020 single, ND taxable income $50,000. Pre-reform 5-bracket
  # schedule: 1.10% x 40,125 + 2.04% x (50,000 - 40,125) = 441.375 + 201.45.
  run_case('ND', 2020, list(agi = 50000, txbl_inc = 50000),
           expect = list(st_agi = 50000, liab_st_iit = 642.825),
           label = 'ND-1 2020 single pre-reform schedule')

  # ND-2: TY2023 single, $100,000. HB1158 three-tier: 0% to 44,725, then
  # 1.95% x (100,000 - 44,725) = 1,077.8625. Tests the zero-tax bottom bracket.
  run_case('ND', 2023, list(agi = 100000, txbl_inc = 100000),
           expect = list(liab_st_iit = 1077.8625),
           label = 'ND-2 2023 single HB1158 three-tier')

  # ND-3: TY2023 single with $10,000 net long-term gain. 40% exclusion drops
  # the base to 96,000: 1.95% x (96,000 - 44,725) = 999.8625.
  run_case('ND', 2023, list(agi = 100000, txbl_inc = 100000, kg_lt = 10000),
           expect = list(st_agi = 96000, liab_st_iit = 999.8625),
           label = 'ND-3 40% net long-term capital gain exclusion')

  # ND-4: TY2024 single with $5,000 qualified dividends. 40% exclusion drops
  # the base to 58,000: 1.95% x (58,000 - 47,150) = 211.575.
  run_case('ND', 2024, list(agi = 60000, txbl_inc = 60000, div_pref = 5000),
           expect = list(st_agi = 58000, liab_st_iit = 211.575),
           label = 'ND-4 40% qualified dividend exclusion')

  # ND-5: TY2019 age-40 single with $3,000 taxable SS and federal AGI $45,000
  # (<= $50,000 cap): the SS exemption applies at ANY age, base 42,000.
  # 1.10% x 39,450 + 2.04% x (42,000 - 39,450) = 433.95 + 52.02.
  run_case('ND', 2019,
           list(agi = 45000, txbl_inc = 45000, txbl_ss = 3000, age1 = 40),
           expect = list(st_agi = 42000, liab_st_iit = 485.97),
           label = 'ND-5 all-ages AGI-capped SS exemption (2019)')

  # ND-5b: same filer with AGI $60,000 (> cap): no SS subtraction, base 45,000.
  run_case('ND', 2019,
           list(agi = 60000, txbl_inc = 45000, txbl_ss = 3000, age1 = 40),
           expect = list(st_agi = 45000, liab_st_iit = 547.17),
           label = 'ND-5b SS exemption denied above AGI cap')

  # ND-6: TY2020 MFS uses its own schedule (not single/2). $50,000:
  # 1.10% x 33,525 + 2.04% x (50,000 - 33,525) = 368.775 + 336.09.
  run_case('ND', 2020, list(filing_status = 3, agi = 50000, txbl_inc = 50000),
           expect = list(liab_st_iit = 704.865),
           label = 'ND-6 2020 MFS distinct schedule')

  # ND-7: TY2020 MFJ, $100,000: 1.10% x 67,050 + 2.04% x (100,000 - 67,050)
  # = 737.55 + 672.18.
  run_case('ND', 2020, list(filing_status = 2, agi = 100000, txbl_inc = 100000),
           expect = list(liab_st_iit = 1409.73),
           label = 'ND-7 2020 MFJ schedule')

  # ND-8: HB 1515 resident tax relief credit ($350/taxpayer, TY2021-22
  # only). Single, taxable 60,000: 1.10% x 40,525 + 2.04% x 19,475 =
  # 843.06 - 350 = 493.06. Nonrefundable: at taxable 17,450 the 191.95
  # of tax floors at zero. Absent in 2020 and 2023 (ND-7 pins 2020)
  run_case('ND', 2021, list(agi = 60000, txbl_inc = 60000),
           expect = list(st_exempt_credit = 350,
                         liab_st_iit = 0.011 * 40525 + 0.0204 * 19475 - 350),
           label = 'ND-8 2021 relief credit')
  run_case('ND', 2022, list(agi = 20000, txbl_inc = 17450),
           expect = list(liab_st_iit = 0),
           label = 'ND-8b relief credit nonrefundable floor')

  # ND-9: marriage penalty credit (N.D.C.C. 57-38-01.28, Form ND-1 line 22),
  # TY2019 worksheet. Encoded on the generic mc_* family (same mechanism as
  # MN Schedule M1MA). Gates: ND taxable income over 66,006 and the lesser
  # qualified income over 38,756; line 5 allowance 12,200; maximum 195.
  #
  # Below the cap. ei 60,000/45,000, ND taxable income 100,000:
  #   line 6  45,000 - 12,200                                     = 32,800
  #   line 7  single tax on 32,800: 1.10% x 32,800                 = 360.80
  #   line 8  100,000 - 32,800                                     = 67,200
  #   line 9  1.10% x 39,450 + 2.04% x 27,750                     = 1,000.05
  #   line 10 MFJ tax: 1.10% x 65,900 + 2.04% x 34,100            = 1,420.54
  #   line 12 1,420.54 - 1,360.85                                  =   59.69
  # Credit is under the 195 maximum, so liability collapses to lines 7 + 9.
  run_case('ND', 2019,
           list(filing_status = 2, agi = 100000, txbl_inc = 100000,
                ei1 = 60000, ei2 = 45000),
           expect = list(st_marriage_credit = 59.69,
                         liab_st_iit = 1360.85),
           label = 'ND-9 2019 marriage penalty credit below the cap')

  # ND-9c: qualified income includes taxable pensions/IRAs and Social
  # Security (ND-1 instructions), split evenly between the spouses because
  # whose they are is unobserved. Wages 15,000 (one spouse) + pensions 90,000:
  # spouse incomes 60,000 / 45,000, the same as ND-9 -> 59.69
  run_case('ND', 2019,
           list(filing_status = 2, agi = 105000, txbl_inc = 100000,
                ei1 = 15000, wages1 = 15000, txbl_pens_dist = 90000),
           expect = list(st_marriage_credit = 59.69),
           label = 'ND-9c marriage credit with pensions split')
  # ND-9d: Social Security the state subtracts (ND-1 line 15; all of it
  # from TY2021) is not qualified income: one earner plus Social Security
  # leaves the other spouse with nothing -> no credit
  run_case('ND', 2022,
           list(filing_status = 2, agi = 90000, txbl_inc = 70000,
                ei1 = 60000, wages1 = 60000, gross_ss = 35000,
                txbl_ss = 29750),
           expect = list(st_marriage_credit = 0),
           label = 'ND-9d Social Security netted out of qualified income')

  # ND-9b: at the cap. ei 200,000/200,000, ND taxable income 400,000:
  #   line 6  187,800; line 7  = 3,672.58
  #   line 8  212,200; line 9  = 4,274.375
  #   line 10 = 8,676.945; line 12 = 729.99 -> capped at 195
  run_case('ND', 2019,
           list(filing_status = 2, agi = 400000, txbl_inc = 400000,
                ei1 = 200000, ei2 = 200000),
           expect = list(st_marriage_credit = 195,
                         liab_st_iit = 8676.945 - 195),
           label = 'ND-9b 2019 marriage penalty credit at the maximum')

  # ND-9c: a ONE-earner couple gets nothing -- the lesser qualified income of
  # zero fails the line 5 gate. This is the case that makes the credit a
  # marriage-PENALTY credit rather than a joint-filer rebate.
  run_case('ND', 2019,
           list(filing_status = 2, agi = 100000, txbl_inc = 100000,
                ei1 = 100000, ei2 = 0),
           expect = list(st_marriage_credit = 0, liab_st_iit = 1420.54),
           label = 'ND-9c 2019 one-earner couple declines')

  # ND-9d: the line 2 gate in isolation -- two equal earners clear the lesser
  # income gate (40,000 > 38,756) but ND taxable income of 60,000 is below
  # 66,006, so no credit. 1.10% x 60,000.
  run_case('ND', 2019,
           list(filing_status = 2, agi = 60000, txbl_inc = 60000,
                ei1 = 40000, ei2 = 40000),
           expect = list(st_marriage_credit = 0, liab_st_iit = 660),
           label = 'ND-9d 2019 below the taxable-income gate')

  # ND-9e: single filers never qualify (the worksheet stops at line 1).
  run_case('ND', 2019, list(agi = 100000, txbl_inc = 100000, ei1 = 100000),
           expect = list(st_marriage_credit = 0),
           label = 'ND-9e 2019 single filer ineligible')

  # ND-10 (2026-12-26): TY2026 schedules (Form ND-1ES). Single, taxable
  # 100,000: 1.95% x 50,425 = 983.29
  run_case('ND', 2026, list(agi = 116100, txbl_inc = 100000),
           expect = list(liab_st_iit = 983.29),
           label = 'ND-10a TY2026 single schedule')
  # Marriage credit, two 90,000 earners, joint taxable 180,000: joint tax
  # 1.95% x 97,200 = 1,895.40; single tax on 73,900 and 106,100 = 1,576.58;
  # credit 318.83, under the derived 319 maximum
  run_case('ND', 2026,
           list(filing_status = 2, agi = 212200, txbl_inc = 180000,
                ei1 = 90000, ei2 = 90000),
           expect = list(st_marriage_credit = 318.83, liab_st_iit = 1576.58),
           label = 'ND-10b TY2026 marriage penalty credit')

  #--------------------------------------------------------------------------
  # South Carolina (SC1040) -- federal-taxable-income start, one schedule for
  # all filing statuses
  #--------------------------------------------------------------------------

  # SC-1: TY2021 pre-reform six-bracket schedule, taxable income $50,000.
  # 3/4/5/6% on each $3,110 band + 7% x (50,000 - 15,550) = 559.80 + 2,411.50.
  run_case('SC', 2021, list(agi = 50000, txbl_inc = 50000),
           expect = list(liab_st_iit = 2971.3),
           label = 'SC-1 2021 pre-reform six-bracket schedule')

  # SC-2: TY2024 reform three-bracket, $60,000. 3% x (17,350 - 3,460) + 6.2% x
  # (60,000 - 17,350) = 6.2% x 60,000 - 659 (exact published constant) = 3,061.
  run_case('SC', 2024, list(agi = 60000, txbl_inc = 60000),
           expect = list(liab_st_iit = 3061.0),
           label = 'SC-2 2024 reform schedule (exact constant C)')

  # SC-3: TY2024 with $20,000 net long-term gain, 44% deduction -> base 51,200:
  # 6.2% x 51,200 - 659 = 2,515.40.
  run_case('SC', 2024, list(agi = 60000, txbl_inc = 60000, kg_lt = 20000),
           expect = list(st_agi = 51200, liab_st_iit = 2515.4),
           label = 'SC-3 44% net capital gain deduction')

  # SC-4: SS fully exempt. TY2024, $40,000 base incl. $10,000 taxable SS,
  # filer 67: SS subtraction 10,000 + age-65 deduction 15,000 (no
  # retirement deduction claimed, so no (A) offset) -> base 15,000, now in
  # the 3% middle bracket: 3% x (15,000 - 3,460) = 346.20. (Updated
  # 2026-08-11 when the 12-6-1170(B) aged deduction was encoded; the SS
  # subtraction itself is unchanged)
  run_case('SC', 2024,
           list(agi = 40000, txbl_inc = 40000, txbl_ss = 10000, age1 = 67),
           expect = list(st_agi = 15000, liab_st_iit = 346.20),
           label = 'SC-4 full Social Security exemption')

  # SC-5: retirement-income deduction. Age 67: $8,000 pension fully
  # deducted under the $10,000 (A) cap, plus the aged deduction (B) =
  # 15,000 - 8,000 = 7,000 -> base 25,000: 6.2% x 25,000 - 659 = 891.
  # (Updated 2026-08-11 with the 12-6-1170(B) encoding)
  run_case('SC', 2024,
           list(agi = 40000, txbl_inc = 40000, txbl_pens_dist = 8000, age1 = 67),
           expect = list(st_agi = 25000, liab_st_iit = 891.0),
           label = 'SC-5 age-65 retirement deduction ($10k cap)')

  # SC-5b: under-65 filer gets only the $3,000 retirement cap -> base 37,000.
  run_case('SC', 2024,
           list(agi = 40000, txbl_inc = 40000, txbl_pens_dist = 8000, age1 = 50),
           expect = list(st_agi = 37000),
           label = 'SC-5b under-65 retirement deduction ($3k cap)')

  # SC-6: nonrefundable SC EITC at 125% of the $1,000 federal EITC (TY2023).
  # Tax before credits on $60,000 = 6.4% x 60,000 - 670 = 3,170; less $1,250.
  run_case('SC', 2023, list(agi = 60000, txbl_inc = 60000, eitc = 1000),
           expect = list(st_eitc = 1250, liab_st_iit = 1920.0),
           label = 'SC-6 nonrefundable SC EITC (125% of federal)')

  # SC-8: age-65 deduction (12-6-1170(B)): single 70, wages 20,000 +
  # pension 20,000, federal taxable 26,150. Retirement deduction (A) =
  # min(20,000, 10,000 cap); aged deduction (B) = 15,000 - 10,000 = 5,000;
  # SC income 26,150 - 15,000 = 11,150. TAXSIM within $3.20 on this case
  run_case('SC', 2019,
           list(age1 = 70, agi = 40000, txbl_inc = 26150, wages1 = 20000,
                ei1 = 20000, txbl_pens_dist = 20000),
           expect = list(st_agi = 11150),
           label = 'SC-8 age-65 deduction net of retirement deduction')

  # SC-9: both-65+ couple: pensions 40,000, (A) = 2 x 10,000; (B) =
  # 2 x 15,000 - 20,000 = 10,000 -> subtractions 30,000
  run_case('SC', 2019,
           list(filing_status = 2, age1 = 70, age2 = 70, agi = 60000,
                txbl_inc = 50000, txbl_pens_dist = 40000),
           expect = list(st_agi = 20000),
           label = 'SC-9 joint age-65 deductions with (A) offset')

  # SC-10: Two Wage Earner Credit (12-6-3330, Act 266 phase-in): 2019 cap
  # 36,667 -> credit 0.7% x 36,667 = 256.67 (lower earner 40,000 exceeds
  # the cap). TAXSIM produces exactly this value
  run_case('SC', 2019,
           list(filing_status = 2, age2 = 40, agi = 100000,
                txbl_inc = 75600, wages1 = 60000, wages2 = 40000,
                ei1 = 60000, ei2 = 40000),
           expect = list(st_twoearner_credit = 256.67),
           label = 'SC-10 two wage earner credit at the 2019 cap')

  # SC-11: TWEC below the cap: 2024 lower earner 20,000 -> 0.7% x 20,000
  run_case('SC', 2024,
           list(filing_status = 2, age2 = 40, agi = 80000,
                txbl_inc = 50000, wages1 = 60000, wages2 = 20000,
                ei1 = 60000, ei2 = 20000),
           expect = list(st_twoearner_credit = 140),
           label = 'SC-11 two wage earner credit below the cap')
  # SC-12 (2026-10-21): line t -- a dependent under 6 on December 31 adds a
  # second dependent amount. TY2023 joint, dependents aged 3 and 8:
  # 2 x 4,610 + 4,610 = 13,830
  run_case('SC', 2023,
           list(filing_status = 2, age1 = 35, age2 = 35, agi = 80000,
                txbl_inc = 52300, n_dep = 2, dep_age1 = 3, dep_age2 = 8),
           expect = list(st_exempt = 13830),
           label = 'SC-12 under-6 dependent deduction (line t)')
  # SC-13: TY2025 OBBBA nonconformity (line e). Single federal non-itemizer
  # with the $15,750 standard deduction and a $5,000 federal tips deduction:
  # add back 750 + 5,000 = 5,750; none of it in TY2024
  run_case('SC', 2025,
           list(agi = 60000, txbl_inc = 39250, std_ded = 15750,
                tip_ded = 5000),
           expect = list(st_additions = 5750),
           label = 'SC-13 TY2025 OBBBA deductions added back')
  run_case('SC', 2024,
           list(agi = 60000, txbl_inc = 40400, std_ded = 14600,
                tip_ded = 5000),
           expect = list(st_additions = 0),
           label = 'SC-13b no OBBBA add-back before TY2025')
  # SC-14 (2026-10-21): child and dependent care credit, 7% of capped
  # federal expenses. Joint, two children under 13, $8,000 of care, both
  # earning: 7% x 6,000 = 420. One child with $2,000: 140. Separate filers: 0
  run_case('SC', 2023,
           list(filing_status = 2, age1 = 35, age2 = 35, agi = 90000,
                txbl_inc = 62300, wages1 = 50000, wages2 = 40000,
                ei1 = 50000, ei2 = 40000, n_dep = 2, dep_age1 = 4,
                dep_age2 = 9, care_exp = 8000),
           expect = list(st_care_credit = 420),
           label = 'SC-14a care credit $420 cap for two children')
  run_case('SC', 2023,
           list(agi = 50000, txbl_inc = 36150, filing_status = 4,
                wages1 = 50000, ei1 = 50000, n_dep = 1, dep_age1 = 6,
                care_exp = 2000),
           expect = list(st_care_credit = 140),
           label = 'SC-14b care credit 7% of expenses')
  run_case('SC', 2023,
           list(agi = 50000, txbl_inc = 36150, filing_status = 3,
                wages1 = 50000, ei1 = 50000, n_dep = 1, dep_age1 = 6,
                care_exp = 2000),
           expect = list(st_care_credit = 0),
           label = 'SC-14c no care credit for separate filers')
  # SC-15 (2026-12-26): TY2026 Act 110. Federal-AGI start, Income Adjusted
  # Deduction, 1.99% / 5.21%. Single, AGI 60,000: 15,000 - 3/11 x 20,000 =
  # 9,545.45; taxable 50,454.55 -> 597 + 5.21% x 20,454.55 = 1,662.68. (The
  # statute rounds the reduction to 5,450, giving 1,662.45.) The federal
  # deductions no longer matter, so nothing is added back
  run_case('SC', 2026,
           list(agi = 60000, txbl_inc = 38900, std_ded = 16100, tip_ded = 5000),
           expect = list(st_additions = 0, st_std_ded = 9545.45,
                         st_txbl_inc = 50454.55, liab_st_iit = 1662.68),
           label = 'SC-15 TY2026 federal-AGI start and income adjusted deduction')
  # SC-15b: the deduction phases out on FEDERAL AGI, Social Security included.
  # Joint, AGI 90,000 with 10,000 of taxable benefits, one child aged 3:
  # deduction 30,000 - 3/11 x 10,000 = 27,272.73; exemptions 2 x 5,040;
  # taxable 80,000 - 27,272.73 - 10,080 = 42,647.27 -> 1,255.92
  run_case('SC', 2026,
           list(filing_status = 2, age2 = 40, agi = 90000, txbl_ss = 10000,
                gross_ss = 12000, n_dep = 1, dep_age1 = 3),
           expect = list(st_agi = 80000, st_std_ded = 27272.73,
                         st_exempt = 10080, liab_st_iit = 1255.92),
           label = 'SC-15b TY2026 deduction reads federal AGI')
  # SC-16: TY2026 EITC cap. Head of household, AGI 45,000, one child aged 8,
  # federal credit 1,000: taxable 45,000 - 22,500 - 5,040 = 17,460 -> 347.45
  # of tax, less min(1,250, 200)
  run_case('SC', 2026,
           list(filing_status = 4, agi = 45000, wages1 = 45000, ei1 = 45000,
                n_dep = 1, dep_age1 = 8, eitc = 1000),
           expect = list(st_eitc = 200, liab_st_iit = 147.45),
           label = 'SC-16 TY2026 $200 EITC cap')

  #--------------------------------------------------------------------------
  # Connecticut (CT-1040) -- federal-AGI start, graduated rates with stepped
  # Table C add-back / Table D recapture, Table A exemption phase-out,
  # Table E percentage-of-tax credit (all keyed to CT AGI)
  #--------------------------------------------------------------------------

  # CT-1: 2024 single, AGI 40,000. Exemption 15,000 - 10 x 1,000 = 5,000
  # (Table A band (39,000, 40,000]); TI 35,000. Tax = 2% x 10,000 + 4.5% x
  # 25,000 = 1,325. No add-back/recapture (< 56,500). Table E: 40,000 in
  # (33,300, 60,000] -> 10% -> 132.50. Liab = 1,325 - 132.50
  run_case('CT', 2024, list(agi = 40000),
           expect = list(st_agi = 40000, st_exempt = 5000,
                         st_txbl_inc = 35000, st_tax_pre_credit = 1325,
                         st_pct_credit = 132.5, liab_st_iit = 1192.5),
           label = 'CT-1 2024 exemption phase-out + Table E')

  # CT-2: 2025 single, AGI 250,000. Exemption 0; TI 250,000. Schedule:
  # 10,750 + 6.5% x 50,000 = 14,000. Table C: ceil(193,500/5,000) x 25 = 975
  # -> capped 250. Tier 0: ceil(145,000/5,000) x 25 = 725 -> capped 250.
  # Tier 1: ceil(50,000/5,000) x 90 = 900. No Table E above 64,500.
  # Tax = 14,000 + 250 + 250 + 900 = 15,400
  run_case('CT', 2025, list(agi = 250000),
           expect = list(st_exempt = 0, st_tax_pre_credit = 15400,
                         st_pct_credit = 0, liab_st_iit = 15400),
           label = 'CT-2 2025 stepped add-back + two recapture tiers')

  # CT-3: 2017 MFJ, AGI 110,000. Exemption 0 (> 71,000); TI 110,000. Old
  # rates: 600 + 5% x 80,000 + 5.5% x 10,000 = 5,150. Table C: ceil(9,500/
  # 5,000) x 40 = 80 (tier 0 inert pre-2024). No Table E above 100,500
  run_case('CT', 2017, list(agi = 110000, filing_status = 2),
           expect = list(st_tax_pre_credit = 5230, liab_st_iit = 5230),
           label = 'CT-3 2017 rates + Table C add-back')

  # CT-4: 2025 MFJ retirees (68/66), AGI 110,000 = SS 20,000 taxable (30,000
  # gross) + pensions 40,000 + IRA 20,000 + interest 30,000. Above the SS
  # limit: sub = 20,000 - 25% x 30,000 = 12,500. Phase-out factor at
  # 110,000 (MFJ band 110,000-114,999) = 0.55: pension 40,000 x 1.0 + IRA
  # 20,000 x 0.75 = 55,000 x 0.55 = 30,250. US-obligation share of interest
  # (15% x 30,000 = 4,500) also comes out. CT AGI = 62,750; exemption
  # 24,000 - 15 x 1,000 = 9,000; TI 53,750. Tax = 400 + 4.5% x 33,750 =
  # 1,918.75. Table E: 62,750 in (52,000, 96,000] -> 10% -> 191.875.
  # Property tax credit: min(6,000, 300) x 1.0 (62,750 < 70,500) = 300.
  # Liab = 1,918.75 - 191.875 - 300 = 1,426.875
  run_case('CT', 2025,
           list(agi = 110000, filing_status = 2, age1 = 68, age2 = 66,
                gross_ss = 30000, txbl_ss = 20000, txbl_pens_dist = 40000,
                txbl_ira_dist = 20000, txbl_int = 30000, salt_prop = 6000),
           expect = list(st_agi = 62750, st_exempt = 9000,
                         st_tax_pre_credit = 1918.75,
                         liab_st_iit = 1426.875),
           label = 'CT-4 SS cap + pension/IRA phase-out + property tax credit')

  # CT-5: 2023 MFJ, AGI 26,000, 2 kids, federal EITC 6,000. Full exemption
  # 24,000 -> TI 2,000; tax 3% x 2,000 = 60. Table E: 26,000 in (24,000,
  # 30,000] -> 75% -> 45. CT EITC = 40% x 6,000 = 2,400 (refundable; no
  # child bonus until 2025). Liab = (60 - 45) - 2,400 = -2,385
  run_case('CT', 2023,
           list(agi = 26000, filing_status = 2, n_dep = 2, n_dep_eitc = 2,
                dep_age1 = 5, dep_age2 = 8, eitc = 6000),
           expect = list(st_exempt = 24000, st_tax_pre_credit = 60,
                         st_eitc = 2400, liab_st_iit = -2385),
           label = 'CT-5 low-income EITC + 75% Table E')

  # CT-6: 2025 MFS, AGI 60,000. Exemption 0 (> 35,000); single-schedule tax
  # 200 + 4.5% x 40,000 + 5.5% x 10,000 = 2,550. Table C MFS: ceil(9,750/
  # 2,500) x 25 = 100. No Table E above 52,500. Liab = 2,650
  run_case('CT', 2025, list(agi = 60000, filing_status = 3),
           expect = list(st_tax_pre_credit = 2650, liab_st_iit = 2650),
           label = 'CT-6 MFS Table C increments')

  # CT-7: 2025 single, AGI 20,000, 1 kid, federal EITC 3,000. Exemption
  # 15,000 -> TI 5,000; tax 2% x 5,000 = 100. Table E: 20,000 in (19,800,
  # 20,300] -> 60% -> 60. CT EITC = 40% x 3,000 + 250 child bonus = 1,450.
  # Liab = (100 - 60) - 1,450 = -1,410
  run_case('CT', 2025,
           list(agi = 20000, n_dep = 1, n_dep_eitc = 1, dep_age1 = 5,
                eitc = 3000),
           expect = list(st_eitc = 1450, liab_st_iit = -1410),
           label = 'CT-7 2025 EITC child bonus')
  # CT-7b (2026-12-26): the TY2026 $500 child care home credit is refundable and
  # reads optional data, so it is zero without it. Same return as CT-7
  run_case('CT', 2026,
           list(agi = 20000, n_dep = 1, n_dep_eitc = 1, dep_age1 = 5,
                eitc = 3000, child_care_homes_owned = 1),
           expect = list(st_care_home_credit = 500, liab_st_iit = -1910),
           label = 'CT-7b 2026 family child care home credit')
  run_case('CT', 2026,
           list(agi = 20000, n_dep = 1, n_dep_eitc = 1, dep_age1 = 5,
                eitc = 3000),
           expect = list(st_care_home_credit = 0, liab_st_iit = -1410),
           label = 'CT-7c 2026 no credit without the optional input')
  # CT-7d: the IRA subtraction reaches 100% in TY2026. Single, 66, AGI 60,000
  # with 20,000 of IRA distributions -> CT AGI 40,000
  run_case('CT', 2026, list(agi = 60000, age1 = 66, txbl_ira_dist = 20000),
           expect = list(st_agi = 40000),
           label = 'CT-7d 2026 IRA subtraction at 100%')

  # CT-8: fractional CT AGI rounds to whole dollars before the Table E
  # lookup (the booklet's own instruction; adopted with the dense-table
  # migration, review item #7). AGI 19,800.40 rounds to 19,800 -> band
  # (19,300, 19,800] -> 65% (the old continuous-band encoding put
  # 19,800.40 in the 60% band). Exemption 15,000; TI = 4,800.40; tax =
  # 2% x 4,800.40 = 96.008; credit 65% -> liab = 96.008 x 0.35 = 33.6028
  run_case('CT', 2024, list(agi = 19800.40),
           expect = list(st_tax_pre_credit = 96.008,
                         st_pct_credit = 96.008 * 0.65,
                         liab_st_iit = 96.008 * 0.35),
           tol = 0.001, label = 'CT-8 Table E whole-dollar rounding')

  #--------------------------------------------------------------------------
  # Virginia (Form 760)
  #--------------------------------------------------------------------------

  # VA-1: 2024 single, AGI 50,000, federal standard deduction. VAGI 50,000;
  # std 8,500; exemption 930. TI = 40,570. Tax = 720 + 5.75% x 23,570 =
  # 2,075.275
  run_case('VA', 2024, list(agi = 50000),
           expect = list(st_agi = 50000, st_ded = 8500, st_exempt = 930,
                         st_txbl_inc = 40570, liab_st_iit = 2075.275),
           label = 'VA-1 basic single')

  # VA-2: 2024 single, VAGI 11,900 < $11,950 filing threshold -> tax is $0
  # outright (Form 760 Line 9 cliff) and the unit is not a filer
  run_case('VA', 2024, list(agi = 11900),
           expect = list(liab_st_iit = 0, st_filer = 0),
           label = 'VA-2 no-tax cliff')

  # VA-3: 2024 single, AGI 14,000 (above threshold, below the $15,060
  # poverty guideline for family size 1). TI = 14,000 - 8,500 - 930 =
  # 4,570 -> tax 60 + 3% x 1,570 = 107.10. CLI = $300 x 1 exemption
  # (nonrefundable) wipes the tax
  run_case('VA', 2024, list(agi = 14000),
           expect = list(st_cli = 300, liab_st_iit = 0),
           label = 'VA-3 CLI')

  # VA-4: 2024 HoH (files as single in VA), AGI 25,000, 2 deps, federal
  # EITC 6,000. Std 8,500 (single amount); exemptions 3 x 930 = 2,790.
  # TI = 13,710 -> tax 120 + 5% x 8,710 = 555.50. Choice: 20% nonref
  # (benefit 555.50) vs 15% refundable (900) -> refundable 900. CLI (300 x
  # 3 = 900 nonref, family of 3 under the 25,820 guideline) benefit 555.50
  # loses. Liab = 555.50 - 900 = -344.50
  run_case('VA', 2024,
           list(filing_status = 4, agi = 25000, n_dep = 2, dep_age1 = 8,
                dep_age2 = 10, eitc = 6000),
           expect = list(st_ded = 8500, st_eitc = 900, st_cli = 0,
                         liab_st_iit = -344.50),
           label = 'VA-4 refundable EITC option')

  # VA-4b: the refundable 20% ends after TY2029. Same family in 2029 (std
  # 9,300): taxable 12,910 -> 120 + 5% x 7,910 = 515.50, less 1,200. In 2030
  # the credit only offsets tax
  run_case('VA', 2029,
           list(filing_status = 4, agi = 25000, n_dep = 2, dep_age1 = 8,
                dep_age2 = 10, eitc = 6000),
           expect = list(st_eitc = 1200, liab_st_iit = -684.50),
           label = 'VA-4b refundable EITC in TY2029')
  run_case('VA', 2030,
           list(filing_status = 4, agi = 25000, n_dep = 2, dep_age1 = 8,
                dep_age2 = 10, eitc = 6000),
           expect = list(liab_st_iit = 0),
           label = 'VA-4c nonrefundable EITC from TY2030')

  # VA-5: 2022 single, AGI 30,000, 1 dep, federal EITC 1,500. TI = 30,000
  # - 8,000 - 1,860 = 20,140 -> tax 720 + 5.75% x 3,140 = 900.55. Choice:
  # 20% nonref (300) vs 15% refundable (225) -> nonrefundable 300.
  # Liab = 600.55
  run_case('VA', 2022,
           list(agi = 30000, n_dep = 1, dep_age1 = 6, eitc = 1500),
           expect = list(st_eitc = 300, liab_st_iit = 600.55),
           label = 'VA-5 nonrefundable EITC wins')

  # VA-6: 2025 MFJ both 70 (income-tested window), AGI 90,000 incl. 10,000
  # taxable SS, no wages. AFAGI = 80,000 -> joint excess 5,000; age
  # deduction pool 24,000 - 5,000 = 19,000. VAGI = 90,000 - 10,000 SS -
  # 19,000 = 61,000. Std 17,500; exemptions 2 x 930 + 2 x 800 = 3,460.
  # TI = 40,040 -> schedule tax 2,044.80. STA: each spouse nets (61,000/2
  # - 1,730) = 28,770 > half TI 20,020 -> two pieces at 20,020 -> 2 x
  # 893.65 = 1,787.30; STA = min(259, 257.50). Liab = 1,787.30
  run_case('VA', 2025,
           list(filing_status = 2, agi = 90000, age1 = 70, age2 = 70,
                txbl_ss = 10000, txbl_pens_dist = 60000),
           expect = list(st_agi = 61000, st_exempt = 3460,
                         st_txbl_inc = 40040, st_tax_pre_credit = 1787.30,
                         liab_st_iit = 1787.30),
           label = 'VA-6 age deduction phase-out + STA')

  # VA-7: 2020 single age 82 (born 1938, on/before 1/1/1939): flat 12,000
  # age deduction with NO income test at AGI 100,000. VAGI 88,000; std
  # 4,500; exemptions 930 + 800 = 1,730. TI = 81,770 -> tax = 720 +
  # 5.75% x 64,770 = 4,444.275
  run_case('VA', 2020, list(agi = 100000, age1 = 82),
           expect = list(st_agi = 88000, liab_st_iit = 4444.275),
           label = 'VA-7 grandfathered age deduction')

  # VA-8: same as VA-7 but age 70 (income-tested): AFAGI 100,000 excess
  # 50,000 wipes the 12,000 -> no age deduction. TI = 100,000 - 4,500 -
  # 1,730 = 93,770 -> tax = 720 + 5.75% x 76,770 = 5,134.275
  run_case('VA', 2020, list(agi = 100000, age1 = 70),
           expect = list(st_agi = 100000, liab_st_iit = 5134.275),
           label = 'VA-8 age deduction phased to zero')

  # VA-9: 2024 single, AGI 400,000, itemizing federally (coupled): VA
  # itemized = mortgage 20,000 + charity 10,000 + property tax 15,000
  # (uncapped; income taxes excluded via addback). VA Pease: 3% x
  # (400,000 - 323,650) = 2,290.50 (< 80% of 45,000) -> 42,709.50.
  # TI = 400,000 - 42,709.50 - 930 = 356,360.50 -> tax = 720 + 5.75% x
  # 339,360.50 = 20,233.23
  run_case('VA', 2024,
           list(agi = 400000, itemizing = 1, mort_int_item_ded = 20000,
                char_item_ded = 10000, salt_prop = 15000,
                salt_inc_sales = 30000, item_ded = 65000,
                item_ded_ex_limits = 65000, salt_item_ded = 10000),
           expect = list(st_item_ded = 42709.50, liab_st_iit = 20233.229),
           label = 'VA-9 itemized + VA Pease')

  # VA-10: 2023 MFJ, AGI 80,000, wages 40,000 each, 2 care-age deps,
  # care expenses 8,000: deduction capped at 6,000 (2 x 3,000). Std
  # 16,000; exemptions 4 x 930 = 3,720. TI = 54,280 -> schedule tax
  # 2,863.60. STA: each nets 40,000 - 930 = 39,070 > half TI 27,140 ->
  # 2 x T(27,140) = 2 x 1,303.05 -> STA 257.50. Liab = 2,606.10
  run_case('VA', 2023,
           list(filing_status = 2, agi = 80000, wages1 = 40000,
                wages2 = 40000, ei1 = 40000, ei2 = 40000, n_dep = 2,
                dep_age1 = 3, dep_age2 = 6, care_exp = 8000),
           expect = list(st_ded = 22000, st_tax_pre_credit = 2606.10,
                         liab_st_iit = 2606.10),
           label = 'VA-10 care expense deduction + STA')

  # VA-11: age package vs EITC exclusivity. 2024 MFJ (67/60), AGI 22,000,
  # 1 dep, federal EITC 4,000. Package value approx 5.75% x (12,000 +
  # 800) = 736 < best match 20% x 4,000 = 800 -> package forgone: no age
  # deduction, no aged add-on (exemptions 3 x 930 = 2,790). VAGI 22,000 <
  # 23,900 -> tax floored to 0; refundable 15% option (600) beats the
  # nonref 20% (benefit 0). Liab = -600
  run_case('VA', 2024,
           list(filing_status = 2, agi = 22000, age1 = 67, age2 = 60,
                n_dep = 1, dep_age1 = 4, eitc = 4000),
           expect = list(st_age_package_forgone = 1, st_exempt = 2790,
                         st_eitc = 600, liab_st_iit = -600),
           label = 'VA-11 exclusivity: EITC side')

  # VA-12: exclusivity, age side. 2024 single 67, AGI 40,000, federal
  # EITC 500: package value 736 > 20% x 500 = 100 -> package kept, EITC
  # and CLI denied. VAGI = 28,000; TI = 28,000 - 8,500 - 1,730 = 17,770
  # -> tax = 720 + 5.75% x 770 = 764.275
  run_case('VA', 2024, list(agi = 40000, age1 = 67, eitc = 500),
           expect = list(st_age_package_taken = 1, st_eitc = 0,
                         st_agi = 28000, liab_st_iit = 764.275),
           label = 'VA-12 exclusivity: age side')

  # VA-13: 2021 single, AGI 30,000 incl. 5,000 unemployment benefits:
  # fully subtracted. VAGI 25,000; std 4,500; exemption 930. TI = 19,570
  # -> tax = 720 + 5.75% x 2,570 = 867.775
  run_case('VA', 2021, list(agi = 30000, ui = 5000),
           expect = list(st_agi = 25000, liab_st_iit = 867.775),
           label = 'VA-13 UI subtraction')

  #--------------------------------------------------------------------------
  # Utah (TC-40)
  #--------------------------------------------------------------------------

  # UT-1: 2024 single, AGI 60,000, standard deduction 14,600. Taxable =
  # 60,000 -> tax = 2,730. Taxpayer credit: 6% x 14,600 = 876, phase-out
  # .013 x (60,000 - 17,652) = 550.524 -> 325.476.
  # Liab = 2,730 - 325.476 = 2,404.524
  run_case('UT', 2024, list(agi = 60000, std_ded = 14600),
           expect = list(st_agi = 60000, st_ded_credit = 325.476,
                         liab_st_iit = 2404.524),
           label = 'UT-1 taxpayer credit phase-out')

  # UT-2: 2024 MFJ, AGI 40,000, deps ages 2 and 5, std 29,200. Taxpayer
  # credit: 6% x (29,200 + 2 x 2,046) = 1,997.52 minus .013 x (40,000 -
  # 35,304) = 61.048 -> 1,936.472. CTC (2024 ages 1-3): one qualifying
  # child x 1,000, MAGI 40,000 < 54,000 -> 1,000 NONREFUNDABLE.
  # Tax = 1,820 < credits -> liab 0 (not negative)
  run_case('UT', 2024,
           list(agi = 40000, filing_status = 2, n_dep = 2, n_dep_ctc = 2,
                dep_age1 = 2, dep_age2 = 5, std_ded = 29200),
           expect = list(st_ded_credit = 1936.472, st_ctc = 1000,
                         liab_st_iit = 0),
           label = 'UT-2 CTC age band + nonrefundability')

  # UT-3: 2025 single age 75, AGI 40,000 incl. taxable SS 10,000 (NOT
  # subtracted from the base), std 15,000. SS credit = 4.5% x 10,000 = 450
  # (no phase-out below 54,000) beats retirement credit 450 - .025 x
  # (40,000 - 25,000) = 75. Taxpayer credit = 900 - .013 x (40,000 -
  # 18,213) = 616.769. Liab = 1,800 - 450 - 616.769 = 733.231
  run_case('UT', 2025,
           list(agi = 40000, age1 = 75, txbl_ss = 10000, gross_ss = 12000,
                std_ded = 15000),
           expect = list(st_agi = 40000, st_age_credit = 450,
                         liab_st_iit = 733.231),
           label = 'UT-3 SS credit vs retirement credit')

  # UT-4: 2023 MFJ itemizer, AGI 80,000; itemized 30,000 with SALT 10,000
  # of which property 4,000 -> income-tax component 6,000 removed. Newborn
  # (age 0) counts twice: 2 x 1,941 = 3,882. Credit = 6% x (24,000 + 3,882)
  # = 1,672.92 minus .013 x (80,000 - 33,484) = 604.708 -> 1,068.212.
  # No CTC in 2023. Liab = 3,720 - 1,068.212 = 2,651.788
  run_case('UT', 2023,
           list(agi = 80000, filing_status = 2, itemizing = 1,
                item_ded = 30000, item_ded_ex_limits = 30000,
                salt_item_ded = 10000, salt_prop = 4000,
                salt_inc_sales = 6000, n_dep = 1, n_dep_ctc = 1,
                dep_age1 = 0, std_ded = 27700),
           expect = list(st_ded_credit = 1068.212, st_ctc = 0,
                         liab_st_iit = 2651.788),
           label = 'UT-4 itemizer SALT removal + newborn double exemption')

  # UT-5: 2023 EITC W-2 wage cap. HoH, one EITC child, federal EITC 3,000.
  # (a) SE-only (wages 0): UT EITC = min(20% x 3,000, 0) = 0.
  # (b) wage earner: min(600, 15,000) = 600
  run_case('UT', 2023,
           list(agi = 15000, filing_status = 4, n_dep = 1, dep_age1 = 8,
                n_dep_eitc = 1, eitc = 3000, sole_prop = 15000, ei1 = 15000,
                std_ded = 20800),
           expect = list(st_eitc = 0),
           label = 'UT-5a EITC wage cap: SE-only')
  run_case('UT', 2023,
           list(agi = 15000, filing_status = 4, n_dep = 1, dep_age1 = 8,
                n_dep_eitc = 1, eitc = 3000, wages1 = 15000, ei1 = 15000,
                std_ded = 20800),
           expect = list(st_eitc = 600, liab_st_iit = 0),
           label = 'UT-5b EITC wage cap: wage earner')

  # UT-6: 2017 pre-TCJA exemption: MFJ, AGI 50,000, 2 deps, std 12,700.
  # Exemption = 4 x 3,038 = 12,152 (taxpayer+spouse+deps). Credit = 6% x
  # 24,852 = 1,491.12 minus .013 x (50,000 - 27,956) = 286.572 ->
  # 1,204.548. Liab = 2,500 - 1,204.548 = 1,295.452
  run_case('UT', 2017,
           list(agi = 50000, filing_status = 2, n_dep = 2, dep_age1 = 8,
                dep_age2 = 10, std_ded = 12700),
           expect = list(st_ded_credit = 1204.548, liab_st_iit = 1295.452),
           label = 'UT-6 2017 taxpayer/spouse/dep exemption')

  # UT-7: frozen retirement-credit cohort (born on/before 12/31/1952):
  # 2024 single age 72 (born 1952) gets 450; age 71 (born 1953) gets 0
  run_case('UT', 2024, list(agi = 20000, age1 = 72, std_ded = 14600),
           expect = list(st_age_credit = 450),
           label = 'UT-7a retirement credit cohort: eligible at 72')
  run_case('UT', 2024, list(agi = 20000, age1 = 71, std_ded = 14600),
           expect = list(st_age_credit = 0),
           label = 'UT-7b retirement credit cohort: ineligible at 71')

  #--------------------------------------------------------------------------
  # Ohio (IT 1040)
  #--------------------------------------------------------------------------

  # OH-1: 2024 single, OAGI 60,000. Exemption tier 2 (40-80k) = 2,150 ->
  # TI = 57,850 -> tax = 360.69 + 2.75% x 31,800 = 1,235.19. $20 credit
  # denied (base 57,850 > 30,000). Liab = 1,235.19
  run_case('OH', 2024, list(agi = 60000),
           expect = list(st_agi = 60000, st_exempt = 2150,
                         liab_st_iit = 360.69 + 0.0275 * 31800),
           label = 'OH-1 base-amount schedule')

  # OH-1b: the same unit as a federal non-filer files no state return
  # (decision 2026-10-26): liability, state AGI and the filer flags all zero
  run_case('OH', 2024, list(agi = 60000, filer = 0),
           expect = list(st_agi = 0, liab_st_iit = 0, st_filer = 0,
                         st_tax_filer = 0, liab_st_individual_net = 0),
           label = 'OH-1b federal non-filer gated out')

  # OH-2: zero-bracket cliff, 2024 single. OAGI 28,000: TI = 25,600 <=
  # 26,050 -> tax 0. OAGI 30,000: TI = 27,600 -> tax = 360.69 + 2.75% x
  # 1,550 = 403.315; $20 credit allowed (27,600 < 30,000) -> liab 383.315
  run_case('OH', 2024, list(agi = 28000),
           expect = list(liab_st_iit = 0, st_filer = 1),
           label = 'OH-2a zero-bracket: no tax')
  run_case('OH', 2024, list(agi = 30000),
           expect = list(st_exempt_credit = 20,
                         liab_st_iit = 360.69 + 0.0275 * 1550 - 20),
           label = 'OH-2b zero-bracket cliff + $20 credit')

  # OH-3: 2025 internal discontinuity at 100,000. Single OAGI 105,000:
  # exemption 1,900 -> TI = 103,100 -> tax = 2,394.32 (statutory base, not
  # the 2,375.63 continuation) + 3.125% x 3,100 = 2,491.195
  run_case('OH', 2025, list(agi = 105000),
           expect = list(liab_st_iit = 2394.32 + 0.03125 * 3100),
           label = 'OH-3 2025 statutory base jump at 100k')

  # OH-4: 2024 MFJ, both 67. Wages 30,000 + 20,000, pensions 6,000,
  # taxable SS 15,000 (fully subtracted): OAGI = 56,000. Exemptions
  # 2 x 2,150 = 4,300 -> TI = 51,700 -> tax = 360.69 + 2.75% x 25,650 =
  # 1,066.065. Retirement credit 130 (income 6,000 in the 5-8k band;
  # 51,700 < 100k), senior 50. $20 credit denied. JFC: remaining =
  # 886.065, tier 50-75k -> 10% = 88.6065 (< 650 cap).
  # Liab = 886.065 - 88.6065 = 797.4585
  run_case('OH', 2024,
           list(agi = 71000, filing_status = 2, age1 = 67, age2 = 67,
                wages1 = 30000, wages2 = 20000, ei1 = 30000, ei2 = 20000,
                txbl_ss = 15000, gross_ss = 18000, txbl_pens_dist = 6000),
           expect = list(st_agi = 56000, st_retire_credit = 130,
                         st_senior_credit = 50, st_jfc = 88.6065,
                         liab_st_iit = 797.4585),
           label = 'OH-4 retirement/senior/JFC ordering')

  # OH-5: business income deduction. 2024 single, Schedule C 400,000:
  # BID = 250,000 -> OAGI = 150,000; excess 150,000. Exemption: MAGI =
  # 400,000 -> 1,900 -> TI = 148,100, all business (nonbusiness income is
  # zero, exemptions offset business per 5747.02(A)(4)(b)).
  # Tax = 3% x 148,100 = 4,443; no credits (MAGI-based tests fail)
  run_case('OH', 2024, list(agi = 400000, sole_prop = 400000, ei1 = 400000),
           expect = list(st_agi = 150000, st_bid = 250000,
                         st_bus_excess = 150000,
                         liab_st_iit = 0.03 * 148100),
           label = 'OH-5 BID carve-out + flat 3%')

  # OH-6: 2018 EITC limitation. Single, 2 deps, OAGI 30,000, federal EITC
  # 5,000. Exemptions 3 x 2,350 = 7,050 -> TI = 22,950 -> tax = 323.41 +
  # 2.969% x 1,200 = 359.038. $20 credit: 22,950 < 30,000 -> 60. Tax base
  # 22,950 > 20,000 -> EITC = min(10% x 5,000, 50% x (359.038 - 60)) =
  # 149.519. Liab = 359.038 - 60 - 149.519 = 149.519
  run_case('OH', 2018,
           list(agi = 30000, n_dep = 2, dep_age1 = 8, dep_age2 = 10,
                n_dep_eitc = 2, eitc = 5000, filing_status = 4),
           expect = list(st_exempt_credit = 60, st_eitc = 149.519,
                         liab_st_iit = 149.519),
           label = 'OH-6 2018 EITC 50%-limitation')

  # OH-7: 2021 post-HB 110 top rate. Single OAGI 300,000: exemption 1,900
  # -> TI = 298,100 -> tax = 3,123.05 + 3.99% x 187,450 = 10,602.305
  run_case('OH', 2021, list(agi = 300000),
           expect = list(liab_st_iit = 3123.05 + 0.0399 * 187450),
           label = 'OH-7 2021 top-bracket elimination')

  # OH-8: 2026 flat schedule. Single OAGI 50,000: exemption 2,150 ->
  # TI = 47,850 -> tax = 332 + 2.75% x 21,800 = 931.50
  run_case('OH', 2026, list(agi = 50000),
           expect = list(liab_st_iit = 332 + 0.0275 * 21800),
           label = 'OH-8 2026 flat 2.75%')

  # OH-9: 2017 CDCTC tiers (OAGI base pre-2019). HoH, 1 dep, OAGI 30,000,
  # federal CDCTC 1,200: 25% tier (20k <= OAGI < 40k) -> 300. Exemptions
  # 2 x 2,300 = 4,600 -> TI = 25,400 -> tax = 317.48 + 2.969% x 4,050 =
  # 437.725. $20 credit: 25,400 < 30,000 -> 40.
  # Liab = 437.725 - 300 - 40 = 97.725
  run_case('OH', 2017,
           list(agi = 30000, filing_status = 4, n_dep = 1, dep_age1 = 4,
                care_exp = 3000, cdctc_nonref = 1200, cdctc_potential = 1200),
           expect = list(st_cdctc = 300, st_exempt_credit = 40,
                         liab_st_iit = 97.725),
           label = 'OH-9 2017 CDCTC tiers + $20 credit')

  # OH-9b/9c: TY2019 tiers: below $20,000 100% of the TENTATIVE credit (2441
  # line 9); $20,000-$40,000 25% of the CLAIMED credit (line 11)
  run_case('OH', 2019,
           list(agi = 15000, filing_status = 4, n_dep = 1, dep_age1 = 4,
                care_exp = 3000, cdctc_nonref = 0, cdctc_potential = 1050),
           expect = list(st_cdctc = 1050),
           label = 'OH-9b care credit below 20,000 on the tentative base')
  run_case('OH', 2019,
           list(agi = 30000, filing_status = 4, n_dep = 1, dep_age1 = 4,
                care_exp = 3000, cdctc_nonref = 200, cdctc_potential = 810),
           expect = list(st_cdctc = 50),
           label = 'OH-9c care credit 20,000-40,000 on the claimed base')

  #--------------------------------------------------------------------------
  # Pennsylvania (PA-40) -- own-base state: eight income classes, class-level
  # loss floors, flat 3.07%, Tax Forgiveness (Schedule SP)
  #--------------------------------------------------------------------------

  # PA-1: 2024 single, wages 50,000. Own base = 50,000 x 3.07% = 1,535
  run_case('PA', 2024, list(wages1 = 50000),
           expect = list(st_agi = 50000, liab_st_iit = 1535),
           label = 'PA-1 basic flat rate')

  # PA-2: 2024 single, class-level loss floors. Wages 60,000; business loss
  # -20,000 (floored); rents +5,000; capital loss -3,000 (floored).
  # Base = 65,000 x 3.07% = 1,995.50
  run_case('PA', 2024,
           list(wages1 = 60000, sole_prop = -20000, rent = 5000, net_rent = 5000,
                kg_lt = -3000),
           expect = list(st_agi = 65000, liab_st_iit = 65000 * 0.0307),
           label = 'PA-2 no cross-class loss offset')

  # PA-2b: a partnership's losses net against its own income first. Wages
  # 50,000; partnership income 20,000 and losses 25,000 (net -5,000), so the
  # business class floors at zero and the base is 50,000. The gross field
  # alone used to add 20,000
  run_case('PA', 2024,
           list(wages1 = 50000, part_active = 20000, part_active_loss = 25000,
                part = -5000),
           expect = list(st_agi = 50000, liab_st_iit = 50000 * 0.0307),
           label = 'PA-2b partnership losses net within the class')

  # PA-3: 2024 MFJ retirees. Pensions 40,000, taxable SS 20,000, UI 5,000 all
  # PA-exempt; wages 10,000 -> base 10,000, tax 307. Eligibility income
  # 10,000 <= 13,000 (married, 0 dep) -> 100% forgiveness -> liab 0
  run_case('PA', 2024,
           list(filing_status = 2, age1 = 68, age2 = 66, wages1 = 10000,
                txbl_pens_dist = 40000, txbl_ss = 20000, gross_ss = 25000,
                ui = 5000),
           expect = list(st_agi = 10000, st_forgive_credit = 307,
                         liab_st_iit = 0),
           label = 'PA-3 exclusions + full forgiveness')

  # PA-4: 2024 single, wages 7,000. Tax 214.90. Excess over 6,500 = 500 ->
  # 2 steps of 250 -> 80% forgiveness (SP Table 1: 7,000 is in the 80%
  # column). Credit 171.92; liab 42.98
  run_case('PA', 2024, list(wages1 = 7000),
           expect = list(st_forgive_credit = 214.90 * 0.8,
                         liab_st_iit = 214.90 * 0.2),
           label = 'PA-4 forgiveness step-down')
  # PA-8a/b (2026-10-13): elective deferrals are PA compensation (72 P.S.
  # 7301(d)), read from the elective_deferral overlays (Tax-Data
  # trad_contr_er1/2 once filled). 8a: 7,000 + 1,000 -> tax 245.60;
  # eligibility 8,000 -> 40% forgiveness (SP Table 1) -> liab 147.36.
  # 8b: joint 20,000 + 10,000 + 2,000 + 500 = 32,500 -> 997.75, no forgiveness
  run_case('PA', 2024, list(wages1 = 7000, elective_deferral1 = 1000),
           expect = list(st_agi = 8000, st_forgive_credit = 245.60 * 0.4,
                         liab_st_iit = 245.60 * 0.6),
           label = 'PA-8a elective deferral added to compensation (overlay live)')
  run_case('PA', 2024, list(filing_status = 2, age2 = 40, wages1 = 20000, wages2 = 10000,
                            elective_deferral1 = 2000, elective_deferral2 = 500),
           expect = list(st_agi = 32500, liab_st_iit = 997.75),
           label = 'PA-8b joint deferrals in compensation')

  # PA-5: 2024 MFJ, 2 deps, wages 30,000, exempt interest 2,000. Base =
  # 30,000 + 25% x 2,000 (other-state muni share) = 30,500, tax 936.35.
  # Eligibility income = 30,500 + 75% x 2,000 = 32,000 = Table 2 100% limit
  # (13,000 + 2 x 9,500) -> full forgiveness
  run_case('PA', 2024,
           list(filing_status = 2, age2 = 40, n_dep = 2, dep_age1 = 5,
                dep_age2 = 9, wages1 = 30000, exempt_int = 2000),
           expect = list(st_agi = 30500, liab_st_iit = 0),
           label = 'PA-5 forgiveness at exact limit w/ exempt interest')
  # PA-9a/b: nontaxable support (SP lines 4-10) enters eligibility income
  # from the nontax_support_inc overlay. 9a: +1,000 -> 33,000, excess 1,000
  # -> 4 steps -> 60% -> credit 561.81, liab 374.54. 9b: +3,000 -> 35,000,
  # excess 3,000 > 2,250 -> 0% -> liab 936.35
  run_case('PA', 2024,
           list(filing_status = 2, age2 = 40, n_dep = 2, dep_age1 = 5,
                dep_age2 = 9, wages1 = 30000, exempt_int = 2000,
                nontax_support_inc = 1000),
           expect = list(st_forgive_credit = 936.35 * 0.6, liab_st_iit = 936.35 * 0.4),
           label = 'PA-9a nontaxable support reduces forgiveness (overlay live)')
  run_case('PA', 2024,
           list(filing_status = 2, age2 = 40, n_dep = 2, dep_age1 = 5,
                dep_age2 = 9, wages1 = 30000, exempt_int = 2000,
                nontax_support_inc = 3000),
           expect = list(st_forgive_credit = 0, liab_st_iit = 936.35),
           label = 'PA-9b nontaxable support beyond the table')
  # PA-10a..c: married-separate joint eligibility income (72 P.S.
  # 7304(d)(1)) from spouse_agi_mfs. Wages 10,000 -> tax 307.00; Table 2
  # (0 dependents) 100% at 13,000, 10% column 15,250. Inert: 10,000 ->
  # full forgiveness. Spouse 10,000 -> 20,000 -> none. Spouse 4,000 ->
  # 14,000, excess 1,000 -> 60% -> credit 184.20, liab 122.80
  run_case('PA', 2024, list(filing_status = 3, wages1 = 10000),
           expect = list(liab_st_iit = 0),
           label = 'PA-10a MFS forgiveness on own income (overlay absent)')
  run_case('PA', 2024, list(filing_status = 3, wages1 = 10000, spouse_agi_mfs = 10000),
           expect = list(st_forgive_credit = 0, liab_st_iit = 307.00),
           label = 'PA-10b MFS joint eligibility income ends forgiveness (overlay live)')
  run_case('PA', 2024, list(filing_status = 3, wages1 = 10000, spouse_agi_mfs = 4000),
           expect = list(st_forgive_credit = 307.00 * 0.6, liab_st_iit = 122.80),
           label = 'PA-10c MFS joint eligibility income steps forgiveness down')

  # PA-6: CDCTC enhancement. MFJ, 1 dep, wages 40,000, federal CDCTC 600:
  # tax 1,228; no forgiveness (40,000 > 22,500 + 2,250). 2023+: 100% match
  # -> refundable 600 -> liab 628. 2022: 30% match -> 180 -> liab 1,048
  run_case('PA', 2023,
           list(filing_status = 2, age2 = 40, n_dep = 1, dep_age1 = 4,
                wages1 = 25000, wages2 = 15000, care_exp = 3000,
                cdctc_nonref = 600, cdctc_potential = 600),
           expect = list(st_cdctc = 600, liab_st_iit = 1228 - 600),
           label = 'PA-6a 2023 CDCTC 100%')
  run_case('PA', 2022,
           list(filing_status = 2, age2 = 40, n_dep = 1, dep_age1 = 4,
                wages1 = 25000, wages2 = 15000, care_exp = 3000,
                cdctc_nonref = 600, cdctc_potential = 600),
           expect = list(st_cdctc = 180, liab_st_iit = 1228 - 180),
           label = 'PA-6b 2022 CDCTC 30%')

  # PA-7: Working Pennsylvanians Tax Credit (TY2025+): 10% of federal EITC,
  # refundable. Single, 1 dep, wages 20,000, federal EITC 2,000: tax 614, no
  # forgiveness (20,000 > 16,000 + 2,250). 2025: liab = 614 - 200 = 414;
  # 2024: no WPTC -> 614
  run_case('PA', 2025,
           list(n_dep = 1, n_dep_eitc = 1, dep_age1 = 8, wages1 = 20000,
                ei1 = 20000, eitc = 2000),
           expect = list(st_eitc = 200, liab_st_iit = 614 - 200),
           label = 'PA-7a 2025 WPTC')
  run_case('PA', 2024,
           list(n_dep = 1, n_dep_eitc = 1, dep_age1 = 8, wages1 = 20000,
                ei1 = 20000, eitc = 2000),
           expect = list(st_eitc = 0, liab_st_iit = 614),
           label = 'PA-7b 2024 no WPTC')

  #--------------------------------------------------------------------------
  # Idaho (Form 40 / 39R) -- federal-taxable start, SALT addback, four rate
  # regimes incl. the 2023+ indexed-zero-bracket flat tax, grocery credit,
  # $205 CTC, $10 Permanent Building Fund excise
  #--------------------------------------------------------------------------

  # ID-1: 2017 single, federal taxable income 50,000 (7-bracket schedule):
  # schedule tax at 11,043 = 563.198; + 7.4% x 38,957 = 3,446.016. Grocery
  # credit 100 (refundable); PBF +10. Liab = 3,356.016
  run_case('ID', 2017, list(txbl_inc = 50000),
           expect = list(st_percap_credit = 100,
                         liab_st_iit = 3446.016 - 100 + 10),
           label = 'ID-1 2017 seven brackets + grocery + PBF')

  # ID-2: 2020 MFJ, federal taxable 30,000 incl. taxable SS 10,000 (fully
  # subtracted) -> ID taxable 20,000. 2020 married schedule: 35.28 + 98.00 +
  # 113.68 + 145.04 + 176.40 + 6.625% x 4,320 = 854.60. Grocery 2 x 100;
  # PBF 10 -> liab 664.60
  run_case('ID', 2020,
           list(filing_status = 2, age2 = 40, txbl_inc = 30000,
                txbl_ss = 10000, gross_ss = 12000),
           expect = list(st_agi = 20000, liab_st_iit = 854.60 - 200 + 10),
           label = 'ID-2 2020 SS subtraction + married schedule')

  # ID-3: 2024 single itemizer, federal taxable 100,000; capped SALT 10,000
  # of which property 4,000 -> income-tax addback 6,000 (< itemized-over-
  # standard 10,400). Taxable 106,000; flat tax = 5.695% x (106,000 - 4,673).
  # Grocery 120; PBF 10
  run_case('ID', 2024,
           list(txbl_inc = 100000, itemizing = 1, item_ded = 25000,
                item_ded_ex_limits = 25000, salt_item_ded = 10000,
                salt_prop = 4000, salt_inc_sales = 8000, std_ded = 14600),
           expect = list(st_addback = 6000,
                         liab_st_iit = 0.05695 * 101327 - 120 + 10),
           label = 'ID-3 SALT addback + 2024 flat tax')

  # ID-4: 2023 MFJ, 2 kids (5, 8), federal taxable 60,000; care expenses
  # 8,000 capped at 6,000 deduction (2 x 3,000, under lesser earner 20,000).
  # Taxable 54,000; tax = 5.8% x (54,000 - 8,978) = 2,611.276. CTC 2 x 205
  # nonref; grocery 4 x 120; PBF 10 -> liab 1,731.276
  run_case('ID', 2023,
           list(filing_status = 2, age2 = 40, txbl_inc = 60000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, care_exp = 8000,
                ei1 = 40000, ei2 = 20000),
           expect = list(st_ctc = 410, st_percap_credit = 480,
                         liab_st_iit = 0.058 * 45022 - 410 - 480 + 10),
           label = 'ID-4 care deduction + CTC + family grocery')

  # ID-5: 2025 single age 70, federal taxable 40,000 incl. taxable SS
  # 15,000 -> ID taxable 25,000; tax = 5.3% x (25,000 - 4,811) = 1,070.017.
  # Grocery 155 flat (aged add-on eliminated 2025); PBF 10
  run_case('ID', 2025,
           list(age1 = 70, txbl_inc = 40000, txbl_ss = 15000,
                gross_ss = 18000),
           expect = list(st_percap_credit = 155,
                         liab_st_iit = 0.053 * 20189 - 155 + 10),
           label = 'ID-5 2025 flat 5.3% + $155 grocery')

  # ID-6: 2024 single legally blind, federal taxable 3,000 (under the 4,673
  # zero bracket): tax 0; grocery 120 refundable; PBF exempt (blind) ->
  # liab -120
  run_case('ID', 2024, list(blind1 = 1, txbl_inc = 3000),
           expect = list(liab_st_iit = -120),
           label = 'ID-6 refundable grocery + blind PBF exemption')

  # ID-7: 2021 HoH uses the MARRIED schedule (Idaho tax-table convention).
  # Federal taxable 30,000, 1 kid (10): married 2021 schedule tax = 31.76 +
  # 196.85 + 142.92 + 174.68 + 6.5% x 14,122 = 1,464.14. CTC 205; grocery
  # 2 x 100; PBF 10 -> liab 1,069.14
  run_case('ID', 2021,
           list(filing_status = 4, txbl_inc = 30000, n_dep = 1,
                n_dep_ctc = 1, dep_age1 = 10),
           expect = list(liab_st_iit = 1464.14 - 205 - 200 + 10),
           label = 'ID-7 2021 HoH on married schedule + CTC')

  #--------------------------------------------------------------------------
  # Minnesota (Form M1) -- fed-taxable start 2017 / FAGI 2018+, MN standard
  # deduction with the high-income limitation, dependent exemptions, dual
  # SS regimes, WFC/M1CWFC, marriage credit, M1CD cap, NIIT
  #--------------------------------------------------------------------------

  # MN-1: 2024 single, FAGI 50,000 wages. Std 14,575 -> taxable 35,425;
  # tax = 5.35% x 31,690 + 6.80% x 3,735
  run_case('MN', 2024, list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(st_ded = 14575,
                         liab_st_iit = 31690 * 0.0535 + 3735 * 0.068),
           label = 'MN-1 2024 basic')

  # MN-2: 2017 federal-taxable start + SALT addback. Single itemizer,
  # federal taxable 60,000, SALT income component 8,000 (< item - std) ->
  # MN taxable 68,000; tax = 5.35% x 25,390 + 7.05% x 42,610
  run_case('MN', 2017,
           list(agi = 80000, txbl_inc = 60000, itemizing = 1,
                item_ded = 20000, item_ded_ex_limits = 20000,
                salt_item_ded = 8000, salt_inc_sales = 8000, std_ded = 6350),
           expect = list(st_addback = 8000,
                         liab_st_iit = 25390 * 0.0535 + 42610 * 0.0705),
           label = 'MN-2 2017 taxable-income start + SALT addback')

  # MN-3: 2018 nonconformity stack: TCJA FAGI + MN pre-TCJA deductions.
  # MFJ, FAGI 100,000, 2 deps: std 13,000 + exemptions 4 x 4,150 = 16,600
  # -> taxable 70,400; tax = 5.35% x 37,850 + 7.05% x 32,550
  run_case('MN', 2018,
           list(agi = 100000, filing_status = 2, age2 = 40, n_dep = 2,
                dep_age1 = 5, dep_age2 = 9, wages1 = 100000, ei1 = 100000),
           expect = list(st_ded = 13000, st_exempt = 16600,
                         liab_st_iit = 37850 * 0.0535 + 32550 * 0.0705),
           label = 'MN-3 2018 pre-TCJA stack on FAGI')

  # MN-4: 2021 sliding SS subtraction: MFJ both 70, AGI 60,000 incl.
  # taxable SS 20,000 (gross 25,000). Provisional = 40,000 + 12,500 =
  # 52,500 < 80,270 -> full max 5,290 subtracted. Std 25,050 + 2 x 1,300
  # aged; taxable = 54,710 - 27,650 = 27,060 x 5.35%
  run_case('MN', 2021,
           list(agi = 60000, filing_status = 2, age1 = 70, age2 = 70,
                txbl_ss = 20000, gross_ss = 25000),
           expect = list(st_agi = 60000 - 5290,
                         liab_st_iit = 27060 * 0.0535),
           label = 'MN-4 sliding SS subtraction + aged std add-ons')

  # MN-5: 2024 simplified SS with stepped phase-out: single 68, AGI 90,000
  # incl. taxable SS 30,000. Excess 7,810 over 82,190 -> 2 steps -> 80%
  # share = 24,000 (beats the frozen sliding method's 2,910). Std 14,575 +
  # 1,950 aged; taxable = 66,000 - 16,525 = 49,475
  run_case('MN', 2024,
           list(agi = 90000, age1 = 68, txbl_ss = 30000, gross_ss = 35000),
           expect = list(st_agi = 66000,
                         liab_st_iit = 31690 * 0.0535 + 17785 * 0.068),
           label = 'MN-5 simplified SS stepped phase-out')

  # MN-6: 2023 two-tier deduction limitation + exemption phase-out. MFJ
  # wages/AGI 340,000, 2 deps. Std reduction = 3% x 84,320 + 10% x 35,030
  # = 6,032.60 (< 80% cap) -> std 21,617.40. Exemptions 9,600 reduced 8%
  # (4 steps x 2%) -> 8,832. Taxable 309,550.60
  run_case('MN', 2023,
           list(agi = 340000, filing_status = 2, age2 = 40, n_dep = 2,
                dep_age1 = 5, dep_age2 = 9, wages1 = 340000, ei1 = 340000),
           expect = list(st_ded = 27650 - 6032.6, st_exempt = 8832,
                         liab_st_iit = 43950 * 0.0535 + 130660 * 0.068 +
                                       130360 * 0.0785 + 4580.6 * 0.0985),
           label = 'MN-6 two-tier limitation + exemption phase-out')

  # MN-7: 2021 Working Family Credit: single, 2 kids, earned = AGI =
  # 15,000: 11% phase-in -> 1,650 (< max 2,213, below phase-out).
  # Deductions/exemptions zero the tax; refundable credit nets -1,650
  run_case('MN', 2021,
           list(agi = 15000, wages1 = 15000, ei1 = 15000, n_dep = 2,
                n_dep_eitc = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_earned_credit = 1650, liab_st_iit = -1650),
           label = 'MN-7 WFC triangular schedule')

  # MN-7b/7c: the childless WFC age band. A childless filer must not have
  # attained 65 (IRC 32 through TY2018; 290.0671 subd. 1(a)(1) from 2019):
  # at 70 the credit is zero; at 60, 2.1% x 5,000 = 105 (below the 136
  # maximum and the 8,530 phase-out start)
  run_case('MN', 2018,
           list(agi = 5000, age1 = 70, wages1 = 5000, ei1 = 5000),
           expect = list(st_earned_credit = 0),
           label = 'MN-7b childless WFC barred at 65+')
  run_case('MN', 2018,
           list(agi = 5000, age1 = 60, wages1 = 5000, ei1 = 5000),
           expect = list(st_earned_credit = 105),
           label = 'MN-7c childless WFC inside the age band')

  # MN-7d/7e: the childless floor drops from 21 to 19 in TY2021 (Laws 2021
  # 1Sp ch. 14 art. 1 s. 10). Single aged 20, wages 5,000: 2020 zero;
  # 2021 3.9% x 5,000 = 195 (below the 286 maximum and the 8,960
  # phase-out start)
  run_case('MN', 2020,
           list(agi = 5000, age1 = 20, wages1 = 5000, ei1 = 5000),
           expect = list(st_earned_credit = 0),
           label = 'MN-7d childless WFC barred at 20 in 2020')
  run_case('MN', 2021,
           list(agi = 5000, age1 = 20, wages1 = 5000, ei1 = 5000),
           expect = list(st_earned_credit = 195),
           label = 'MN-7e childless WFC at 20 from 2021')

  # MN-7f/7g: the WFC investment-income limit (2022 M1WFC: $10,300).
  # Single, two children, wages 15,000: interest 10,000 -> 11% x 15,000
  # = 1,650 (AGI 25,000 x 11% exceeds the 2,283 maximum, so earned
  # binds); interest 11,000 -> zero
  run_case('MN', 2022,
           list(agi = 25000, wages1 = 15000, ei1 = 15000, txbl_int = 10000,
                n_dep = 2, n_dep_eitc = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_earned_credit = 1650),
           label = 'MN-7f WFC investment income under the limit')
  run_case('MN', 2022,
           list(agi = 26000, wages1 = 15000, ei1 = 15000, txbl_int = 11000,
                n_dep = 2, n_dep_eitc = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_earned_credit = 0),
           label = 'MN-7g WFC investment income over the limit')

  # MN-7h: AGI below earned income does not reduce the credit in the
  # phase-in (phase-in on earned income, phase-out on the greater of earned
  # income or AGI). 2021 joint, two children, earned 21,733, AGI 18,660:
  # 11% x 21,733 = 2,390.63, capped at the 2,213 maximum (both incomes
  # below the 33,720 phase-out start)
  run_case('MN', 2021,
           list(agi = 18660, filing_status = 2, age2 = 40, wages1 = 21733,
                ei1 = 21733, n_dep = 2, n_dep_eitc = 2, dep_age1 = 8,
                dep_age2 = 10),
           expect = list(st_earned_credit = 2213),
           label = 'MN-7h WFC phase-in on earned income when AGI is lower')

  # MN-8: 2024 M1CWFC: MFJ, 2 kids under 18, earned = AGI = 50,000:
  # 2 x 1,750 + 4% x 9,220 = 3,868.80, less 12% x (50,000 - 36,880) =
  # 1,574.40 -> 2,294.40 refundable. Taxable = 50,000 - 29,150 - 10,100
  # = 10,750 -> tax 575.125
  run_case('MN', 2024,
           list(agi = 50000, filing_status = 2, age2 = 40, n_dep = 2,
                n_dep_ctc = 2, n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8,
                wages1 = 30000, wages2 = 20000, ei1 = 30000, ei2 = 20000),
           expect = list(st_ctc = 2294.4,
                         liab_st_iit = 10750 * 0.0535 - 2294.4),
           label = 'MN-8 M1CWFC combined credit')

  # MN-8b: from TY2023 a separate filer with a qualifying child qualifies
  # for M1CWFC under the separated-spouse exception (2024 M1CWFC
  # instructions; living apart assumed). One child aged 8, earned = AGI =
  # 10,000: 1,750 + 4% x 9,220 = 2,118.80, below the 31,090 threshold
  run_case('MN', 2024,
           list(agi = 10000, filing_status = 3, n_dep = 1, n_dep_ctc = 1,
                dep_age1 = 8, wages1 = 10000, ei1 = 10000),
           expect = list(st_ctc = 2118.8),
           label = 'MN-8b M1CWFC separate filer with a qualifying child')

  # MN-8c: a childless separate filer stays ineligible for M1CWFC (the
  # exception requires a qualifying child), so even the 4% earned-income
  # part is zero
  run_case('MN', 2024,
           list(agi = 10000, filing_status = 3, wages1 = 10000, ei1 = 10000),
           expect = list(st_ctc = 0),
           label = 'MN-8c M1CWFC childless separate filer barred')

  # MN-8d: through TY2022 Minnesota reads the IRC as of December 31, 2018
  # (290.01 subd. 31; 290.0111 adopts only ARPA sec. 9042), so the pre-ARPA
  # 32(d) bar holds: a separate filer with two children gets no WFC
  run_case('MN', 2022,
           list(agi = 15000, filing_status = 3, wages1 = 15000, ei1 = 15000,
                n_dep = 2, n_dep_eitc = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_earned_credit = 0),
           label = 'MN-8d WFC separate filer barred through TY2022')

  # MN-9: 2022 marriage credit: MFJ earned 60,000/40,000, AGI 100,000.
  # Taxable 74,200; share1 = 40,000 - 12,900 = 27,100 (single tax
  # 1,449.85), share2 = 47,100 (single tax 2,795.64); joint tax 4,450.375
  # -> credit 204.885, nonrefundable
  run_case('MN', 2022,
           list(agi = 100000, filing_status = 2, age2 = 40,
                wages1 = 60000, wages2 = 40000, ei1 = 60000, ei2 = 40000),
           expect = list(st_marriage_credit = 204.885,
                         liab_st_iit = 4450.375 - 204.885),
           label = 'MN-9 marriage credit')

  # MN-9b: M1MA lines 3-4 count taxable pensions and Social Security, whose
  # owner is unobserved, so each spouse is credited half. Wages 20,000 (one
  # spouse) + taxable pensions 80,000: spouse incomes 60,000 / 40,000, the
  # same lesser income and taxable income (74,200) as MN-9 -> 204.885
  run_case('MN', 2022,
           list(agi = 100000, filing_status = 2, age2 = 40,
                wages1 = 20000, ei1 = 20000, txbl_pens_dist = 80000),
           expect = list(st_marriage_credit = 204.885),
           label = 'MN-9b marriage credit with retirement income split')

  # MN-10: 2024 NIIT + flat 80% deduction cut: single, AGI 2.1M (NII =
  # 1.65M -> 1% x 650,000 = 6,500); AGI > 1,053,750 -> std = 20% x 14,575.
  # The 15% US-obligation share of 50,000 interest (7,500) comes off the
  # base, shrinking the top-bracket slice
  run_case('MN', 2024,
           list(agi = 2100000, wages1 = 450000, ei1 = 450000,
                kg_lt = 1500000, div_ord = 100000, txbl_int = 50000),
           expect = list(st_ded = 0.20 * 14575,
                         liab_st_iit = 31690 * 0.0535 + 72400 * 0.068 +
                                       89150 * 0.0785 + 1896345 * 0.0985 +
                                       6500),
           label = 'MN-10 NIIT + flat 80% limitation')

  # MN-11: 2023 dependent care cap: MFJ AGI 70,000, expenses 6,000: M1CD
  # credit .20 x 6,000 = 1,200; cap = 1,200 - 5% x 10,790 = 660.50.
  # M1CWFC fully phased out at this income (3,850 - 4,200 < 0). Taxable =
  # 70,000 - 27,650 - 9,600
  run_case('MN', 2023,
           list(agi = 70000, filing_status = 2, age2 = 40, n_dep = 2,
                n_dep_ctc = 2, n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8,
                wages1 = 40000, wages2 = 30000, ei1 = 40000, ei2 = 30000,
                care_exp = 6000, cdctc_nonref = 1200),
           expect = list(st_cdctc = 660.5, st_ctc = 0,
                         liab_st_iit = 32750 * 0.0535 - 660.5),
           label = 'MN-11 dependent care cap')

  # MN-11b: the M1CD credit does not depend on the federal credit being
  # claimed. 2023 head of household, one child aged 4, wages = AGI =
  # 18,439, expenses 3,000, no federal tax (federal credit claimed 0):
  # Table 3 decimal .33 (17,000-19,000) x 3,000 = 990, refundable
  run_case('MN', 2023,
           list(agi = 18439, filing_status = 4, n_dep = 1, n_dep_ctc = 1,
                dep_age1 = 4, wages1 = 18439, ei1 = 18439, care_exp = 3000,
                cdctc_nonref = 0),
           expect = list(st_cdctc = 990),
           label = 'MN-11b M1CD paid without a federal credit')

  # MN-11c: Minnesota did not adopt the ARPA 2021 expansion. Head of
  # household, one child aged 4, AGI 30,000, expenses 8,000: 2021 M1CD
  # Table 3 decimal .27 (29,000-31,000) x the $3,000 limit = 810, where
  # the ARPA federal credit would be 50% x 8,000 = 4,000
  run_case('MN', 2021,
           list(agi = 30000, filing_status = 4, n_dep = 1, n_dep_ctc = 1,
                dep_age1 = 4, wages1 = 30000, ei1 = 30000, care_exp = 8000,
                cdctc_ref = 4000),
           expect = list(st_cdctc = 810),
           label = 'MN-11c M1CD pre-ARPA in 2021')

  # MN-12: M1CWFC childless phase-out at the GENERAL 12% rate (2024 form
  # line 13: 9% only with older children and no young children --
  # verified from the published schedule 2026-08-11). Single, wages
  # 33,000: WFC 4% x 9,220 = 368.80 less 12% x (33,000 - 31,090) =
  # 229.20 -> 139.60
  run_case('MN', 2024,
           list(agi = 33000, txbl_inc = 18400, wages1 = 33000, ei1 = 33000),
           expect = list(st_ctc = 139.60),
           label = 'MN-12 childless M1CWFC 12% phase-out')

  # MN-12b/12c: the M1CWFC childless age band, 19-64 (290.0671 subd.
  # 1(a)(1); 2024 M1CWFC "Am I eligible?"). Single, wages 5,000: aged 19,
  # 4% x 5,000 = 200; aged 70, zero
  run_case('MN', 2024,
           list(agi = 5000, age1 = 19, wages1 = 5000, ei1 = 5000),
           expect = list(st_ctc = 200),
           label = 'MN-12b childless M1CWFC at 19')
  run_case('MN', 2024,
           list(agi = 5000, age1 = 70, wages1 = 5000, ei1 = 5000),
           expect = list(st_ctc = 0),
           label = 'MN-12c childless M1CWFC barred at 65+')

  # MN-12d/12e: the investment-income limit gates the whole schedule,
  # child amounts included (290.0661 subd. 2; 2024 limit $11,600). Single,
  # one child aged 8, wages 10,000: interest 11,000 -> 1,750 + 4% x 9,220
  # = 2,118.80 (AGI 21,000 below the 31,090 threshold); interest 12,000
  # -> zero
  run_case('MN', 2024,
           list(agi = 21000, wages1 = 10000, ei1 = 10000, txbl_int = 11000,
                n_dep = 1, n_dep_ctc = 1, n_dep_eitc = 1, dep_age1 = 8),
           expect = list(st_ctc = 2118.8),
           label = 'MN-12d M1CWFC investment income under the limit')
  run_case('MN', 2024,
           list(agi = 22000, wages1 = 10000, ei1 = 10000, txbl_int = 12000,
                n_dep = 1, n_dep_ctc = 1, n_dep_eitc = 1, dep_age1 = 8),
           expect = list(st_ctc = 0),
           label = 'MN-12e M1CWFC investment income over the limit')

  # MN-12f/12g: a qualifying older child must be younger than the filer
  # (IRC 152(c)(3)(A)). Head of household with a 21-year-old dependent,
  # wages 10,000: filer aged 45 -> 970 + 4% x 9,220 = 1,338.80; filer aged
  # 20 -> no qualifying child, the childless 368.80 only
  run_case('MN', 2024,
           list(agi = 10000, filing_status = 4, age1 = 45, n_dep = 1,
                dep_age1 = 21, wages1 = 10000, ei1 = 10000),
           expect = list(st_ctc = 1338.8),
           label = 'MN-12f M1CWFC older child younger than the filer')
  run_case('MN', 2024,
           list(agi = 10000, filing_status = 4, age1 = 20, n_dep = 1,
                dep_age1 = 21, wages1 = 10000, ei1 = 10000),
           expect = list(st_ctc = 368.8),
           label = 'MN-12g M1CWFC older dependent not younger than the filer')

  # MN-13: 2026 M1CWFC amounts. Joint, two children, earned = AGI = 50,000:
  # 2 x 1,800 + 4% x 9,690 = 3,987.60, less 12% x (50,000 - 38,770) =
  # 1,347.60 -> 2,640. Head with a 21-year-old: 1,020 + 387.60, less 9% x
  # (40,000 - 32,680) = 658.80 -> 748.80
  run_case('MN', 2026,
           list(agi = 50000, filing_status = 2, age2 = 40, n_dep = 2,
                n_dep_ctc = 2, n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8,
                wages1 = 30000, wages2 = 20000, ei1 = 30000, ei2 = 20000),
           expect = list(st_ctc = 2640),
           label = 'MN-13a 2026 M1CWFC amounts, joint')
  run_case('MN', 2026,
           list(agi = 40000, filing_status = 4, age1 = 45, n_dep = 1,
                dep_age1 = 21, wages1 = 40000, ei1 = 40000),
           expect = list(st_ctc = 748.80),
           label = 'MN-13b 2026 M1CWFC amounts, older child')

  #--------------------------------------------------------------------------
  # Maryland (Form 502, state lines only) -- 15%-of-AGI std deduction,
  # banded exemptions, pension exclusion less gross SS, EITC options,
  # CTC, senior credit, 2025 brackets + capital-gains surtax
  #--------------------------------------------------------------------------

  # MD-1: 2024 single, FAGI 50,000. Std = clamp(7,500; 1,800-2,700) =
  # 2,700; exemption 3,200 -> taxable 44,100; tax = 90 + 4.75% x 41,100
  run_case('MD', 2024, list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(st_ded = 2700, st_exempt = 3200,
                         liab_st_iit = 90 + 0.0475 * 41100),
           label = 'MD-1 percent std deduction')

  # MD-2: 2019 pension exclusion less GROSS SS: single 70, pension 30,000,
  # gross SS 20,000 (taxable 10,000), FAGI 40,000. Exclusion = min(30,000,
  # 31,100 - 20,000) = 11,100; MD AGI = 18,900; std = 2,250 (max);
  # exemptions 3,200 + 1,000 aged -> taxable 12,450
  run_case('MD', 2019,
           list(agi = 40000, age1 = 70, txbl_pens_dist = 30000,
                txbl_ss = 10000, gross_ss = 20000),
           expect = list(st_agi = 18900,
                         liab_st_iit = 90 + 0.0475 * 9450),
           label = 'MD-2 pension exclusion with gross-SS offset')

  # MD-3: 2023 exemption bands: MFJ FAGI 160,000, 2 deps -> $1,600 per
  # exemption (150-175k band) x 4 = 6,400; std max 5,150; taxable 148,450
  run_case('MD', 2023,
           list(agi = 160000, filing_status = 2, age2 = 40, n_dep = 2,
                dep_age1 = 8, dep_age2 = 10, wages1 = 160000, ei1 = 160000),
           expect = list(st_exempt = 6400, st_ded = 5150,
                         liab_st_iit = 90 + 0.0475 * 145450),
           label = 'MD-3 banded exemption phase-down')

  # MD-4: 2021 childless EITC (18A.1): single 30, federal EIC 1,000 ->
  # 100% capped at 530, refundable. FAGI 15,000: taxable 9,550, tax
  # 401.125 -> liab -128.875
  run_case('MD', 2021,
           list(agi = 15000, age1 = 30, wages1 = 15000, ei1 = 15000,
                eitc = 1000),
           expect = list(st_eitc = 530,
                         liab_st_iit = (90 + 0.0475 * 6550) - 530),
           label = 'MD-4 childless EITC capped')

  # MD-4b: the 100% childless credit starts in TY2020 (10-704(b)(3) as
  # enacted by 2021 ch. 39: "after December 31, 2019"), capped at 530
  run_case('MD', 2020,
           list(agi = 15000, age1 = 30, wages1 = 15000, ei1 = 15000,
                eitc = 1000),
           expect = list(st_eitc = 530),
           label = 'MD-4b childless EITC in TY2020')

  # MD-4c/4d/4e: from TY2018 a childless filer under the federal minimum age
  # claims the state EITC on the federal credit recomputed without the age
  # test (10-704(b)(3), 2018 ch. 612). Single aged 22, wages 5,000, no
  # federal EIC: recomputed credit 7.65% x 5,000 = 382.50 (phase-in). 2019:
  # tax 2% x (5,000 - 1,500 - 3,200) = 6, so the refundable 28% option
  # (107.10) beats the 50% nonrefundable one (benefit 6). Checked on
  # liability: since 2026-10-09 st_eitc reports the line-22 credit plus the
  # refundable excess (191.25 + 101.10), not the chosen option. 2017: no
  # disregard yet. Aged 66: over the federal maximum age, still barred
  run_case('MD', 2019,
           list(agi = 5000, age1 = 22, wages1 = 5000, ei1 = 5000, eitc = 0),
           expect = list(liab_st_iit = 6 - 0.28 * 382.5),
           label = 'MD-4c childless EITC under 25 from TY2018')
  run_case('MD', 2017,
           list(agi = 5000, age1 = 22, wages1 = 5000, ei1 = 5000, eitc = 0),
           expect = list(st_eitc = 0),
           label = 'MD-4d childless EITC under 25 barred in TY2017')
  run_case('MD', 2019,
           list(agi = 5000, age1 = 66, wages1 = 5000, ei1 = 5000, eitc = 0),
           expect = list(st_eitc = 0),
           label = 'MD-4e childless EITC over the federal maximum age')

  # MD-5: 2023 EITC option choice: HoH, 2 kids, federal EIC 6,000, FAGI
  # 25,000. Tax 500.875; alt (45% refundable = 2,700) beats the capped
  # nonrefundable benefit -> refundable 2,700. Since 2026-10-09 st_eitc is
  # line 22 (3,000, absorbing the tax) plus the refundable excess (2,700 -
  # tax); liability unchanged. CTC zero (FAGI > 15,000)
  run_case('MD', 2023,
           list(agi = 25000, filing_status = 4, n_dep = 2, n_dep_eitc = 2,
                n_dep_ctc = 2, dep_age1 = 3, dep_age2 = 5, wages1 = 25000,
                ei1 = 25000, eitc = 6000),
           expect = list(st_eitc = 3000 + (2700 - (90 + 0.0475 * 8650)),
                         st_ctc = 0,
                         liab_st_iit = (90 + 0.0475 * 8650) - 2700),
           label = 'MD-5 refundable EITC option + CTC cliff')

  # MD-6: 2023 CTC eligible: single, 1 child age 2, FAGI 12,000 <= 15,000
  # -> $500 refundable; EITC alt 45% x 3,000 = 1,350 beats min(tax, 1,500)
  run_case('MD', 2023,
           list(agi = 12000, n_dep = 1, n_dep_eitc = 1, n_dep_ctc = 1,
                dep_age1 = 2, wages1 = 12000, ei1 = 12000, eitc = 3000),
           expect = list(st_ctc = 500,
                         st_eitc = 1500 + (1350 - (90 + 0.0475 * 800)),
                         liab_st_iit = (90 + 0.0475 * 800) - 1350 - 500),
           label = 'MD-6 CTC under-6')

  # MD-7: 2022 senior credit, one-65+ joint tier: MFJ 70/62, FAGI 80,000
  # -> $1,000 (not 1,750); std 4,850, exemptions 6,400 + 1,000 aged
  run_case('MD', 2022,
           list(agi = 80000, filing_status = 2, age1 = 70, age2 = 62,
                wages1 = 80000, ei1 = 80000),
           expect = list(st_senior_credit = 1000,
                         liab_st_iit = (90 + 0.0475 * 64750) - 1000),
           label = 'MD-7 senior credit one-65 tier')

  # MD-8: 2025 new brackets + 2% capital-gains surtax: single FAGI 1.5M
  # (300k wages + 1.2M LTCG); flat std 3,350; exemptions 0. Tax at
  # 1,496,650 = 58,385 + 6.5% x 496,650; surtax 2% x 1.2M
  run_case('MD', 2025,
           list(agi = 1500000, wages1 = 300000, ei1 = 300000,
                kg_lt = 1200000),
           expect = list(st_ded = 3350,
                         liab_st_iit = 58385 + 0.065 * 496650 +
                                       0.02 * 1200000),
           label = 'MD-8 2025 brackets + capital-gains surtax')

  # MD-9: 2019 two-income subtraction + itemized: MFJ 60k/40k wages,
  # itemizers with 20,000 of MD-allowed components (mortgage 8,000 +
  # charity 6,000 + property 6,000); MD AGI = 100,000 - 1,200; itemized
  # beats std 4,550; taxable 72,400
  run_case('MD', 2019,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, itemizing = 1,
                item_ded = 24000, item_ded_ex_limits = 24000,
                salt_item_ded = 10000, salt_prop = 6000,
                salt_inc_sales = 7000, mort_int_item_ded = 8000,
                char_item_ded = 6000, std_ded = 24400),
           expect = list(st_agi = 98800, st_ded = 20000,
                         liab_st_iit = 90 + 0.0475 * 69400),
           label = 'MD-9 two-income subtraction + itemized')

  # MD-10: dependent-care expense subtraction (Form 502 line 9, encoded
  # via the VA care_exp_ded machinery): MFJ 30k/30k wages, 2 qualifying
  # deps (3, 6), 4,000 of care expenses -> full 4,000 allowed (cap 6,000).
  # MD AGI = 60,000 - 1,200 two-income sub = 58,800; std = 15% capped at
  # 4,550; exemptions 3,200 x 4; taxable 58,800 - 4,550 - 4,000 - 12,800
  # = 37,450 -> 90 + 4.75% x 34,450
  run_case('MD', 2019,
           list(agi = 60000, filing_status = 2, age2 = 40, wages1 = 30000,
                wages2 = 30000, ei1 = 30000, ei2 = 30000, n_dep = 2,
                dep_age1 = 3, dep_age2 = 6, care_exp = 4000,
                std_ded = 24400),
           expect = list(st_agi = 58800, st_ded = 8550,
                         liab_st_iit = 90 + 0.0475 * 34450),
           label = 'MD-10 dependent-care expense subtraction')

  # MD-11: child and dependent care credit (Form 502CR Part B; 10-716).
  # (a) 2021 single, FAGI 66,601, federal ARPA credit 4,000 claimed: 19
  #     $2,000 steps over $30,000 -> decimal 0.32 - 19 x 0.0032 = 0.2592
  #     -> 1,036.80 (PolicyEngine record 157421: 1,037); FAGI over the
  #     $52,100 refund limit, so nonrefundable
  run_case('MD', 2021,
           list(agi = 66601, wages1 = 66601, ei1 = 66601, n_dep = 1,
                dep_age1 = 5, care_exp = 14329, cdctc_ref = 4000),
           expect = list(st_cdctc = 0.2592 * 4000),
           label = 'MD-11a care credit, individual chart')
  # (b) 2024 joint, FAGI 60,000, federal credit 600: 4 $3,000 steps over
  #     $50,000 -> 0.3072 (2024 joint chart row $59,001-$62,000) -> 184.32
  run_case('MD', 2024,
           list(agi = 60000, filing_status = 2, age2 = 40, wages1 = 30000,
                wages2 = 30000, ei1 = 30000, ei2 = 30000, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 0.3072 * 600),
           label = 'MD-11b care credit, joint chart')
  # (c) 2024 head of household uses the INDIVIDUAL cap: FAGI 109,500 >
  #     $109,300 -> no credit
  run_case('MD', 2024,
           list(agi = 109500, filing_status = 4, wages1 = 109500,
                ei1 = 109500, n_dep = 1, dep_age1 = 4, care_exp = 3000,
                cdctc_nonref = 600),
           expect = list(st_cdctc = 0),
           label = 'MD-11c care credit, head of household above the cap')
  # (d) 2018 old law: 32.5% less 10% of itself per $1,000 over $41,000;
  #     FAGI 45,500 -> 5 steps -> 0.1625 x 600 = 97.50
  run_case('MD', 2018,
           list(agi = 45500, wages1 = 45500, ei1 = 45500, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 0.1625 * 600),
           label = 'MD-11d care credit, pre-2019 law')
  # (e) 2021 head of household, FAGI 8,000, federal ARPA credit 4,000: full
  #     0.32 -> 1,280, refundable (FAGI under $52,100) against zero tax
  #     (Worksheet 21B). Filer aged 70 so the childless earned income
  #     credit (ages 25-64) cannot ride along
  run_case('MD', 2021,
           list(agi = 8000, filing_status = 4, age1 = 70, wages1 = 8000, ei1 = 8000,
                n_dep = 1, dep_age1 = 4, care_exp = 9000, cdctc_ref = 4000),
           expect = list(st_cdctc = 1280, liab_st_iit = -1280),
           label = 'MD-11e care credit refunded below the income limit')
  # (f) Worksheet 21B refunds only the excess over Maryland tax before
  #     credits. PolicyEngine record 12337 (2023 single, FAGI 22,982, one
  #     child, $3,310 of care, federal care credit 913, federal EIC 3,769):
  #     Maryland AGI 19,982 after the $3,000 care subtraction; deduction
  #     2,550; exemptions 6,400; taxable 11,032 -> tax 471.52. The 50% EIC
  #     absorbs it; the care credit (0.32 x 913 = 292.16) is below the tax,
  #     so nothing is refundable and it is lost; the refundable EIC option
  #     pays 0.45 x 3,769 - 471.52. PolicyEngine: -1,224
  run_case('MD', 2023,
           list(agi = 22982, wages1 = 22982, ei1 = 22982, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 5, care_exp = 3310,
                cdctc_nonref = 913, eitc = 3769),
           expect = list(st_cdctc = 0.32 * 913,
                         liab_st_iit = 471.52 - 0.45 * 3769),
           label = 'MD-11f care credit refundable only above pre-credit tax')

  # MD-12: poverty level credit (10-709, Worksheet 18B). (a) PolicyEngine
  # record 94312, 2024 single aged 22, wages 18,817, one adult dependent
  # (no EIC child; the childless EIC is phased out at this income): two
  # persons, guideline $20,440 > 18,817 -> 5% x 18,817 = 940.85, capped
  # at the 409 of tax -> zero (PolicyEngine: 0)
  run_case('MD', 2024,
           list(agi = 18817, age1 = 22, wages1 = 18817, ei1 = 18817,
                n_dep = 1, dep_age1 = 24),
           expect = list(st_pov_credit = 0.05 * 18817, liab_st_iit = 0),
           label = 'MD-12a poverty level credit, adult dependent')
  # (b) one person, wages 16,000 >= the $15,060 guideline -> none
  run_case('MD', 2024,
           list(agi = 16000, age1 = 40, wages1 = 16000, ei1 = 16000),
           expect = list(st_pov_credit = 0),
           label = 'MD-12b poverty level credit, above the guideline')
  # (c) childless credit and poverty credit together, PolicyEngine record
  #     11515 (2021 single aged 33, wages 11,552, federal EIC 1,502): tax
  #     90 + 4.75% x (11,552 - 1,733 - 3,200 - 3,000) = 261.90; childless
  #     credit 530 (capped) absorbs it on line 22 and refunds only 530 -
  #     261.90; the poverty credit (577.60) finds no tax left.
  #     PolicyEngine: -268
  run_case('MD', 2021,
           list(agi = 11552, age1 = 33, wages1 = 11552, ei1 = 11552,
                eitc = 1502),
           expect = list(st_pov_credit = 0.05 * 11552,
                         liab_st_iit = (90 + 0.0475 * 3619) - 530),
           label = 'MD-12c childless credit refundable only above the tax')
  # (d) Worksheet 18B line 2 excludes a business loss: 2024 single, wages
  #     15,000 and a Schedule C loss of 5,000 (AGI 10,000). Earned income
  #     is 15,000, under the $15,060 guideline -> 5% x 15,000 = 750, not
  #     5% of the netted 10,000
  run_case('MD', 2024,
           list(agi = 10000, age1 = 40, wages1 = 15000, sole_prop = -5000, sole_prop1 = -5000,
                ei1 = 10000),
           expect = list(st_pov_credit = 750),
           label = 'MD-12d poverty level credit ignores a Schedule C loss')
  # (e) the loss cannot buy eligibility: wages 20,000 and a 15,000 loss
  #     (AGI 5,000). Line 4 takes the larger of 20,000 and the income base,
  #     above the guideline -> none
  run_case('MD', 2024,
           list(agi = 5000, age1 = 40, wages1 = 20000, sole_prop = -15000, sole_prop1 = -15000,
                ei1 = 5000),
           expect = list(st_pov_credit = 0),
           label = 'MD-12e poverty level credit, loss does not create eligibility')

  # MD-13: dependent aged 65+ earns a second dependent exemption (Form
  # 502B). PolicyEngine record 45802 (2024 single, FAGI 51,571, one
  # dependent aged 80): exemptions 3 x 3,200 = 9,600 (PolicyEngine owes
  # 3,200 x 4.75% = 152 less than we did without it)
  run_case('MD', 2024,
           list(agi = 51571, age1 = 54, wages1 = 51571, ei1 = 51571,
                n_dep = 1, dep_age1 = 80),
           expect = list(st_exempt = 9600),
           label = 'MD-13 extra exemption for a dependent 65 or over')

  #--------------------------------------------------------------------------
  # Wisconsin (Form 1) -- sliding standard deduction (HoH single-floor),
  # 30% LTCG exclusion, itemized-deduction credit, married couple credit,
  # child-keyed EITC, school property tax credit, $5k retirement exclusion
  #--------------------------------------------------------------------------

  # WI-1: 2024 single, WI income 50,000. SD = 13,230 - 12% x 30,930 =
  # 9,518.40; exemption 700 -> taxable 39,781.60
  run_case('WI', 2024, list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(st_ded = 13230 - 0.12 * 30930,
                         liab_st_iit = 14320 * 0.035 + 14320 * 0.044 +
                                       (39781.6 - 28640) * 0.053),
           label = 'WI-1 sliding standard deduction')

  # WI-2: 2024 HoH floors at the single schedule: WI income 80,000 -> HoH
  # slide 3,371.61 < single slide 5,918.40 -> SD 5,918.40; exemptions
  # 2 x 700; single rate schedule
  run_case('WI', 2024,
           list(agi = 80000, filing_status = 4, n_dep = 1, dep_age1 = 10,
                wages1 = 80000, ei1 = 80000),
           expect = list(st_ded = 13230 - 0.12 * 60930,
                         liab_st_iit = 14320 * 0.035 + 14320 * 0.044 +
                                       (80000 - 5918.4 - 1400 - 28640) * 0.053),
           label = 'WI-2 HoH single-schedule floor')

  # WI-3: 2022 30% LTCG exclusion: 40,000 wages + 20,000 LTCG -> exclusion
  # 6,000; WI income 54,000; SD 7,348.80; taxable 45,951.20
  run_case('WI', 2022,
           list(agi = 60000, wages1 = 40000, ei1 = 40000, kg_lt = 20000),
           expect = list(st_agi = 54000,
                         liab_st_iit = 12760 * 0.0354 + 12760 * 0.0465 +
                                       (45951.2 - 25520) * 0.053),
           label = 'WI-3 30% capital gain exclusion')

  # WI-4: 2024 itemized-deduction credit + married couple credit: MFJ
  # 60k/30k wages, charitable 8,000 + mortgage 9,000. SD 12,132.71;
  # credit = 5% x (17,000 - 12,132.71); married couple = min(3% x 30,000,
  # 480) = 480
  run_case('WI', 2024,
           list(agi = 90000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 30000, ei1 = 60000, ei2 = 30000,
                char_item_ded = 8000, mort_int_item_ded = 9000),
           expect = list(st_item_credit = 0.05 * (17000 - (24490 - 0.19778 * 62480)),
                         st_twoearner_credit = 480,
                         liab_st_iit = 19090 * 0.035 + 19100 * 0.044 +
                                       (90000 - (24490 - 0.19778 * 62480) -
                                        1400 - 38190) * 0.053 -
                                       0.05 * (17000 - (24490 - 0.19778 * 62480)) -
                                       480),
           label = 'WI-4 itemized credit + married couple credit')

  # WI-5: 2021 EITC by child count: HoH, 2 kids, federal EIC 5,000 ->
  # 11% = 550 refundable. SD (HoH slide binds) 13,603.17; taxable
  # 4,296.83 at 3.54%
  run_case('WI', 2021,
           list(agi = 20000, filing_status = 4, n_dep = 2, n_dep_eitc = 2,
                dep_age1 = 6, dep_age2 = 9, wages1 = 20000, ei1 = 20000,
                eitc = 5000),
           expect = list(st_eitc = 550,
                         liab_st_iit = (20000 - (14470 - 0.22515 * 3850) -
                                        2100) * 0.0354 - 550),
           label = 'WI-5 child-keyed EITC')

  # WI-6: 2019 one-time rates + school property tax credit: single WI
  # income 40,000, property taxes 3,000 -> credit min(360, 300) = 300;
  # SD 7,939.20; taxable 31,360.80 at 3.86/5.04/6.27
  run_case('WI', 2019,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, salt_prop = 3000),
           expect = list(liab_st_iit = 11760 * 0.0386 + 11760 * 0.0504 +
                                       (31360.8 - 23520) * 0.0627 - 300),
           label = 'WI-6 2019 rates + school property tax credit')

  # WI-7: 2019 $5,000 retirement exclusion at 65+ under the FAGI cliff:
  # single 70, pension 14,000 (FAGI < 15,000) -> WI income 9,000; SD
  # above income -> zero tax
  run_case('WI', 2019,
           list(agi = 14000, age1 = 70, txbl_pens_dist = 14000),
           expect = list(st_agi = 9000, liab_st_iit = 0),
           label = 'WI-7 retirement exclusion cliff')

  # WI-8: 2022 dependent-care credit (2021 Act 58): 50% of the federal
  # CDCTC, nonrefundable. Federal credit 600 -> WI 300
  run_case('WI', 2022,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, n_dep = 1,
                dep_age1 = 4, cdctc_nonref = 600, cdctc_potential = 600, care_exp = 3000),
           expect = list(st_cdctc = 300),
           label = 'WI-8 dependent-care 50% match')

  # WI-9: TY2024 Schedule WI-2441: 100% of a federal-formula credit on up to
  # $10,000 of expenses (one child). Wages = AGI = 40,000, expenses 12,000:
  # .22 x 10,000 = 2,200
  run_case('WI', 2024,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, n_dep = 1,
                dep_age1 = 4, care_exp = 12000, cdctc_nonref = 600),
           expect = list(st_cdctc = 2200),
           label = 'WI-9 2024 Schedule WI-2441 own computation')

  # WI-10: unemployment compensation worksheet (Schedule SB line 3). 2021
  # head of household, wages 12,000 and benefits 20,000 (AGI 32,000): line 7
  # = 32,000 - 12,000 = 20,000, half = 10,000, taxable = min(20,000,
  # 10,000), subtraction 10,000
  run_case('WI', 2021,
           list(agi = 32000, filing_status = 4, wages1 = 12000, ei1 = 12000,
                ui = 20000, n_dep = 1, dep_age1 = 12),
           expect = list(st_subtractions = 10000),
           label = 'WI-10 unemployment compensation worksheet')

  # WI-9: net capital loss addback (71.05(10)(c)): the federal return
  # deducts the full $3,000 net loss; WI allows $500/year through 2022,
  # so $2,500 is added back on Schedule I. Single, wages 55,000,
  # kg_lt -3,000 -> FAGI 52,000, WI income 54,500. TAXSIM applies the
  # same add-back (probe-verified 2026-08-11)
  run_case('WI', 2019,
           list(agi = 52000, age1 = 30, wages1 = 55000, ei1 = 55000,
                kg_lt = -3000),
           expect = list(st_additions = 2500, st_agi = 54500),
           label = 'WI-9 $500 capital loss limit addback')

  #--------------------------------------------------------------------------
  # Kansas (K-40) -- SB 30 2017 retroactive schedule, low-income zero-tax
  # cliff via base_amounts, SB 1 2024 restructure, SS $75k cliff, 17% EITC
  #--------------------------------------------------------------------------

  # KS-1: 2017 SB 30 retroactive schedule, single top bracket. TI =
  # 40,000 - 3,000 - 2,250 = 34,750 -> 1,170 + 5.2% x 4,750 = 1,417
  # (2017 worksheet: 5.2% x 34,750 - 390 = 1,417)
  # KS-F1..F4 (2026-10-13): food sales tax credit (79-32,271) on the generic
  # per-person credit with the eligibility gate. F1: 2020 MFJ, filer 60, one
  # dependent aged 10, AGI 25,000 -> 3 qualified exemptions x $125 = 375,
  # nonrefundable. F2: the same couple at AGI 30,616 is $1 over the ceiling.
  # F3: a childless 30-year-old single at AGI 20,000 fails the gate. F4: a
  # dependent aged 19 does not count (under-18 rule) but a 56-year-old filer
  # still qualifies; and TY2025 pays nothing.
  run_case('KS', 2020, list(filing_status = 2, age1 = 60, age2 = 58, agi = 25000,
                            n_dep = 1, dep_age1 = 10),
           expect = list(st_percap_credit = 375),
           label = 'KS-F1 2020 food sales tax credit, 3 exemptions')
  run_case('KS', 2020, list(filing_status = 2, age1 = 60, age2 = 58, agi = 30616,
                            n_dep = 1, dep_age1 = 10),
           expect = list(st_percap_credit = 0),
           label = 'KS-F2 2020 food credit: AGI one dollar over $30,615')
  run_case('KS', 2020, list(age1 = 30, agi = 20000),
           expect = list(st_percap_credit = 0),
           label = 'KS-F3 2020 food credit: childless under-55 single ineligible')
  run_case('KS', 2020, list(age1 = 56, agi = 20000, n_dep = 1, dep_age1 = 19),
           expect = list(st_percap_credit = 125),
           label = 'KS-F4 2020 food credit: 56-year-old qualifies, 19-year-old dependent does not count')
  run_case('KS', 2025, list(age1 = 56, agi = 20000),
           expect = list(st_percap_credit = 0),
           label = 'KS-F5 2025 food credit gone')
  # KS-F3b: the same childless under-55 single qualifies through the disabled
  # prong once the disabled1 optional data column is live (S43 overlay)
  run_case('KS', 2020, list(age1 = 30, agi = 20000, disabled1 = TRUE),
           expect = list(st_percap_credit = 125),
           label = 'KS-F3b 2020 food credit: disabled prong live via the overlay')
  # KS-F6: ordering without an EITC -- a 60-year-old single at AGI 20,000
  # (2020 TI 20,000 - 3,000 - 2,250 = 14,750 -> 3.1% x 14,750 = 457.25,
  # i.e. 457.25 of tax) takes the full $125 against tax: 332.25
  run_case('KS', 2020, list(age1 = 60, agi = 20000),
           expect = list(st_percap_credit = 125, liab_st_iit = 332.25),
           label = 'KS-F6 2020 food credit nets against tax when no EITC precedes it')

  run_case('KS', 2017, list(agi = 40000),
           expect = list(st_agi = 40000, st_txbl_inc = 34750,
                         liab_st_iit = 1417.00),
           label = 'KS-1 2017 SB 30 retroactive schedule')

  # KS-2/KS-2b: the 2017 MFJ zero-tax cliff at $12,500 taxable -- the
  # booklet table gives 0 through 12,500, then taxes the FULL amount
  # (362.50 + 2.9% x 100 = 2.9% x 12,600)
  run_case('KS', 2017, list(filing_status = 2, age2 = 40, agi = 24400),
           expect = list(st_txbl_inc = 12400, liab_st_iit = 0),
           label = 'KS-2 2017 MFJ below the $12,500 zero-tax cliff')
  run_case('KS', 2017, list(filing_status = 2, age2 = 40, agi = 24600),
           expect = list(st_txbl_inc = 12600, liab_st_iit = 365.40),
           label = 'KS-2b 2017 MFJ cliff: full-amount tax at $12,600')

  # KS-3: 2024 SB 1: two brackets + new std/exemptions + 50% CDCTC. TI =
  # 100,000 - 8,240 - (18,320 + 2 x 2,320) = 68,800 -> 2,392 + 5.58% x
  # 22,800 = 3,664.24; less 50% x 1,200 care credit
  run_case('KS', 2024,
           list(filing_status = 2, age1 = 40, age2 = 38, agi = 100000,
                n_dep = 2, dep_age1 = 8, dep_age2 = 10, cdctc_nonref = 1200),
           expect = list(st_txbl_inc = 68800, st_cdctc = 600,
                         liab_st_iit = 3064.24),
           label = 'KS-3 2024 SB 1 two-bracket + new std/exemptions + 50% CDCTC')

  # KS-4/KS-4b: 2021 HoH SS $75k cliff pair + 17% refundable EITC.
  # Under: AGI 25,000 -> subtract taxable SS 5,000; TI = 20,000 - 6,000 -
  # (4,500 HoH base+addl + 2 x 2,250) = 5,000 -> 77.50 + 3.1% x 2,500 =
  # 155; EITC 17% x 5,000 = 850 refundable -> -695. The food sales tax
  # credit (3 exemptions x $125 = 375, nonrefundable) is computed but
  # ORDERED AFTER the EITC (K-40 lines 17-19): the EITC already covers the
  # 155 of tax, so the food credit applies to nothing and the refund stays
  # 850 - 155 = 695.
  # Over: AGI 76,000 -> no subtraction; TI = 61,000 -> 1,252.50 + 5.7% x
  # 31,000 = 3,019.50
  run_case('KS', 2021,
           list(filing_status = 4, agi = 25000, txbl_ss = 5000,
                gross_ss = 6000, n_dep = 2, dep_age1 = 8, dep_age2 = 10,
                ei1 = 20000, wages1 = 20000, eitc = 5000),
           expect = list(st_agi = 20000, st_txbl_inc = 5000, st_eitc = 850,
                         st_percap_credit = 375, liab_st_iit = -695.00),
           label = 'KS-4 2021 HoH: SS subtraction under the cliff + 17% EITC; food credit ordered after')
  # KS-4c (2026-10-24): ordering after a NONREFUNDABLE EITC subtracts it
  # once. Same unit with a federal EITC of 500 (state 85) and the EITC made
  # nonrefundable: the food credit takes the 155 - 85 = 70 left, so the
  # liability is zero (subtracting the EITC twice left it 70)
  run_case('KS', 2021,
           list(filing_status = 4, agi = 25000, txbl_ss = 5000,
                gross_ss = 6000, n_dep = 2, dep_age1 = 8, dep_age2 = 10,
                ei1 = 20000, wages1 = 20000, eitc = 500),
           expect = list(st_eitc = 85, liab_st_iit = 0),
           law_overrides = list(st_credits.eitc_refundable = 0),
           label = 'KS-4c food credit after a nonrefundable EITC')
  run_case('KS', 2021,
           list(filing_status = 4, agi = 76000, txbl_ss = 5000,
                gross_ss = 6000, n_dep = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_agi = 76000, liab_st_iit = 3019.50),
           label = 'KS-4b SS subtraction denied above $75,000 (cliff)')

  # KS-5: 2018 SB 30 itemized phase-in shares: federal itemizer with
  # mortgage 10,000 / property tax 4,000 / charity 2,000 -> KS itemized =
  # 0.5 x 10,000 + 0.5 x 4,000 + 2,000 = 9,000 (beats std 3,000). TI =
  # 60,000 - 9,000 - 2,250 = 48,750 -> 1,252.50 + 5.7% x 18,750 = 2,321.25
  run_case('KS', 2018,
           list(agi = 60000, itemizing = 1, item_ded = 26000,
                item_ded_ex_limits = 26000, mort_int_item_ded = 10000,
                salt_prop = 4000, char_item_ded = 2000, salt_item_ded = 10000,
                salt_inc_sales = 6000, std_ded = 12000),
           expect = list(st_ded = 9000, liab_st_iit = 2321.25),
           label = 'KS-5 2018 itemized component phase-in')

  #--------------------------------------------------------------------------
  # Delaware (PIT-RES) -- one schedule for every filing status, $110
  # per-exemption CREDIT, two-tier age-60 retirement exclusion, combined
  # separate filing, 20%-nonrefundable/4.5%-refundable EITC election
  #--------------------------------------------------------------------------

  # DE-R1 (2026-10-15): the 60+ exclusion's eligible retirement income is
  # dividends, net gains, interest, net rental income from real property and
  # qualified plans (PIT-RES Line 6) -- not passive pass-through income.
  # TY2019 MFJ aged 61/62, wages 69,000 + 12,500 of passive partnership
  # income and nothing eligible: no exclusion
  run_case('DE', 2019,
           list(filing_status = 2, age1 = 61, age2 = 62, agi = 81500,
                wages1 = 69000, ei1 = 69000, part_passive = 12500),
           expect = list(st_retirement_excl = 0),
           label = 'DE-R1 passive pass-through income is not eligible retirement income')
  # DE-E1 (2026-10-15): the 20% nonrefundable EITC option can only absorb the
  # tax left AFTER the $110 personal credits. TY2021 single, one dependent,
  # federal EITC 3,621: tax 237.95, personal credits 220 leave 17.95, so the
  # 20% option is worth 17.95 against 4.5% x 3,621 = 162.94 refundable ->
  # the refundable option: 237.95 - 220 - 162.94 = -144.99 (PE agrees)
  run_case('DE', 2021,
           list(agi = 12659, wages1 = 12659, ei1 = 12659, eitc = 3621,
                n_dep = 1, dep_age1 = 5),
           expect = list(st_eitc = 162.94, liab_st_iit = -144.99),
           label = 'DE-E1 EITC option valued after the personal credits')

  # DE-1: 2024 single, AGI 50,000, two dependents. Std 3,250 -> taxable
  # 46,750 in the 5.55% band: 1,001 + 5.55% x 21,750 = 2,208.125; less
  # three $110 personal credits
  run_case('DE', 2024, list(agi = 50000, n_dep = 2, dep_age1 = 8,
                            dep_age2 = 10),
           expect = list(st_agi = 50000, st_std_ded = 3250,
                         st_exempt_credit = 330, liab_st_iit = 1878.125),
           label = 'DE-1 graduated schedule and $110 personal credits')

  # DE-2: 2024 single age 67, AGI 35,000 = pension 30,000 + interest 4,000 +
  # dividends 1,000. The age-60 exclusion covers pension PLUS eligible
  # retirement income, capped 12,500; the 15% US-obligation share of
  # interest (600) also comes out -> st_agi 21,900; std 3,250 + 2,500
  # (65+) = 5,750; taxable 16,150 -> 261 + 4.8% x 6,150 = 556.20; less $110
  # personal + $110 age-60 credits
  run_case('DE', 2024,
           list(agi = 35000, age1 = 67, txbl_pens_dist = 30000,
                txbl_int = 4000, div_ord = 1000),
           expect = list(st_retirement_excl = 12500, st_agi = 21900,
                         st_std_ded = 5750, st_exempt_credit = 110,
                         st_age_credit = 110, liab_st_iit = 336.20),
           label = 'DE-2 age-60 retirement exclusion and 65+ standard deduction')

  # DE-3: 2024 single, one child, wages 6,000, federal EITC 2,040. Taxable
  # 2,750 -> 2.2% x 750 = 16.50 of tax. The 20% nonrefundable option is
  # worth min(408, 16.50) = 16.50; the 4.5% refundable option is 91.80 and
  # wins. Personal credits (220) exhaust the tax
  run_case('DE', 2024,
           list(agi = 6000, wages1 = 6000, ei1 = 6000, n_dep = 1,
                dep_age1 = 5, eitc = 2040),
           expect = list(st_eitc = 91.80, st_exempt_credit = 220,
                         liab_st_iit = -91.80),
           label = 'DE-3 EITC election: 4.5% refundable beats 20% nonrefundable')

  # DE-4: 2024 two-earner MFJ, wages 60,000 each. Joint: taxable 113,500 ->
  # 2,943.50 + 6.6% x 53,500 = 6,474.50. Combined separate (one schedule for
  # all statuses makes this valuable): each column 60,000 - 3,250 = 56,750 ->
  # 1,001 + 5.55% x 31,750 = 2,763.125, x2 = 5,526.25, which is lower; less
  # $220 of personal credits. Pins combined_sep_std_share = 0.5
  run_case('DE', 2024,
           list(filing_status = 2, age2 = 40, agi = 120000,
                wages1 = 60000, wages2 = 60000, ei1 = 60000, ei2 = 60000),
           expect = list(liab_st_iit = 5306.25),
           label = 'DE-4 married filing combined separate (per-column std)')

  # DE-5: 2024 single, one dependent, AGI 40,000, federal care credit 1,000.
  # DE child care credit = 50% x 1,000 = 500, nonrefundable. Taxable
  # 36,750 -> 1,001 + 5.55% x 11,750 = 1,653.125; less 500 care credit and
  # two $110 personal credits
  run_case('DE', 2024,
           list(agi = 40000, n_dep = 1, dep_age1 = 4, care_exp = 3000,
                cdctc_nonref = 1000),
           expect = list(st_cdctc = 500, st_exempt_credit = 220,
                         liab_st_iit = 933.125),
           label = 'DE-5 50% child and dependent care credit')

  #--------------------------------------------------------------------------
  # Rhode Island (RI-1040) -- one schedule for every filing status, own
  # indexed std/exemption BOTH phased out on a stepped 20%-per-increment
  # schedule, full-retirement-age + AGI-capped SS and pension modifications
  #--------------------------------------------------------------------------

  # RI-1: 2024 single, wages 90,000. Std 10,550 + exemption 4,950 ->
  # taxable 74,500, inside the first bracket: 3.75% x 74,500
  run_case('RI', 2024, list(agi = 90000, wages1 = 90000, ei1 = 90000),
           expect = list(st_std_ded = 10550, st_exempt = 4950,
                         st_txbl_inc = 74500, liab_st_iit = 74500 * 0.0375),
           label = 'RI-1 2024 single: schedule, own std and exemption')

  # RI-2: the stepped phase-out of BOTH the std deduction and the exemptions.
  # 2024 MFJ, 2 dependents (4 exemptions), AGI 260,000. Excess over 246,450
  # = 13,550; 13,550/7,050 = 1.922 -> ceil = 2 steps -> share 0.60.
  # Std 21,150 x 0.6 = 12,690; exemptions 19,800 x 0.6 = 11,880; taxable
  # 235,430 -> 7,587.88 + 5.99% x 59,380 = 11,144.74
  run_case('RI', 2024,
           list(filing_status = 2, age2 = 40, agi = 260000, n_dep = 2,
                dep_age1 = 8, dep_age2 = 12, wages1 = 260000, ei1 = 260000),
           expect = list(st_std_ded = 12690, st_exempt = 11880,
                         st_txbl_inc = 235430, liab_st_iit = 11144.74),
           label = 'RI-2 2024 stepped std and exemption phase-out (2 steps)')

  # RI-2b: past the cliff. AGI 275,000 -> excess 28,550 > 4 x 7,050 = 28,200
  # -> ceil(4.05) = 5 steps -> share 0; BOTH amounts zero out, so taxable
  # income is the whole 275,000. Expectation written as the continuous
  # schedule rather than the published "Pay" constants, which are rounded to
  # the cent (7,587.88 for 7,587.875) and so differ by half a cent
  run_case('RI', 2024,
           list(filing_status = 2, age2 = 40, agi = 275000, n_dep = 2,
                dep_age1 = 8, dep_age2 = 12, wages1 = 275000, ei1 = 275000),
           expect = list(st_std_ded = 0, st_exempt = 0,
                         liab_st_iit = 0.0375 * 77450 +
                                       0.0475 * (176050 - 77450) +
                                       0.0599 * (275000 - 176050)),
           label = 'RI-2b phase-out cliff: std and exemptions both zero')

  # RI-3: 2024 single age 70, AGI 60,000 = pension 22,000 + IRA 18,000 +
  # taxable SS 12,000 + wages 8,000. SS modification: age 70 >= 66 and AGI
  # 60,000 <= 104,200 -> subtract all 12,000. Pension modification: cap
  # 20,000 on pensions ONLY (IRA excluded) -> min(22,000, 20,000) = 20,000.
  # st_agi 28,000; std 10,550; exemption 4,950; taxable 12,500 -> 3.75%
  run_case('RI', 2024,
           list(agi = 60000, age1 = 70, txbl_pens_dist = 22000,
                txbl_ira_dist = 18000, txbl_ss = 12000, gross_ss = 14000,
                wages1 = 8000, ei1 = 8000),
           expect = list(st_agi = 28000, st_txbl_inc = 12500,
                         liab_st_iit = 12500 * 0.0375),
           label = 'RI-3 2024 SS + pension modifications (IRA excluded)')

  # RI-4: 16% refundable EITC (the rate rose from 15% in TY2024). 2024 HoH,
  # two dependents, wages 30,000, federal EITC 4,000. Std 15,850 +
  # exemptions 3 x 4,950 = 14,850 exceed income -> zero tax; the credit
  # pays out in full
  run_case('RI', 2024,
           list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                n_dep = 2, dep_age1 = 8, dep_age2 = 12, eitc = 4000),
           expect = list(st_txbl_inc = 0, st_eitc = 640,
                         liab_st_iit = -640),
           label = 'RI-4 2024 16% refundable EITC')

  # RI-5: 25% nonrefundable child and dependent care credit. 2024 MFJ, two
  # dependents, AGI 80,000, federal care credit 1,200 -> RI 300. Taxable
  # 80,000 - 21,150 - 19,800 = 39,050 -> 3.75% x 39,050 = 1,464.375
  run_case('RI', 2024,
           list(filing_status = 2, age2 = 40, agi = 80000, wages1 = 50000,
                wages2 = 30000, ei1 = 50000, ei2 = 30000, n_dep = 2,
                dep_age1 = 4, dep_age2 = 7, care_exp = 6000,
                cdctc_nonref = 1200),
           expect = list(st_cdctc = 300, st_txbl_inc = 39050,
                         liab_st_iit = 39050 * 0.0375 - 300),
           label = 'RI-5 2024 25% nonrefundable care credit')

  # RI-6 (2026-12-26): TY2026 indexed values. Joint, 2 dependents, AGI
  # 265,000: 4,000 over 261,000 is one started 7,450 step -> 80%. Std 17,920,
  # exemptions 16,800, taxable 230,280 -> 3.75% x 82,050 + 4.75% x 104,400 +
  # 5.99% x 43,830 = 10,661.29
  run_case('RI', 2026,
           list(filing_status = 2, age2 = 40, agi = 265000, n_dep = 2,
                dep_age1 = 8, dep_age2 = 12, wages1 = 265000, ei1 = 265000),
           expect = list(st_std_ded = 17920, st_exempt = 16800, st_ctc = 0,
                         st_txbl_inc = 230280, liab_st_iit = 10661.29),
           label = 'RI-6 TY2026 schedule and stepped phase-out')
  # RI-7: the Social Security age test. Age 66 is below full retirement age in
  # TY2026 (born 1960), and the test is repealed from TY2027
  run_case('RI', 2026,
           list(agi = 60000, age1 = 66, txbl_ss = 12000, gross_ss = 14000,
                wages1 = 48000, ei1 = 48000),
           expect = list(st_agi = 60000),
           label = 'RI-7a TY2026 Social Security modification denied at 66')
  run_case('RI', 2027,
           list(agi = 60000, age1 = 63, txbl_ss = 12000, gross_ss = 14000,
                wages1 = 48000, ei1 = 48000),
           expect = list(st_agi = 48000),
           label = 'RI-7b TY2027 Social Security modification at any age')
  run_case('RI', 2026,
           list(agi = 110000, age1 = 67, txbl_pens_dist = 60000,
                wages1 = 50000, ei1 = 50000),
           expect = list(st_agi = 60000),
           label = 'RI-7c TY2026 pension modification under the 110,500 limit')
  # RI-8: TY2027 child credit. Head, AGI 92,000, children 2, 10 and 18: 3,500
  # over 88,500 is two started 2,875 steps -> 60% x 330 x 3 = 594. Taxable
  # 92,000 - 17,350 - 4 x 5,400 = 53,050 -> 1,989.38 - 594
  run_case('RI', 2027,
           list(filing_status = 4, agi = 92000, wages1 = 92000, ei1 = 92000,
                n_dep = 3, dep_age1 = 2, dep_age2 = 10, dep_age3 = 18),
           expect = list(st_ctc = 594, liab_st_iit = 1395.38),
           label = 'RI-8a TY2027 child credit, two phase-out steps')
  # Joint uses 110,640 and 3,590: AGI 125,000 is exactly four steps -> 20%
  run_case('RI', 2027,
           list(filing_status = 2, age2 = 40, agi = 125000, wages1 = 125000,
                ei1 = 125000, n_dep = 1, dep_age1 = 5),
           expect = list(st_ctc = 66, liab_st_iit = 3155.38),
           label = 'RI-8b TY2027 child credit, joint threshold and step')
  # Refundable: no tax, full credit
  run_case('RI', 2027,
           list(filing_status = 4, agi = 15000, wages1 = 15000, ei1 = 15000,
                n_dep = 1, dep_age1 = 5),
           expect = list(st_ctc = 330, liab_st_iit = -330),
           label = 'RI-8c TY2027 child credit is refundable')
  # RI-9: high-income surtax, 1% in TY2027 and 3% from TY2029, on taxable
  # income over 1,000,000. Ordinary tax on 1,500,000 is 86,615.38
  run_case('RI', 2027, list(agi = 1500000, wages1 = 1500000, ei1 = 1500000),
           expect = list(st_taxable_income_surtax = 5000,
                         liab_st_iit = 91615.38),
           label = 'RI-9a TY2027 surtax at 1%')
  run_case('RI', 2029, list(agi = 1500000, wages1 = 1500000, ei1 = 1500000),
           expect = list(st_taxable_income_surtax = 15000),
           label = 'RI-9b TY2029 surtax at 3%')

  #--------------------------------------------------------------------------
  # West Virginia (IT-140) -- NO standard deduction and NO itemized deduction,
  # flat $2,000 exemptions, five brackets with an exact half-bracket MFS
  # mirror, two-track SS phase-in, $8,000 senior modification NETTED by the SS
  # subtraction, and an FPG-keyed percentage-of-tax Family Tax Credit
  #--------------------------------------------------------------------------

  # WV-1: 2019 five-bracket schedule, exemptions only, no deduction of any
  # kind. MFJ 2 dependents -> 4 exemptions x 2,000 = 8,000. Taxable
  # 120,000 - 8,000 = 112,000, top band: 2,775 + 6.5% x 52,000 = 6,155
  run_case('WV', 2019,
           list(filing_status = 2, age2 = 40, agi = 120000, n_dep = 2,
                dep_age1 = 8, dep_age2 = 10, wages1 = 120000, ei1 = 120000),
           expect = list(st_agi = 120000, st_ded = 0, st_exempt = 8000,
                         st_txbl_inc = 112000, liab_st_iit = 6155.00),
           label = 'WV-1 2019 five-bracket schedule, exemptions only')

  # WV-1b: Rate Schedule II. 2019 MFS -> ONE exemption (box (b) is MFJ-only).
  # Taxable 40,000 - 2,000 = 38,000 on the halved ladder:
  # 1,387.50 + 6.5% x 8,000 = 1,907.50
  run_case('WV', 2019,
           list(filing_status = 3, agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(st_exempt = 2000, st_txbl_inc = 38000,
                         liab_st_iit = 1907.50),
           label = 'WV-1b 2019 MFS half-bracket schedule, single exemption')

  # WV-2: 2023 HB 2526 rates (a 21.25% cut) with the 100% SS subtraction below
  # the AGI limit. Single age 63 (no senior modification), FAGI 45,000 =
  # wages 20,000 + pension 12,000 + taxable SS 13,000. 45,000 <= 50,000 ->
  # subtract all 13,000; st_agi 32,000 - 2,000 = 30,000 taxable ->
  # 708.50 + 3.54% x 5,000 = 885.50
  run_case('WV', 2023,
           list(agi = 45000, age1 = 63, wages1 = 20000, ei1 = 20000,
                txbl_pens_dist = 12000, txbl_ss = 13000, gross_ss = 15000),
           expect = list(st_agi = 32000, st_txbl_inc = 30000,
                         liab_st_iit = 885.50),
           label = 'WV-2 2023 HB 2526 rates + 100% SS below the limit')

  # WV-2b: the $50,000 cliff. Same unit at FAGI 52,000 -> no subtraction in
  # 2023 (the above-limit track starts TY2024). Taxable 50,000 ->
  # 1,239.50 + 4.72% x 10,000 = 1,711.50
  run_case('WV', 2023,
           list(agi = 52000, age1 = 63, wages1 = 27000, ei1 = 27000,
                txbl_pens_dist = 12000, txbl_ss = 13000, gross_ss = 15000),
           expect = list(st_agi = 52000, st_txbl_inc = 50000,
                         liab_st_iit = 1711.50),
           label = 'WV-2b SS subtraction denied above $50,000 (cliff)')

  # WV-3: TY2025 SB 2033 rates (a further 6% cut, LEGISLATED not certified)
  # plus the HB 4880 second SS track. MFJ ages 62/60, FAGI 130,000 = wages
  # 100,000 + taxable SS 30,000. Above the $100,000 limit, so the 2025
  # above-limit share applies: 65% x 30,000 = 19,500. st_agi 110,500 - 4,000
  # = 106,500 taxable -> 2,053.50 + 4.82% x 46,500 = 4,294.80
  run_case('WV', 2025,
           list(filing_status = 2, age1 = 62, age2 = 60, agi = 130000,
                wages1 = 100000, ei1 = 100000, txbl_ss = 30000,
                gross_ss = 34000),
           expect = list(st_agi = 110500, st_txbl_inc = 106500,
                         liab_st_iit = 4294.80),
           label = 'WV-3 2025 SB 2033 rates + 65% above-limit SS track')

  # WV-4: the Family Tax Credit. 2024 HoH, 2 dependents -> family size 3,
  # whose 2024 guideline is 15,060 + 2 x 5,380 = 25,820. Modified AGI 26,500
  # is 680 above -> ceiling(680/300) = 3 steps -> 70% (the published table row
  # 26,420-26,720 reads 70%). Taxable 26,500 - 6,000 = 20,500 ->
  # 236 + 3.15% x 10,500 = 566.75; credit 70% x 566.75 = 396.725
  run_case('WV', 2024,
           list(filing_status = 4, agi = 26500, wages1 = 26500, ei1 = 26500,
                n_dep = 2, dep_age1 = 8, dep_age2 = 10),
           expect = list(st_exempt = 6000, st_txbl_inc = 20500,
                         st_forgive_credit = 396.725,
                         liab_st_iit = 170.025),
           label = 'WV-4 2024 Family Tax Credit at 70% (3 steps above FPG)')

  # WV-5: the $8,000 senior citizen modification in a year with NO Social
  # Security subtraction, so the offset is inert. 2019 MFJ ages 70/68,
  # FAGI 60,000 = pension 30,000 + IRA 20,000 + interest 10,000 ->
  # modification 8,000 x 2 = 16,000 plus the 15% US-obligation share of
  # interest (1,500): st_agi 42,500; taxable 38,500 -> 900 + 4.5% x 13,500
  run_case('WV', 2019,
           list(filing_status = 2, age1 = 70, age2 = 68, agi = 60000,
                txbl_pens_dist = 30000, txbl_ira_dist = 20000,
                txbl_int = 10000),
           expect = list(st_agi = 42500, st_txbl_inc = 38500,
                         liab_st_iit = 1507.50),
           label = 'WV-5 2019 senior citizen modification, 8,000 x 2')
  # WV-5c (2026-10-14): box (c) caps each qualifying spouse's $8,000 at that
  # spouse's OWN income. Same couple, but all 60,000 is the primary's wages:
  # the spouse has no income, so the modification is 8,000, not 16,000.
  # st_agi 52,000; taxable 48,000 -> 900 + 4.5% x 15,000 + 6% x 8,000 = 2,055
  run_case('WV', 2019,
           list(filing_status = 2, age1 = 70, age2 = 68, agi = 60000,
                wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 52000, st_txbl_inc = 48000,
                         liab_st_iit = 2055),
           label = 'WV-5c senior modification capped at the spouse\'s own income')

  # WV-5b: the SS NETTING that age_ded_less_ss_sub exists for. Same couple in
  # 2023 with taxable SS 20,000. Schedule M line 47 box (d) nets each spouse's
  # SS subtraction out of that spouse's $8,000, so the modification is ZERO
  # here: st_agi = 60,000 - 20,000 (SS) - 0 - 1,500 (15% US-obligation share
  # of interest) = 38,500; taxable 34,500 -> 708.50 + 3.54% x 9,500 =
  # 1,044.80. Without the SS offset the model once returned roughly half
  # the true liability
  run_case('WV', 2023,
           list(filing_status = 2, age1 = 68, age2 = 68, agi = 60000,
                txbl_pens_dist = 20000, txbl_ira_dist = 10000,
                txbl_int = 10000, txbl_ss = 20000, gross_ss = 23000),
           expect = list(st_agi = 38500, st_txbl_inc = 34500,
                         liab_st_iit = 1044.80),
           label = 'WV-5b senior modification netted by the SS subtraction')

  # WV-6: dependent filer -- the $500 allowance in place of exemptions, and
  # the Family Tax Credit barred ("Individuals who file their income tax
  # return with zero exemptions cannot claim the credit"). 2023 wages 12,000,
  # above the $10,000 low-income-exclusion cliff so the case is exact.
  # Taxable 12,000 - 500 = 11,500 -> 236 + 3.15% x 1,500 = 283.25
  run_case('WV', 2023,
           list(agi = 12000, dep_status = 1, wages1 = 12000, ei1 = 12000),
           expect = list(st_ded = 500, st_exempt = 0, st_txbl_inc = 11500,
                         st_forgive_credit = 0, liab_st_iit = 283.25),
           label = 'WV-6 2023 dependent filer: $500 allowance, credit barred')

  # WV-7: the 50% child and dependent care credit, which FIRST APPEARS in
  # TY2024 (no care line exists in the 2017-2023 booklets). MFJ, 2 dependents,
  # AGI 80,000, federal care credit 1,200 -> WV 600, nonrefundable. Taxable
  # 80,000 - 8,000 = 72,000 -> 2,183.50 + 5.12% x 12,000 = 2,797.90; the
  # Family Tax Credit is zero at this income
  run_case('WV', 2024,
           list(filing_status = 2, age2 = 40, agi = 80000, wages1 = 50000,
                wages2 = 30000, ei1 = 50000, ei2 = 30000, n_dep = 2,
                dep_age1 = 4, dep_age2 = 7, care_exp = 6000,
                cdctc_nonref = 1200),
           expect = list(st_cdctc = 600, st_txbl_inc = 72000,
                         liab_st_iit = 2797.90 - 600),
           label = 'WV-7 2024 50% care credit (first year it exists)')

  # WV-8/WV-8b: the AGI-GATED PARTIAL Social Security share (TY2021 = 65% at
  # or below $100,000 joint, nothing above). MFJ 68/66 with taxable SS 20,000.
  # Below the limit: SS subtraction 0.65 x 20,000 = 13,000, and the senior
  # modification is 8,000 x 2 less that 13,000 = 3,000, so st_agi = 80,000 -
  # 13,000 - 3,000 = 64,000; taxable 60,000 -> 2,775 exactly at the top band.
  # Above the limit: no SS subtraction in 2021 (the above-limit track starts
  # TY2024), so the senior modification is the full 16,000 -> st_agi 104,000,
  # taxable 100,000 -> 2,775 + 6.5% x 40,000 = 5,375. Together these pin
  # ss_allages_sub_share AND its interaction with age_ded_less_ss_sub
  run_case('WV', 2021,
           list(filing_status = 2, age1 = 68, age2 = 66, agi = 80000,
                wages1 = 60000, ei1 = 60000, txbl_ss = 20000,
                gross_ss = 23000),
           expect = list(st_agi = 64000, st_txbl_inc = 60000,
                         liab_st_iit = 2775.00),
           label = 'WV-8 2021 gated 65% SS share below the AGI limit')
  run_case('WV', 2021,
           list(filing_status = 2, age1 = 68, age2 = 66, agi = 120000,
                wages1 = 100000, ei1 = 100000, txbl_ss = 20000,
                gross_ss = 23000),
           expect = list(st_agi = 104000, st_txbl_inc = 100000,
                         liab_st_iit = 5375.00),
           label = 'WV-8b 2021 no SS subtraction above the AGI limit')

  #--------------------------------------------------------------------------
  # NEW MEXICO (PIT-1, PIT-ADJ, PIT-RC)
  #
  # Every case pins st_ded.std_amount (and the aged add-on where it bites) to
  # the REAL federal standard deduction for that year. NM's ded.yaml mirrors
  # the federal std.yaml including its indexation, and this suite's synthetic
  # 2.5% index leaves indexed federal parameters at their anchor values, so the
  # harness would otherwise compute against $12,000 where TY2019 was $12,200.
  # Pinning keeps the arithmetic form-true; test_nm_std_mirrors_federal() in
  # test_state_tax_law.R is what guarantees the mirror itself tracks federal.
  #--------------------------------------------------------------------------

  # NM-1 TY2019 single, FAGI 28,000, no dependents. Low- and middle-income
  # exemption on the slope: 2,500 - 0.15 x (28,000 - 20,000) = 1,300 for the
  # one exemption. Taxable 28,000 - 12,200 - 1,300 = 14,500, on the four-bracket
  # 2017-2020 schedule: 5,500 x 1.7% = 93.50, 5,500 x 3.2% = 176.00,
  # 3,500 x 4.7% = 164.50
  # NM-L1..L6 (2026-10-13): Low Income Comprehensive Tax Rebate (7-2-14),
  # PIT-RC Table 1, values transcribed from the TY2017-2025 instructions.
  # L1: 2024 single, MGI 5,000, one exemption -> 246. L2: 2024 MFJ with two
  # dependents (four exemptions), MGI 20,000 -> 185. L3: 2024 single aged 70
  # (1 + 2 aged exemptions), MGI 5,000 -> 454. L4: married filing separately
  # takes one-half of L1. L5: MGI above the $36,000 ceiling -> 0. L6: 2017
  # vintage, single, MGI 5,000 -> 125; nontaxable Social Security and a
  # Schedule C loss count toward MGI (2021 MFJ: federal AGI 20,000 already
  # nets a 5,000 Schedule C loss, which MGI adds back, plus 5,000 nontaxable
  # SS -> MGI 30,000, two exemptions -> 55).
  run_case('NM', 2024, list(agi = 5000, wages1 = 5000, ei1 = 5000),
           expect = list(st_lictr = 246),
           label = 'NM-L1 2024 LICTR single, one exemption')
  run_case('NM', 2024, list(filing_status = 2, age2 = 40, agi = 20000, wages1 = 20000, ei1 = 20000,
                            n_dep = 2, n_dep_ctc = 2, dep_age1 = 4, dep_age2 = 9),
           expect = list(st_lictr = 185),
           label = 'NM-L2 2024 LICTR joint with two dependents')
  run_case('NM', 2024, list(age1 = 70, agi = 5000, txbl_pens_dist = 5000),
           expect = list(st_lictr = 454),
           label = 'NM-L3 2024 LICTR aged filer adds two exemptions')
  run_case('NM', 2024, list(filing_status = 3, agi = 5000, wages1 = 5000, ei1 = 5000),
           expect = list(st_lictr = 123.0),
           label = 'NM-L4 2024 LICTR married filing separately takes half')
  run_case('NM', 2024, list(agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(st_lictr = 0),
           label = 'NM-L5 2024 LICTR above the ceiling')
  run_case('NM', 2017, list(agi = 5000, wages1 = 5000, ei1 = 5000),
           expect = list(st_lictr = 125),
           label = 'NM-L6 2017 LICTR pre-HB 291 table')
  run_case('NM', 2021, list(filing_status = 2, age2 = 40, agi = 20000, wages1 = 25000, ei1 = 25000,
                            sole_prop = -5000, gross_ss = 5000, txbl_ss = 0),
           expect = list(st_lictr = 55),
           label = 'NM-L7 2021 LICTR: losses un-netted and nontaxable SS added to MGI')
  # NM-L8: TANF/SSI/child support enter MGI once hh_resources_inc is live:
  # 2024 single, AGI 5,000 + 25,000 of resources = 30,000, one exemption
  run_case('NM', 2024, list(agi = 5000, wages1 = 5000, ei1 = 5000, hh_resources_inc = 25000),
           expect = list(st_lictr = 44),
           label = 'NM-L8 2024 LICTR: household resources live via the overlay')
  # NM-L9 (2026-10-14): a net operating loss is added back to MGI (7-2-2(L),
  # "undiminished by losses"): wages 40,000 less a 50,000 NOL is AGI -10,000,
  # which floored to MGI 0 drew the first-band $218; with the NOL added back
  # MGI is 40,000, above the $36,000 ceiling -> no rebate
  run_case('NM', 2024, list(agi = -10000, wages1 = 40000, ei1 = 40000, other_inc = -50000),
           expect = list(st_lictr = 0),
           label = 'NM-L9 2024 LICTR adds back a net operating loss')

  run_case('NM', 2019,
           list(agi = 28000, wages1 = 28000, ei1 = 28000, std_ded = 12200),
           expect = list(st_exempt = 1300, st_txbl_inc = 14500,
                         liab_st_iit = 434.00),
           law_overrides = list(st_ded.std_amount = 12200),
           label = 'NM-1 2019 four-bracket schedule + LMI exemption slope')

  # NM-1b the LMI exemption reaches exactly zero at the published single-filer
  # limit of $36,667 (0.15 x 16,667 = 2,500.05), which is why the limit needs
  # no separate parameter. Taxable 36,667 - 12,200 = 24,467
  run_case('NM', 2019,
           list(agi = 36667, wages1 = 36667, ei1 = 36667, std_ded = 12200),
           expect = list(st_exempt = 0),
           law_overrides = list(st_ded.std_amount = 12200),
           label = 'NM-1b LMI exemption zero at the published AGI limit')

  # NM-2 TY2023 MFJ, two children aged 5 and 8, FAGI 45,000, federal EITC
  # 3,049.08. Four exemptions x 2,500 = 10,000 gross LMI, reduced
  # 0.10 x (45,000 - 30,000) = 1,500 per exemption -> 4,000 left. Dependent
  # deduction 4,000 x (2 - 1) = 4,000 (the count_offset). Taxable
  # 45,000 - 27,700 - 4,000 - 4,000 = 9,300 -> 8,000 x 1.7% + 1,300 x 3.2%
  # = 177.60. Child credit at tier 2 (25,001-50,000): 400 x 2 = 800.
  # WFTC 25% x 3,049.08 = 762.27. Both refundable, so
  # 177.60 - 800 - 762.27 = -1,384.67
  run_case('NM', 2023,
           list(filing_status = 2, age2 = 38, agi = 45000, wages1 = 30000,
                ei1 = 30000, wages2 = 15000, ei2 = 15000, n_dep = 2,
                n_dep_ctc = 2, n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8,
                eitc = 3049.08, std_ded = 27700),
           expect = list(st_exempt = 4000, st_child_ded = 4000,
                         st_txbl_inc = 9300, st_ctc = 800, st_eitc = 762.27,
                         liab_st_iit = -1384.67),
           law_overrides = list(st_ded.std_amount = 27700),
           label = 'NM-2 2023 dependent deduction, tier-2 child credit, WFTC')

  # NM-2b the same return with a THIRD child, which is where count_offset
  # earns its keep: the deduction is 4,000 x (3 - 1) = 8,000, not 12,000.
  # Taxable 45,000 - 27,700 - 4,000 (LMI is now 5 x 2,500 = 12,500 gross less
  # 1,500 x 5 = 7,500, so 5,000) - 8,000 = 4,300; the child credit reaches
  # only three children because three dependent age slots are tracked
  run_case('NM', 2023,
           list(filing_status = 2, age2 = 38, agi = 45000, wages1 = 30000,
                ei1 = 30000, wages2 = 15000, ei2 = 15000, n_dep = 3,
                n_dep_ctc = 3, n_dep_eitc = 3, dep_age1 = 5, dep_age2 = 8,
                dep_age3 = 11, eitc = 3049.08, std_ded = 27700),
           expect = list(st_exempt = 5000, st_child_ded = 8000,
                         st_txbl_inc = 4300, st_ctc = 1200),
           law_overrides = list(st_ded.std_amount = 27700),
           label = 'NM-2b count_offset excludes only the FIRST dependent')

  # NM-2c a single filer with the same two children gets NO dependent
  # deduction: 7-2-39 is limited to joint, surviving-spouse and head-of-
  # household returns, encoded through the amounts mapper
  run_case('NM', 2023,
           list(agi = 45000, wages1 = 45000, ei1 = 45000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, std_ded = 13850),
           expect = list(st_child_ded = 0),
           law_overrides = list(st_ded.std_amount = 13850),
           label = 'NM-2c dependent deduction denied to single filers')
  # NM-2d (2026-10-14): the deduction counts every dependent, not only CTC
  # children -- a joint return with one child and one 19-year-old student
  # gets 4,000 x (2 - 1) = 4,000
  run_case('NM', 2023,
           list(filing_status = 2, age2 = 38, agi = 45000, wages1 = 45000, ei1 = 45000,
                n_dep = 2, n_dep_ctc = 1, dep_age1 = 8, dep_age2 = 19, std_ded = 27700),
           expect = list(st_child_ded = 4000),
           law_overrides = list(st_ded.std_amount = 27700),
           label = 'NM-2d dependent deduction counts an adult dependent')
  # NM-6c (2026-10-14): married filing separately takes half the child income
  # tax credit (7-2-18.34(E)): one child, AGI 20,000 -> band 1 $600 -> $300
  run_case('NM', 2023, list(filing_status = 3, agi = 20000, wages1 = 20000, ei1 = 20000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 8),
           expect = list(st_ctc = 300),
           label = 'NM-6c child income tax credit halved for married filing separately')
  # NM-7 (2026-10-14): the Working Families Tax Credit reaches a childless
  # filer aged 18-24 (7-2-18.15(A), 2021+) on the federal childless credit
  # recomputed without the federal age test: TY2023 single aged 22, earned
  # income 6,000 -> federal childless credit 7.65% x 6,000 = 459 -> 25% = 114.75
  run_case('NM', 2023, list(age1 = 22, agi = 6000, wages1 = 6000, ei1 = 6000, eitc = 0,
                            eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                            eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                            eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 114.75),
           label = 'NM-7 WFTC for a childless 22-year-old')
  # NM-8 (2026-10-14): PIT-1 line 10 SALT addback is PRO-RATED, not
  # property-first. TY2023 single itemizer: income tax 20,000 + property tax
  # 5,000 = 25,000 paid, 10,000 claimed under the cap; line 12 is the federal
  # itemized 25,000 (SALT 10,000 + mortgage 15,000). Addback = 10,000 x
  # 20,000/25,000 = 8,000, inside the 25,000 - 13,850 excess
  nm8_unit = list(agi = 200000, wages1 = 200000, ei1 = 200000, itemizing = 1,
                  mort_int_item_ded = 15000, salt_prop = 5000, salt_inc_sales = 20000,
                  salt_item_ded = 10000, item_ded = 25000, item_ded_ex_limits = 25000,
                  std_ded = 13850)
  run_case('NM', 2023, nm8_unit,
           expect = list(st_ded = 25000, st_addback = 8000),
           label = 'NM-8 SALT addback pro-rated on the capped deduction')
  # NM-8b: the addback is limited to the itemized-over-standard excess:
  # income tax 19,000 + property 1,000, 10,000 claimed + charity 5,000 =
  # 15,000 itemized. Share 9,500 > excess 15,000 - 13,850 = 1,150 -> 1,150
  run_case('NM', 2023, list(agi = 200000, wages1 = 200000, ei1 = 200000, itemizing = 1,
                            char_item_ded = 5000, salt_prop = 1000, salt_inc_sales = 19000,
                            salt_item_ded = 10000, item_ded = 15000,
                            item_ded_ex_limits = 15000, std_ded = 13850),
           expect = list(st_ded = 15000, st_addback = 1150),
           label = 'NM-8b SALT addback limited to the excess over the standard deduction')
  # NM-9 (2026-10-14): a separate filer takes half the joint deduction
  # (7-2-34): the $1,000 floor is $500. TY2023 MFS, 800 of long-term gain ->
  # greater of 500 and 40% x 800 = 320 -> 500
  run_case('NM', 2023, list(filing_status = 3, agi = 50000, wages1 = 49200, ei1 = 49200,
                            kg_lt = 800),
           expect = list(st_sub_capgain = 500),
           label = 'NM-9 capital gains floor halved for married filing separately')

  # NM-3 TY2025 MFJ both aged 70, FAGI 72,000 including 22,000 of federally
  # taxable Social Security. THE CASE THAT JUSTIFIES start_point 1. The SS
  # exemption is a cliff and 72,000 <= 150,000, so all 22,000 comes out ->
  # st_agi 50,000. The aged $8,000-per-person exemption is already exhausted
  # (16,000 - (72,000 - 35,000) < 0). LMI is zero (0.10 x 42,000 > 2,500).
  # Federal deduction 31,500 + 2 x 1,600 aged = 34,700, so taxable 15,300 on
  # the HB 252 six-bracket schedule: 8,000 x 1.5% + 7,300 x 3.2% = 353.60.
  # txbl_inc is supplied as 25,300 -- federal taxable income AFTER the OBBBA
  # senior deduction of 2 x 6,000 -- to show it is not read.
  nm3_unit = list(filing_status = 2, age1 = 70, age2 = 70, agi = 72000,
                  txbl_inc = 25300, wages1 = 50000, ei1 = 50000,
                  txbl_ss = 22000, gross_ss = 26000, std_ded = 34700)
  run_case('NM', 2025, nm3_unit,
           expect = list(st_agi = 50000, st_exempt = 0, st_txbl_inc = 15300,
                         liab_st_iit = 353.60),
           law_overrides = list(st_ded.std_amount = 31500,
                                st_ded.std_aged_addl = 1600),
           label = 'NM-3 2025 six-bracket schedule, SS cliff, aged exhausted')

  # NM-3b the same return read from federal TAXABLE income instead, which is
  # what a start_point 2 encoding would do: 25,300 - 22,000 = 3,300 of NM
  # taxable income and 49.50 of tax. That is a $304 (86%) understatement on one
  # return, and it is the OBBBA senior deduction plus QBI leaking in. This case
  # exists so the decision cannot be silently reversed
  run_case('NM', 2025, nm3_unit,
           expect = list(st_agi = 3300, st_txbl_inc = 3300,
                         liab_st_iit = 49.50),
           law_overrides = list(st_agi.start_point = 2,
                                st_ded.std_amount = 0,
                                st_ded.std_aged_addl = 0,
                                st_ded.item_allowed = 0),
           label = 'NM-3b start_point 2 would leak the OBBBA senior deduction')

  # NM-4 TY2018 single with a 50,000 long-term gain and 100,000 of wages: the
  # net capital gains deduction is the GREATER of 50% of the gain (25,000) and
  # the flat 1,000, so 25,000. st_agi 150,000 - 25,000 = 125,000; LMI zero;
  # taxable 125,000 - 12,000 = 113,000 on the four-bracket schedule, whose top
  # rate is 4.9% (the 5.9% bracket does NOT exist before 2021 -- PolicyEngine
  # applies it from 2008 and overstates NM tax here):
  # 93.50 + 176.00 + 235.00 + 0.049 x (113,000 - 16,000) = 5,257.50
  run_case('NM', 2018,
           list(agi = 150000, wages1 = 100000, ei1 = 100000, kg_lt = 50000,
                txbl_kg = 50000, std_ded = 12000),
           expect = list(st_agi = 125000, st_txbl_inc = 113000,
                         liab_st_iit = 5257.50),
           law_overrides = list(st_ded.std_amount = 12000),
           label = 'NM-4 2018 50% capital gains deduction, pre-2021 top rate')

  # NM-4b TY2025 the percentage leg is gone (it survives only for sales of a
  # New Mexico business, unobservable) and the flat floor is 2,500, so a
  # 50,000 gain now yields a 2,500 deduction rather than 20,000
  run_case('NM', 2025,
           list(agi = 150000, wages1 = 100000, ei1 = 100000, kg_lt = 50000,
                txbl_kg = 50000, std_ded = 15000),
           expect = list(st_agi = 147500),
           law_overrides = list(st_ded.std_amount = 15000),
           label = 'NM-4b 2025 flat $2,500 capital gains floor replaces the share')
  # NM-10 (2026-12-26): TY2026 indexed amounts, derived from the statutory
  # formula. Head, AGI 20,000, one child: first band 656
  run_case('NM', 2026,
           list(filing_status = 4, agi = 20000, wages1 = 20000, ei1 = 20000,
                n_dep = 1, dep_age1 = 8, std_ded = 24150),
           expect = list(st_ctc = 656),
           label = 'NM-10a TY2026 child credit')
  # Rebate, one exemption, first band: 195 x 324.800 / 274.310 = 230.9 -> 230
  run_case('NM', 2026, list(agi = 500, wages1 = 500, ei1 = 500),
           expect = list(st_lictr = 230),
           label = 'NM-10b TY2026 low-income rebate')

  # NM-5 TY2022 single aged 68, FAGI 24,000 with 6,000 of taxable SS. Both
  # senior provisions bite at once: the SS cliff exempts all 6,000, and the
  # aged deduction pays 8,000 - (24,000 - 20,500) = 4,500. st_agi
  # 24,000 - 6,000 - 4,500 = 13,500. LMI 2,500 - 0.15 x 4,000 = 1,900.
  # Taxable 13,500 - 12,950 - 1,900 floors at zero. Since 2026-10-13 the
  # LICTR pays too: MGI 24,000 + 1,000 nontaxable SS = 25,000 with three
  # exemptions (one plus two for age 65+) -> $115 refundable (2021-22 table)
  run_case('NM', 2022,
           list(age1 = 68, agi = 24000, wages1 = 18000, ei1 = 18000,
                txbl_ss = 6000, gross_ss = 7000, std_ded = 12950),
           expect = list(st_agi = 13500, st_exempt = 1900, st_txbl_inc = 0,
                         st_lictr = 115, liab_st_iit = -115),
           law_overrides = list(st_ded.std_amount = 12950),
           label = 'NM-5 2022 SS cliff and aged deduction ramp together')

  # NM-6 TY2024 MFJ, FAGI 260,000, two children: the SIXTH tier of the child
  # credit (200,001-350,000) pays 51 per child, which the pre-generalization
  # three-tier selector would have paid as zero. The LMI exemption is long gone
  # at this income but the dependent deduction is not income-tested, so taxable
  # is 260,000 - 29,200 - 4,000 = 226,800 -- below the 5.9% bracket that begins
  # at 315,000, so the top of the schedule here is 4.9%:
  # 136.00 + 256.00 + 376.00 + 0.049 x (226,800 - 24,000) = 10,705.20,
  # less 102 of child credit
  run_case('NM', 2024,
           list(filing_status = 2, age2 = 40, agi = 260000, wages1 = 260000,
                ei1 = 260000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 5,
                dep_age2 = 8, std_ded = 29200),
           expect = list(st_exempt = 0, st_child_ded = 4000,
                         st_txbl_inc = 226800, st_ctc = 102,
                         liab_st_iit = 10603.20),
           law_overrides = list(st_ded.std_amount = 29200),
           label = 'NM-6 2024 sixth child-credit tier (was zero at 3 tiers)')

  # NM-6b the seventh tier is UNBOUNDED ("over $350,000"), so a 400,000 return
  # still collects 25 per child. This is the semantic that separates NM from
  # Colorado, whose credit ends above its last bound
  run_case('NM', 2024,
           list(filing_status = 2, age2 = 40, agi = 400000, wages1 = 400000,
                ei1 = 400000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 5,
                dep_age2 = 8, std_ded = 29200),
           expect = list(st_ctc = 50),
           law_overrides = list(st_ded.std_amount = 29200),
           label = 'NM-6b seventh child-credit tier stays open above 350,000')

  #--------------------------------------------------------------------------
  # VERMONT (Form IN-111, Schedules IN-112 / IN-153)
  #
  # Vermont publishes its own standard deduction and personal exemption from
  # TY2018, so unlike New Mexico these cases need no federal pinning -- except
  # in 2017, whose base is federal taxable income and whose IN-155 addback is
  # measured against the federal standard deduction.
  #--------------------------------------------------------------------------

  # VT-1 TY2017 single, FAGI 120,000, itemized 21,000 of which 6,000 is state
  # income tax, 1,000 of out-of-state municipal interest. Federal taxable income
  # 120,000 - 21,000 - 4,050 exemption = 94,950 is the base. Additions: the muni
  # addback at the model's 25% out-of-state convention = 250, and the IN-155
  # first term = min(6,000 state income tax, 21,000 - 6,350 federal standard)
  # = 6,000. VT taxable 101,200 on the 2017 FIVE-bracket schedule:
  # 37,900 x 3.55% = 1,345.45, 53,950 x 6.80% = 3,668.60,
  # 9,350 x 7.80% = 729.30 -> 5,743.35. The printed 2017 Schedule X gives
  # 5,743.30; the $0.05 is the schedule's whole-dollar base rounding
  run_case('VT', 2017,
           list(agi = 120000, txbl_inc = 94950, wages1 = 120000, ei1 = 120000,
                itemizing = 1, exempt_int = 1000, item_ded = 21000,
                item_ded_ex_limits = 21000, salt_item_ded = 6000,
                salt_inc_sales = 6000, std_ded = 6350),
           expect = list(st_txbl_inc = 101200, liab_st_iit = 5743.35),
           label = 'VT-1 2017 taxable-income base + IN-155 SALT addback')

  # VT-2 TY2019 MFJ aged 67 and 64, one dependent, FAGI 58,000 including 8,000
  # of federally taxable Social Security. AGI is under the 60,000 joint
  # threshold so the SS exemption is FULL -> st_agi 50,000. Standard deduction
  # 12,300 plus ONE aged box (only the 67-year-old qualifies) = 13,300;
  # exemptions 3 x 4,250 = 12,750. Taxable 23,950 x 3.35% = 802.33
  run_case('VT', 2019,
           list(filing_status = 2, age1 = 67, age2 = 64, agi = 58000,
                wages1 = 50000, ei1 = 50000, txbl_ss = 8000, gross_ss = 9000,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_agi = 50000, st_ded = 13300, st_exempt = 12750,
                         st_txbl_inc = 23950, liab_st_iit = 802.33),
           label = 'VT-2 2019 full SS exemption below the joint threshold')

  # VT-2b the phase-out band: TY2023 single aged 68, AGI 52,000 with 10,000 of
  # taxable SS. The single threshold is 50,000, so the excess is 2,000 = 20
  # whole $100 steps, leaving an exempt share of 1 - 0.20 = 0.80 -> 8,000
  # subtracted. st_agi 44,000; deduction 7,000 + 1,150 aged = 8,150; exemption
  # 4,850. Taxable 31,000 x 3.35% = 1,038.50
  run_case('VT', 2023,
           list(age1 = 68, agi = 52000, wages1 = 42000, ei1 = 42000,
                txbl_ss = 10000, gross_ss = 11500),
           expect = list(st_agi = 44000, st_txbl_inc = 31000,
                         liab_st_iit = 1038.50),
           label = 'VT-2b 2023 SS exemption at 80% inside the phase-out band')

  # VT-2c above the band the exemption is gone entirely: the same return at AGI
  # 62,000 is more than 10,000 over the 50,000 threshold, so no Social Security
  # comes out and st_agi equals AGI
  run_case('VT', 2023,
           list(age1 = 68, agi = 62000, wages1 = 52000, ei1 = 52000,
                txbl_ss = 10000, gross_ss = 11500),
           expect = list(st_agi = 62000),
           label = 'VT-2c SS exemption exhausted 10,000 above the threshold')

  # VT-3 TY2023 head of household, two dependents aged 8 and 10, wages 24,000
  # plus an 8,000 long-term gain, federal EITC 4,200, charitable contributions
  # 2,000. THE ARCHETYPAL VERMONT CASE: both provisions that had no parameter
  # until 2026-08-12 bind here.
  #   capital gains: max(share 0, min(flat 5,000, gain 8,000)) = 5,000, then
  #     capped at 40% of federal taxable income (32,000 - 20,800 = 11,200), so
  #     4,480 -- the CEILING binds, which is why a flat parameter alone was not
  #     enough
  #   st_agi 32,000 - 4,480 = 27,520; deduction 10,550; exemptions 3 x 4,850
  #     = 14,550 -> taxable 2,420 x 3.35% = 81.07 of tax
  #   charitable credit 5% x 2,000 = 100, nonrefundable, so it absorbs the
  #     81.07 and no more
  #   EITC 38% x 4,200 = 1,596, refundable
  # Total -1,596.00. The dependents are too old for Vermont's child credit
  # (age 5 or under in 2023), which is what leaves the EITC alone on the line
  run_case('VT', 2023,
           list(filing_status = 4, agi = 32000, txbl_inc = 11200,
                wages1 = 24000, ei1 = 24000, kg_lt = 8000, txbl_kg = 8000,
                n_dep = 2, n_dep_eitc = 2, dep_age1 = 8, dep_age2 = 10,
                eitc = 4200, char_cash = 2000, std_ded = 20800),
           expect = list(st_agi = 27520, st_txbl_inc = 2420,
                         st_char_credit = 100, st_eitc = 1596,
                         liab_st_iit = -1596.00),
           label = 'VT-3 2023 capital gains ceiling + charitable credit')

  # VT-4 TY2023 MFJ, two children aged 3 and 4, AGI 145,000: the child credit
  # with its PER-CHILD phase-out. The reduction is 20 whole $1,000 steps x $20
  # = 400 against EACH child's 1,000, so 2 x 600 = 1,200 -- not the 1,600 that
  # reducing the aggregate credit once would give
  run_case('VT', 2023,
           list(filing_status = 2, age2 = 40, agi = 145000, wages1 = 145000,
                ei1 = 145000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 3,
                dep_age2 = 4),
           expect = list(st_ctc = 1200),
           label = 'VT-4 2023 child credit phased out per child')

  # VT-4b at AGI 185,000 the reduction is 1,200, more than one child's 1,000,
  # so the per-child floor zeroes the credit -- matching the statute's full
  # phase-out at 175,000. Reducing the aggregate would still pay 800
  run_case('VT', 2023,
           list(filing_status = 2, age2 = 40, agi = 185000, wages1 = 185000,
                ei1 = 185000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 3,
                dep_age2 = 4),
           expect = list(st_ctc = 0),
           label = 'VT-4b child credit fully phased out at 175,000')

  # VT-4c "or fraction thereof": AGI 145,500 is a partial 21st step, counted
  # whole, so the reduction is 420 and each child keeps 580
  run_case('VT', 2023,
           list(filing_status = 2, age2 = 40, agi = 145500, wages1 = 145500,
                ei1 = 145500, n_dep = 2, n_dep_ctc = 2, dep_age1 = 3,
                dep_age2 = 4),
           expect = list(st_ctc = 1160),
           label = 'VT-4c child credit counts a partial step whole')

  # VT-5 TY2025 the childless EITC match becomes 100% of the federal credit
  # (Act 71) while filers with children stay at 38%. Same 4,200 federal credit,
  # no qualifying children -> 4,200 rather than 1,596
  run_case('VT', 2025,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 4200),
           expect = list(st_eitc = 4200),
           label = 'VT-5 2025 childless EITC match at 100%')

  # VT-5b a filer WITH children stays on the 38% match in the same year, which
  # is what the child-count-keyed family is for
  run_case('VT', 2025,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 10, eitc = 4200),
           expect = list(st_eitc = 1596),
           label = 'VT-5b 2025 match stays 38% with a qualifying child')

  # VT-6 TY2019: at 20,000 of federal AGI the Low Income Child and Dependent
  # Care Credit applies (5828c: 50% of the federal credit, refundable, instead
  # of the 24% nonrefundable credit; all care assumed accredited). Single with
  # one dependent: deduction 6,150, exemptions 2 x 4,250 = 8,500 (the
  # dependent counts), so taxable 5,350 and tax 179.23. 50% of 600 = 300
  # beats the 144 (24%) credit and is refunded past the tax: -120.77
  run_case('VT', 2019,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 300, st_exempt = 8500,
                         st_txbl_inc = 5350, liab_st_iit = 179.23 - 300),
           label = 'VT-6 2019 low-income care credit, refundable')

  # VT-6c: above the $30,000 limit the 24% credit, nonrefundable: 35,000 of
  # AGI, federal credit 700 -> 168
  run_case('VT', 2019,
           list(agi = 35000, filing_status = 4, wages1 = 35000, ei1 = 35000,
                n_dep = 1, dep_age1 = 4, care_exp = 3000, cdctc_nonref = 700),
           expect = list(st_cdctc = 168),
           label = 'VT-6c 2019 above the limit: the 24% credit')

  # VT-6d: TY2021 the low-income credit is 50% of Form 2441 line 10, the full
  # refundable ARPA credit: head of household, AGI 20,000, federal 4,000 ->
  # 2,000 refundable
  run_case('VT', 2021,
           list(agi = 20000, filing_status = 4, wages1 = 20000, ei1 = 20000,
                n_dep = 1, dep_age1 = 4, care_exp = 8000, cdctc_ref = 4000),
           expect = list(st_cdctc = 2000, st_credits_ref = 2000),
           label = 'VT-6d 2021 low-income care credit on the ARPA credit')

  # VT-6b the same return in TY2022: 72% of 600 = 432, REFUNDABLE. Deduction
  # 6,500 and exemptions 2 x 4,500 = 9,000 leave 4,500 taxable and 150.75 of
  # tax. TY2022 is also the first year of the child credit and this dependent is
  # 4, so a further 1,000 lands unphased at this income:
  # 150.75 - 432 - 1,000 = -1,281.25. Act 138 turned both credits at once,
  # which is why the pair of them shows up together
  run_case('VT', 2022,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                n_dep_ctc = 1, dep_age1 = 4, care_exp = 3000,
                cdctc_nonref = 600),
           expect = list(st_cdctc = 432, st_ctc = 1000, st_txbl_inc = 4500,
                         liab_st_iit = -1281.25),
           label = 'VT-6b 2022 care credit at 72% refundable, plus the new CTC')

  # VT-6e: TY2022 the 72% credit is ONLY the low-income 5828c credit (Act 138
  # sec. 2-3 kept the $30,000/$40,000 cap and struck care from the 24%
  # credit), so the VT-6c head of household at AGI 35,000 gets nothing; from
  # TY2023 Act 72 of 2023 sec. 14 drops the cap: 72% x 700 = 504
  run_case('VT', 2022,
           list(agi = 35000, filing_status = 4, wages1 = 35000, ei1 = 35000,
                n_dep = 1, dep_age1 = 4, care_exp = 3000, cdctc_nonref = 700),
           expect = list(st_cdctc = 0),
           label = 'VT-6e 2022 above the $30,000 cap: no Vermont care credit')
  run_case('VT', 2023,
           list(agi = 35000, filing_status = 4, wages1 = 35000, ei1 = 35000,
                n_dep = 1, dep_age1 = 4, care_exp = 3000, cdctc_nonref = 700),
           expect = list(st_cdctc = 504),
           label = 'VT-6f 2023 cap removed: 72% above $30,000')

  #--------------------------------------------------------------------------
  # OKLAHOMA (Form 511, Schedules 511-A/B/D/F/G)
  #
  # No Form 511 packet prints a bracket schedule in any year, so the schedule
  # in ord.yaml was RECOVERED from the $50-range tax table and the printed
  # "over $100,000" constants. OK-1 and OK-2 are the acceptance test for that
  # recovery: they put taxable income at exactly $100,000 and check the
  # cumulative tax against the printed constant, for every vintage and both
  # rate columns.
  #--------------------------------------------------------------------------

  # OK-1 the single column across all three vintages. AGI 107,350 less the
  # frozen 6,350 standard deduction and one 1,000 exemption is exactly 100,000
  # of taxable income, where the printed constants are $4,812 (2017-2021),
  # $4,562 (2022-2025) and -- for the not-yet-published 2026 schedule -- an
  # expected $4,285
  ok_single_100k = list(agi = 107350, wages1 = 107350, ei1 = 107350)
  # OK-S1..S4 (2026-10-13): sales tax relief credit (68 O.S. 5011) on the
  # generic per-person credit. S1: single, 30, AGI 15,000 -> $40 refundable.
  # S2: AGI 25,000 with no dependent exceeds the $20,000 base ceiling. S3:
  # the same AGI with one dependent uses the $50,000 ceiling -> 2 x $40.
  # S4: nontaxable Social Security counts toward household income (AGI
  # 15,000 + 6,000 nontaxable SS = 21,000 > 20,000 for a 40-year-old).
  run_case('OK', 2022, list(age1 = 30, agi = 15000),
           expect = list(st_percap_credit = 40),
           label = 'OK-S1 2022 sales tax relief credit, single')
  run_case('OK', 2022, list(age1 = 30, agi = 25000),
           expect = list(st_percap_credit = 0),
           label = 'OK-S2 2022 sales tax relief: over $20,000 without a dependent')
  run_case('OK', 2022, list(filing_status = 4, age1 = 30, agi = 25000, n_dep = 1, dep_age1 = 6),
           expect = list(st_percap_credit = 80),
           label = 'OK-S3 2022 sales tax relief: $50,000 ceiling with a dependent')
  run_case('OK', 2022, list(age1 = 40, agi = 15000, gross_ss = 6000, txbl_ss = 0),
           expect = list(st_percap_credit = 0),
           label = 'OK-S4 2022 sales tax relief: nontaxable Social Security counts')
  # OK-S5: nontaxable household resources (public assistance, child support)
  # count once the hh_resources_inc optional column is live: 15,000 + 6,000
  run_case('OK', 2022, list(age1 = 40, agi = 15000, hh_resources_inc = 6000),
           expect = list(st_percap_credit = 0),
           label = 'OK-S5 2022 sales tax relief: household resources live via the overlay')
  # OK-S6: losses cannot reduce gross household income (538-S: negative
  # amounts prohibited). AGI 15,000 after a 10,000 business loss is 25,000 of
  # gross household income, over the $20,000 ceiling for a 30-year-old
  run_case('OK', 2022, list(age1 = 30, agi = 15000, wages1 = 25000,
                            ei1 = 25000, sole_prop = -10000),
           expect = list(st_percap_credit = 0),
           label = 'OK-S6 2022 sales tax relief: a business loss is un-netted')

  run_case('OK', 2017, ok_single_100k,
           expect = list(st_txbl_inc = 100000, liab_st_iit = 4811.50),
           label = 'OK-1 2017 single schedule reproduces the $4,812 constant')
  run_case('OK', 2022, ok_single_100k,
           expect = list(liab_st_iit = 4561.50),
           label = 'OK-1b 2022 rate cut reproduces the $4,562 constant')
  run_case('OK', 2026, ok_single_100k,
           expect = list(liab_st_iit = 4285.25),
           label = 'OK-1c 2026 HB 2764 schedule hits the expected $4,285')

  # OK-2 the married column, which is where the risk is. AGI 114,700 less the
  # 12,700 deduction and two exemptions is 100,000 of taxable income. TY2024
  # must differ from TY2023 by $22 -- HB 1040X moved the married top-bracket
  # start from 12,200 to 14,400 by changing ONE number, with no rate change and
  # nothing visible in the single column. This pair is what stops that vintage
  # from being simplified away
  ok_mfj_100k = list(filing_status = 2, age2 = 40, agi = 114700,
                     wages1 = 114700, ei1 = 114700)
  run_case('OK', 2017, ok_mfj_100k,
           expect = list(st_txbl_inc = 100000, liab_st_iit = 4645.00),
           label = 'OK-2 2017 married schedule reproduces the $4,645 constant')
  run_case('OK', 2023, ok_mfj_100k,
           expect = list(liab_st_iit = 4395.00),
           label = 'OK-2b 2023 married constant $4,395 (top bracket 12,200)')
  run_case('OK', 2024, ok_mfj_100k,
           expect = list(liab_st_iit = 4373.00),
           label = 'OK-2c 2024 HB 1040X moves the married top bracket to 14,400')

  # OK-3 head of household takes the MARRIED rate column while keeping only one
  # personal exemption. AGI 110,350 less the 9,350 HoH deduction, one personal
  # and one dependent exemption leaves 99,000, taxed on the married schedule:
  # 307.00 cumulative at 14,400 plus 4.75% of 84,600 = 4,325.50
  run_case('OK', 2024,
           list(filing_status = 4, agi = 110350, wages1 = 110350,
                ei1 = 110350, n_dep = 1, dep_age1 = 10),
           expect = list(st_exempt = 2000, st_txbl_inc = 99000,
                         liab_st_iit = 4325.50),
           label = 'OK-3 head of household on the married rate column')

  # OK-4 the age-65 special exemption, encoded as a subtraction because it
  # carries a hard federal-AGI cliff no exemption add-on can express. A single
  # 66-year-old at AGI 14,000 is under the 15,000 limit, so the full 1,000
  # comes out: st_agi 13,000, taxable 13,000 - 6,350 - 1,000 = 5,650
  run_case('OK', 2024,
           list(age1 = 66, agi = 14000, wages1 = 14000, ei1 = 14000),
           expect = list(st_agi = 13000, st_txbl_inc = 5650),
           label = 'OK-4 age-65 exemption allowed under the AGI limit')

  # OK-4b at AGI 16,000 the statute allows nothing at all. The calculator ramps
  # the 1,000 down dollar for dollar above the limit rather than cliffing, so it
  # reaches zero exactly here and is form-exact outside a 1,000-wide AGI band
  run_case('OK', 2024,
           list(age1 = 66, agi = 16000, wages1 = 16000, ei1 = 16000),
           expect = list(st_agi = 16000),
           label = 'OK-4b age-65 exemption gone 1,000 above the limit')

  # OK-5 THE GREATER-OF. Oklahoma grants the larger of 20% of the federal child
  # care credit and 5% of the federal child tax credit, never both. MFJ at AGI
  # 60,000 with a 4,000 federal CTC and a 1,200 federal CDCC: the care leg
  # (240) beats the child leg (200), so the child leg is zeroed
  run_case('OK', 2019,
           list(filing_status = 2, age2 = 38, agi = 60000, wages1 = 40000,
                ei1 = 40000, wages2 = 20000, ei2 = 20000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, care_exp = 6000,
                ctc_nonref = 4000, cdctc_nonref = 1200),
           expect = list(st_ctc = 0, st_cdctc = 240),
           label = 'OK-5 greater-of picks the 20% care credit')

  # OK-5b the same family with no care expenses: the child leg is all there is,
  # and it survives at 200. Encoding only the care leg -- the fallback before
  # the greater-of machinery existed -- would have paid this family nothing
  run_case('OK', 2019,
           list(filing_status = 2, age2 = 38, agi = 60000, wages1 = 40000,
                ei1 = 40000, wages2 = 20000, ei2 = 20000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, ctc_nonref = 4000),
           expect = list(st_ctc = 200, st_cdctc = 0),
           label = 'OK-5b greater-of keeps the 5% child credit alone')

  # OK-5c above 100,000 of federal AGI the whole credit is denied -- a cliff,
  # not a phase-out. Both legs must go to zero, which is why the child leg uses
  # a single-tier ladder and the care leg a zero cap above the threshold
  run_case('OK', 2019,
           list(filing_status = 2, age2 = 38, agi = 120000, wages1 = 120000,
                ei1 = 120000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 5,
                dep_age2 = 8, care_exp = 6000, ctc_nonref = 4000,
                cdctc_nonref = 1200),
           expect = list(st_ctc = 0, st_cdctc = 0),
           label = 'OK-5c both credit legs denied above the 100,000 cliff')

  # OK-6 the $17,000 itemized cap with charity and medical EXEMPT from it.
  # Components: 3,000 medical, 20,000 mortgage, 5,000 charity, 6,000 property
  # tax and 4,000 income tax, with the federal SALT deduction capped at 10,000.
  # Oklahoma's base replaces capped SALT with uncapped property tax and drops
  # the income-tax component: 38,000 - 10,000 + 6,000 = 34,000. The cap then
  # applies to everything except the 8,000 of charity and medical:
  # min(17,000, 34,000 - 8,000) + 8,000 = 25,000. Taxable 80,000 - 25,000
  # - 1,000 = 54,000, taxed 171.50 + 5% x 46,800 = 2,511.50
  ok_itemizer = list(agi = 80000, wages1 = 80000, ei1 = 80000, itemizing = 1,
                     item_ded = 38000, item_ded_ex_limits = 38000,
                     salt_item_ded = 10000, salt_prop = 6000,
                     salt_inc_sales = 4000, med_item_ded = 3000,
                     char_item_ded = 5000, mort_int_item_ded = 20000,
                     std_ded = 12200)
  run_case('OK', 2019, ok_itemizer,
           expect = list(st_ded = 25000, st_txbl_inc = 54000,
                         liab_st_iit = 2511.50),
           label = 'OK-6 $17,000 itemized cap, charity and medical exempt')

  # OK-6b TY2017 had no cap, so the same return deducts the full 34,000 and is
  # exact: taxable 45,000, tax 171.50 + 5% x 37,800 = 2,061.50
  run_case('OK', 2017, ok_itemizer,
           expect = list(st_ded = 34000, st_txbl_inc = 45000,
                         liab_st_iit = 2061.50),
           label = 'OK-6b no itemized cap existed in 2017')

  # OK-7 the EITC changes character in 2022. A single filer at AGI 7,000 owes
  # nothing (7,000 - 6,350 - 1,000 floors at zero), so the 5% of a 500 federal
  # credit is worth nothing in 2019 and pays out in 2022
  ok_eitc_unit = list(agi = 7000, wages1 = 7000, ei1 = 7000, eitc = 500)
  # Since 2026-10-13 the $40 sales tax relief credit (538-S, refundable,
  # household income under $20,000) also pays on this unit
  run_case('OK', 2019, ok_eitc_unit,
           expect = list(st_eitc = 25, st_txbl_inc = 0, st_percap_credit = 40,
                         liab_st_iit = -40),
           label = 'OK-7 2019 EITC nonrefundable, worth nothing at zero tax; 538-S pays $40')
  run_case('OK', 2022, ok_eitc_unit,
           expect = list(st_eitc = 25, st_percap_credit = 40, liab_st_iit = -65),
           label = 'OK-7b 2022 HB 2962 restored refundability')

  # OK-8 Social Security comes out in full, with no age or income test. A
  # single 70-year-old at AGI 40,000 including 15,000 of taxable benefits keeps
  # 25,000 of base; the age-65 exemption is long gone at this income
  run_case('OK', 2024,
           list(age1 = 70, agi = 40000, wages1 = 25000, ei1 = 25000,
                txbl_ss = 15000, gross_ss = 17000),
           expect = list(st_agi = 25000, st_txbl_inc = 17650),
           label = 'OK-8 full Social Security subtraction, unconditional')

  # OK-9 the retirement exclusion is $10,000 PER PERSON, and the calculator
  # pools the two caps at unit level. A couple where one spouse holds all
  # 30,000 of pension income therefore excludes 20,000 where Oklahoma allows
  # 10,000 -- the documented over-exclusion, pinned here so it cannot drift
  # silently
  run_case('OK', 2024,
           list(filing_status = 2, age1 = 70, age2 = 68, agi = 80000,
                wages1 = 50000, ei1 = 50000, txbl_pens_dist = 30000),
           expect = list(st_agi = 60000),
           label = 'OK-9 retirement exclusion caps pooled across spouses')

  #--------------------------------------------------------------------------
  # DISTRICT OF COLUMBIA (D-40, Schedule S Calculations F / G / G-1 / J)
  #
  # DC runs ONE graduated schedule for every filing status, so the acceptance
  # test for the rate encoding is the published BASE AMOUNT at each bracket
  # knot: 28,150 at 350,000 under the 2017-2021 schedule and 42,775 at 500,000
  # under the 2022 restructure. Both reproduce exactly from the marginal rates,
  # which is why DC needs no base_amounts family.
  #--------------------------------------------------------------------------

  # DC-J1 (2026-10-15): Calculation J (married filing separately on the same
  # return) lets the couple allocate the dependents' exemptions between the
  # columns. TY2017, two earners at 23,064 / 23,063, three children: joint
  # taxable 26,977 -> 1,418.62. Each column: 23,063.50 - 5,137.50 (half the
  # 10,275 std) - 1,775 (own) - 2,662.50 (half of 3 x 1,775) = 13,488.50 ->
  # 400 + 6% x 3,488.50 = 609.31; two columns 1,218.62, so J wins
  run_case('DC', 2017,
           list(filing_status = 2, agi = 46127, wages1 = 23064, wages2 = 23063,
                ei1 = 23064, ei2 = 23063, n_dep = 3, dep_age1 = 3, dep_age2 = 6,
                dep_age3 = 9),
           expect = list(st_tax_pre_credit = 1218.62),
           label = 'DC-J1 Calculation J allocates dependent exemptions')
  # DC-U1/U2 (2026-10-15): unemployment insurance is excluded from District
  # gross income from TY2021 and fully taxable before. Single, wages 30,000 +
  # UI 10,000: DC AGI 30,000 in 2021, 40,000 in 2020
  run_case('DC', 2021, list(agi = 40000, wages1 = 30000, ei1 = 30000, ui = 10000),
           expect = list(st_agi = 30000), label = 'DC-U1 UI excluded from TY2021')
  run_case('DC', 2020, list(agi = 40000, wages1 = 30000, ei1 = 30000, ui = 10000),
           expect = list(st_agi = 40000), label = 'DC-U2 UI taxable through TY2020')

  # DC-1 TY2019 single, AGI 60,000, standard deduction 12,200 (federal
  # conformity years), no exemptions after TCJA. Taxable 47,800:
  # 10,000 x 4% + 30,000 x 6% + 7,800 x 6.5% = 400 + 1,800 + 507 = 2,707
  run_case('DC', 2019,
           list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_exempt = 0, st_txbl_inc = 47800,
                         liab_st_iit = 2707.00),
           label = 'DC-1 2019 single, federal-conformity standard deduction')

  # DC-2 the published base amount at the top knot of the 2022 schedule. AGI
  # 512,950 less the 12,950 deduction is exactly 500,000 of taxable income,
  # where the booklet prints a base of 42,775
  run_case('DC', 2022,
           list(agi = 512950, wages1 = 512950, ei1 = 512950),
           expect = list(st_txbl_inc = 500000, liab_st_iit = 42775.00),
           label = 'DC-2 2022 schedule reproduces the published 42,775 base')

  # DC-2b the same check on the 2017-2021 schedule, whose top knot is 350,000
  # with a published base of 28,150. The two schedules share their four lowest
  # bands; only the top end was restructured
  run_case('DC', 2021,
           list(agi = 362550, wages1 = 362550, ei1 = 362550),
           expect = list(st_txbl_inc = 350000, liab_st_iit = 28150.00),
           label = 'DC-2b 2021 schedule reproduces the published 28,150 base')

  # DC-3 the TY2017 exemption and its stepped phase-out: 2% of the allowance
  # per $2,500 (or fraction) of federal AGI over 150,000. At AGI 200,000 the
  # excess is 20 whole steps, so 40% is removed and 1,775 x 0.6 = 1,065 remains
  run_case('DC', 2017,
           list(agi = 200000, wages1 = 200000, ei1 = 200000),
           expect = list(st_exempt = 1065),
           label = 'DC-3 2017 exemption phased 40% at AGI 200,000')

  # DC-3b at 275,000 the 50 steps remove 100%, which is why the published
  # eligibility limit needs no separate parameter
  run_case('DC', 2017,
           list(agi = 275000, wages1 = 275000, ei1 = 275000),
           expect = list(st_exempt = 0),
           label = 'DC-3b 2017 exemption zeroes exactly at 275,000')

  # DC-3c a head of household gets an EXTRA exemption in 2017 -- two at 1,775
  # for the filer plus one for the dependent. Taxable 50,000 - 7,800 - 5,325
  run_case('DC', 2017,
           list(filing_status = 4, agi = 50000, wages1 = 50000, ei1 = 50000,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_exempt = 5325, st_txbl_inc = 36875),
           label = 'DC-3c 2017 head-of-household extra exemption')

  # DC-4 THE CHILDLESS-WORKER CREDIT, which is an independent DC formula rather
  # than a match: 7.65% of earned income up to 649, reduced by 8.48% of the
  # excess over 23,288. At 25,000 of earned income that is
  # 649 - 0.0848 x 1,712 = 503.82
  run_case('DC', 2025,
           list(age1 = 40, agi = 25000, wages1 = 25000, ei1 = 25000),
           expect = list(st_earned_credit = 503.82),
           label = 'DC-4 2025 childless EITC on the DC formula')

  # DC-4b the age ceiling. A 66-year-old childless filer is ineligible for the
  # federal childless credit and for DC's, which the calculator could not
  # express until earned_credit_age_max landed
  run_case('DC', 2025,
           list(age1 = 66, agi = 8483, wages1 = 8483, ei1 = 8483),
           expect = list(st_earned_credit = 0),
           label = 'DC-4b childless credit denied above age 64')

  # DC-5 a filer WITH children takes the match and nothing from the independent
  # credit. This pair is the reason the match is loaded through the
  # child-count-keyed family with slot 1 zeroed: calc_st_credits SUMS the two,
  # so a scalar match would pay both to every childless recipient
  run_case('DC', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 2,
                n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8, eitc = 5000),
           expect = list(st_eitc = 3500, st_earned_credit = 0),
           label = 'DC-5 2024 match at 70% for filers with children')

  # DC-5b TY2025 takes the match to 100% of the federal credit
  run_case('DC', 2025,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 2,
                n_dep_eitc = 2, dep_age1 = 5, dep_age2 = 8, eitc = 5000),
           expect = list(st_eitc = 5000, st_earned_credit = 0),
           label = 'DC-5b 2025 match at 100%')

  # DC-6 the TY2025 dependent-filer decoupling, which the booklet settles: a
  # flat 15,000 where the federal worksheet would have given
  # min(15,000, max(1,300, earned + 450)). A dependent with 20,000 of earned
  # income keeps 5,000 of taxable income
  run_case('DC', 2025,
           list(dep_status = 1, agi = 20000, wages1 = 20000, ei1 = 20000),
           expect = list(st_ded = 15000, st_txbl_inc = 5000),
           label = 'DC-6 2025 dependent filer takes the flat 15,000')

  # DC-6b TY2024 still runs the federal worksheet, which caps at that year's
  # 14,600 standard deduction rather than the earned-income figure
  run_case('DC', 2024,
           list(dep_status = 1, agi = 20000, wages1 = 20000, ei1 = 20000),
           expect = list(st_ded = 14600, st_txbl_inc = 5400),
           label = 'DC-6b 2024 dependent filer on the federal worksheet')

  # DC-7 Social Security comes out in full at any age with no income test, and
  # DC has no pension exclusion of any kind
  run_case('DC', 2024,
           list(age1 = 70, agi = 50000, wages1 = 30000, ei1 = 30000,
                txbl_ss = 20000, gross_ss = 23000),
           expect = list(st_agi = 30000),
           label = 'DC-7 full Social Security subtraction at any age')

  # DC-8 the DC-specific itemized limitation: non-protected components reduced
  # by 5% of AGI over 200,000. Components are 5,000 medical + 30,000 mortgage
  # + 10,000 charity + 12,000 real property = 57,000, with income tax stripped.
  # Medical is protected, so 52,000 is exposed and the reduction is
  # 5% x 100,000 = 5,000, leaving 52,000. Taxable 248,000 gives
  # 400 + 1,800 + 1,300 + 8.5% x 188,000 = 19,480
  run_case('DC', 2019,
           list(agi = 300000, wages1 = 300000, ei1 = 300000, itemizing = 1,
                item_ded = 57000, item_ded_ex_limits = 57000,
                salt_item_ded = 10000, salt_prop = 12000,
                salt_inc_sales = 15000, med_item_ded = 5000,
                char_item_ded = 10000, mort_int_item_ded = 30000,
                std_ded = 12200),
           expect = list(st_ded = 52000, st_txbl_inc = 248000,
                         liab_st_iit = 19480.00),
           label = 'DC-8 2019 itemized limitation, 5% of AGI over 200,000')

  # DC-8b the same return filed married separately: Calculation F's
  # threshold is $100,000, so the reduction is 5% x 200,000 = 10,000 and the
  # deduction 57,000 - 10,000 = 47,000
  run_case('DC', 2019,
           list(agi = 300000, filing_status = 3, wages1 = 300000, ei1 = 300000,
                itemizing = 1, item_ded = 57000, item_ded_ex_limits = 57000,
                salt_item_ded = 10000, salt_prop = 12000,
                salt_inc_sales = 15000, med_item_ded = 5000,
                char_item_ded = 10000, mort_int_item_ded = 30000,
                std_ded = 12200),
           expect = list(st_ded = 47000),
           label = 'DC-8b 2019 itemized limitation for MFS, 5% over 100,000')

  # DC-9 the care credit is 32% of the federal section 21 credit and
  # nonrefundable. Single with one young dependent at AGI 40,000: taxable
  # 27,800 gives 400 + 6% x 17,800 = 1,468 of tax, which absorbs the 192
  run_case('DC', 2019,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_nonref = 600, cdctc_potential = 600),
           expect = list(st_cdctc = 192, st_txbl_inc = 27800,
                         liab_st_iit = 1276.00),
           label = 'DC-9 2019 care credit at 32%, nonrefundable')

  # DC-9b: 32% of the federal credit "regardless of the amount ... actually
  # used to offset federal tax liability": tentative 600, claimed 0 -> 192
  run_case('DC', 2019,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                dep_age1 = 4, care_exp = 3000, cdctc_nonref = 0,
                cdctc_potential = 600),
           expect = list(st_cdctc = 192),
           label = 'DC-9b care credit on the tentative federal credit')

  # DC-10 state income tax refunds taxed federally come back out of the DC
  # base ("Taxable refunds, credits or offsets of state and local income
  # tax", Line 8 of the 2017 D-40, Line 9 of the 2020 D-40). Added 2026-08-15:
  # the missing subtraction was 76-86% of the fed-aligned state-AGI-stage
  # cross-model mismatches in every TAXSIM-window year
  run_case('DC', 2019,
           list(agi = 61500, wages1 = 60000, ei1 = 60000, state_ref = 1500),
           expect = list(st_agi = 60000, st_txbl_inc = 47800,
                         liab_st_iit = 2707.00),
           label = 'DC-10 2019 state income tax refund subtracted')

  # DC-11 (2026-12-26): the match for filers with children is 85% in
  # TY2026-2028 and 100% again from TY2029. Head, wages 40,000, federal credit
  # 2,000: taxable 17,500 -> 400 + 6% x 7,500 = 850, less 1,700. No D.C. child
  # credit is in force for TY2026
  run_case('DC', 2026,
           list(filing_status = 4, agi = 40000, wages1 = 40000, ei1 = 40000,
                n_dep = 1, n_dep_eitc = 1, dep_age1 = 8, eitc = 2000),
           expect = list(st_eitc = 1700, st_ctc = 0, liab_st_iit = -850),
           label = 'DC-11a TY2026 EITC match at 85%')
  run_case('DC', 2029,
           list(filing_status = 4, agi = 40000, wages1 = 40000, ei1 = 40000,
                n_dep = 1, n_dep_eitc = 1, dep_age1 = 8, eitc = 2000),
           expect = list(st_eitc = 2000),
           label = 'DC-11b TY2029 EITC match back to 100%')
  # DC-12: the federal Schedule 1-A deductions, denied in TY2025 and allowed
  # from TY2026. Single, 67, AGI 50,000 with 4,000 of tips and the 6,000
  # senior deduction: DC AGI 40,000; std 15,000 + 2,050
  run_case('DC', 2026,
           list(age1 = 67, agi = 50000, wages1 = 50000, ei1 = 50000,
                tip_ded = 4000, senior_ded = 6000),
           expect = list(st_agi = 40000, st_std_ded = 17050),
           label = 'DC-12a TY2026 Schedule 1-A deductions allowed')
  run_case('DC', 2025,
           list(age1 = 67, agi = 50000, wages1 = 50000, ei1 = 50000,
                tip_ded = 4000, senior_ded = 6000),
           expect = list(st_agi = 50000),
           label = 'DC-12b TY2025 Schedule 1-A deductions denied')

  # DC-13 (2026-12-28): other states' municipal interest is taxable from
  # TY2025 only. 25% of 4,000 is treated as out of state
  run_case('DC', 2024,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, exempt_int = 4000),
           expect = list(st_agi = 50000),
           label = 'DC-13a TY2024 municipal interest not added back')
  run_case('DC', 2025,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, exempt_int = 4000),
           expect = list(st_agi = 51000),
           label = 'DC-13b TY2025 out-of-state municipal interest added back')
  # DC-14: the federal standard deduction returns in TY2030
  run_case('DC', 2029,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, std_ded_potential = 18000),
           expect = list(st_std_ded = 15000),
           label = 'DC-14a TY2029 District standard deduction')
  run_case('DC', 2030,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, std_ded_potential = 18000),
           expect = list(st_std_ded = 18000),
           label = 'DC-14b TY2030 federal standard deduction')
  # DC-15: the federal investment income limit (11,950 in TY2025) applies to
  # the childless-worker credit. 7.65% x 10,000 = 765, capped at 649
  run_case('DC', 2025,
           list(age1 = 40, agi = 21950, wages1 = 10000, ei1 = 10000,
                txbl_int = 11950),
           expect = list(st_earned_credit = 649),
           label = 'DC-15a childless credit at the investment income limit')
  run_case('DC', 2025,
           list(age1 = 40, agi = 21951, wages1 = 10000, ei1 = 10000,
                txbl_int = 11951),
           expect = list(st_earned_credit = 0),
           label = 'DC-15b childless credit over the investment income limit')

  #--------------------------------------------------------------------------
  # NEBRASKA (Form 1040N, Schedules I/II, Form 2441N)
  #--------------------------------------------------------------------------

  # NE-1 TY2017 single, AGI 50,000. Standard deduction 6,350 leaves 43,650 of
  # taxable income on the four-bracket schedule, less the $132 per-exemption
  # CREDIT (Nebraska's answer to a personal exemption is a credit, not an
  # allowance). Independently validated against the printed 2017 tax table: the
  # 43,860-43,960 row reads $2,147 and this schedule gives $2,147.45 at the
  # 43,910 midpoint
  run_case('NE', 2017,
           list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(st_exempt = 0, st_txbl_inc = 43650,
                         st_percap_credit = 132, liab_st_iit = 1997.68),
           label = 'NE-1 2017 four-bracket schedule + per-exemption credit')

  # NE-2 THE 2017-ONLY ADDITIONAL TAX, a graduated-rate-benefit recapture keyed
  # to federal AGI. Above full phase-in the whole return is taxed at the top
  # rate, so the recapture is the constant 6.84% x B - T(B) for any taxable
  # income in the top bracket -- the published maximum of $855.99 for a single
  # filer. The pair isolates it: the same return with the trigger disabled pays
  # exactly that much less (the cent is floating-point, against a published
  # figure that is itself rounded)
  ne_high = list(agi = 600000, wages1 = 600000, ei1 = 600000)
  run_case('NE', 2017, ne_high,
           expect = list(st_txbl_inc = 593650, liab_st_iit = 40473.66),
           label = 'NE-2 2017 Additional Tax fully phased in')
  run_case('NE', 2017, ne_high,
           expect = list(liab_st_iit = 39617.68),
           law_overrides = list(st_ord.recapture_agi_start = Inf),
           label = 'NE-2b same return without the recapture: 855.98 less')

  # NE-3 TY2024 MFJ both aged 68, 28,000 of taxable Social Security and 120,000
  # of pension. The SS ramp reached 100% in TY2024 (LB 754), so all 28,000 comes
  # out; the standard deduction is 16,700 plus two aged boxes at 1,600 = 19,900,
  # matching the printed chart; and the top rate is 5.84%
  ne_retired = list(filing_status = 2, age1 = 68, age2 = 68, agi = 148000,
                    txbl_ss = 28000, gross_ss = 32000, txbl_pens_dist = 120000)
  run_case('NE', 2024, ne_retired,
           expect = list(st_agi = 120000, st_ded = 19900, st_txbl_inc = 100100,
                         liab_st_iit = 4105.32),
           label = 'NE-3 2024 full SS exclusion, two aged boxes, 5.84% top rate')

  # NE-3b the same couple under TY2022 law, where the percentage rule was only
  # 40% and the top rate still 6.84%: 11,200 of Social Security comes out,
  # taxable 119,300, tax 6,255.85 less two $146 credits
  run_case('NE', 2022, ne_retired,
           expect = list(st_agi = 136800, st_txbl_inc = 119300,
                         liab_st_iit = 5963.85),
           label = 'NE-3b 2022 SS at 40% and the pre-LB 754 top rate')

  # NE-4 THE SOCIAL SECURITY GREATER-OF, and the genuine cliff it creates. The
  # statute grants the better of a percentage rule and a full exclusion at or
  # below an AGI threshold ($61,760 joint in TY2022). At AGI 61,000 the
  # threshold rule wins and ALL 20,000 of benefits come out; at 65,000 only the
  # 40% percentage survives. A $4,000 increase in AGI raises Nebraska tax by
  # $561.60 -- that is the law, not an artifact
  run_case('NE', 2022,
           list(filing_status = 2, age1 = 68, age2 = 66, agi = 61000,
                wages1 = 41000, ei1 = 41000, txbl_ss = 20000, gross_ss = 23000),
           expect = list(st_agi = 41000, liab_st_iit = 460.82),
           label = 'NE-4 2022 SS threshold rule wins below the limit')
  run_case('NE', 2022,
           list(filing_status = 2, age1 = 68, age2 = 66, agi = 65000,
                wages1 = 45000, ei1 = 45000, txbl_ss = 20000, gross_ss = 23000),
           expect = list(st_agi = 57000, liab_st_iit = 1022.42),
           label = 'NE-4b 2022 only the 40% rule survives above the limit')

  # NE-5 the care credit spans two regimes on one share table: a decimal that
  # runs 1.00 at or below 22,000 down to 0.30 at 29,000, then the flat 25%
  # match above. The middle band is LINEARIZED (the form steps 10 points per
  # $1,000), so 25,500 gives 0.65 where the form gives 0.70 -- at most half a
  # step, which is the documented cost of fitting eight steps into the six-slot
  # share family
  ne_care = function(agi) {
    list(agi = agi, wages1 = agi, ei1 = agi, n_dep = 1, dep_age1 = 4,
         care_exp = 3000, cdctc_nonref = 1000, cdctc_potential = 1000)
  }
  run_case('NE', 2019, ne_care(20000),
           expect = list(st_cdctc = 1000),
           label = 'NE-5 care credit at 100% below 22,000')
  run_case('NE', 2019, ne_care(35000),
           expect = list(st_cdctc = 250),
           label = 'NE-5b care credit at the 25% match above 29,000')
  # NE-5c/5d: at or below $29,000 Form 2441N works from the TENTATIVE federal
  # credit (no federal tax needed); above it the claimed credit governs
  run_case('NE', 2019, modifyList(ne_care(20000), list(cdctc_nonref = 0)),
           expect = list(st_cdctc = 1000),
           label = 'NE-5c care credit on the tentative base below 29,000')
  run_case('NE', 2019, modifyList(ne_care(35000), list(cdctc_nonref = 0)),
           expect = list(st_cdctc = 0),
           label = 'NE-5d care credit on the claimed base above 29,000')

  # NE-5e: itemized deductions = the federal total (SALT capped at 10,000)
  # less the FULL state income tax on Schedule A line 5a (Form 1040N line 8,
  # "even if the total ... was limited to $10,000"). Federal itemized 37,379
  # (mortgage 26,847 + SALT 10,000 + charity 532), state income tax 15,000:
  # 22,379 > the 7,350 standard deduction
  run_case('NE', 2022,
           list(agi = 300000, wages1 = 300000, ei1 = 300000, itemizing = TRUE,
                item_ded = 37379, item_ded_potential = 37379,
                item_ded_ex_limits_potential = 37379, salt_inc_sales = 15000,
                salt_prop = 9000, salt_item_ded = 10000,
                salt_item_ded_potential = 10000,
                mort_int_item_ded_potential = 26847,
                char_item_ded_potential = 532),
           expect = list(st_ded = 22379),
           label = 'NE-5e itemized less the uncapped income tax')

  # NE-6 the per-exemption credit is NONREFUNDABLE. A single filer at AGI
  # 13,000 in TY2024 has 4,650 of taxable income and 122.27 of tax, which the
  # $166 credit can only zero -- not turn negative
  run_case('NE', 2024,
           list(agi = 13000, wages1 = 13000, ei1 = 13000),
           expect = list(st_txbl_inc = 4650, st_percap_credit = 166,
                         liab_st_iit = 0),
           label = 'NE-6 per-exemption credit stops at zero, not below')

  # NE-6b the same filer with a dependent and a federal EITC: the two credits
  # behave differently on the same return. Two $166 exemption credits absorb the
  # 192.47 of tax and stop there, while the 10% EITC match is REFUNDABLE and
  # takes the return to -300
  run_case('NE', 2024,
           list(agi = 15000, wages1 = 15000, ei1 = 15000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 6, eitc = 3000),
           expect = list(st_percap_credit = 332, st_eitc = 300,
                         liab_st_iit = -300),
           label = 'NE-6b 10% EITC refundable against a nonrefundable credit')

  #--------------------------------------------------------------------------
  # Hawaii (N-11)
  #--------------------------------------------------------------------------

  # HI-1: 2018 single, wages 60,000, standard deduction. TI = 60,000 - 2,200
  # - 1,144 = 56,656 -> 3,213.60 + 8.25% x 8,656 = 3,927.72 (continuous
  # schedule; the printed base rounds to 3,214). Food credit denied
  # (single gate $30,000)
  run_case('HI', 2018, list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 60000, liab_st_iit = 3927.72),
           label = 'HI-1 2018 twelve-bracket schedule, standard deduction',
           # schedule case: own-tax itemizing (HI-10) switched off
           law_overrides = list(st_ded.salt_own_tax_impute = 0))

  # HI-2: 2017 nine-bracket year, MFJ 66/64, wages 40,000 + pension 30,000 +
  # taxable SS 10,000 (FAGI 80,000). Pension and SS fully subtracted -> HI
  # AGI 40,000. Exemptions 2 x 1,144 + one aged extra = 3,432; std 4,400;
  # TI = 32,168 -> 1,363.20 + 6.8% x 3,368 = 1,592.22 (continuous). Food
  # credit: FAGI
  # 80,000 over the $50,000 gate -> 0
  run_case('HI', 2017,
           list(agi = 80000, filing_status = 2, age1 = 66, age2 = 64,
                wages1 = 24000, wages2 = 16000, ei1 = 24000, ei2 = 16000,
                txbl_pens_dist = 30000, txbl_ss = 10000, gross_ss = 12000),
           expect = list(st_agi = 40000, st_exempt = 3432,
                         liab_st_iit = 1592.22),
           label = 'HI-2 2017 schedule, pension/SS exclusions, aged exemption')
  # HI-10 (2026-10-15): Worksheet A-2 deducts state income taxes paid on the
  # independent Hawaii election; for a federal non-itemizer the unit's own
  # Hawaii tax stands in (st_ded.salt_own_tax_impute). TY2019 MFJ, wages
  # 120,000, nothing else deductible: without the deduction taxable income is
  # 120,000 - 4,400 - 2 x 1,144 = 113,312 and tax 7,855.44 (8.25% bracket).
  # Itemizing its own tax x: T = 7,855.44 - 0.0825 x (113,312 - (117,712 - x))
  # = 8,218.44 - 0.0825x, and x = T gives x = 8,218.44 / 1.0825 = 7,592.09
  run_case('HI', 2019,
           list(filing_status = 2, agi = 120000, wages1 = 120000, ei1 = 120000,
                itemizing = 0),
           expect = list(st_itemizing = 1, liab_st_iit = 7592.09),
           tol = 1, label = 'HI-10 own Hawaii tax deducted on the independent election')

  # HI-9a..c (2026-10-13): N-11 line 13 excludes public pensions in full and
  # only the employer-funded share of private plans, from the pension_public
  # and pension_er_funded_share overlays. 9a: 10,000 public + 50% of the
  # 20,000 private remainder = 20,000 excluded -> HI AGI 50,000, TI 42,168
  # -> 2,016.00 + 7.2% x 3,768 = 2,287.30. 9b: all public -> = HI-2.
  # 9c: pure 401(k) -> nothing excluded -> TI 62,168 -> 3,783.97
  run_case('HI', 2017,
           list(agi = 80000, filing_status = 2, age1 = 66, age2 = 64,
                wages1 = 24000, wages2 = 16000, ei1 = 24000, ei2 = 16000,
                txbl_pens_dist = 30000, txbl_ss = 10000, gross_ss = 12000,
                pension_public = 10000, pension_er_funded_share = 0.5),
           expect = list(st_agi = 50000, st_subtractions = 30000,
                         liab_st_iit = 2287.30),
           label = 'HI-9a employer-funded share of a mixed pension (overlay live)')
  run_case('HI', 2017,
           list(agi = 80000, filing_status = 2, age1 = 66, age2 = 64,
                wages1 = 24000, wages2 = 16000, ei1 = 24000, ei2 = 16000,
                txbl_pens_dist = 30000, txbl_ss = 10000, gross_ss = 12000,
                pension_public = 30000, pension_er_funded_share = 0),
           expect = list(st_agi = 40000, liab_st_iit = 1592.22),
           label = 'HI-9b an all-public pension is excluded regardless of the share')
  run_case('HI', 2017,
           list(agi = 80000, filing_status = 2, age1 = 66, age2 = 64,
                wages1 = 24000, wages2 = 16000, ei1 = 24000, ei2 = 16000,
                txbl_pens_dist = 30000, txbl_ss = 10000, gross_ss = 12000,
                pension_public = 0, pension_er_funded_share = 0),
           expect = list(st_agi = 70000, liab_st_iit = 3783.97),
           label = 'HI-9c a pure 401(k) distribution stays taxable')

  # HI-3: 2024 single, wages 100,000 + net LTCG 100,000, standard deduction.
  # TI = 194,456. Regular tax 13,878.60 + 10% x 19,456 = 15,824.20. Alternative
  # (Tax on Capital Gains Worksheet): ordinary part max(TI - 100,000,
  # 24,000) = 94,456 -> 3,213.60 + 8.25% x 46,456 = 7,046.22; plus 7.25% x
  # 100,000 = 7,250 -> 14,296.22, the smaller -> tax (continuous schedule)
  run_case('HI', 2024,
           list(agi = 200000, wages1 = 100000, ei1 = 100000, kg_lt = 100000,
                kg_pref = 100000, txbl_kg = 100000),
           expect = list(st_tax_pre_credit = 14296.22,
                         liab_st_iit = 14296.22),
           label = 'HI-3 7.25% alternative capital-gains tax')

  # HI-3b: the worksheet's filing-status floor binds. 2024 single, wages
  # 20,000 + gain 30,000: TI = 44,456; ordinary part floored at 24,000
  # (schedule tax 1,353.60), alternative-rate part = 20,456 x 7.25% =
  # 1,483.06 -> 2,836.66 versus regular 2,933.62 (continuous)
  run_case('HI', 2024,
           list(agi = 50000, wages1 = 20000, ei1 = 20000, kg_lt = 30000,
                kg_pref = 30000, txbl_kg = 30000),
           expect = list(liab_st_iit = 2836.66),
           label = 'HI-3b alternative tax with the $24,000 ordinary floor',
           law_overrides = list(st_ded.salt_own_tax_impute = 0))

  # HI-4: 2023 single, one dependent, wages 18,000, federal EITC 3,000. TI
  # = 18,000 - 2,200 - 2,288 = 13,512 -> 374.40 + 6.4% x 3,912 = 624.77
  # (continuous). HI
  # EITC 40% x 3,000 = 1,200 REFUNDABLE (Act 114/163); food credit: FAGI
  # 18,000 in the 15,000-19,999 band of the doubled 2023 table -> $200 x 2
  # persons = 400. Liability 624.77 - 1,600 = -975.23
  run_case('HI', 2023,
           list(agi = 18000, wages1 = 18000, ei1 = 18000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 4, eitc = 3000),
           expect = list(st_eitc = 1200, st_percap_credit = 400,
                         liab_st_iit = -975.23),
           label = 'HI-4 refundable 40% EITC + doubled food credit')

  # HI-4b: the same unit in 2019 -- the 20% NONREFUNDABLE vintage and the
  # original food table. EITC 600 can only offset; food credit $70 x 2 =
  # 140 stays refundable. Tax 624.77 - 600 = 24.77, less 140 -> -115.23
  run_case('HI', 2019,
           list(agi = 18000, wages1 = 18000, ei1 = 18000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 4, eitc = 3000),
           expect = list(st_eitc = 600, st_percap_credit = 140,
                         liab_st_iit = -115.23),
           label = 'HI-4b nonrefundable 20% EITC vintage')

  # HI-5: 2023 MFJ, two care-age dependents, wages 60,000/30,000, care
  # expenses 12,000. Rate floor 15% (HI AGI over 50,000); Act 163 cap
  # 20,000 for two, earned-income cap 30,000 -> credit 15% x 12,000 =
  # 1,800 refundable. TI = 90,000 - 4,400 - 4,576 = 81,024 -> 4,531.20 +
  # 7.9% x 9,024 = 5,244.10 (continuous); liability 3,444.10
  run_case('HI', 2023,
           list(agi = 90000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 30000, ei1 = 60000, ei2 = 30000, n_dep = 2,
                dep_age1 = 3, dep_age2 = 5, care_exp = 12000),
           expect = list(st_cdctc = 1800, liab_st_iit = 3444.10),
           label = 'HI-5 refundable care credit at the 15% floor, Act 163 caps',
           law_overrides = list(st_ded.salt_own_tax_impute = 0))

  # HI-5b: the sliding rate one band in. 2019 single, HI AGI 27,500 -> rate
  # 25% - 1 x 1% = 24%; cap 2,400 (one qualifying person) -> credit 576.
  # TI = 23,012 -> 1,008 + 7.2% x 3,812 = 1,282.46; food credit 55 x 2 =
  # 110; liability 1,282.46 - 576 - 110 = 596.46
  run_case('HI', 2019,
           list(agi = 27500, wages1 = 27500, ei1 = 27500, n_dep = 1,
                dep_age1 = 2, care_exp = 3000),
           expect = list(st_cdctc = 576, st_percap_credit = 110,
                         liab_st_iit = 596.46),
           label = 'HI-5b care-credit rate slide, pre-2023 expense cap')

  # HI-6: 2024 MFJ itemizer at FAGI 250,000: the state-income-tax deduction
  # is DENIED (over the $200,000 Worksheet A-2 threshold) and the overall
  # limitation bites. Base = 45,000 - 10,000 SALT + 8,000 property =
  # 43,000; reduction min(3% x (250,000 - 166,800), 80% x 43,000) = 2,496
  # -> 40,504. TI = 250,000 - 40,504 - 2,288 = 207,208 -> 6,427.20 + 8.25%
  # x 111,208 = 15,601.86 (continuous)
  run_case('HI', 2024,
           list(agi = 250000, filing_status = 2, age2 = 40, wages1 = 150000,
                wages2 = 100000, ei1 = 150000, ei2 = 100000, itemizing = 1,
                item_ded = 45000, item_ded_ex_limits = 45000,
                salt_item_ded = 10000, salt_inc_sales = 20000,
                salt_prop = 8000, mort_int_item_ded = 25000,
                char_item_ded = 10000, char_cash = 10000),
           expect = list(st_item_ded = 40504, liab_st_iit = 15601.86),
           label = 'HI-6 SALT disallowance over $200k + overall limitation')

  # HI-6b: the same deductions at FAGI 150,000 -- BELOW both the SALT
  # threshold and the $166,800 limitation, so income taxes stay deductible:
  # 43,000 + 20,000 = 63,000. TI = 84,712 -> 4,531.20 + 7.9% x 12,712 =
  # 5,535.45 (continuous)
  run_case('HI', 2024,
           list(agi = 150000, filing_status = 2, age2 = 40, wages1 = 90000,
                wages2 = 60000, ei1 = 90000, ei2 = 60000, itemizing = 1,
                item_ded = 45000, item_ded_ex_limits = 45000,
                salt_item_ded = 10000, salt_inc_sales = 20000,
                salt_prop = 8000, mort_int_item_ded = 25000,
                char_item_ded = 10000, char_cash = 10000),
           expect = list(st_item_ded = 63000, liab_st_iit = 5535.45),
           label = 'HI-6b state income tax deductible under the threshold')

  # HI-7: 2025 -- the FIRST Act 46 bracket step (printed in the 2025
  # booklet) with the 2024 standard deduction. Single wages 80,000: TI =
  # 74,456 -> 2,539.20 + 7.6% x 26,456 = 4,549.86 (continuous)
  run_case('HI', 2025, list(agi = 80000, wages1 = 80000, ei1 = 80000),
           expect = list(liab_st_iit = 4549.86),
           label = 'HI-7 Act 46 TY2025 bracket step',
           law_overrides = list(st_ded.salt_own_tax_impute = 0))

  # HI-8: 2027 -- the second Act 46 bracket step plus the TY2026 standard-
  # deduction step ($8,000 single). TI = 80,000 - 8,000 - 1,144 = 70,856
  # -> 2,203.20 + 7.2% x 22,856 = 3,848.83 (continuous; enacted future law)
  run_case('HI', 2027, list(agi = 80000, wages1 = 80000, ei1 = 80000),
           expect = list(liab_st_iit = 3848.83),
           label = 'HI-8 Act 46 TY2027 schedule + TY2026 standard deduction')

  #--------------------------------------------------------------------------
  # Mississippi (Form 80-105)
  #
  # An own-base state that never takes a federal AGI figure. Its brackets are
  # the same for every filing status, and the only things that move across the
  # window are the zero-bracket ceiling and the top rate -- the $10,000
  # top-bracket threshold never moves at all. Retirement income is exempt in
  # total, which is the largest single feature.
  #--------------------------------------------------------------------------

  # MS-1: 2024 single, wages 40,000. The $6,000 exemption and $2,300 standard
  # deduction leave taxable income of 31,700; the first $10,000 is untaxed and
  # the rest is at 4.7% = 1,019.90
  run_case('MS', 2024,
           list(agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(st_agi = 40000, st_exempt = 6000, st_ded = 2300,
                         st_txbl_inc = 31700, liab_st_iit = 1019.90),
           label = 'MS-1 2024 single, $10,000 zero bracket at 4.7%')
  # MS-ADJ1: own adjustments repeating a federal item (lines 50-61) and
  # out-of-state bond interest. 2024 single, $50,000 of wages, $3,000 IRA,
  # $10,000 of federally exempt interest (assumed 25% out of state): 50,000
  # - 3,000 + 2,500 = 49,500
  run_case('MS', 2024, list(agi = 47000, wages1 = 50000, ei1 = 50000, trad_contr_ira = 3000, exempt_int = 10000),
           expect = list(st_agi = 49500), label = 'MS-ADJ1 IRA adjustment and out-of-state bond interest')
  # MS-CC1/CC2: the TY2023 child care credit is 25% of the federal credit up
  # to $50,000 of federal AGI and nothing above it (a cliff)
  run_case('MS', 2023, list(agi = 50000, wages1 = 50000, ei1 = 50000, filing_status = 4, n_dep = 1, n_dep_ctc = 1, dep_age1 = 5,
                            care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 150), label = 'MS-CC1 care credit at the $50,000 bound')
  run_case('MS', 2023, list(agi = 50001, wages1 = 50001, ei1 = 50001, filing_status = 4, n_dep = 1, n_dep_ctc = 1, dep_age1 = 5,
                            care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 0), label = 'MS-CC2 care credit cliff one dollar over')
  # MS-SALT1: Schedule A taxes keep the federal $10,000 limit, read off the
  # federal calculation (item_salt_cap_fed). 2024 single, $200,000 of wages,
  # $15,000 of property tax and $8,000 of mortgage interest; the federal
  # capped SALT is 10,000: Mississippi itemized = 8,000 + 10,000 = 18,000
  run_case('MS', 2024, list(agi = 200000, wages1 = 200000, ei1 = 200000, salt_prop = 15000,
                            mort_int_item_ded_potential = 8000, item_ded_ex_limits_potential = 18000, salt_item_ded_potential = 10000),
           expect = list(st_item_ded = 18000), label = 'MS-SALT1 itemized taxes capped at $10,000')
  # MS-SALT2: the federal limit returns to $10,000 in 2030, and Mississippi
  # follows it. $30,000 of property tax: federal capped SALT 10,000, so
  # Mississippi itemized = 8,000 + 10,000 = 18,000 (a transcribed $40,000
  # cap would give 38,000)
  run_case('MS', 2030, list(agi = 200000, wages1 = 200000, ei1 = 200000, salt_prop = 30000,
                            mort_int_item_ded_potential = 8000, item_ded_ex_limits_potential = 18000, salt_item_ded_potential = 10000),
           expect = list(st_item_ded = 18000), label = 'MS-SALT2 2030 limit follows the federal reversion')
  # MS-CP1/CP2: combined return, two columns on the single schedule with the
  # $12,000 exemption and $4,600 standard deduction divided freely. 2024,
  # $60,000 of wages. Two earners at 30,000 each: 30,000 - 6,000 - 2,300 =
  # 21,700 per column -> 4.7% x 11,700 x 2 = 1,099.80. One earner: the other
  # column has nothing, so 60,000 - 16,600 = 43,400 -> 4.7% x 33,400 = 1,569.80
  run_case('MS', 2024,
           list(agi = 60000, filing_status = 2, age2 = 40, wages1 = 30000, wages2 = 30000, ei1 = 30000, ei2 = 30000),
           expect = list(liab_st_iit = 1099.80), label = 'MS-CP1 combined return, two earners')
  run_case('MS', 2024,
           list(agi = 60000, filing_status = 2, age2 = 40, wages1 = 60000, ei1 = 60000),
           expect = list(liab_st_iit = 1569.80), label = 'MS-CP2 combined return, one earner')
  # MS-1b: the same unit with $43,000 of wages and a $20,000 short-term
  # capital loss. Mississippi follows the federal $3,000 loss limit (Form
  # 80-105 line 40), so income is 40,000 and the tax is MS-1's 1,019.90
  run_case('MS', 2024,
           list(agi = 40000, wages1 = 43000, ei1 = 43000, kg_st = -20000),
           expect = list(st_agi = 40000, liab_st_iit = 1019.90),
           label = 'MS-1b capital loss limited to $3,000')

  # MS-2a / MS-2b: the zero bracket grew from nothing into the 3% band rather
  # than the 3% RATE being cut, which is what the phase-out actually was. The
  # same unit in TY2017 has no zero bracket and pays 3% on the first $5,000,
  # 4% on the next $5,000 and 5% above -- 1,435.00. By TY2020 the first $3,000
  # is untaxed and the bill falls to 1,345.00, with every rate unchanged.
  run_case('MS', 2017,
           list(agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(st_txbl_inc = 31700, liab_st_iit = 1435.00),
           label = 'MS-2a 2017 no zero bracket, 3/4/5% schedule')

  run_case('MS', 2020,
           list(agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(st_txbl_inc = 31700, liab_st_iit = 1345.00),
           label = 'MS-2b 2020 the zero bracket has eaten $3,000 of the 3% band')

  # MS-3: retirement income is exempt IN TOTAL -- Social Security, and
  # pensions and IRA distributions from federal, state and private systems
  # alike. 2024 single aged 70 with 20,000 of wages, 30,000 of pension and
  # 15,000 of taxable Social Security: the Mississippi base is 20,000, not
  # 65,000. Exemptions are 6,000 plus the 1,500 age amount, standard deduction
  # 2,300, so taxable income is 10,200 -- only $200 of it above the zero
  # bracket -- and tax just $9.40
  run_case('MS', 2024,
           list(agi = 65000, age1 = 70, wages1 = 20000, ei1 = 20000,
                txbl_pens_dist = 30000, txbl_ss = 15000, gross_ss = 17000),
           expect = list(st_agi = 20000, st_exempt = 7500,
                         st_txbl_inc = 10200, liab_st_iit = 9.40),
           label = 'MS-3 2024 retirement income exempt in total')

  # MS-4: exemptions do the work Mississippi's small standard deduction does
  # not. 2024 joint with two dependents and 80,000 of wages: 12,000 of
  # exemption plus 2 x 1,500 for the dependents, then a 4,600 standard
  # deduction, leaves 60,400 of joint taxable income. On the combined
  # return (2026-10-02) the couple is taxed in two columns: the 19,600 of
  # exemptions and deduction all go to the 50,000 column (the 20,000 gap
  # exceeds them), leaving 30,400 and 30,000, each with its own zero
  # bracket -> 4.7% x 20,400 + 4.7% x 20,000 = 1,898.80 (one zero bracket on
  # the joint figure would give 2,368.80)
  run_case('MS', 2024,
           list(agi = 80000, filing_status = 2, age2 = 40, wages1 = 50000,
                wages2 = 30000, ei1 = 50000, ei2 = 30000, n_dep = 2,
                dep_age1 = 6, dep_age2 = 10),
           expect = list(st_exempt = 15000, st_ded = 4600,
                         st_txbl_inc = 60400, liab_st_iit = 1898.80),
           label = 'MS-4 2024 joint exemption and dependent amounts')

  # MS-5: the enacted rate path. The MS-1 unit a year later pays 4.4% rather
  # than 4.7% -- 954.80. Rates are enacted through TY2030; the further
  # reductions HB 1 provides for from TY2031 are trigger-contingent and are
  # deliberately not encoded
  run_case('MS', 2025,
           list(agi = 40000, wages1 = 40000, ei1 = 40000),
           expect = list(liab_st_iit = 954.80),
           label = 'MS-5 2025 top rate steps to 4.4%')

  # MS-6: Mississippi has no earned income credit at all -- a verified
  # negative across all nine booklets, not an unfound one
  run_case('MS', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_eitc = 0),
           label = 'MS-6 2024 no state earned income credit')

  # MS-7a / MS-7b: the child care credit at 25% of the federal credit, which
  # did NOT exist before TY2023 -- the earlier "Business Child/Dependent Care
  # Credit" is an employer credit, and the TY2017 booklet warns in bold that
  # it is not the federal one. The same unit gets 150 in TY2024 and nothing in
  # TY2022.
  run_case('MS', 2024,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, cdctc_nonref = 600),
           expect = list(st_cdctc = 150, liab_st_iit = 1019.90 - 150),
           label = 'MS-7a 2024 child care credit at 25% of federal')

  run_case('MS', 2022,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, cdctc_nonref = 600),
           expect = list(st_cdctc = 0),
           label = 'MS-7b 2022 no child care credit existed yet')

  #--------------------------------------------------------------------------
  # Arkansas (AR1000F)
  #
  # An own-base state whose published schedule is a `rate x income - minus
  # adjustment` memo rather than a marginal ladder. It is encoded through the
  # base-amount family because two features need the discontinuities kept: a
  # genuine NOTCH at the top of the fourth bracket through TY2021, and a
  # recapture tail at the top. Arkansas grants personal CREDITS rather than
  # exemptions, so nothing but the standard deduction comes out of the base.
  #--------------------------------------------------------------------------

  # AR-1: 2024 single, wages 52,410. The standard deduction is 2,410 (indexed
  # from 2,200 since TY2022), so net taxable income is 50,000. Tax = 592.44 +
  # 3.9% x 24,300 = 1,540.14, less the $29 personal credit = 1,511.14
    # AR-ST1..ST3: filing status 4, separately on the same return (st_split.R),
  # 2019. A single $50,000 earner owes 2,041.55; a couple earning $50,000 each
  # owes twice that in two columns, 4,083.10, against more on the joint
  # schedule; a one-earner couple keeps the joint computation (the second
  # column would waste its standard deduction), 5,562.76. TAXSIM-35 gives the
  # same three figures (2026-10-01 probe)
  run_case('AR', 2019, list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(liab_st_iit = 2041.55), label = 'AR-ST1 single $50,000')
  run_case('AR', 2019,
           list(agi = 100000, filing_status = 2, age2 = 45, wages1 = 50000, wages2 = 50000, ei1 = 50000, ei2 = 50000),
           expect = list(liab_st_iit = 4083.10), label = 'AR-ST2 two earners take the split')
  run_case('AR', 2019,
           list(agi = 100000, filing_status = 2, age2 = 45, wages1 = 100000, ei1 = 100000),
           expect = list(liab_st_iit = 5562.76), label = 'AR-ST3 one earner keeps the joint computation')
  # AR-ST4: credits come off the COMBINED column tax (AR1000F line 30). 2022,
  # wages 40,000 and 3,000. Split tax 1,220.52 (4.9% x 37,730 - 628.25, and
  # nothing on the second column's 730); credits 418 (each column $29
  # personal and $150 Inflationary Relief, plus the second column's $60
  # Qualified Individuals credit). Pooled: 1,220.52 - 418 = 802.52, beating
  # the joint 898.29. Floored column by column the second column's $239
  # would be lost (1,041.52) and the joint return would win
  run_case('AR', 2022,
           list(agi = 43000, filing_status = 2, age2 = 40, wages1 = 40000, wages2 = 3000, ei1 = 40000, ei2 = 3000),
           expect = list(liab_st_iit = 802.52), label = 'AR-ST4 split columns pool their credits')

  # AR-CL1: AR-ST1's unit with $53,000 of wages and a $20,000 short-term
  # capital loss. The loss is limited to $3,000 (AR1000F line 13), so income
  # is 50,000 and the tax is AR-ST1's 2,041.55
  run_case('AR', 2019, list(agi = 50000, wages1 = 53000, ei1 = 53000, kg_st = -20000),
           expect = list(st_agi = 50000, liab_st_iit = 2041.55), label = 'AR-CL1 capital loss limited to $3,000')

  # AR-PT1: $70,000 of wages and a $20,000 S-corporation loss allowed on the
  # federal return. AR1000F line 19 takes Schedule E as reported federally, so
  # Arkansas income is 50,000 and the tax is AR-ST1's 2,041.55
  run_case('AR', 2019, list(agi = 50000, wages1 = 70000, ei1 = 70000, scorp = -20000),
           expect = list(st_agi = 50000, liab_st_iit = 2041.55), label = 'AR-PT1 pass-through loss as allowed federally')

  # AR-MI1: the same unit with $10,000 of federally exempt interest. Arkansas
  # taxes other states' bonds; the assumed out-of-state 25% (1 -
  # OWN_STATE_MUNI_SHARE) is added back, so Arkansas income is 52,500
  run_case('AR', 2019, list(agi = 50000, wages1 = 50000, ei1 = 50000, exempt_int = 10000),
           expect = list(st_agi = 52500), label = 'AR-MI1 out-of-state bond interest added back')

  # AR-CC1/CC2: TY2021 child care credit on the pre-ARPA federal credit.
  # Head of household, $60,000 of federal AGI, one child, $5,000 of
  # expenses: the pre-ARPA rate is at its 20% floor on $3,000, so 20% x 600
  # = 120 (a single earner, so the status 4 split election stays out of
  # it). Head of
  # household at $20,000: 35% less 3 points ($5,000 over $15,000 is three
  # $2,000 steps or fractions) = 32%, x $3,000 x 20% = 192
  run_case('AR', 2021,
           list(agi = 60000, filing_status = 4, wages1 = 60000, ei1 = 60000,
                n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 5000),
           expect = list(st_cdctc = 120), label = 'AR-CC1 TY2021 pre-ARPA care credit, rate floor')
  run_case('AR', 2021,
           list(agi = 20000, filing_status = 4, wages1 = 20000, ei1 = 20000,
                n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 5000),
           expect = list(st_cdctc = 192), label = 'AR-CC2 TY2021 pre-ARPA care credit, on the slide')

  # AR-CG1/CG2: 2024 single, long-term gain only. AR1000D line 7b caps the
  # gain at $10,000,000 and line 8 taxes half of it: a $12,000,000 gain gives
  # Arkansas income of 5,000,000; an $8,000,000 gain stays on the 50% tier
  run_case('AR', 2024, list(agi = 12000000, kg_lt = 12000000),
           expect = list(st_agi = 5000000), label = 'AR-CG1 gain above $10,000,000 exempt')
  run_case('AR', 2024, list(agi = 8000000, kg_lt = 8000000),
           expect = list(st_agi = 4000000), label = 'AR-CG2 gain below $10,000,000 half taxed')

  # AR-LT1..LT5: the Low Income Tax Tables (calc_st_alt_table), TY2019
  # booklet. Single: zero through $12,492; $12,901-13,000 pays $60, less the
  # $26 personal credit = 34; $15,000 is above the single table's $14,900
  # ceiling and stays on the schedule (12,800 taxable, 201.03 - 26). Head of
  # household with two dependents: $23,001-23,100 pays $316, less three $26
  # credits = 238. LT5: $13,000 of wages with $5,000 of exempt Social
  # Security fails the "total income from all sources" test
  run_case('AR', 2019, list(agi = 12400, wages1 = 12400, ei1 = 12400),
           expect = list(st_tax_pre_credit = 0, st_alt_table_used = 1), label = 'AR-LT1 zero band')
  run_case('AR', 2019, list(agi = 13000, wages1 = 13000, ei1 = 13000),
           expect = list(st_tax_pre_credit = 60, liab_st_iit = 34), label = 'AR-LT2 single in the table')
  run_case('AR', 2019, list(agi = 15000, wages1 = 15000, ei1 = 15000),
           expect = list(st_alt_table_used = 0, liab_st_iit = 175.03), label = 'AR-LT3 above the ceiling')
  run_case('AR', 2019,
           list(agi = 23050, wages1 = 23050, ei1 = 23050, filing_status = 4, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 6),
           expect = list(st_tax_pre_credit = 316, liab_st_iit = 238), label = 'AR-LT4 head of household, two dependents')
  run_case('AR', 2019, list(agi = 13000, wages1 = 13000, ei1 = 13000, gross_ss = 5000),
           expect = list(st_alt_table_used = 0), label = 'AR-LT5 exempt income counts toward the ceiling')

  # AR-SC1..SC4: stepped flat credits on net taxable income (AR1000TC lines
  # 6-7), 2022, standard deduction $2,270 single / $4,540 joint. Inflationary
  # Relief: single, taxable ~52,700 -> $150; joint, taxable ~100,460 -> $300;
  # single, wages 89,770 -> taxable 87,500, one step above $87,000 -> $140.
  # Qualified Individuals: single, wages 26,620 -> taxable 24,350, one step
  # above $24,300 -> $55, plus the $150 relief credit = $205
  run_case('AR', 2022, list(agi = 55000, wages1 = 55000, ei1 = 55000),
           expect = list(st_step_credit = 150), label = 'AR-SC1 inflationary relief single')
  run_case('AR', 2022, list(agi = 105000, filing_status = 2, age2 = 40, wages1 = 105000, ei1 = 105000),
           expect = list(st_step_credit = 300), label = 'AR-SC2 inflationary relief joint')
  run_case('AR', 2022, list(agi = 89770, wages1 = 89770, ei1 = 89770),
           expect = list(st_step_credit = 140), label = 'AR-SC3 one step above the threshold')
  run_case('AR', 2022, list(agi = 26620, wages1 = 26620, ei1 = 26620),
           expect = list(st_step_credit = 205), label = 'AR-SC4 qualified individuals + relief')

run_case('AR', 2024,
           list(agi = 52410, wages1 = 52410, ei1 = 52410),
           expect = list(st_agi = 52410, st_ded = 2410, st_txbl_inc = 50000,
                         st_exempt_credit = 29, liab_st_iit = 1511.14),
           label = 'AR-1 2024 single, indexed standard deduction')

  # AR-2a / AR-2b: the NOTCH. Through TY2021 the statute ran three whole-income
  # tables selected by income level, so crossing the boundary re-taxed the
  # entire income on a higher table. In TY2020 net taxable income of $22,899
  # owes $537.00 and $22,900 owes $717.29 -- a $180 jump on one dollar of
  # income. A smooth marginal schedule cannot express it, which is why the
  # published base amounts are encoded rather than integrated rates.
  run_case('AR', 2020,
           list(agi = 25099, wages1 = 25099, ei1 = 25099),
           expect = list(st_txbl_inc = 22899, liab_st_iit = 537.00 - 29),
           label = 'AR-2a 2020 just below the whole-income table notch')

  run_case('AR', 2020,
           list(agi = 25100, wages1 = 25100, ei1 = 25100),
           expect = list(st_txbl_inc = 22900, liab_st_iit = 717.29 - 29),
           label = 'AR-2b 2020 one dollar above it, $180 more tax')

  # AR-3: half of net long-term capital gain is excluded, while short-term
  # gain stays fully taxable. 2024 single with 40,000 of wages and 20,000 of
  # long-term gain: 10,000 comes out, so Arkansas AGI is 50,000 and taxable
  # income 47,590 -> 1,446.15, less the credit = 1,417.15
  run_case('AR', 2024,
           list(agi = 60000, wages1 = 40000, ei1 = 40000, kg_lt = 20000),
           expect = list(st_agi = 50000, st_txbl_inc = 47590,
                         liab_st_iit = 1446.15 - 29),
           label = 'AR-3 2024 fifty percent long-term capital gain exclusion')

  # AR-4: Social Security is wholly outside the base and the $6,000 retirement
  # exemption applies at ANY age on the employer-plan branch. 2024 single aged
  # 70 with 20,000 of wages, 15,000 of pension and 12,000 of taxable Social
  # Security: the base is 20,000 + 15,000 - 6,000 = 29,000, taxable income
  # 26,590, tax 627.15, less the personal AND age-65 credits (2 x 29) = 569.15,
  # less the Additional Tax Credit for Qualified Individuals (encoded
  # 2026-10-01): 26,590 is 790 over the $25,800 threshold, eight $100 steps,
  # 60 - 8 x 5 = 20 -> 549.15
  run_case('AR', 2024,
           list(agi = 47000, age1 = 70, wages1 = 20000, ei1 = 20000,
                txbl_pens_dist = 15000, txbl_ss = 12000, gross_ss = 14000),
           expect = list(st_agi = 29000, st_txbl_inc = 26590,
                         st_exempt_credit = 58, st_step_credit = 20,
                         liab_st_iit = 549.15),
           label = 'AR-4 2024 Social Security exempt, $6,000 retirement exemption')

  # AR-5: above the recapture tail the published final adjustment governs.
  # 2024 single with net taxable income of exactly 100,000: the encoded bands
  # give 3,812.60, which is precisely 3.9% x 100,000 - the published $87.40
  # final adjustment
  run_case('AR', 2024,
           list(agi = 102410, wages1 = 102410, ei1 = 102410),
           expect = list(st_txbl_inc = 100000, liab_st_iit = 3812.60 - 29),
           label = 'AR-5 2024 above the recapture tail')

  # AR-6: Arkansas has NO state earned income credit -- a verified negative
  # rather than an unfound one. The same unit that would collect a match in a
  # neighbouring state collects nothing here. (Taxable 17,590 is under the
  # $25,800 Qualified Individuals threshold, so that credit's $60 maximum
  # applies, encoded 2026-10-01.)
  run_case('AR', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_txbl_inc = 17590, st_eitc = 0, st_step_credit = 60,
                         liab_st_iit = 316.69 - 29 - 60),
           label = 'AR-6 2024 no state earned income credit')

  # AR-7: the child care credit is 20% of the federal credit, nonrefundable.
  # 2024 single, wages 40,000, federal credit 600 -> 120 of Arkansas credit on
  # top of the $29 personal credit
  run_case('AR', 2024,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, cdctc_nonref = 600, cdctc_potential = 600),
           expect = list(st_txbl_inc = 37590, st_cdctc = 120,
                         liab_st_iit = 1056.15 - 149),
           label = 'AR-7 2024 child care credit at 20% of federal')

  # AR-7b: the same 20% is refundable through the Early Childhood Program
  # Credit (payments line 43) for care at an approved facility -- assumed for
  # all qualifying care (cdctc_ref_qual_share = 1). 2019, low tax, claimed
  # federal credit 600 -> 120 refundable
  run_case('AR', 2019,
           list(agi = 8000, wages1 = 8000, ei1 = 8000, n_dep = 1, dep_age1 = 4,
                care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 120, st_credits_ref = 120),
           label = 'AR-7b early childhood program credit refundable')

  #--------------------------------------------------------------------------
  # Montana (Form 2)
  #
  # Two regimes either side of SB 399 (2021), effective TY2024, and almost
  # nothing survives the transition. Through TY2023: a seven-bracket ladder
  # whose bounds do not vary by filing status, a standard deduction that is
  # 20% of Montana AGI between an indexed floor and cap, per-exemption
  # amounts, and -- the feature that shapes everything else -- a federal
  # income tax deduction that lives INSIDE the itemized schedule, so a
  # standard-deduction taker forgoes it entirely. From TY2024: two brackets,
  # the federal standard deduction, no exemptions, a preferential capital
  # gains schedule and a single age-65 subtraction.
  #--------------------------------------------------------------------------

  # MT-1: the pre-2024 baseline. 2023 single, wages 60,000, nothing to
  # itemize. The standard deduction is 20% x 60,000 = 12,000 capped at 5,540,
  # the exemption is 2,960, so taxable income is 51,500. The ladder charges
  # 802.00 through the top of the sixth band ($21,600) and 6.75% on the
  # 29,900 above it -> 2,820.25
  run_case('MT', 2023,
           list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 60000, st_ded = 5540, st_exempt = 2960,
                         st_txbl_inc = 51500, liab_st_iit = 2820.25),
           label = 'MT-1 2023 single, capped percentage standard deduction')

  # MT-2: the federal income tax deduction, and why it has to sit inside the
  # itemized schedule. The same unit with 8,000 of federal tax, 2,000 of
  # property tax and 1,500 of charity itemizes: 3,500 of ordinary components
  # plus the federal tax deduction capped at 5,000 gives 8,500, which beats
  # the 5,540 standard deduction. Taxable income 48,540, tax 2,620.45.
  # Encoded as a free-standing deduction it would have reached the standard
  # deduction taker in MT-1 as well, which Montana never allowed
  run_case('MT', 2023,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 8000,
                salt_prop = 2000, char_item_ded_potential = 1500),
           expect = list(st_fed_tax_ded = 5000, st_ded = 8500,
                         st_txbl_inc = 48540, liab_st_iit = 2620.45),
           label = 'MT-2 2023 federal tax deduction inside the itemized schedule')

  # MT-3: the two filing-status groupings run in OPPOSITE directions, and a
  # head-of-household filer is where that shows. The federal tax deduction
  # cap groups head of household with single at 5,000, while the standard
  # deduction bounds group it with joint at 4,920/11,080. 2023 head of
  # household with one dependent, AGI 120,000, federal tax 20,000, 6,000 of
  # property tax and 4,000 of charity: itemized 15,000 beats the 11,080
  # standard deduction, exemptions are 2 x 2,960, taxable income 99,080 and
  # tax 6,031.90
  run_case('MT', 2023,
           list(agi = 120000, filing_status = 4, wages1 = 120000,
                ei1 = 120000, n_dep = 1, dep_age1 = 10, liab_bc = 20000,
                salt_prop = 6000, char_item_ded_potential = 4000),
           expect = list(st_fed_tax_ded = 5000, st_ded = 15000,
                         st_exempt = 5920, st_txbl_inc = 99080,
                         liab_st_iit = 6031.90),
           label = 'MT-3 2023 head of household takes the SINGLE federal tax cap')

  # MT-4: the partial pension exemption and its $2-for-$1 phase-out. 2023
  # single aged 66 with 44,000 of AGI including 24,000 of pension income.
  # The exemption starts at the 5,060 per-taxpayer maximum and loses two
  # dollars for every dollar of federal AGI above 42,140 -- 2 x 1,860 =
  # 3,720 -- leaving 1,340. Montana AGI 42,660, standard deduction 5,540,
  # exemptions 2,960 personal plus 2,960 for age, taxable income 31,200,
  # tax 1,450.00
  run_case('MT', 2023,
           list(agi = 44000, age1 = 66, wages1 = 20000, ei1 = 20000,
                txbl_pens_dist = 24000),
           expect = list(st_agi = 42660, st_exempt = 5920,
                         st_txbl_inc = 31200, liab_st_iit = 1450.00),
           label = 'MT-4 2023 pension exemption loses $2 per $1 of AGI')

  # MT-5: the 65-and-older interest exemption, $800 single and never
  # indexed. 2023 single aged 70 with 25,000 of wages and 5,000 of interest.
  # The assumed US-obligation share takes 750 of that interest first and the
  # Montana exemption another 800, leaving Montana AGI of 28,450; the
  # standard deduction is 5,540 and exemptions 5,920, so taxable income is
  # 16,990 and tax 525.40
  run_case('MT', 2023,
           list(agi = 30000, age1 = 70, wages1 = 25000, ei1 = 25000,
                txbl_int = 5000),
           expect = list(st_agi = 28450, st_txbl_inc = 16990,
                         liab_st_iit = 525.40),
           label = 'MT-5 2023 senior interest exemption')

  # MT-6: the standard deduction FLOOR, which is what most low-income
  # Montanans actually got. 2023 single with 10,000 of wages: 20% is 2,000,
  # below the 2,460 floor, so the floor governs. Taxable income 4,580, tax
  # 55.60
  run_case('MT', 2023,
           list(agi = 10000, wages1 = 10000, ei1 = 10000),
           expect = list(st_ded = 2460, st_txbl_inc = 4580,
                         liab_st_iit = 55.60),
           label = 'MT-6 2023 the percentage standard deduction floor binds')

  # MT-7: the 2% capital gains credit, the pre-2024 counterpart of the
  # preferential rate schedule. The MT-1 unit with 10,000 of its income as
  # long-term gain owes the same 2,820.25 and takes a 200 credit
  run_case('MT', 2023,
           list(agi = 60000, wages1 = 50000, ei1 = 50000, kg_lt = 10000),
           expect = list(st_txbl_inc = 51500, st_kg_credit = 200,
                         liab_st_iit = 2620.25),
           label = 'MT-7 2023 capital gains credit at 2%')

  # MT-8: the TY2024 regime. Federal standard deduction, no exemption, two
  # brackets. Single with 100,000 of AGI: taxable income 85,400, taxed at
  # 4.7% to 20,500 and 5.9% above -> 4,792.60
  run_case('MT', 2024,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, std_ded = 14600),
           expect = list(st_ded = 14600, st_exempt = 0,
                         st_txbl_inc = 85400, liab_st_iit = 4792.60),
           label = 'MT-8 2024 federal standard deduction, two brackets')

  # MT-9a / MT-9b: the preferential long-term capital gains schedule, which
  # HB 221 (2023) put in the capital gains credit's place. It stacks
  # federal-style: ordinary income fills the low bracket first and the gain
  # takes whatever room is left at 3.0%, with the excess at 4.1%.
  #
  # In MT-9a the ordinary income (45,400) already exceeds the 20,500
  # threshold, so no room remains and the whole 40,000 gain pays 4.1% --
  # 2,432.60 of ordinary tax plus 1,640 = 4,072.60, against the 4,792.60 the
  # same taxable income would owe as ordinary income in MT-8.
  run_case('MT', 2024,
           list(agi = 100000, wages1 = 60000, ei1 = 60000, kg_lt = 40000,
                std_ded = 14600),
           expect = list(st_txbl_inc = 85400, liab_st_iit = 4072.60),
           label = 'MT-9a 2024 long-term gain stacked above the threshold')

  # In MT-9b there is no ordinary income at all, so the first 20,500 of the
  # gain pays 3.0% and only the remaining 4,900 pays 4.1% -> 815.90
  run_case('MT', 2024,
           list(agi = 40000, wages1 = 10000, ei1 = 10000, kg_lt = 30000,
                std_ded = 14600),
           expect = list(st_txbl_inc = 25400, liab_st_iit = 815.90),
           label = 'MT-9b 2024 the gain fills the low bracket first')

  # MT-10: the age-65 subtraction that replaced the exemption, the pension
  # exemption, the interest exemption and Montana's own Social Security
  # schedule all at once. 2024 single aged 70 with 60,000 of AGI: 16,550 of
  # federal standard deduction (including the age addition) and the 5,500
  # subtraction leave 37,950, tax 1,993.05
  run_case('MT', 2024,
           list(agi = 60000, age1 = 70, wages1 = 30000, ei1 = 30000,
                txbl_pens_dist = 30000, std_ded = 16550),
           expect = list(st_exempt = 5500, st_txbl_inc = 37950,
                         liab_st_iit = 1993.05),
           label = 'MT-10 2024 the age-65 subtraction')

  # MT-11a / MT-11b: the earned income credit, refundable, which arrived in
  # TY2019 at 3% of the federal credit and tripled to 10% for TY2024 under
  # SB 121. The same 3,000 federal credit yields 90 and then 300
  run_case('MT', 2023,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_eitc = 90),
           label = 'MT-11a 2023 earned income credit at 3% of federal')

  run_case('MT', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000,
                std_ded = 14600),
           expect = list(st_eitc = 300),
           label = 'MT-11b 2024 earned income credit at 10% of federal')

  # MT-12a / MT-12b / MT-13: filing status 2a, married filing SEPARATELY ON
  # THE SAME FORM, the first per-spouse election the module actually computes
  # rather than documents. Because the pre-2024 ladder does not vary by filing
  # status, running it twice is worth real money to a two-earner couple.
  #
  # MT-12a: 2023, wages of 60,000 and 40,000. Filing jointly, the 11,080
  # deduction cap and 5,920 of exemptions leave 83,000 and a bill of 4,946.50.
  # Split, each column takes the SINGLE cap of 5,540 -- 11,080 between them,
  # the same total -- so taxable income is identical and the entire saving
  # comes from running the ladder twice: 2,820.25 + 1,470.25 = 4,290.50
  run_case('MT', 2023,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000),
           expect = list(st_txbl_inc = 83000, liab_st_iit = 4290.50),
           label = 'MT-12a 2023 status 2a splits the status-invariant ladder')

  # MT-12b: the case that needs the WHOLE pipeline rerun, not just the ladder.
  # At 30,000 and 20,000 of wages the joint deduction is 20% of 50,000 =
  # 10,000, with neither bound binding. Split, column one's 20% of 30,000
  # exceeds the single cap so it takes 5,540, while column two's 20% of
  # 20,000 is 4,000 -- so the columns share LESS deduction than the joint
  # return (9,540 against 10,000) and taxable income RISES to 34,540. The
  # split still wins on the ladder: 796.00 + 326.00 = 1,122.00 against
  # 1,644.40. A schedule-only rerun would get the deductions wrong here
  run_case('MT', 2023,
           list(agi = 50000, filing_status = 2, age2 = 40, wages1 = 30000,
                wages2 = 20000, ei1 = 30000, ei2 = 20000),
           expect = list(st_txbl_inc = 34540, liab_st_iit = 1122.00),
           label = 'MT-12b 2023 status 2a recomputes each spouse deduction')

  # MT-13: the election is a better-of, so it must also DECLINE. A one-earner
  # couple with the same 100,000 gains nothing by splitting -- the second
  # column has no income to shelter, so its deduction and exemption are
  # wasted and the pair would owe 5,520.25. The joint 4,946.50 stands
  run_case('MT', 2023,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 100000,
                ei1 = 100000),
           expect = list(st_txbl_inc = 83000, liab_st_iit = 4946.50),
           label = 'MT-13 2023 a one-earner couple declines the election')

  # MT-14 (2026-10-21): TY2024 revised Worksheet A. Joint federal itemizer,
  # itemized total 40,000 with SALT capped at 10,000 (property 8,000, state
  # income tax 6,000): line 5 = 10,000 - 8,000 = 2,000; line 8 = 40,000 -
  # 29,200 = 10,800; line 9 = 2,000; Montana itemized = 38,000
  run_case('MT', 2024,
           list(filing_status = 2, age1 = 50, age2 = 50, agi = 200000,
                wages1 = 200000, ei1 = 200000, itemizing = TRUE,
                std_ded = 29200, item_ded = 40000, item_ded_potential = 40000,
                item_ded_ex_limits_potential = 40000,
                salt_item_ded = 10000, salt_item_ded_potential = 10000,
                salt_prop = 8000, salt_inc_sales = 6000),
           expect = list(st_item_ded = 38000, st_ded = 38000),
           label = 'MT-14 TY2024 Worksheet A on the capped federal SALT')
  # MT-14b: a federal standard-deduction filer cannot itemize for Montana
  # from TY2024, however large the property tax: deduction = 29,200
  run_case('MT', 2024,
           list(filing_status = 2, age1 = 50, age2 = 50, agi = 200000,
                wages1 = 200000, ei1 = 200000, itemizing = FALSE,
                std_ded = 29200, item_ded_potential = 25000,
                item_ded_ex_limits_potential = 25000,
                salt_item_ded_potential = 10000, salt_prop = 60000,
                mort_int_item_ded_potential = 15000),
           expect = list(st_ded = 29200),
           label = 'MT-14b TY2024 federal standard deduction filers stay standard')
  # MT-14c: the production shape -- do_taxes() zeroes std_ded for itemizers
  # and keeps the amount in std_ded_potential. Line 8 must still read 29,200:
  # itemized 32,000 with capped SALT 10,000, all state income tax (line 5 =
  # 10,000); line 8 = 32,000 - 29,200 = 2,800; line 9 = 2,800; Montana
  # itemized = 29,200 (std_ded = 0 had removed the whole 10,000)
  run_case('MT', 2025,
           list(filing_status = 2, age1 = 50, age2 = 50, agi = 200000,
                wages1 = 200000, ei1 = 200000, itemizing = TRUE,
                std_ded = 0, std_ded_potential = 29200,
                item_ded = 32000, item_ded_potential = 32000,
                item_ded_ex_limits_potential = 32000,
                salt_item_ded = 10000, salt_item_ded_potential = 10000,
                salt_inc_sales = 10000),
           expect = list(st_item_ded = 29200),
           label = 'MT-14c Worksheet line 8 reads the pre-election standard deduction')

  # MT-15 (2026-12-26): HB 337. Single, AGI 100,000, federal standard deduction
  # 16,100, taxable 83,900. TY2026: 4.7% x 47,500 + 5.65% x 36,400 = 4,289.10.
  # TY2027: 4.7% x 65,000 + 5.4% x 18,900 = 4,075.60
  run_case('MT', 2026,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, std_ded = 16100),
           expect = list(st_txbl_inc = 83900, liab_st_iit = 4289.10),
           label = 'MT-15a TY2026 rates and bracket')
  run_case('MT', 2027,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, std_ded = 16100),
           expect = list(liab_st_iit = 4075.60),
           label = 'MT-15b TY2027 rates and bracket')
  # The gain threshold moves with the bracket: taxable 53,900, all long-term
  # gain -> 3.0% x 47,500 + 4.1% x 6,400 = 1,687.40
  run_case('MT', 2026,
           list(agi = 70000, wages1 = 10000, ei1 = 10000, kg_lt = 60000,
                std_ded = 16100),
           expect = list(liab_st_iit = 1687.40),
           label = 'MT-15c TY2026 capital gains threshold')
  run_case('MT', 2026,
           list(age1 = 67, agi = 50000, wages1 = 50000, ei1 = 50000,
                std_ded = 18150),
           expect = list(st_exempt = 5810),
           label = 'MT-15d TY2026 age-65 subtraction by the statutory formula')

  #--------------------------------------------------------------------------
  # Louisiana (IT-540)
  #
  # The structural feature is where the exemption comes off. Louisiana does
  # not subtract its combined personal exemption-standard deduction before
  # applying the brackets: the statute relieves it at the LOWEST brackets
  # while the bracket bounds stay anchored to unreduced income, so
  #     tax = sched(tax table income) - sched(exemption)
  # which is not sched(income - exemption) whenever more than one rate is in
  # play. Three rate regimes: 2/4/6% through TY2021 alongside an uncapped
  # federal income tax deduction, 1.85/3.50/4.25% for TY2022-24 with that
  # deduction repealed, and a flat 3% from TY2025 on a restructured
  # exemption with no dependant allowance at all.
  #--------------------------------------------------------------------------

  # LA-1: the bottom-up exemption rule, which is the whole reason this state
  # needs its own mechanic. 2024 single, wages 60,000, one exemption of
  # 4,500. Tax table income is 60,000, so tax = sched(60,000) - sched(4,500)
  # = 1,968.75 - 83.25 = 1,885.50. Subtracting the exemption first would give
  # sched(55,500) = 1,777.50, understating by 108
  run_case('LA', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 60000, st_exempt = 4500,
                         st_txbl_inc = 55500, liab_st_iit = 1885.50),
           label = 'LA-1 2024 single, exemption relieved at the bottom brackets')

  # LA-2: the uncapped federal income tax deduction, constitutionally
  # mandated until the November 2021 amendment and repealed by Act 395 from
  # TY2022. Same unit in TY2021 with 6,000 of federal tax: all 6,000 comes
  # off, tax table income is 54,000, and at the old 2/4/6% rates the tax is
  # sched(54,000) - sched(4,500) = 1,990 - 90 = 1,900
  run_case('LA', 2021,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000),
           expect = list(st_fed_tax_ded = 6000, st_ded = 6000,
                         st_txbl_inc = 49500, liab_st_iit = 1900.00),
           label = 'LA-2 2021 uncapped federal income tax deduction')

  # LA-3: the per-exemption add-on. 2024 joint with two dependants and
  # 100,000 of wages: 9,000 of base plus 1,000 for each dependant is 11,000,
  # and the joint brackets are exactly double the single ones, so tax =
  # sched(100,000) - sched(11,000) = 3,087.50 - 203.50 = 2,884.00
  run_case('LA', 2024,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, n_dep = 2,
                dep_age1 = 6, dep_age2 = 10),
           expect = list(st_exempt = 11000, st_txbl_inc = 89000,
                         liab_st_iit = 2884.00),
           label = 'LA-3 2024 joint base plus per-dependant add-ons')

  # LA-4: head of household is a hybrid, and both halves show here. It takes
  # the JOINT exemption base of 9,000 -- plus 1,000 for its dependant -- but
  # the SINGLE brackets. 2024 head of household, wages 60,000: tax =
  # sched(60,000) - sched(10,000) = 1,968.75 - 185 = 1,783.75
  run_case('LA', 2024,
           list(agi = 60000, filing_status = 4, wages1 = 60000, ei1 = 60000,
                n_dep = 1, dep_age1 = 10),
           expect = list(st_exempt = 10000, st_txbl_inc = 50000,
                         liab_st_iit = 1783.75),
           label = 'LA-4 2024 head of household: joint exemption, single brackets')

  # LA-5: the TY2025 restructure. The exemption nearly triples to 12,500 but
  # every add-on is repealed, so a single filer with two dependants gets
  # 12,500 flat -- Louisiana has no dependant allowance of any kind from
  # TY2025. At the flat 3% the tax is 3% x 47,500 = 1,425.00, and under a
  # flat rate the bottom-up rule collapses to the ordinary one
  run_case('LA', 2025,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, n_dep = 2,
                dep_age1 = 6, dep_age2 = 10),
           expect = list(st_exempt = 12500, st_txbl_inc = 47500,
                         liab_st_iit = 1425.00),
           label = 'LA-5 2025 flat 3% and no dependant allowance')

  # LA-6a / LA-6b: retirement, where Louisiana is generous twice over --
  # Social Security is 100% exempt in every year, and every taxpayer 65 or
  # older gets a per-person exclusion against pension and IRA income that
  # Act 11 doubled to 12,000 for TY2025.
  #
  # A joint couple both aged 70 with 20,000 of wages, 80,000 of pension and
  # 20,000 of taxable Social Security: in TY2024 the 20,000 of benefits and
  # 2 x 6,000 of pension come out, leaving 88,000, against an exemption of
  # 9,000 plus 2,000 for age. Tax = sched(88,000) - sched(11,000) = 2,464.00
  retiree_unit = list(agi = 120000, filing_status = 2, age1 = 70, age2 = 70,
                      wages1 = 20000, ei1 = 20000, txbl_pens_dist = 80000,
                      txbl_ss = 20000, gross_ss = 24000)
  run_case('LA', 2024, retiree_unit,
           expect = list(st_agi = 88000, st_exempt = 11000,
                         st_txbl_inc = 77000, liab_st_iit = 2464.00),
           label = 'LA-6a 2024 Social Security exempt, 6,000 per 65+ taxpayer')

  # In TY2025 the exclusion is 2 x 12,000, leaving 76,000, and the exemption
  # is a flat 25,000 with no age add-on. Tax = 3% x 51,000 = 1,530.00
  run_case('LA', 2025, retiree_unit,
           expect = list(st_agi = 76000, st_exempt = 25000,
                         st_txbl_inc = 51000, liab_st_iit = 1530.00),
           label = 'LA-6b 2025 the retirement exclusion doubles')

  # LA-7a / LA-7b: the earned income credit, refundable, which stepped from
  # 3.5% to 5% for TY2019 under Act 6 of the 2018 Second Extraordinary
  # Session. The same 3,000 federal credit yields 105 and then 150
  run_case('LA', 2018,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_eitc = 105),
           label = 'LA-7a 2018 earned income credit at 3.5% of federal')

  run_case('LA', 2019,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_eitc = 150),
           label = 'LA-7b 2019 earned income credit at 5% of federal')

  # LA-8a / LA-8b: the excess federal itemized deduction was NARROWED, not
  # repealed -- the correction that matters most about Act 395. A TY2021
  # single itemizer with 20,000 of federal itemized deductions against a
  # 12,550 federal standard deduction deducts the 7,450 excess, so tax =
  # sched(52,550) - sched(4,500) = 1,903 - 90 = 1,813.00.
  run_case('LA', 2021,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, itemizing = 1,
                item_ded = 20000, med_item_ded = 5000, std_ded = 12550),
           expect = list(st_ded = 7450, st_txbl_inc = 48050,
                         liab_st_iit = 1813.00),
           label = 'LA-8a 2021 excess over the federal standard deduction')

  # From TY2022 the base is MEDICAL AND DENTAL ONLY, so the same filer's
  # 5,000 of medical falls far short of the 12,950 federal standard
  # deduction and the deduction is nothing at all. Line 8A, the itemized
  # total, is still collected on the form but no longer enters the
  # arithmetic
  run_case('LA', 2022,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, itemizing = 1,
                item_ded = 20000, med_item_ded = 5000, std_ded = 12950),
           expect = list(st_ded = 0, st_txbl_inc = 55500,
                         liab_st_iit = 1885.50),
           label = 'LA-8b 2022 narrowed to medical and dental only')

  # LA-9: the refundable branch of the child care credit, which Louisiana
  # computes from its own worksheet rather than as a share of the federal
  # credit. 2024 single, AGI 20,000, one child, 3,000 of expenses: the AGI
  # decimal at 20,000 is .32, halved by the worksheet's own 0.50 multiplier
  # to .16, so the credit is 480
  care_unit = list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                   dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600)
  run_case('LA', 2024, care_unit,
           expect = list(st_exempt = 5500, st_txbl_inc = 14500,
                         st_cdctc = 480),
           label = 'LA-9 2024 refundable child care credit off the state worksheet')

  # LA-10: TY2021 ONLY, the decimal table collapses to a single .50 row,
  # tracking the one-year ARPA expansion of the federal credit. The same
  # unit gets .25 after the multiplier, so 750 rather than 480. Hard-coding
  # the sliding scale understates the TY2021 credit by a third
  run_case('LA', 2021, care_unit,
           expect = list(st_cdctc = 750),
           label = 'LA-10 2021 the flat .50 decimal table')

  # LA-11a / LA-11b: above 25,000 of federal AGI the same credit becomes a
  # share of the FEDERAL credit and stops being refundable -- 30% from
  # 25,001 to 35,000, then 10%. On a 600 federal credit that is 180 at an
  # AGI of 30,000.
  run_case('LA', 2024,
           list(agi = 30000, wages1 = 30000, ei1 = 30000, n_dep = 1,
                dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600),
           expect = list(st_cdctc = 180),
           label = 'LA-11a 2024 nonrefundable share of the federal credit')

  # Above 60,000 a $25 backstop applies -- the lesser of $25 or 10% of the
  # federal credit -- and in practice the $25 always binds. It is per RETURN
  # however many children there are
  run_case('LA', 2024,
           list(agi = 80000, wages1 = 80000, ei1 = 80000, n_dep = 2,
                dep_age1 = 5, dep_age2 = 8, care_exp = 6000,
                cdctc_nonref = 1200),
           expect = list(st_cdctc = 25),
           label = 'LA-11b 2024 the $25 backstop above 60,000')
  # LA-12: TY2021 federal tax deduction is Form 1040 line 22, before the
  # wholly refundable child tax credit. Federal tax 5,000 before credits,
  # 2,000 of the credit applied against it (nonref = ctc_nonref = 2,000):
  # deduction 5,000
  run_case('LA', 2021,
           list(agi = 100000, filing_status = 4, wages1 = 100000, ei1 = 100000,
                n_dep = 1, dep_age1 = 8, liab_bc = 5000, nonref = 2000,
                ctc_nonref = 2000),
           expect = list(st_fed_tax_ded = 5000),
           label = 'LA-12 2021 refundable CTC added back to the federal tax deduction')

  #--------------------------------------------------------------------------
  # Iowa (IA 1040)
  #
  # Three regimes and four bracket counts in nine years. Through TY2022 a
  # nine-bracket ladder that DOES NOT VARY BY FILING STATUS, a small indexed
  # standard deduction, and a full uncapped federal income tax deduction that
  # -- unlike every other federal-deduction state in this set -- reached
  # STANDARD-deduction filers too. What Iowa gave married couples instead of a
  # joint schedule was a combined return: two columns of one form, each
  # running the same ladder against one spouse's income. From TY2023 the base
  # is federal taxable income, the Iowa deduction and the combined return are
  # gone, and the ladder collapses to four brackets, then three, then a flat
  # 3.8%. Exemptions are CREDITS throughout, and the alternate tax caps the
  # bill for every status except single.
  #--------------------------------------------------------------------------

  # IA-1: the pre-2023 baseline. 2022 single, wages 60,000, standard
  # deduction 2,210, so taxable income is 57,790. The ladder charges
  # 2,654.24 through the top of the seventh band (52,290) and 7.44% on the
  # 5,500 above it, then the $40 personal credit comes off tax
  run_case('IA', 2022,
           list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 60000, st_ded = 2210, st_txbl_inc = 57790,
                         st_exempt_credit = 40, liab_st_iit = 3023.44),
           label = 'IA-1 2022 single, nine-bracket ladder')

  # IA-2: the federal income tax deduction, uncapped, and reaching a filer
  # who takes the STANDARD deduction -- the feature that separates Iowa from
  # Missouri, Alabama, Oregon and Montana, where it is available only to
  # itemizers or capped or both. The same unit with 6,000 of federal tax
  # deducts 2,210 plus 6,000, so taxable income is 51,790
  run_case('IA', 2022,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000),
           expect = list(st_fed_tax_ded = 6000, st_ded = 8210,
                         st_txbl_inc = 51790, liab_st_iit = 2582.99),
           label = 'IA-2 2022 uncapped federal tax deduction for a std-deduction filer')

  # IA-3: the combined return, and why a two-earner Iowa couple always used
  # it. 2022 joint, 60,000 and 40,000 of wages. Filing jointly runs the whole
  # 94,550 up one status-invariant ladder for 5,974.04; splitting into two
  # columns with a 2,210 deduction each gives 3,063.44 plus 1,747.99 =
  # 4,811.43, a saving of 1,162.61. Two $40 credits then come off
  run_case('IA', 2022,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000),
           expect = list(st_txbl_inc = 94550, st_exempt_credit = 80,
                         liab_st_iit = 4731.43),
           label = 'IA-3 2022 combined return beats joint filing')

  # IA-4: the TY2023 regime. The base is federal TAXABLE income, so the
  # federal standard deduction is embedded and Iowa allows nothing further;
  # the ladder is four brackets. Single with 100,000 of AGI and 13,850 of
  # federal standard deduction: 86,150 of Iowa taxable income, 3,985.80
  # through the 75,000 boundary plus 6% on the rest
  run_case('IA', 2023,
           list(agi = 100000, txbl_inc = 86150, wages1 = 100000,
                ei1 = 100000, std_ded = 13850),
           expect = list(st_agi = 86150, st_ded = 0, st_txbl_inc = 86150,
                         liab_st_iit = 4614.80),
           label = 'IA-4 2023 federal taxable income base, four brackets')

  # IA-5: the flat rate. SF 2442 replaced the ladder with 3.8% for TY2025 and
  # repealed bracket indexation outright
  run_case('IA', 2025,
           list(agi = 100000, txbl_inc = 85000, wages1 = 100000,
                ei1 = 100000, std_ded = 15000),
           expect = list(st_txbl_inc = 85000, liab_st_iit = 3190.00),
           label = 'IA-5 2025 flat 3.8%')

  # IA-6: the ALTERNATE TAX binding. It caps tax at the top marginal rate
  # times income above 13,500, which helps a couple just above that line
  # because the ordinary schedule's average rate there is far below the top
  # one. 2022 joint with 16,000 of wages: the regular tax on 10,550 is
  # 243.99, the ceiling is 8.53% x 2,500 = 213.25, so 30.74 of relief comes
  # off before the two 40 credits
  run_case('IA', 2022,
           list(agi = 16000, filing_status = 2, age2 = 40, wages1 = 16000,
                ei1 = 16000),
           expect = list(st_txbl_inc = 10550, st_lic = 30.7442,
                         liab_st_iit = 133.25),
           label = 'IA-6 2022 alternate tax caps a joint filer near the threshold')

  # IA-7: single filers may NOT use the alternate tax, and the encoding gets
  # there without a gate. With the single threshold left at zero the ceiling
  # becomes the alternate rate times all of income, and since that rate is
  # Iowa's own top marginal rate the ceiling always clears the tax. The same
  # 16,000 of wages filed single owes the full schedule amount
  run_case('IA', 2022,
           list(agi = 16000, wages1 = 16000, ei1 = 16000),
           expect = list(st_txbl_inc = 13790, st_lic = 0,
                         liab_st_iit = 338.13),
           label = 'IA-7 2022 the alternate tax self-nullifies for single filers')

  # IA-8 / IA-9: retirement, where HF 2317 simply removed the cap. The age
  # test is 55, not 65. A single filer aged 60 with 20,000 of wages and
  # 30,000 of pension excludes 6,000 in TY2022, leaving an Iowa base of
  # 44,000.
  run_case('IA', 2022,
           list(agi = 50000, age1 = 60, wages1 = 20000, ei1 = 20000,
                txbl_pens_dist = 30000),
           expect = list(st_agi = 44000, st_txbl_inc = 41790,
                         liab_st_iit = 1957.99),
           label = 'IA-8 2022 retirement exclusion capped at 6,000')

  # IA-8b: a joint couple where only one spouse is 55+ (IA 1040 line 21,
  # Example 2: the couple's combined exclusion of up to 12,000 is available
  # to the eligible spouse). Ages 70 / 40, 30,000 of pension: 12,000 excluded,
  # so an Iowa base of 50,000 - 12,000 = 38,000. IA-8c: both spouses eligible
  # pool to the same 12,000
  run_case('IA', 2022,
           list(agi = 50000, filing_status = 2, age1 = 70, age2 = 40,
                wages1 = 20000, ei1 = 20000, txbl_pens_dist = 30000),
           expect = list(st_agi = 38000),
           label = 'IA-8b 2022 one eligible spouse takes the joint 12,000')
  run_case('IA', 2022,
           list(agi = 50000, filing_status = 2, age1 = 70, age2 = 60,
                wages1 = 20000, ei1 = 20000, txbl_pens_dist = 30000),
           expect = list(st_agi = 38000),
           label = 'IA-8c 2022 two eligible spouses: still 12,000 in total')

  # In TY2023 the same filer excludes the whole 30,000, and does so from a
  # base that is already federal taxable income -- so an Iowa base of 6,150
  # against 36,150 of federal taxable income
  run_case('IA', 2023,
           list(agi = 50000, txbl_inc = 36150, age1 = 60, wages1 = 20000,
                ei1 = 20000, txbl_pens_dist = 30000, std_ded = 13850),
           expect = list(st_agi = 6150, st_txbl_inc = 6150,
                         liab_st_iit = 231.23),
           label = 'IA-9 2023 retirement income exempt without limit')

  # IA-10: the exemption credits, where head of household gets the DOUBLED
  # $80 personal amount, the same as a married couple. 2022 head of household
  # with two dependants: 80 plus 2 x 40 = 160 of credit, and the joint
  # standard deduction of 5,450
  run_case('IA', 2022,
           list(agi = 50000, filing_status = 4, wages1 = 50000, ei1 = 50000,
                n_dep = 2, dep_age1 = 8, dep_age2 = 12),
           expect = list(st_ded = 5450, st_txbl_inc = 44550,
                         st_exempt_credit = 160, liab_st_iit = 2010.49),
           label = 'IA-10 2022 head of household takes the doubled credit')

  # IA-11: the earned income credit, 15% of the federal credit and fully
  # refundable -- unchanged in every year 2017 through 2026, one of the
  # steadiest parameters in the fifty-state set
  run_case('IA', 2022,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_eitc = 450),
           label = 'IA-11 2022 earned income credit at 15% of federal')

  # IA-12: the child and dependent care credit, refundable, at 50% of the
  # federal credit for a filer in the 25,000-34,999 band
  run_case('IA', 2022,
           list(agi = 30000, wages1 = 30000, ei1 = 30000, n_dep = 1,
                dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600, cdctc_potential = 600),
           expect = list(st_cdctc = 300),
           label = 'IA-12 2022 care credit at 50% of federal')

  # IA-13a / IA-13b: the top tier of that credit was extended from a 45,000
  # cutoff to 90,000 by 2021 Acts ch 177, retroactively to TY2021. The same
  # filer at 50,000 of income gets nothing in TY2020 and 30% of the federal
  # credit from TY2021
  cdc_unit = list(agi = 50000, wages1 = 50000, ei1 = 50000, n_dep = 1,
                  dep_age1 = 5, care_exp = 3000, cdctc_nonref = 600,
                  cdctc_potential = 600)
  run_case('IA', 2020, cdc_unit,
           expect = list(st_cdctc = 0),
           label = 'IA-13a 2020 care credit cut off above 45,000')

  run_case('IA', 2021, cdc_unit,
           expect = list(st_cdctc = 180),
           label = 'IA-13b 2021 the cutoff moves to 90,000')

  # IA-14: the federal tax deduction is federal liability after nonrefundable
  # credits, NOT reduced by refundable credits that pay it (Expanded
  # Instructions line 31: "The $1,500 federal tax liability paid by EITC ...
  # is deductible"). 2021 head of household, federal tax 2,000 before credits,
  # EITC 2,500 and refundable CTC 3,000: the deduction stays 2,000
  run_case('IA', 2021,
           list(agi = 30000, filing_status = 4, wages1 = 30000, ei1 = 30000,
                n_dep = 1, dep_age1 = 6, liab_bc = 2000, nonref = 0,
                eitc = 2500, ctc_ref = 3000),
           expect = list(st_fed_tax_ded = 2000),
           label = 'IA-14 federal tax deduction not reduced by refundable credits')
  # IA-14b: TY2021, the fully refundable child tax credit: the part applied
  # against federal liability (ctc_nonref) is added back, so the deduction
  # is federal tax before the credit. Federal tax 5,000 before credits,
  # CTC 3,000 applied against it (nonref = 3,000): deduction 5,000
  run_case('IA', 2021,
           list(agi = 60000, filing_status = 4, wages1 = 60000, ei1 = 60000,
                n_dep = 1, dep_age1 = 6, liab_bc = 5000, nonref = 3000,
                ctc_nonref = 3000),
           expect = list(st_fed_tax_ded = 5000),
           label = 'IA-14b 2021 fully refundable CTC added back')

  # IA-15: the elderly alternate-tax test counts Social Security at the 50%
  # tier only (reportable Social Security). A constructed case shaped like
  # PolicyEngine record 51314 (2021 joint, 74 and 67, $26,196 of pensions,
  # $20,802 of benefits; here no other income, so federally taxable
  # benefits are 15,172 and AGI 41,368): provisional income 26,196 +
  # 10,401 = 36,597; reportable 0.5 x (36,597 - 32,000) = 2,298.5; test
  # income 28,494.5 <= $32,000 -> the alternate tax is zero and removes the
  # whole Iowa tax. On federal AGI it was 41,368 and the filer owed tax
  run_case('IA', 2021,
           list(agi = 41368.11, filing_status = 2, age1 = 74, age2 = 67,
                txbl_pens_dist = 26195.87, gross_ss = 20802.43,
                txbl_ss = 15172.24),
           expect = list(liab_st_iit = 0),
           label = 'IA-15 elderly test income uses reportable Social Security')
  # IA-16: single filers' tax reduction (form 41-146): tax capped at test
  # income less $24,000 at 65 or older. 2021 single aged 65, $19,000 of
  # pensions, $21,783 of benefits (none federally taxable at this income),
  # AGI 19,000: test income 19,000 < 24,000 -> no tax
  run_case('IA', 2021,
           list(agi = 19000, age1 = 65, txbl_pens_dist = 19000,
                gross_ss = 21783, txbl_ss = 0),
           expect = list(liab_st_iit = 0),
           label = 'IA-16 single filer low-income tax reduction at 65')

  #--------------------------------------------------------------------------
  # New Jersey (NJ-1040)
  #
  # The strictest own-base state in the set: enumerated categories of gross
  # income, no cross-category loss offsets, no carryovers, no standard
  # deduction. The pension exclusion is the intricate part -- a flat
  # filing-status maximum behind a hard cliff through TY2020, then a
  # three-tier step-down from TY2021, both tested on TOTAL income, which is
  # the figure before the exclusion itself.
  #--------------------------------------------------------------------------

  # NJ-1: 2024 single, wages 60,000. The only allowance is the $1,000 personal
  # exemption, so taxable income is 59,000 and tax is 5.525% x 59,000 -
  # 1,492.50 = 1,767.25 (the form's subtract-a-constant schedule and the
  # marginal ladder agree exactly)
  run_case('NJ', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000),
           expect = list(st_agi = 60000, st_exempt = 1000,
                         st_txbl_inc = 59000, liab_st_iit = 1767.25),
           label = 'NJ-1 2024 single, personal exemption only')

  # NJ-1b: losses net WITHIN a category before the category is floored.
  # Wages 60,000; long-term gains 10,000 with a 4,000 short-term loss (one
  # "net gains from disposition of property" category: 6,000); a partnership
  # with 10,000 of income and 15,000 of losses (net -5,000, floored to 0);
  # rents 8,000 less 3,000 of rental losses (5,000). Gross income 71,000.
  # Before 2026-10-01 the gross PUF fields were used and short-term losses
  # were floored apart, giving 88,000
  run_case('NJ', 2024,
           list(agi = 66000, wages1 = 60000, ei1 = 60000, kg_lt = 10000,
                kg_st = -4000, part_active = 10000, part_active_loss = 15000,
                part = -5000, rent = 8000, rent_loss = 3000, net_rent = 5000),
           expect = list(st_agi = 71000),
           label = 'NJ-1b within-category netting before the floor')

  # NJ-1b2: estate and trust income is New Jersey gross income (NK-1 total on
  # the Other line). Wages 60,000 + 15,000 of net trust income -> 75,000; it
  # is not offset by a negative other-income amount (a federal NOL)
  run_case('NJ', 2024,
           list(agi = 70000, wages1 = 60000, ei1 = 60000, net_estate = 15000,
                other_inc = -5000),
           expect = list(st_agi = 75000),
           label = 'NJ-1b2 estate and trust income, own floored class')

  # NJ-1c/1d/1e: no tax at or below the filing threshold (N.J.S.A. 54A:2-4):
  # single $9,500 and joint $19,000 owe nothing (without the floor the single
  # case would owe 1.4% x 8,500 = 119); single $12,000 is over the $10,000
  # threshold and owes 1.4% x 11,000 = 154
  run_case('NJ', 2024, list(agi = 9500, wages1 = 9500, ei1 = 9500),
           expect = list(liab_st_iit = 0), label = 'NJ-1c single under the threshold')
  run_case('NJ', 2024,
           list(agi = 19000, filing_status = 2, age2 = 40, wages1 = 19000, ei1 = 19000),
           expect = list(liab_st_iit = 0), label = 'NJ-1d joint under the threshold')
  run_case('NJ', 2024, list(agi = 12000, wages1 = 12000, ei1 = 12000),
           expect = list(liab_st_iit = 154), label = 'NJ-1e single over the threshold')

  # NJ-1f..1i: NJEITC for childless filers outside the federal age band
  # (NJ-1040 line 58). 2022: a flat 40% of the federal childless maximum,
  # 0.4 x 0.0765 x 7,320 = 224, for an 18+ filer who meets every federal test
  # but age. A federally eligible filer gets the ordinary 40% match; a young
  # filer past the federal childless phase-out gets nothing
  run_case('NJ', 2022, list(agi = 8000, age1 = 22, wages1 = 8000, ei1 = 8000),
           expect = list(st_eitc = 224), label = 'NJ-1f childless age 22')
  run_case('NJ', 2022, list(agi = 8000, age1 = 70, wages1 = 8000, ei1 = 8000),
           expect = list(st_eitc = 224), label = 'NJ-1g childless age 70 (no maximum age)')
  run_case('NJ', 2022, list(agi = 8000, age1 = 30, wages1 = 8000, ei1 = 8000, eitc = 300),
           expect = list(st_eitc = 120), label = 'NJ-1h federally eligible: 40% match')
  run_case('NJ', 2022, list(agi = 30000, age1 = 22, wages1 = 30000, ei1 = 30000),
           expect = list(st_eitc = 0), label = 'NJ-1i past the federal childless phase-out')
  # NJ-1o/1p: a separate filer with a federal credit (IRC 32(d)(2), 2021+)
  # gets no NJEITC in TY2021 (booklet bar, TY2018-21) but the 40% match from
  # TY2023 (the booklet's separated-spouse rule, i.e. the federal one)
  run_case('NJ', 2021, list(agi = 15000, filing_status = 3, wages1 = 15000, ei1 = 15000,
                            n_dep = 1, n_dep_eitc = 1, dep_age1 = 6, eitc = 1000),
           expect = list(st_eitc = 0), label = 'NJ-1o separate filer barred in TY2021')
  run_case('NJ', 2023, list(agi = 15000, filing_status = 3, wages1 = 15000, ei1 = 15000,
                            n_dep = 1, n_dep_eitc = 1, dep_age1 = 6, eitc = 1000),
           expect = list(st_eitc = 400), label = 'NJ-1p separate filer matched from TY2023')

  # NJ-1j/1k: the NJ child tax credit bars separate filers (line 65). 2024,
  # one child aged 3, taxable income under $30,000: $1,000 for a head of
  # household, nothing for a separate filer
  run_case('NJ', 2024,
           list(agi = 20000, filing_status = 3, wages1 = 20000, ei1 = 20000, n_dep = 1, dep_age1 = 3),
           expect = list(st_ctc = 0), label = 'NJ-1j CTC separate filer barred')
  run_case('NJ', 2024,
           list(agi = 20000, filing_status = 4, wages1 = 20000, ei1 = 20000, n_dep = 1, dep_age1 = 3),
           expect = list(st_ctc = 1000), label = 'NJ-1k CTC head of household')
  # The amounts are a quarter higher for TY2026-2028 (P.L. 2026 c. 26)
  run_case('NJ', 2026,
           list(agi = 20000, filing_status = 4, wages1 = 20000, ei1 = 20000, n_dep = 1, dep_age1 = 3),
           expect = list(st_ctc = 1250), label = 'NJ-1q CTC 2026 amount')
  run_case('NJ', 2029,
           list(agi = 20000, filing_status = 4, wages1 = 20000, ei1 = 20000, n_dep = 1, dep_age1 = 3),
           expect = list(st_ctc = 1000), label = 'NJ-1r CTC 2029 amount')

  # NJ-1l/1m/1n: the care credit, a stepped share of the FEDERAL credit on NJ
  # taxable income (Worksheet J). 2019, one child aged 4, AGI 26,000: taxable
  # 26,000 - 1,000 - 1,500 = 23,500 (40% band), federal credit 600 -> 240.
  # 2019, taxable under 20,000 (50%), federal credit 1,050 -> 525, capped at
  # $500 for one qualifying person. 2022 (cap removed), taxable ~69,500 (30%),
  # federal credit 1,000 -> 300
  run_case('NJ', 2019,
           list(agi = 26000, filing_status = 4, wages1 = 26000, ei1 = 26000,
                n_dep = 1, dep_age1 = 4, cdctc_nonref = 600),
           expect = list(st_cdctc = 240), label = 'NJ-1l care credit 40% band')
  run_case('NJ', 2019,
           list(agi = 19000, filing_status = 4, wages1 = 19000, ei1 = 19000,
                n_dep = 1, dep_age1 = 4, cdctc_nonref = 1050),
           expect = list(st_cdctc = 500), label = 'NJ-1m care credit $500 cap (TY2018-20)')
  run_case('NJ', 2022,
           list(agi = 72000, filing_status = 4, wages1 = 72000, ei1 = 72000,
                n_dep = 1, dep_age1 = 4, cdctc_nonref = 1000),
           expect = list(st_cdctc = 300), label = 'NJ-1n care credit 30% band, no cap')

  # NJ-2: the property tax deduction, which for a homeowner is the property
  # tax actually paid. Same unit with 8,000 of property tax: taxable income
  # 51,000, tax 1,325.25
  run_case('NJ', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, salt_prop = 8000),
           expect = list(st_ded = 8000, st_txbl_inc = 51000,
                         liab_st_iit = 1325.25),
           label = 'NJ-2 2024 property tax deduction')

  # NJ-3a / NJ-3b: the deduction cap, and the fact that it ROSE from $10,000
  # to $15,000 for TY2018. With 20,000 of property tax the cap binds in both
  # years, so the same unit deducts 15,000 in 2024 and only 10,000 in 2017.
  run_case('NJ', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, salt_prop = 20000),
           expect = list(st_ded = 15000, st_txbl_inc = 44000,
                         liab_st_iit = 938.50),
           label = 'NJ-3a 2024 property tax deduction capped at 15,000')

  run_case('NJ', 2017,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, salt_prop = 20000),
           expect = list(st_ded = 10000, st_txbl_inc = 49000,
                         liab_st_iit = 1214.75),
           label = 'NJ-3b 2017 the cap was 10,000')

  # NJ-4: the pension exclusion inside the eligibility band. 2020 single aged
  # 65 with 60,000 of wages and 30,000 of pension income: total income is
  # 90,000, under the $100,000 limit, so the whole 30,000 is excluded (the
  # single maximum that year is 75,000). Exemptions are 1,000 personal plus
  # 1,000 for age 65, so taxable income is 58,000 and tax 1,712.00
  run_case('NJ', 2020,
           list(agi = 90000, age1 = 65, wages1 = 60000, ei1 = 60000,
                txbl_pens_dist = 30000),
           expect = list(st_agi = 60000, st_exempt = 2000,
                         st_txbl_inc = 58000, liab_st_iit = 1712.00),
           label = 'NJ-4 2020 pension exclusion within the band')

  # NJ-5a / NJ-5b: the same filer with 20,000 more of wages, either side of
  # the TY2021 restructure. Under TY2020 law total income of 110,000 breaks
  # the $100,000 cliff and the ENTIRE exclusion is lost. Under TY2021 law the
  # cliff has moved to $150,000 and the $100,001-$125,000 tier allows 37.5% of
  # pension income for a single filer -- 11,250 -- so the base falls to
  # 98,750 and tax from 4,753.35 to 4,036.73.
  run_case('NJ', 2020,
           list(agi = 110000, age1 = 65, wages1 = 80000, ei1 = 80000,
                txbl_pens_dist = 30000),
           expect = list(st_agi = 110000, st_txbl_inc = 108000,
                         liab_st_iit = 4753.35),
           label = 'NJ-5a 2020 the $100,000 cliff wipes out the exclusion')

  run_case('NJ', 2021,
           list(agi = 110000, age1 = 65, wages1 = 80000, ei1 = 80000,
                txbl_pens_dist = 30000),
           expect = list(st_agi = 98750, st_txbl_inc = 96750,
                         liab_st_iit = 4036.73),
           label = 'NJ-5b 2021 the tier allows 37.5% of pension income')

  # NJ-6: no cross-category loss offset. 2024 single with 50,000 of wages and
  # a 20,000 business loss: the business category floors at zero rather than
  # reducing wages, so the base stays 50,000 and taxable income is 49,000.
  # A state without the category rule would tax 29,000
  run_case('NJ', 2024,
           list(agi = 30000, wages1 = 50000, ei1 = 50000, sole_prop = -20000),
           expect = list(st_agi = 50000, st_txbl_inc = 49000,
                         liab_st_iit = 1214.75),
           label = 'NJ-6 2024 a business loss cannot offset wages')

  # NJ-6b: business, partnership and S-corporation income are SEPARATE
  # categories (Schedule NJ-BUS-1 Parts I-III, each "If loss, make no
  # entry"). 50,000 of sole-proprietorship profit and a 30,000 partnership
  # loss: the base is 50,000, not 20,000
  run_case('NJ', 2024,
           list(agi = 20000, sole_prop = 50000, part = -30000),
           expect = list(st_agi = 50000),
           label = 'NJ-6b 2024 a partnership loss cannot offset business profit')

  # NJ-7: the Child Tax Credit, refundable and tiered on New Jersey TAXABLE
  # income. 2024 joint, wages 45,000, two children aged 3 and 7 -- only the
  # three-year-old qualifies, since the credit reaches children aged 5 and
  # under. Exemptions are 2 x 1,000 plus 2 x 1,500 = 5,000, so taxable income
  # is 40,000, which sits in the "over $30,000, not over $40,000" tier at
  # $800 per child
  run_case('NJ', 2024,
           list(agi = 45000, filing_status = 2, age2 = 40, wages1 = 45000,
                ei1 = 45000, n_dep = 2, dep_age1 = 3, dep_age2 = 7),
           expect = list(st_exempt = 5000, st_txbl_inc = 40000,
                         st_ctc = 800, liab_st_iit = 630.00 - 800),
           label = 'NJ-7 2024 Child Tax Credit tier on taxable income')

  # NJ-7b: the UNCLAIMED-exclusion component (line 28b Part I), whose ceiling
  # runs on the same tier bands but against TOTAL income rather than pension
  # income. 2024 joint, both aged 65, with 114,000 of interest and 6,000 of
  # pension and no earned income at all. Total income 120,000 sits in the
  # $100,001-$125,000 tier, so the pension exclusion itself is only 50% x
  # 6,000 = 3,000 -- but the unclaimed ceiling is 50% x 120,000 = 60,000, so
  # a further 57,000 comes out and the base falls to 60,000, not 117,000.
  # This is Tax Topic Bulletin GIT-1 & 2's own worked example in miniature;
  # reusing one ceiling for both would silently zero the component. Exemptions
  # are 2 x 1,000 plus 2 x 1,000 for age, so taxable income is 56,000 and tax
  # 2.45% x 56,000 - 420 = 952.00
  run_case('NJ', 2024,
           list(agi = 120000, filing_status = 2, age1 = 65, age2 = 65,
                txbl_int = 114000, txbl_pens_dist = 6000),
           expect = list(st_agi = 60000, st_exempt = 4000,
                         st_txbl_inc = 56000, liab_st_iit = 952.00),
           label = 'NJ-7b 2024 unclaimed exclusion runs on TOTAL income')

  # NJ-7c: the same unit with 4,000 of wages breaks the $3,000 earned-income
  # cliff, so ONLY the 3,000 pension exclusion survives. Total income is
  # 124,000 (still inside the same tier), the base is 121,000, exemptions
  # 4,000 and taxable income 117,000 -> 5.525% x 117,000 - 2,775 = 3,689.25
  run_case('NJ', 2024,
           list(agi = 124000, filing_status = 2, age1 = 65, age2 = 65,
                txbl_int = 114000, txbl_pens_dist = 6000, wages1 = 4000,
                ei1 = 4000),
           expect = list(st_agi = 121000, st_txbl_inc = 117000,
                         liab_st_iit = 3689.25),
           label = 'NJ-7c 2024 the $3,000 earned-income cliff kills it')

  # NJ-8: the earned income credit at 40% of the federal credit (it stepped
  # 35% / 37% / 39% / 40% over TY2017-TY2020), refundable. 2024 single, wages
  # 20,000, federal credit 3,000 -> 1,200 against 266 of tax
  run_case('NJ', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, eitc = 3000),
           expect = list(st_txbl_inc = 19000, st_eitc = 1200,
                         liab_st_iit = 266.00 - 1200),
           label = 'NJ-8 2024 earned income credit at 40%')

  #--------------------------------------------------------------------------
  # Massachusetts (Form 1)
  #
  # A SCHEDULAR own-base state. Over this window the classes collapse to two
  # rates: the headline rate covers Part B, Part A interest and dividends, and
  # Part C long-term gains alike, while Part A SHORT-TERM gains carry their
  # own (12% to TY2022, 8.5% from TY2023). No standard deduction and no
  # itemized deduction -- just the payroll-contribution deduction and the
  # exemptions. Cases supply liab_pr_ee for the payroll deduction.
  #--------------------------------------------------------------------------

  # MA-1: 2024 single, wages 60,000 with 4,590 of employee payroll tax. The
  # payroll deduction is capped at 2,000, the personal exemption is 4,400, so
  # taxable income is 53,600 and tax is 5% x 53,600 = 2,680
  run_case('MA', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_pr_ee = 4590),
           expect = list(st_agi = 60000, st_ded = 2000, st_exempt = 4400,
                         st_txbl_inc = 53600, liab_st_iit = 2680.00),
           label = 'MA-1 2024 single, payroll deduction at its cap')

  # MA-2: the same unit on the TY2017 rate of 5.1% -> 2,733.60. The rate path
  # is 5.1% (2017-2018), 5.05% (2019), 5.0% (2020 onward)
  run_case('MA', 2017,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_pr_ee = 4590),
           expect = list(liab_st_iit = 2733.60),
           label = 'MA-2 2017 headline rate of 5.1%')

  # MA-3a / MA-3b: short-term capital gains are a separate class at their own
  # rate, and they are NOT reduced by deductions or exemptions. 2022 single,
  # wages 50,000 plus 10,000 of short-term gains: taxable Part B income is
  # 43,600, so tax = 5% x 43,600 + 12% x 10,000 = 2,180 + 1,200 = 3,380. The
  # same unit in 2023 pays 8.5% on the gains instead: 2,180 + 850 = 3,030
  run_case('MA', 2022,
           list(agi = 60000, wages1 = 50000, ei1 = 50000, kg_st = 10000,
                liab_pr_ee = 3825),
           expect = list(st_agi = 50000, st_txbl_inc = 43600,
                         liab_st_iit = 3380.00),
           label = 'MA-3a 2022 short-term gains at 12%')

  run_case('MA', 2023,
           list(agi = 60000, wages1 = 50000, ei1 = 50000, kg_st = 10000,
                liab_pr_ee = 3825),
           expect = list(liab_st_iit = 3030.00),
           label = 'MA-3b 2023 short-term gains at 8.5%')

  # MA-4: No Tax Status. 2024 single with Massachusetts income of 7,500, at or
  # below the $8,000 threshold, owes nothing at all -- the limited income
  # credit machinery removes the whole tax because the 10% cap on the excess
  # over the threshold is zero
  run_case('MA', 2024,
           list(agi = 7500, wages1 = 7500, ei1 = 7500, liab_pr_ee = 574),
           expect = list(st_lic = 126.30, liab_st_iit = 0),
           label = 'MA-4 2024 No Tax Status below $8,000')

  # MA-5: the Limited Income Credit binding. 2024 single with 10,000 of
  # interest income (no earned income, so no payroll deduction): taxable
  # income is 5,600 and tax 280, but the credit caps liability at 10% of the
  # 2,000 excess over the $8,000 threshold, so the credit is 80 and the filer
  # pays exactly 200
  run_case('MA', 2024,
           list(agi = 10000, txbl_int = 10000),
           expect = list(st_txbl_inc = 5600, st_lic = 80.00,
                         liab_st_iit = 200.00),
           label = 'MA-5 2024 Limited Income Credit caps tax at 10% of excess')

  # MA-6: exemptions and the Child and Family Tax Credit. 2024 joint, wages
  # 50,000 + 40,000, two dependents aged 4 and 8. Each spouse's payroll
  # deduction caps at 2,000 (4,000 total); exemptions are 8,800 + 2 x 1,000 =
  # 10,800; taxable income 75,200 and tax 3,760. The credit pays $440 per
  # dependent under 13 = 880, refundable, leaving 2,880
  run_case('MA', 2024,
           list(agi = 90000, filing_status = 2, age2 = 40, wages1 = 50000,
                wages2 = 40000, ei1 = 50000, ei2 = 40000, liab_pr_ee = 6885,
                n_dep = 2, dep_age1 = 4, dep_age2 = 8),
           expect = list(st_ded = 4000, st_exempt = 10800,
                         st_txbl_inc = 75200, st_ctc = 880,
                         liab_st_iit = 2880.00),
           label = 'MA-6 2024 exemptions and the Child and Family Tax Credit')

  # MA-7: the 4% surtax, TY2024, whose $1,053,750 threshold is the same for
  # every filing status -- there is no doubling for joint filers. Joint wages
  # of 1,200,000 with 30,000 of payroll tax: taxable income 1,189,200, so tax
  # is 5% x 1,189,200 = 59,460 plus 4% x 135,450 = 5,418, i.e. 64,878
  run_case('MA', 2024,
           list(agi = 1200000, filing_status = 2, age2 = 40, wages1 = 1200000,
                ei1 = 1200000, liab_pr_ee = 30000),
           expect = list(st_txbl_inc = 1189200, liab_st_iit = 64878.00),
           label = 'MA-7 2024 surtax threshold does not double for joint filers')

  # MA-8: Social Security is wholly outside the Massachusetts base while
  # long-term gains sit inside it at the headline rate. 2024 single aged 70
  # with 40,000 of wages, 20,000 of taxable Social Security and 15,000 of
  # long-term gains: the base is 55,000, not 75,000. Exemptions are 4,400 plus
  # the $700 age-65 amount, taxable income 47,900, tax 2,395
  run_case('MA', 2024,
           list(agi = 75000, age1 = 70, wages1 = 40000, ei1 = 40000,
                txbl_ss = 20000, gross_ss = 23000, kg_lt = 15000,
                liab_pr_ee = 3060),
           expect = list(st_agi = 55000, st_exempt = 5100,
                         st_txbl_inc = 47900, liab_st_iit = 2395.00),
           label = 'MA-8 2024 Social Security excluded, long-term gains included')

  # MA-9: the earned income credit at 40% of the federal credit (2017-2018
  # were 23%, 2019-2022 30%), refundable, alongside the Child and Family Tax
  # Credit. 2024 single, wages 20,000, one dependent aged 5, federal earned
  # income credit 3,000: Massachusetts pays 1,200 of earned income credit and
  # 440 of family credit against 653.50 of tax
  run_case('MA', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, liab_pr_ee = 1530,
                n_dep = 1, dep_age1 = 5, eitc = 3000),
           expect = list(st_txbl_inc = 13070, st_eitc = 1200, st_ctc = 440),
           label = 'MA-9 2024 earned income credit at 40% and the family credit')

  # MA-10: the TY2017-2020 household-member deduction (Form 1 line 13), the
  # branch that needs no expenditure at all. 2018 single, wages 50,000 with
  # 3,825 of employee payroll tax and one dependent aged 5: deductions are the
  # 2,000 payroll cap plus 3,600 for the one under-12 member, exemptions are
  # 4,400 plus 1,000 for the dependent, so taxable income is 50,000 - 5,600 -
  # 5,400 = 39,000 and tax is 5.1% x 39,000 = 1,989
  run_case('MA', 2018,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, liab_pr_ee = 3825,
                n_dep = 1, dep_age1 = 5),
           expect = list(st_ded = 5600, st_exempt = 5400,
                         st_txbl_inc = 39000, liab_st_iit = 1989.00),
           label = 'MA-10 2018 household-member deduction of $3,600')

  # MA-11: line 12 beats line 13, and the count cap binds at two. 2019 joint,
  # wages 60,000 and 40,000, 7,650 of employee payroll tax, two dependents
  # aged 4 and 8 and 12,000 of care expenses. Line 12 allows 2 x 4,800 =
  # 9,600 (under the 40,000 lesser-earner limit and under the 12,000 spent),
  # line 13 would allow only 2 x 3,600 = 7,200, so the larger 9,600 is taken.
  # The payroll deduction reaches its 2,000 cap on each spouse's share of the
  # 7,650, so deductions are 4,000 + 9,600 = 13,600, exemptions 8,800 + 2,000,
  # taxable income 75,600 and tax 5.05% x 75,600 = 3,817.80
  run_case('MA', 2019,
           list(agi = 100000, filing_status = 2, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, liab_pr_ee = 7650,
                n_dep = 2, dep_age1 = 4, dep_age2 = 8, care_exp = 12000),
           expect = list(st_ded = 13600, st_exempt = 10800,
                         st_txbl_inc = 75600, liab_st_iit = 3817.80),
           label = 'MA-11 2019 care-expense branch taken over the flat one')

  # MA-12: both branches are barred to married filing separately ("Only if
  # single, head of household or married filing jointly"). The same dependent
  # and expenses as MA-11 buy nothing, leaving the 2,000 payroll deduction
  run_case('MA', 2019,
           list(agi = 50000, filing_status = 3, wages1 = 50000, ei1 = 50000,
                liab_pr_ee = 3825, n_dep = 1, dep_age1 = 5, care_exp = 5000),
           expect = list(st_ded = 2000),
           label = 'MA-12 2019 care deductions barred to married filing separately')

  # MA-13: the regime ends after TY2020 -- from TY2021 both lines are gone
  # from Form 1, replaced by small refundable credits and then by the Child
  # and Family Tax Credit. The same unit as MA-10 keeps only the payroll cap
  run_case('MA', 2021,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, liab_pr_ee = 3825,
                n_dep = 1, dep_age1 = 5, care_exp = 5000),
           expect = list(st_ded = 2000),
           label = 'MA-13 2021 care deductions no longer exist')

  # MA-14..MA-18 (2026-10-13): TY2021-22 Dependent Care Tax Credit (line 45)
  # and Household Dependent Tax Credit (line 46), refundable, exclusive per
  # return. MA-14: HoH, one child aged 5, $1,000 expenses, earned income
  # 30,000 -> DCTC min(1000, 240, 30000) = 240 beats HDTC 180. MA-15: no
  # expenses -> HDTC 180. MA-16: two children (5, 8), $5,000 expenses ->
  # 480. MA-17: married filing separately barred. MA-18: a 70-year-old
  # dependent counts for the HDTC; gone in 2023.
  run_case('MA', 2021, list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 1000),
           expect = list(st_care_credit = 240),
           label = 'MA-14 2021 dependent care credit, one child')
  run_case('MA', 2021, list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 0),
           expect = list(st_care_credit = 180),
           label = 'MA-15 2021 household dependent credit without expenses')
  run_case('MA', 2022, list(filing_status = 2, age2 = 38, agi = 80000, wages1 = 50000, wages2 = 30000,
                            ei1 = 50000, ei2 = 30000, n_dep = 2, n_dep_ctc = 2,
                            dep_age1 = 5, dep_age2 = 8, care_exp = 5000),
           expect = list(st_care_credit = 480),
           label = 'MA-16 2022 dependent care credit, two children')
  run_case('MA', 2021, list(filing_status = 3, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 1000),
           expect = list(st_care_credit = 0),
           label = 'MA-17 2021 care credits barred to married filing separately')
  run_case('MA', 2022, list(agi = 30000, wages1 = 30000, ei1 = 30000, n_dep = 1, dep_age1 = 70),
           expect = list(st_care_credit = 180),
           label = 'MA-18 2022 household dependent credit for a dependent aged 65+')
  run_case('MA', 2023, list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 5, care_exp = 1000),
           expect = list(st_care_credit = 0),
           label = 'MA-19 2023 care credits replaced by the CFTC')
  # MA-20 (2026-10-24): a disabled dependent who also qualifies by age is
  # counted once. One disabled child aged 8, $5,000 expenses -> DCTC 240,
  # not 2 x 240. MA-20b: the disabled dependent is a second, adult
  # dependent who qualifies by no age test -> 2 x 240 = 480
  run_case('MA', 2021, list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, n_dep_ctc = 1, dep_age1 = 8, dep_disabled_n = 1L,
                            care_exp = 5000),
           expect = list(st_care_credit = 240),
           label = 'MA-20 disabled child counted once')
  run_case('MA', 2021, list(filing_status = 4, agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 2, n_dep_ctc = 1, dep_age1 = 8, dep_age2 = 30,
                            dep_disabled_n = 1L, care_exp = 5000),
           expect = list(st_care_credit = 480),
           label = 'MA-20b disabled adult dependent adds a qualifying individual')
  # MA-20 (2026-10-21): the Child and Family Tax Credit also reaches a
  # dependent aged 65 or over -- TY2024 single with a dependent aged 80: 440.
  # Separate filers are barred: a separate filer with a child of 5 gets 0
  run_case('MA', 2024,
           list(agi = 45000, wages1 = 45000, ei1 = 45000, filing_status = 4,
                n_dep = 1, dep_age1 = 80),
           expect = list(st_ctc = 440),
           label = 'MA-20a CFTC for a dependent aged 65 or over')
  run_case('MA', 2024,
           list(agi = 45000, wages1 = 45000, ei1 = 45000, filing_status = 3,
                n_dep = 1, dep_age1 = 5),
           expect = list(st_ctc = 0),
           label = 'MA-20b CFTC barred to separate filers')
  # MA-21 (2026-10-21): the Limited Income Credit band ends at 1.75 x the No
  # Tax Status threshold even when short-term gains taxed at 8.5% outside the
  # state AGI measure push tax above 10% of that measure. TY2023 single,
  # $30,000 wages and $400,000 of short-term gain: no credit
  run_case('MA', 2023,
           list(agi = 430000, wages1 = 30000, ei1 = 30000, kg_st = 400000),
           expect = list(st_lic = 0),
           label = 'MA-21 no Limited Income Credit above the band')
  # MA-22: the 4% surtax base includes Part A short-term gains. TY2024
  # single, $500,000 wages and $700,000 of short-term gain: base about
  # 500,000 - 4,400 + 700,000 = 1,195,600, over the $1,053,750 threshold by
  # 141,850 -> 5,674 (tolerance covers the small Part B deduction)
  run_case('MA', 2024,
           list(agi = 1200000, wages1 = 500000, ei1 = 500000, kg_st = 700000),
           expect = list(st_taxable_income_surtax = 5674), tol = 100,
           label = 'MA-22 surtax base includes short-term gains')
  # MA-23 (2026-10-21): Schedule B netting. TY2023 single, $60,000 wages,
  # $1,000 interest, $10,000 short-term loss, $50,000 long-term gain:
  # line 20 uses $1,000 against interest (the smaller of interest and the
  # loss, max $2,000); the other $9,000 offsets long-term gain (line 22), so
  # the base is 60,000 + 1,000 - 1,000 + 41,000 = 101,000, nothing at the
  # short-term rate
  run_case('MA', 2023,
           list(agi = 98000, wages1 = 60000, ei1 = 60000, txbl_int = 1000,
                kg_st = -10000, kg_lt = 50000),
           expect = list(st_agi = 101000, st_st_gains = 0),
           label = 'MA-23a short-term loss against interest, then long-term gain')
  # MA-23b: a $30,000 long-term loss against $20,000 of short-term gain
  # (line 25) leaves no short-term gain to tax; the $10,000 left reduces
  # interest of $5,000 to 3,000 (line 32, $2,000 cap)
  run_case('MA', 2023,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, txbl_int = 5000,
                kg_st = 20000, kg_lt = -30000),
           expect = list(st_agi = 63000, st_st_gains = 0),
           label = 'MA-23b long-term loss against short-term gain, then interest')
  # MA-24 (2026-10-21): Schedule Y 9c charitable deduction from TY2023, for
  # federal non-itemizers too: $5,000 of federal charitable deduction comes
  # off; none in TY2022
  run_case('MA', 2023,
           list(agi = 80000, wages1 = 80000, ei1 = 80000, itemizing = FALSE,
                char_item_ded_potential = 5000),
           expect = list(st_ded = 5000),
           label = 'MA-24a charitable deduction from TY2023')
  run_case('MA', 2022,
           list(agi = 80000, wages1 = 80000, ei1 = 80000, itemizing = FALSE,
                char_item_ded_potential = 5000),
           expect = list(st_ded = 0),
           label = 'MA-24b no charitable deduction in TY2022')
  # MA-25 (2026-10-21): a Part B loss cannot reach Part C gains. TY2025
  # single, $50,000 business loss and $60,000 long-term gain: the base is the
  # whole $60,000 (the ordinary class floors at zero), not $10,000
  run_case('MA', 2025,
           list(agi = 10000, sole_prop = -50000, kg_lt = 60000),
           expect = list(st_agi = 60000),
           label = 'MA-25 ordinary-class loss does not offset long-term gain')
  # MA-26 (2026-10-21): Schedule Y line 10 takes the federal student loan
  # interest deduction. TY2019 single, $40,000 wages and $2,000 of it: base
  # 38,000
  run_case('MA', 2019,
           list(agi = 38000, wages1 = 40000, ei1 = 40000, sl_int_ded = 2000),
           expect = list(st_agi = 38000),
           label = 'MA-26 Schedule Y student loan interest')

  #--------------------------------------------------------------------------
  # Oregon (Form OR-40)
  #
  # The federal tax liability subtraction sits at line 10 among Oregon's
  # subtractions rather than its deductions, but it reaches taxable income by
  # the same route and is carried by the shared fed_tax_ded component, so
  # these cases read it out of st_fed_tax_ded. Oregon's ceiling is a dollar
  # cap cut in five steps by federal AGI, and the federal earned income
  # credit is the one refundable credit that does NOT reduce it.
  #--------------------------------------------------------------------------

  # OR-1: 2024 single, wages 60,000, federal tax after nonrefundable credits
  # 6,000. AGI is under $125,000 so the full $8,250 cap applies and the whole
  # 6,000 is subtracted. TI = 60,000 - 6,000 - 2,745 = 51,255. Tax = 4.75% x
  # 4,300 + 6.75% x 6,450 + 8.75% x 40,505 = 204.25 + 435.38 + 3,544.19 =
  # 4,183.81, less the $249 exemption credit = 3,934.81
  run_case('OR', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000),
           expect = list(st_agi = 60000, st_fed_tax_ded = 6000,
                         st_std_ded = 2745, st_txbl_inc = 51255,
                         st_exempt_credit = 249, liab_st_iit = 3934.81),
           label = 'OR-1 2024 single, full federal tax subtraction')
  # OR-12 (2026-10-13): other states' bond interest addition (ORS 316.680(2)(a))
  # at the 25% out-of-state convention: exempt_int 4,000 -> +1,000 ->
  # st_agi 61,000; TI 52,255 -> 4,271.31 - 249 = 4,022.31
  run_case('OR', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000,
                exempt_int = 4000),
           expect = list(st_additions = 1000, st_agi = 61000, liab_st_iit = 4022.31),
           label = 'OR-12 other states bond interest added')
  # OR-11a..c: retirement income credit (ORS 316.157), 9% of the lesser of
  # the eligible spouses' pension income and the base less gross SS less
  # household income over the threshold. 11a: single 70, pension 12,000, SS
  # 6,000 -> base 7,500 - 6,000 = 1,500 -> credit 135; tax 457.71 - 249 -
  # 135 = 73.71. 11b: household income 30,000 -> excess 15,000 wipes the
  # base -> 0; tax 1,891.31 - 249 = 1,642.31. 11c: joint 64/58, pension
  # 16,000 (half eligible), SS 2,000 -> credit 9% x 8,000 = 720, more than
  # the 39.09 of tax left after exemption credits -> 0 (nonrefundable)
  run_case('OR', 2024,
           list(age1 = 70, agi = 12000, txbl_pens_dist = 12000, gross_ss = 6000,
                txbl_ss = 0, liab_bc = 0),
           expect = list(st_retire_credit = 135, liab_st_iit = 73.71),
           label = 'OR-11a retirement income credit, SS reduces the base')
  run_case('OR', 2024,
           list(age1 = 65, wages1 = 10000, ei1 = 10000, agi = 30000,
                txbl_pens_dist = 20000, liab_bc = 1000),
           expect = list(st_retire_credit = 0, liab_st_iit = 1642.31),
           label = 'OR-11b retirement income credit killed by household income')
  run_case('OR', 2024,
           list(filing_status = 2, age1 = 64, age2 = 58, agi = 16000,
                txbl_pens_dist = 16000, gross_ss = 2000, txbl_ss = 0, liab_bc = 0),
           expect = list(st_retire_credit = 720, liab_st_iit = 0),
           label = 'OR-11c retirement income credit, one eligible spouse, nonrefundable')

  # OR-2: the AGI-banded CAP. Same year, AGI 132,000 lands in the third band
  # ($130,000-$135,000), where the allowance is $4,950 rather than $8,250 --
  # so only 4,950 of a 25,000 federal liability is subtracted. TI = 132,000 -
  # 4,950 - 2,745 = 124,305, tax = 639.63 + 8.75% x 113,555 = 10,575.69, and
  # the exemption credit is gone (AGI over $100,000)
  run_case('OR', 2024,
           list(agi = 132000, wages1 = 132000, ei1 = 132000, liab_bc = 25000),
           expect = list(st_fed_tax_ded = 4950, st_exempt_credit = 0,
                         liab_st_iit = 10575.69),
           label = 'OR-2 2024 federal subtraction cut by the third AGI band')

  # OR-3a / OR-3b: the exemption credit is a HARD CLIFF, not a taper. At
  # exactly $100,000 of federal AGI a single filer keeps the whole $249; one
  # dollar more and it is zero. The tax base moves by a dollar, the credit by
  # $249.
  run_case('OR', 2024,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, liab_bc = 15000),
           expect = list(st_fed_tax_ded = 8250, st_exempt_credit = 249,
                         liab_st_iit = 7237.94),
           label = 'OR-3a 2024 exemption credit at the AGI cliff')

  run_case('OR', 2024,
           list(agi = 100001, wages1 = 100001, ei1 = 100001, liab_bc = 15000),
           expect = list(st_exempt_credit = 0, liab_st_iit = 7487.03),
           label = 'OR-3b 2024 one dollar past the cliff')

  # OR-4: the earned income credit pays a HIGHER rate where a dependent is
  # under 3 -- 12% rather than 9% -- and the Oregon Kids Credit pays $1,000
  # per dependent under 6 below the phase-out threshold. 2024 single with
  # wages 20,000, a federal earned income credit of 3,000 and a one-year-old:
  # Oregon EIC = 12% x 3,000 = 360, Kids Credit = 1,000, exemption credit =
  # 2 x 249 = 498 (taxpayer plus dependent).
  run_case('OR', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, n_dep = 1,
                n_dep_eitc = 1, dep_age1 = 1, eitc = 3000),
           expect = list(st_eitc = 360, st_ctc = 1000, st_exempt_credit = 498),
           label = 'OR-4 2024 young-child EIC rate and Kids Credit')

  # OR-5: the Kids Credit phase-out is proportional over a $5,000 range. 2024
  # single with two dependents under 6 and Oregon income of 28,250 -- halfway
  # through the range above the $25,750 threshold -- keeps half of the
  # 2 x $1,000, so $1,000.
  run_case('OR', 2024,
           list(agi = 28250, wages1 = 28250, ei1 = 28250, n_dep = 2,
                dep_age1 = 2, dep_age2 = 4),
           expect = list(st_ctc = 1000),
           label = 'OR-5 2024 Kids Credit half phased out')

  # OR-6: the pre-2020 regime -- 5/7/9/9.9% rates and an 8% earned income
  # credit. 2017 single, wages 40,000, federal tax 4,000, federal earned
  # income credit 500 (no dependent under 3): subtraction 4,000 (cap 6,550),
  # standard deduction 2,175, TI = 33,825. Tax = 170 + 357 + 9% x 25,325 =
  # 2,806.25, less the $197 exemption credit and 8% x 500 = 40 of Oregon EIC
  # = 2,569.25
  run_case('OR', 2017,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, liab_bc = 4000,
                eitc = 500),
           expect = list(st_std_ded = 2175, st_eitc = 40,
                         st_exempt_credit = 197, liab_st_iit = 2569.25),
           label = 'OR-6 2017 pre-cut rates and the 8% earned income credit')

  # OR-7: the AGI bands DOUBLE for joint filers, and head of household uses
  # the joint set too. 2024 joint with AGI 260,000 sits in the joint second
  # band ($250,000-$260,000) at a $6,600 allowance -- a single filer at that
  # income would get nothing. TI = 260,000 - 6,600 - 5,495 = 247,905, tax =
  # 408.50 + 870.75 + 8.75% x 226,405 = 21,089.69, no exemption credit
  run_case('OR', 2024,
           list(agi = 260000, filing_status = 2, age2 = 40, wages1 = 160000,
                wages2 = 100000, ei1 = 160000, ei2 = 100000, liab_bc = 50000),
           expect = list(st_fed_tax_ded = 6600, st_std_ded = 5495,
                         st_exempt_credit = 0, liab_st_iit = 21089.69),
           label = 'OR-7 2024 joint AGI bands are double the single ones')

  # OR-8: TY2020 economic stimulus reduces the deductible federal tax. Single,
  # wages 60,000, federal tax after nonrefundable credits 6,000, and the full
  # 1,800 TY2020 rebate entitlement (EIP1 1,200 + EIP2 600). The line 10
  # worksheet strips the rebate from the base, so the subtraction is 6,000 -
  # 1,800 = 4,200, well under the $6,950 cap that applies below $125,000
  run_case('OR', 2020,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000,
                rebate = 1800),
           expect = list(st_fed_tax_ded = 4200),
           label = 'OR-8 2020 stimulus reduces the federal tax subtraction')

  # OR-9: the same unit in TY2019 keeps the whole 6,000. The rule is scoped to
  # the two years the worksheet carries the line, so a rebate amount present
  # on the record must NOT reduce the subtraction in any other year
  run_case('OR', 2019,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000,
                rebate = 1800),
           expect = list(st_fed_tax_ded = 6000),
           label = 'OR-9 2019 has no stimulus offset')

  # OR-10: TY2021 carries the same line for the third payment (1,400 per
  # adult), against that year's $7,050 cap: 6,000 - 1,400 = 4,600
  run_case('OR', 2021,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, liab_bc = 6000,
                rebate = 1400),
           expect = list(st_fed_tax_ded = 4600),
           label = 'OR-10 2021 stimulus offset continues')

  # OR-W1 (2026-10-21): Working Family Household and Dependent Care credit,
  # the 2023 Publication OR-WFHDC-TB Example 1 -- household of five, youngest
  # qualifying child four on January 1 (five at year end), AGI $58,000:
  # 58,000 / 35,140 (2023 guideline, five) = 1.65 -> row P, column "at least
  # 3 but under 6" = 45%. $10,000 of expenses, both spouses earning more:
  # 0.45 x 10,000 = 4,500
  run_case('OR', 2023,
           list(filing_status = 2, age1 = 35, age2 = 35, agi = 58000,
                wages1 = 40000, wages2 = 18000, ei1 = 40000, ei2 = 18000,
                n_dep = 3, dep_age1 = 5, dep_age2 = 8, dep_age3 = 10,
                care_exp = 10000),
           expect = list(st_care_credit = 4500),
           label = 'OR-W1 WFHDC booklet example 1 (row P, 45%)')
  # OR-W2: two qualifying children, $30,000 of expenses: capped at $24,000,
  # then at the lesser earner's $15,000. Household of four, AGI 45,000 /
  # 30,000 (2023 guideline, four) = 1.50 -> row N; youngest is 1 at year
  # end (0 on January 1) -> under-3 column, 55%. 0.55 x 15,000 = 8,250
  run_case('OR', 2023,
           list(filing_status = 2, age1 = 30, age2 = 30, agi = 45000,
                wages1 = 30000, wages2 = 15000, ei1 = 30000, ei2 = 15000,
                n_dep = 2, dep_age1 = 1, dep_age2 = 4, care_exp = 30000),
           expect = list(st_care_credit = 8250),
           label = 'OR-W2 WFHDC expense caps and under-3 column')
  # OR-W3: above 300% of the guideline (row Y) pays nothing; no qualifying
  # child (youngest dependent 14) pays nothing
  run_case('OR', 2023,
           list(filing_status = 2, age1 = 30, age2 = 30, agi = 95000,
                wages1 = 50000, wages2 = 45000, ei1 = 50000, ei2 = 45000,
                n_dep = 2, dep_age1 = 1, dep_age2 = 4, care_exp = 10000),
           expect = list(st_care_credit = 0),
           label = 'OR-W3a WFHDC zero above 300% of poverty')
  run_case('OR', 2023,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, filing_status = 4,
                n_dep = 1, dep_age1 = 14, care_exp = 3000),
           expect = list(st_care_credit = 0),
           label = 'OR-W3b WFHDC needs a child under 13')

  #--------------------------------------------------------------------------
  # Alabama (Form 40)
  #
  # An own-base state: Alabama builds its own income concept rather than
  # starting from federal AGI, so cases supply income components directly.
  # Social Security and unemployment compensation are fully exempt, the
  # standard deduction slides down with Alabama AGI in fixed dollar steps,
  # the dependent exemption is AGI-tiered with hard cliffs, and the federal
  # income tax deduction is full and uncapped.
  #--------------------------------------------------------------------------

  # AL-1: 2024 single, wages 50,000, federal tax after nonrefundable credits
  # 4,016. Alabama AGI 50,000 is past the standard deduction floor, so the
  # deduction is the $2,500 minimum. TI = 50,000 - 2,500 - 4,016 - 1,500 =
  # 41,984. Tax = 2% x 500 + 4% x 2,500 + 5% x 38,984 = 10 + 100 + 1,949.20
  run_case('AL', 2024,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, liab_bc = 4016),
           expect = list(st_agi = 50000, st_std_ded = 2500,
                         st_fed_tax_ded = 4016, st_exempt = 1500,
                         st_txbl_inc = 41984, liab_st_iit = 2059.20),
           label = 'AL-1 2024 single, full federal tax deduction')

  # AL-2: the TY2019 vintage moved the thresholds only. Same unit in 2019
  # with federal tax 4,300: the standard deduction floor is $2,000 (it did
  # not rise to $2,500 until TY2022), so TI = 50,000 - 2,000 - 4,300 - 1,500
  # = 42,200 and tax = 10 + 100 + 5% x 39,200 = 2,070.00
  # AL-ADJ1: own adjustments that repeat a federal item (Form 40 Part II).
  # 2024 single, $50,000 of wages, a $3,000 IRA deduction and $1,000 of HSA
  # contributions: Alabama income is 46,000
  run_case('AL', 2024, list(agi = 46000, wages1 = 50000, ei1 = 50000, trad_contr_ira = 3000, hsa_contr = 1000),
           expect = list(st_agi = 46000), label = 'AL-ADJ1 IRA and HSA adjustments')
  # AL-SP1: separate Alabama returns from a joint federal return (split
  # election, federal tax apportioned by AGI share). 2024, wages 45,000 and
  # 10,000, two dependents, federal tax 4,400. Joint: 55,000 - 5,000 std -
  # 4,400 - (3,000 + 2 x 500) = 41,600 -> 2,000. Separate: column 1 takes
  # 45/55 of the federal tax (3,600) and $1,000 per dependent (own AGI at
  # most $50,000): 45,000 - 2,500 - 3,600 - 3,500 = 35,400 -> 1,730; column
  # 2: 10,000 - 4,250 - 800 - 1,500 = 3,450 -> 132.50. Total 1,862.50
  run_case('AL', 2024,
           list(agi = 55000, filing_status = 2, age2 = 40, wages1 = 45000, wages2 = 10000, ei1 = 45000, ei2 = 10000,
                liab_bc = 4400, n_dep = 2, n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 7),
           expect = list(liab_st_iit = 1862.50), label = 'AL-SP1 separate returns apportion the federal tax')
  # AL-SP2: a couple's payroll taxes are deducted once across two separate
  # returns. 2024, wages 200,000 each, no federal tax; Schedule A holds
  # 30,000 of employee payroll tax, 2,000 of employer-share self-employment
  # tax and 1,350 of Additional Medicare Tax. Joint: 400,000 - 33,350 - 3,000
  # = 363,650 -> 20 + 200 + 5% x 357,650 = 18,102.50. Separate: each spouse
  # 200,000 - 16,675 - 1,500 = 181,825 -> 9,051.25, the same in total. Taking
  # the last two amounts whole on both returns would give 17,935
  run_case('AL', 2024,
           list(agi = 400000, filing_status = 2, age2 = 40, wages1 = 200000, wages2 = 200000, ei1 = 200000, ei2 = 200000,
                liab_pr_ee = 30000, liab_seca_er = 2000, liab_add_med = 1350),
           expect = list(st_item_ded = 33350, liab_st_iit = 18102.50), label = 'AL-SP2 separate returns deduct payroll taxes once')

  # AL-PR1/PR2: payroll taxes on Schedule A line 6. A sole proprietor with
  # $50,000 of profit and $7,650 of self-employment tax (liab_pr_ee carries
  # the employee half, 3,825): the itemized payroll add-on is the 7,650 paid,
  # not 11,475. A $300,000 earner: FICA withheld 10,453 Social Security +
  # 4,350 Medicare + 900 Additional Medicare (0.9% over $200,000) = 15,703
  run_case('AL', 2024, list(agi = 46175, sole_prop = 50000, ei1 = 46175, liab_pr_ee = 3825, liab_seca = 7650, liab_seca_er = 3825),
           expect = list(st_item_ded = 7650), label = 'AL-PR1 self-employment tax counted once')
  run_case('AL', 2024, list(agi = 300000, wages1 = 300000, ei1 = 300000, liab_pr_ee = 14803, liab_add_med = 900),
           expect = list(st_item_ded = 15703), label = 'AL-PR2 Additional Medicare withheld')
  # AL-MI1: $10,000 of federally exempt interest on $50,000 of wages; the
  # assumed out-of-state 25% is Alabama income, so 52,500
  run_case('AL', 2024, list(agi = 50000, wages1 = 50000, ei1 = 50000, exempt_int = 10000),
           expect = list(st_agi = 52500), label = 'AL-MI1 out-of-state bond interest added back')

  run_case('AL', 2019,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, liab_bc = 4300),
           expect = list(st_std_ded = 2000, liab_st_iit = 2070.00),
           label = 'AL-2 2019 standard deduction vintage')

  # AL-3: the standard deduction slide in its stepped region. 2024 single
  # with Alabama AGI 30,000: the flat $3,000 runs through $25,999, then $25
  # comes off per $500 step, and 30,000 is on the ninth step -> 3,000 - 225 =
  # 2,775. TI = 30,000 - 2,775 - 1,800 - 1,500 = 23,925, tax = 1,156.25
  run_case('AL', 2024,
           list(agi = 30000, wages1 = 30000, ei1 = 30000, liab_bc = 1800),
           expect = list(st_std_ded = 2775, liab_st_iit = 1156.25),
           label = 'AL-3 2024 standard deduction slide, ninth step')

  # AL-4: below the slide the deduction is flat at its maximum. Same year,
  # Alabama AGI 25,000 -> the full $3,000
  run_case('AL', 2024,
           list(agi = 25000, wages1 = 25000, ei1 = 25000, liab_bc = 1200),
           expect = list(st_std_ded = 3000, liab_st_iit = 925.00),
           label = 'AL-4 2024 standard deduction flat maximum')

  # AL-5a / AL-5b: the dependent exemption CLIFF. 2024 married filing joint
  # with two dependents and federal tax 8,000. At Alabama AGI of exactly
  # $100,000 each dependent is worth $500; one dollar more and each is worth
  # $300, so the couple loses $400 of exemptions on a single dollar of
  # income.
  #   at 100,000: TI = 100,000 - 5,000 - 8,000 - 3,000 - 1,000 = 83,000 ->
  #               20 + 200 + 5% x 77,000 = 4,070.00
  #   at 100,001: TI = 83,401 -> 20 + 200 + 5% x 77,401 = 4,090.05
  # Both pin the JOINT return (split election off): with separate returns
  # the couple escapes the cliff, since spouse 1's own AGI of 60,001 keeps
  # the $500 tier -- the reason the election exists (AL-SP1)
  run_case('AL', 2024,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, n_dep = 2,
                dep_age1 = 6, dep_age2 = 10, liab_bc = 8000),
           expect = list(st_exempt = 4000, liab_st_iit = 4070.00),
           label = 'AL-5a 2024 dependent exemption at the $100,000 bound',
           law_overrides = list(st_ord.split_election = 0))

  run_case('AL', 2024,
           list(agi = 100001, filing_status = 2, age2 = 40, wages1 = 60001,
                wages2 = 40000, ei1 = 60001, ei2 = 40000, n_dep = 2,
                dep_age1 = 6, dep_age2 = 10, liab_bc = 8000),
           expect = list(st_exempt = 3600, liab_st_iit = 4090.05),
           label = 'AL-5b 2024 one dollar past it',
           law_overrides = list(st_ord.split_election = 0))

  # AL-6a / AL-6b: claiming the federal earned income credit RAISES Alabama
  # tax, because it comes off the deductible federal tax. 2024 single with
  # Alabama AGI 24,000 and federal tax before credits 1,000: with no earned
  # income credit the deduction is 1,000 and TI = 18,500 (tax 885.00); with
  # an 800 credit the deduction falls to 200 and TI = 19,300 (tax 925.00).
  run_case('AL', 2024,
           list(agi = 24000, wages1 = 24000, ei1 = 24000, liab_bc = 1000),
           expect = list(st_fed_tax_ded = 1000, liab_st_iit = 885.00),
           label = 'AL-6a 2024 no earned income credit')

  run_case('AL', 2024,
           list(agi = 24000, wages1 = 24000, ei1 = 24000, liab_bc = 1000,
                eitc = 800),
           expect = list(st_fed_tax_ded = 200, liab_st_iit = 925.00),
           label = 'AL-6b 2024 federal EIC reduces the federal deduction')

  # AL-7: Alabama's own Schedule A, including the employee FICA that the
  # federal schedule has no line for. 2024 single, wages 60,000, mortgage
  # interest 12,000 and employee payroll tax 4,590: the state itemized total
  # is 16,590, which beats the $2,500 standard deduction even though this
  # unit takes the federal standard deduction -- Alabama's election is
  # independent. TI = 60,000 - 16,590 - 6,000 - 1,500 = 35,910, tax =
  # 1,755.50
  run_case('AL', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000,
                mort_int_item_ded = 12000, liab_bc = 6000, liab_pr_ee = 4590),
           expect = list(st_item_ded = 16590, st_itemizing = TRUE,
                         liab_st_iit = 1755.50),
           label = 'AL-7 2024 Schedule A with the FICA deduction')

  # AL-8a / AL-8b: Act 2022-294's age-65 retirement exclusion, effective
  # TY2023. Single aged 70 with 40,000 of wages and 20,000 of pension
  # income, federal tax 3,000. In TY2022 the whole pension is taxed:
  # Alabama AGI 60,000, TI = 60,000 - 2,500 - 3,000 - 1,500 = 53,000, tax =
  # 2,610.00. In TY2023 the first 6,000 is excluded: Alabama AGI 54,000,
  # TI = 47,000, tax = 2,310.00.
  run_case('AL', 2022,
           list(agi = 60000, age1 = 70, wages1 = 40000, ei1 = 40000,
                txbl_pens_dist = 20000, liab_bc = 3000),
           expect = list(st_agi = 60000, liab_st_iit = 2610.00),
           label = 'AL-8a 2022 pension fully taxed')

  run_case('AL', 2023,
           list(agi = 60000, age1 = 70, wages1 = 40000, ei1 = 40000,
                txbl_pens_dist = 20000, liab_bc = 3000),
           expect = list(st_agi = 54000, liab_st_iit = 2310.00),
           label = 'AL-8b 2023 Act 2022-294 excludes the first 6,000')

  # AL-9: Social Security and unemployment compensation are wholly outside
  # the Alabama base -- no provisional-income test, no partial inclusion.
  # 2024 single with 30,000 of wages, 20,000 of federally taxable Social
  # Security and 5,000 of unemployment: Alabama AGI is 30,000, not 55,000.
  # Standard deduction 2,775, TI = 30,000 - 2,775 - 2,000 - 1,500 = 23,725,
  # tax = 1,146.25
  run_case('AL', 2024,
           list(agi = 55000, age1 = 70, wages1 = 30000, ei1 = 30000,
                txbl_ss = 20000, gross_ss = 24000, ui = 5000, liab_bc = 2000),
           expect = list(st_agi = 30000, liab_st_iit = 1146.25),
           label = 'AL-9 2024 Social Security and unemployment fully exempt')

  # AL-10: the net investment income tax is added BACK to the deductible
  # federal tax, because it rides Schedule 2 Part II and never reaches 1040
  # line 22. 2024 joint, wages 200,000, federal tax 35,000 plus 1,900 of net
  # investment income tax: the deduction is 36,900, not 35,000. TI =
  # 200,000 - 5,000 - 36,900 - 3,000 = 155,100, tax = 7,675.00
  run_case('AL', 2024,
           list(agi = 200000, filing_status = 2, age2 = 40, wages1 = 120000,
                wages2 = 80000, ei1 = 120000, ei2 = 80000, liab_bc = 35000,
                liab_niit = 1900),
           expect = list(st_fed_tax_ded = 36900, liab_st_iit = 7675.00),
           label = 'AL-10 2024 net investment income tax added back')

  #--------------------------------------------------------------------------
  # Missouri (MO-1040)
  #
  # Every case supplies the federal liability inputs the Missouri federal
  # income tax deduction reads: liab_bc is federal tax before credits
  # (including AMT and excess advance premium tax credit) and nonref the
  # nonrefundable credits used, so liab_bc - nonref is 1040 line 22, the
  # worksheet's starting figure. std_ded is supplied because Missouri adopts
  # the federal standard deduction outright.
  #--------------------------------------------------------------------------

  # MO-1: 2024 single, wages 50,000, federal tax after nonrefundable credits
  # 4,016. Missouri AGI 50,000 falls in the "$25,001 to $50,000" band -> 25%,
  # so the federal deduction is 0.25 x 4,016 = 1,004 (under the $5,000 cap).
  # TI = 50,000 - 14,600 - 1,004 = 34,396. Chart: 248 + 4.8% x (34,396 -
  # 8,911) = 248 + 1,223.28 = 1,471.28
  run_case('MO', 2024,
           list(agi = 50000, wages1 = 50000, ei1 = 50000, std_ded = 14600,
                liab_bc = 4016),
           expect = list(st_agi = 50000, st_fed_tax_ded = 1004,
                         st_std_ded = 14600, liab_st_iit = 1471.28),
           label = 'MO-1 2024 single, federal tax deduction at 25%')

  # MO-1b: the Working Family Tax Credit (20% of the federal EIC in 2024)
  # excludes married filing separately (Form MO-WFTC), even where the
  # federal credit reaches a separated spouse with a child
  run_case('MO', 2024,
           list(agi = 15000, filing_status = 3, wages1 = 15000, ei1 = 15000,
                n_dep = 1, n_dep_eitc = 1, dep_age1 = 6, eitc = 1000),
           expect = list(st_eitc = 0),
           label = 'MO-1b WFTC separate filer barred')

  # MO-2: the band is a cliff, not a phase-out. Same unit as MO-1 but one
  # dollar of Missouri AGI higher, into the "$50,001 to $100,000" band ->
  # 15%: deduction 602.40, TI = 50,001 - 14,600 - 602.40 = 34,798.60, tax =
  # 248 + 4.8% x 25,887.60 = 1,490.60. A $401.60 jump in the deduction and a
  # $19.28 jump in tax off a single dollar of income
  run_case('MO', 2024,
           list(agi = 50001, wages1 = 50001, ei1 = 50001, std_ded = 14600,
                liab_bc = 4016),
           expect = list(st_fed_tax_ded = 602.40, liab_st_iit = 1490.60),
           label = 'MO-2 2024 federal-deduction band cliff at $50,000')

  # MO-3: the $10,000 combined cap, which can only bind before the TY2019
  # percentage existed. 2018 MFJ, one earner, wages 150,000, federal tax
  # 24,000: deduction = min(10,000, 100% x 24,000) = 10,000. TI = 150,000 -
  # 24,000 - 10,000 = 116,000. The combined split gives the earning spouse
  # 100% of it, so tax = 324 + 5.9% x (116,000 - 9,253) = 6,622.07
  run_case('MO', 2018,
           list(agi = 150000, filing_status = 2, age2 = 40, wages1 = 150000,
                ei1 = 150000, std_ded = 24000, liab_bc = 24000),
           expect = list(st_fed_tax_ded = 10000, liab_st_iit = 6622.07),
           label = 'MO-3 2018 combined cap binds (no percentage pre-2019)')

  # MO-4: married filing combined splits TAXABLE income by each spouse's
  # share of Missouri AGI and runs the schedule twice. 2024 MFJ, wages
  # 60,000 + 40,000, federal tax 8,000. Missouri AGI 100,000 -> 15% band ->
  # deduction 1,200. TI = 100,000 - 29,200 - 1,200 = 69,600, split 60/40 into
  # 41,760 and 27,840. Tax = (248 + 4.8% x 32,849) + (248 + 4.8% x 18,929) =
  # 1,824.75 + 1,156.59 = 2,981.34. Taxing the 69,600 on one schedule would
  # give 3,161.07, so the split is worth $179.73 here
  run_case('MO', 2024,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, std_ded = 29200,
                liab_bc = 8000),
           expect = list(st_fed_tax_ded = 1200, liab_st_iit = 2981.34),
           label = 'MO-4 2024 combined return splits taxable income 60/40')

  # MO-5: the income percentages round to whole percent and must sum to 100
  # ("97.5 percent would be shown as 98 percent" -- half rounds UP, which is
  # not R's round()). Wages 60,500 + 39,500 on Missouri AGI 100,000 give a
  # 60.5% share, rounded to 61%. TI = 69,600 splits 42,456 / 27,144: tax =
  # (248 + 4.8% x 33,545) + (248 + 4.8% x 18,233) = 1,858.16 + 1,123.18 =
  # 2,981.34... but at the rounded 61/39 split it is 2,981.34 only if the
  # schedule were linear; the top band is flat here so both shares sit in it
  # and the total is unchanged from MO-4. The case pins the ROUNDING itself
  # against a banker's-rounding regression via the share-sensitive low-income
  # case below
  run_case('MO', 2024,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60500,
                wages2 = 39500, ei1 = 60500, ei2 = 39500, std_ded = 29200,
                liab_bc = 8000),
           expect = list(liab_st_iit = 2981.34),
           label = 'MO-5 2024 whole-percent income shares')

  # MO-6: the pre-2023 schedule's second band taxes the WHOLE taxable income
  # at 1.5%, not the excess ("At least $101 but not over $1,008 ... 1.5% of
  # the Missouri taxable income"). 2017 single, Missouri AGI 8,600, standard
  # deduction 6,350, personal exemption 2,100, no federal tax: TI = 150 and
  # the chart gives 1.5% x 150 = 2.25 -- which the encoded base amount
  # (1.5% x $101 = 1.515) reproduces exactly: 1.515 + 1.5% x (150 - 101)
  run_case('MO', 2017,
           list(agi = 8600, wages1 = 8600, ei1 = 8600, std_ded = 6350),
           expect = list(st_exempt = 2100, st_txbl_inc = 150,
                         liab_st_iit = 2.25),
           label = 'MO-6 2017 whole-income 1.5% band')

  # MO-7: TY2017 exemptions in full -- $2,100 per taxpayer and $1,200 per
  # dependent. Single with two dependents: 2,100 + 2 x 1,200 = 4,500.
  # Missouri AGI 40,000, federal tax 3,000 (deducted in full, no percentage
  # in 2017). TI = 40,000 - 6,350 - 3,000 - 4,500 = 26,150, tax = 315 + 6% x
  # (26,150 - 9,072) = 315 + 1,024.68 = 1,339.68
  run_case('MO', 2017,
           list(agi = 40000, wages1 = 40000, ei1 = 40000, std_ded = 6350,
                n_dep = 2, dep_age1 = 7, dep_age2 = 11, liab_bc = 3000),
           expect = list(st_exempt = 4500, st_fed_tax_ded = 3000,
                         liab_st_iit = 1339.68),
           label = 'MO-7 2017 personal and dependent exemptions')

  # MO-8: the retirement exemption is a DEDUCTION struck after Missouri AGI,
  # and each piece falls dollar-for-dollar with income above its own limit.
  # 2023 single aged 70, Social Security 10,000 taxable, pension 20,000,
  # Missouri AGI 90,000. The limit income is 90,000 - 10,000 = 80,000: under
  # the $85,000 Social Security limit, so all 10,000 is exempt; but $55,000
  # over the $25,000 private pension limit, which wipes out the $6,000
  # pension exemption entirely. Federal deduction = 15% x 10,000 = 1,500.
  # TI = 90,000 - 13,850 - 1,500 - 10,000 = 64,650, tax = 234 + 4.95% x
  # 56,201 = 3,015.95
  run_case('MO', 2023,
           list(agi = 90000, age1 = 70, wages1 = 60000, ei1 = 60000,
                txbl_ss = 10000, txbl_pens_dist = 20000, std_ded = 13850,
                liab_bc = 10000),
           expect = list(st_agi = 90000, st_retire_exempt = 10000,
                         st_fed_tax_ded = 1500, liab_st_iit = 3015.95),
           label = 'MO-8 2023 Social Security exempt, pension exemption phased out')

  # MO-9: the private pension exemption partially surviving. 2023 single
  # aged 70, pension 20,000 and no Social Security, Missouri AGI 28,000. The
  # limit income is 28,000, which is $3,000 over the $25,000 limit, so the
  # $6,000 exemption is cut to 3,000. Federal deduction = 25% x 1,500 = 375.
  # TI = 28,000 - 15,700 - 375 - 3,000 = 8,925, tax = 234 + 4.95% x 476 =
  # 257.56
  run_case('MO', 2023,
           list(agi = 28000, age1 = 70, txbl_pens_dist = 20000,
                std_ded = 15700, liab_bc = 1500),
           expect = list(st_retire_exempt = 3000, st_fed_tax_ded = 375,
                         liab_st_iit = 257.56),
           label = 'MO-9 2023 private pension exemption partially reduced')
  # MO-15a..d (2026-10-13): MO-A Section A public pension exemption from the
  # pension_public overlay. 15a = MO-8 with the 20,000 pension public:
  # min(20,000, 44,683) less the 10,000 SS exemption = 10,000, limit income
  # 80,000 < 85,000 -> st_retire_exempt 20,000; TI 54,650 -> 2,520.95.
  # 15b = MO-10b (2024, no income limit) with a 25,000 public pension: 25,000
  # - 15,000 SS = 10,000 -> st_retire_exempt 25,000 -> 3,537.87. 15c = MO-10a
  # (2023, limit income 105,000) with 30,000 public: 30,000 - 0 - 20,000 =
  # 10,000 -> 4,434.12. 15d = MO-9 with 12,000 of the 20,000 public: Section
  # A 12,000; Section B private 8,000 -> min(8,000, 6,000) - 3,000 = 3,000 ->
  # st_retire_exempt 15,000 -> no tax
  run_case('MO', 2023,
           list(agi = 90000, age1 = 70, wages1 = 60000, ei1 = 60000,
                txbl_ss = 10000, txbl_pens_dist = 20000, std_ded = 13850,
                liab_bc = 10000, pension_public = 20000),
           expect = list(st_retire_exempt = 20000, liab_st_iit = 2520.95),
           label = 'MO-15a public pension exemption net of the SS exemption (overlay live)')
  run_case('MO', 2024,
           list(agi = 120000, age1 = 70, wages1 = 80000, ei1 = 80000,
                txbl_ss = 15000, txbl_pens_dist = 25000, std_ded = 16550,
                liab_bc = 20000, pension_public = 25000),
           expect = list(st_retire_exempt = 25000, liab_st_iit = 3537.87),
           label = 'MO-15b public pension exemption without the income limit (2024)')
  run_case('MO', 2023,
           list(agi = 120000, age1 = 70, wages1 = 80000, ei1 = 80000,
                txbl_ss = 15000, txbl_pens_dist = 30000, std_ded = 15700,
                liab_bc = 20000, pension_public = 30000),
           expect = list(st_retire_exempt = 10000, liab_st_iit = 4434.12),
           label = 'MO-15c public pension exemption reduced by the 2023 income limit')
  run_case('MO', 2023,
           list(agi = 28000, age1 = 70, txbl_pens_dist = 20000,
                std_ded = 15700, liab_bc = 1500, pension_public = 12000),
           expect = list(st_retire_exempt = 15000, liab_st_iit = 0),
           label = 'MO-15d public exemption with a private remainder')

  # MO-10a / MO-10b: SB 190 removed the income limit on the Social Security
  # exemption from TY2024 -- and ONLY on that one. The same unit is run
  # either side of the change: single aged 70, Missouri AGI 120,000 with
  # 15,000 of taxable Social Security, so the limit income is 105,000.
  # Under TY2023 law that is $20,000 past the $85,000 limit, which wipes out
  # the whole 15,000 exemption; under TY2024 law there is no limit and all
  # 15,000 survives. Federal deduction is 5% x 20,000 = 1,000 in both years.
  #   2023: TI = 120,000 - 15,700 - 1,000 - 0 = 103,300 -> 234 + 4.95% x
  #         94,851 = 4,929.12
  #   2024: TI = 120,000 - 16,550 - 1,000 - 15,000 = 87,450 -> 248 + 4.8% x
  #         78,539 = 4,017.87
  run_case('MO', 2023,
           list(agi = 120000, age1 = 70, wages1 = 80000, ei1 = 80000,
                txbl_ss = 15000, std_ded = 15700, liab_bc = 20000),
           expect = list(st_retire_exempt = 0, liab_st_iit = 4929.12),
           label = 'MO-10a 2023 Social Security exemption killed by the income limit')

  run_case('MO', 2024,
           list(agi = 120000, age1 = 70, wages1 = 80000, ei1 = 80000,
                txbl_ss = 15000, std_ded = 16550, liab_bc = 20000),
           expect = list(st_retire_exempt = 15000, liab_st_iit = 4017.87),
           label = 'MO-10b 2024 SB 190 removes that limit (private limit stays)')

  # MO-11: the Working Family Tax Credit, and the refundable credits that
  # reduce the deductible federal tax base. 2024 single, wages 20,000,
  # federal tax before credits 600 with a 500 earned income credit: the
  # deductible base is 600 - 500 = 100, so the deduction is 35% x 100 = 35.
  # TI = 20,000 - 14,600 - 35 = 5,365, tax = 95 + 3.5% x 273 = 104.56. The
  # credit is 20% x 500 = 100, nonrefundable, leaving 4.56
  run_case('MO', 2024,
           list(agi = 20000, wages1 = 20000, ei1 = 20000, std_ded = 14600,
                liab_bc = 600, eitc = 500),
           expect = list(st_fed_tax_ded = 35, st_eitc = 100,
                         liab_st_iit = 4.56),
           label = 'MO-11 2024 Working Family Tax Credit, EIC nets the fed base')

  # MO-12: Missouri itemizers add their own payroll and self-employment
  # taxes to the federal itemized total and subtract state income tax.
  # 2024 single, wages 100,000, federal itemized 20,000 of which 10,000 is
  # capped SALT (6,000 income tax, 4,000 property) and 10,000 mortgage
  # interest; employee FICA 7,650. State base = 20,000 - 10,000 + 4,000 +
  # 7,650 = 21,650. Federal deduction = 15% x 15,000 = 2,250. TI = 100,000 -
  # 21,650 - 2,250 = 76,100, tax = 248 + 4.8% x 67,189 = 3,473.07
  run_case('MO', 2024,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, itemizing = 1,
                item_ded = 20000, item_ded_ex_limits = 20000,
                salt_item_ded = 10000, salt_inc_sales = 6000,
                salt_prop = 4000, mort_int_item_ded = 10000,
                std_ded = 14600, liab_bc = 15000, liab_pr_ee = 7650),
           expect = list(st_item_ded = 21650, st_itemizing = TRUE,
                         liab_st_iit = 3473.07),
           label = 'MO-12 2024 itemized: payroll add-on and state tax removal')

  # MO-13: the business income deduction, 20% of Schedule C/E-part-2/F
  # profit from TY2023. Single sole proprietor with 50,000 of profit:
  # Missouri AGI = 50,000 - 10,000 = 40,000, which also drops the federal
  # deduction into the 25% band -> 0.25 x 4,000 = 1,000. TI = 40,000 -
  # 14,600 - 1,000 = 24,400, tax = 248 + 4.8% x 15,489 = 991.47
  run_case('MO', 2024,
           list(agi = 50000, sole_prop = 50000, ei1 = 50000, std_ded = 14600,
                liab_bc = 4000),
           expect = list(st_agi = 40000, st_fed_tax_ded = 1000,
                         liab_st_iit = 991.47),
           label = 'MO-13 2024 business income deduction at 20%')

  # MO-14: TY2025 subtracts 100% of federally reported capital gains
  # (HB 594). Single with 40,000 of wages and 30,000 of long-term gain:
  # Missouri AGI = 70,000 - 30,000 = 40,000 -> 25% band -> deduction 0.25 x
  # 6,000 = 1,500. TI = 40,000 - 15,750 - 1,500 = 22,750, tax = 256 + 4.7% x
  # (22,750 - 9,191) = 256 + 637.27 = 893.27
  run_case('MO', 2025,
           list(agi = 70000, wages1 = 40000, ei1 = 40000, kg_lt = 30000,
                std_ded = 15750, liab_bc = 6000),
           expect = list(st_agi = 40000, liab_st_iit = 893.27),
           label = 'MO-14 2025 full capital gains subtraction')

  # MO-16: MO-A Part 2 starts from the CAPPED federal Schedule A total and
  # removes only the income-tax share of the capped SALT (line 9 worksheet).
  # 2024 single: SALT paid 20,000 (6,000 income tax, 14,000 property),
  # capped at 10,000; mortgage 20,000; federal itemized 30,000. Subtraction
  # = 10,000 x 6,000 / 20,000 = 3,000; plus FICA 7,650 -> 34,650 (the
  # uncapped rebuild gave 30,000 - 10,000 + 14,000 + 7,650 = 41,650)
  run_case('MO', 2024,
           list(agi = 100000, wages1 = 100000, ei1 = 100000, itemizing = 1,
                item_ded = 30000, item_ded_ex_limits = 30000,
                salt_item_ded = 10000, salt_inc_sales = 6000,
                salt_prop = 14000, mort_int_item_ded = 20000,
                std_ded = 0, std_ded_potential = 14600, liab_bc = 15000,
                liab_pr_ee = 7650),
           expect = list(st_item_ded = 34650, st_itemizing = TRUE),
           label = 'MO-16 2024 itemized: prorated income-tax share of capped SALT')

  # MO-17: a federal itemizer takes the larger of Missouri itemized and the
  # standard deduction (MO-1040 line 14). 2024 single, federal itemized
  # 15,000 (8,000 income tax, 7,000 mortgage), FICA 4,590: Missouri
  # itemized = 15,000 - 8,000 + 4,590 = 11,590 < 14,600 -> standard
  run_case('MO', 2024,
           list(agi = 60000, wages1 = 60000, ei1 = 60000, itemizing = 1,
                item_ded = 15000, item_ded_ex_limits = 15000,
                salt_item_ded = 8000, salt_inc_sales = 8000,
                mort_int_item_ded = 7000, std_ded = 0,
                std_ded_potential = 14600, liab_bc = 6000, liab_pr_ee = 4590),
           expect = list(st_itemizing = FALSE, st_std_ded = 14600),
           label = 'MO-17 2024 federal itemizer takes the larger standard deduction')

  # MO-18: MO-A Part 2 lines 6-7 add the Additional Medicare Tax and only
  # the half of self-employment tax not deducted above the line (Schedule 2
  # line 4 less Schedule 1 line 15). 2024 single, federal itemized 20,000
  # (mortgage only), employee payroll incl. the employee SE half 10,000, the
  # deductible SE half 5,000, Additional Medicare Tax 900: 20,000 + 10,000 +
  # 900 = 30,900
  run_case('MO', 2024,
           list(agi = 200000, wages1 = 200000, ei1 = 200000, itemizing = 1,
                item_ded = 20000, item_ded_ex_limits = 20000,
                mort_int_item_ded = 20000, std_ded = 0,
                std_ded_potential = 14600, liab_bc = 40000,
                liab_pr_ee = 10000, liab_seca_er = 5000, liab_add_med = 900),
           expect = list(st_item_ded = 30900),
           label = 'MO-18 2024 itemized: SE tax less its deductible half, plus Additional Medicare')

  #--------------------------------------------------------------------------
  # Maine (1040ME)
  #--------------------------------------------------------------------------

  # ME-1: 2024 single, wages 50,000, standard deduction (= federal 14,600),
  # exemption 5,000. TI = 30,400 -> 1,510.90 + 6.75% x 4,350 = 1,804.53
  # (continuous schedule; the printed base rounds to 1,511)
  # ME-10 (2026-10-13): the dependent exemption tax credit reaches every
  # dependent claimed for the federal CTC or the credit for other dependents
  # (36 M.R.S. 5219-SS), so a 70-year-old dependent parent earns $300 in 2024
  # (refundable from TY2024)
  run_case('ME', 2024, list(agi = 30000, wages1 = 30000, ei1 = 30000,
                            n_dep = 1, dep_age1 = 70),
           expect = list(st_ctc = 300),
           label = 'ME-10 2024 DETC for an adult dependent (ODC)')
  # ME-11 (2026-10-13): the sales tax fairness credit's total income adds
  # back losses (5213-A(1)(B)): wages 35,000 less a 30,000 Schedule C loss is
  # AGI 5,000 but total income 35,000, past the 2023 single phase-out
  # (140 at 23,300, $10 per $500) -> no credit
  run_case('ME', 2023, list(agi = 5000, wages1 = 35000, ei1 = 35000, sole_prop = -30000),
           expect = list(st_stfc = 0),
           label = 'ME-11 2023 STFC total income adds back a business loss')

  run_case('ME', 2024, list(agi = 50000, wages1 = 50000, ei1 = 50000),
           expect = list(st_agi = 50000, liab_st_iit = 1804.53),
           label = 'ME-1 2024 basic single')

  # ME-2: 2017 regime -- the exemption is the FEDERAL amount including
  # dependents (4 x 4,050 = 16,200) and the std is Maine's own 23,200. MFJ
  # wages 100,000, two dependents: TI = 60,600 -> 2,450.50 + 6.75% x
  # 18,350 = 3,689.13 (continuous; no DETC in 2017; STFC zero here)
  run_case('ME', 2017,
           list(agi = 100000, filing_status = 2, age2 = 40, wages1 = 60000,
                wages2 = 40000, ei1 = 60000, ei2 = 40000, n_dep = 2,
                dep_age1 = 5, dep_age2 = 9),
           expect = list(st_exempt = 16200, liab_st_iit = 3689.13),
           label = 'ME-2 2017 federal-style exemptions incl. dependents')

  # ME-3: the deduction phase-out. 2024 single, wages 120,000: excess over
  # 97,150 = 22,850 -> ratio 0.304667 -> std 14,600 x 0.695333 = 10,151.87.
  # TI = 104,848.13 -> 3,910.53 + 7.15% x 43,248.13 = 7,002.77 (continuous)
  run_case('ME', 2024, list(agi = 120000, wages1 = 120000, ei1 = 120000),
           expect = list(st_std_ded = 10151.87, liab_st_iit = 7002.77),
           label = 'ME-3 linear deduction phase-out on the standard deduction')

  # ME-4: itemized cap + phase-out interaction, in the worksheet's order
  # (cap FIRST, then the whole-deduction phase-out). 2024 MFJ, FAGI
  # 250,000, federal itemized 52,000 of which medical 4,000 / SALT 10,000
  # capped (income 15,000, property 12,000) / mortgage 30,000 / charity
  # 8,000. Maine base = 52,000 - 10,000 + 12,000 = 54,000; cap 35,250 with
  # medical exempt -> 39,250; phase-out (250,000 - 194,300)/150,000 =
  # 0.371333 -> 24,675.17 (the phased standard, 18,357.07, loses the
  # best-of election). TI = 215,324.83 -> 7,824.43 + 7.15% x 92,074.83 =
  # 14,407.78 (continuous)
  run_case('ME', 2024,
           list(agi = 250000, filing_status = 2, age2 = 40, wages1 = 150000,
                wages2 = 100000, ei1 = 150000, ei2 = 100000, itemizing = 1,
                item_ded = 52000, item_ded_ex_limits = 52000,
                salt_item_ded = 10000, salt_inc_sales = 15000,
                salt_prop = 12000, med_item_ded = 4000,
                mort_int_item_ded = 30000, char_item_ded = 8000,
                char_cash = 8000),
           expect = list(st_item_ded = 24675.17, liab_st_iit = 14407.78),
           label = 'ME-4 itemized cap (medical exempt) then phase-out')

  # ME-5: 2024 pension deduction under the NEW $45,864 per-person cap (the
  # maximum-SS-benefit rule -- NOT the superseded $35,000), reduced by
  # GROSS SS received. MFJ both 68: pensions 60,000 + IRA 10,000 (IRAs
  # eligible) + taxable SS 20,000 of 30,000 gross. Caps 91,728 - 30,000 =
  # 61,728 -> deduction 61,728; SS fully subtracted -> ME AGI 8,272; std
  # 29,200 + 2 x 1,550 aged = 32,300 -> TI 0. STFC income = FAGI + nontax
  # SS = 100,000 -> 0
  run_case('ME', 2024,
           list(agi = 90000, filing_status = 2, age1 = 68, age2 = 68,
                txbl_pens_dist = 60000, txbl_ira_dist = 10000,
                gross_ss = 30000, txbl_ss = 20000),
           expect = list(st_agi = 8272, liab_st_iit = 0),
           label = 'ME-5 SS-max pension cap less gross SS, aged std add-ons')

  # ME-6: the TY2025 pension-deduction phase-out (P.L. 2025 c. 388 Pt. H).
  # Single 70, pension 60,000 + wages 100,000: capped deduction 48,216 x
  # (1 - 35,000/100,000) = 31,340.40 -> ME AGI 128,659.60. Deduction
  # phase-out: excess 28,659.60/75,000 -> std 17,000 x 0.617867 =
  # 10,503.73; exemption 5,150. TI = 113,005.87 -> 4,028.28 + 7.15% x
  # 49,555.87 = 7,571.52 (continuous)
  run_case('ME', 2025,
           list(agi = 160000, age1 = 70, wages1 = 100000, ei1 = 100000,
                txbl_pens_dist = 60000),
           expect = list(st_agi = 128659.60, liab_st_iit = 7571.52),
           label = 'ME-6 2025 pension phase-out + phased aged std deduction')

  # ME-7: the 2022 credit stack. HoH, two children (4/8), wages 25,000,
  # federal EITC 5,000, care credit base 800. TI = 25,000 - 19,400 - 4,450
  # = 1,150 -> tax 66.70. ME EITC 25% (2+ kids) = 1,250 refundable; DETC
  # 300 x 2 = 600 NONREFUNDABLE (zeroes the tax); care credit 25% x 800 =
  # 200, within the $500 refundable cap; STFC HoH/2 deps at income 25,000
  # = 210 (table). Liability = 0 - 1,250 - 200 - 210 = -1,660
  run_case('ME', 2022,
           list(agi = 25000, filing_status = 4, wages1 = 25000, ei1 = 25000,
                n_dep = 2, n_dep_eitc = 2, n_dep_ctc = 2, dep_age1 = 4,
                dep_age2 = 8, eitc = 5000, cdctc_nonref = 800,
                care_exp = 3000),
           expect = list(st_eitc = 1250, st_ctc = 600, st_cdctc = 200,
                         st_stfc = 210, liab_st_iit = -1660),
           label = 'ME-7 EITC/DETC/care/STFC stack, 2022 vintages')

  # ME-8: the TY2025 DETC restructure -- $610 under-6 + $305 for 6+, with
  # the new $20-per-$500 phase-out over $150,000 (MFJ). Children 3 and 9,
  # wages 160,000: credit 915 - 20 x 20 steps = 515, refundable. TI =
  # 160,000 - 30,000 - 10,300 = 119,700 -> 3,108.80 + 6.75% x 66,100 =
  # 7,570.55 (continuous); liability 7,055.55
  run_case('ME', 2025,
           list(agi = 160000, filing_status = 2, age2 = 40, wages1 = 100000,
                wages2 = 60000, ei1 = 100000, ei2 = 60000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 3, dep_age2 = 9),
           expect = list(st_ctc = 515, liab_st_iit = 7055.55),
           label = 'ME-8 2025 DETC: doubled under-6 amount, $500-step phase-out')

  # ME-9: STFC alone on a childless single, 2024 -- income 26,000 sits in
  # the 25,751-26,250 band ($10-per-$500 decrements from the $150 base) =
  # 120, refundable. TI = 6,400 -> tax 371.20; liability 251.20
  run_case('ME', 2024, list(agi = 26000, wages1 = 26000, ei1 = 26000),
           expect = list(st_stfc = 120, liab_st_iit = 251.20),
           label = 'ME-9 sales tax fairness credit, childless single')

  # ME-12: the 2% surcharge from TY2026 (36 M.R.S. 5111(7)). Single, AGI
  # 1,500,000: deduction and exemption are phased out, so TI = 1,500,000 ->
  # 1,589.20 + 6.75% x 37,450 + 7.15% x 1,435,150 = 106,730.30, plus 2% x
  # 500,000 = 10,000
  run_case('ME', 2026, list(agi = 1500000, wages1 = 1500000, ei1 = 1500000),
           expect = list(st_tax_pre_credit = 106730.30,
                         st_taxable_income_surtax = 10000,
                         liab_st_iit = 116730.30),
           label = 'ME-12 2026 surcharge above $1 million')
  run_case('ME', 2025, list(agi = 1500000, wages1 = 1500000, ei1 = 1500000),
           expect = list(st_taxable_income_surtax = 0),
           label = 'ME-12b no surcharge before 2026')
  # The threshold is 1,500,000 for joint returns and 750,000 for separate ones
  run_case('ME', 2026, list(agi = 1600000, filing_status = 2, age2 = 40),
           expect = list(st_taxable_income_surtax = 2000),
           label = 'ME-12c joint surcharge threshold')
  run_case('ME', 2026, list(agi = 1000000, filing_status = 3),
           expect = list(st_taxable_income_surtax = 5000),
           label = 'ME-12d separate surcharge threshold')

  # ME-13: from TY2027 the standard deduction is the federal one, still phased
  # out (5124-C(1-D)). Single, AGI 120,000, federal amount 16,500: the threshold
  # is 102,250 x 1.025 rounded down = 104,800, so 15,200/75,000 is lost
  run_case('ME', 2027,
           list(agi = 120000, wages1 = 120000, ei1 = 120000,
                std_ded = 16500, std_ded_potential = 16500),
           expect = list(st_std_ded = 16500 * (1 - 15200 / 75000)),
           label = 'ME-13 2027 federal standard deduction, phased out')

  # ME-14: 2026 dependent exemption tax credit, 630 + 315 = 945, less 20 for
  # each of the 14 steps begun over 153,450 on a joint AGI of 160,000 = 665
  run_case('ME', 2026,
           list(agi = 160000, filing_status = 2, age2 = 40, wages1 = 100000,
                wages2 = 60000, ei1 = 100000, ei2 = 60000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 3, dep_age2 = 9),
           expect = list(st_ctc = 665),
           label = 'ME-14 2026 DETC amounts and threshold')

  # ME-15: from TY2020 workers without children aged 18-24 get the credit
  # (5219-S(5)). 459 x 50% = 229.50 in 2022. The federal maximum age stays
  run_case('ME', 2022,
           list(age1 = 20, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 229.50),
           label = 'ME-15a childless credit at 20')
  run_case('ME', 2019,
           list(age1 = 20, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 0),
           label = 'ME-15b childless credit at 20 barred before 2020')
  run_case('ME', 2022,
           list(age1 = 70, agi = 6000, wages1 = 6000, ei1 = 6000,
                eitc = 0, eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7840,
                eitc.po_rate_0 = 0.0765, eitc.po_thresh_0 = 9800,
                eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 11000),
           expect = list(st_eitc = 0),
           label = 'ME-15c childless credit at 70 barred')

  #--------------------------------------------------------------------------
  # GENERIC MACHINERY CASES
  #
  # These prove parameters that no encoded state consumes yet. Each was added
  # for a batch-C state whose research showed no existing parameter could
  # express its provision, and each is exercised here by overriding the named
  # parameter on a HOST state's law row (see run_case's law_overrides). The
  # rest of the suite proves the additions are neutral at their defaults;
  # these prove they actually work, so the first state to use one is not also
  # the first test of it. Retire a case once its own state's tests cover it.
  #--------------------------------------------------------------------------

  # MACH-1: flat-dollar capital gains exclusion, capped at the eligible gain
  # (VT 32 V.S.A. 5811(21)(B)(ii): a flat $5,000). Host IL 2024, whose own
  # subtractions are zero for this unit, so the exclusion is isolated:
  # min(5,000, gain 3,000) = 3,000
  run_case('IL', 2024, list(agi = 60000, kg_lt = 3000, txbl_inc = 50000),
           expect = list(st_subtractions = 3000),
           law_overrides = list(st_agi.cap_gains_excl_flat = 5000),
           label = 'MACH-1 flat capital-gains exclusion, capped at the gain')

  # MACH-2: the GREATER of the flat amount and the share, then the
  # federal-taxable-income CEILING (VT IN-153 Part III: 40% of federal
  # taxable income). Gain 20,000 -> max(40% x 20,000 = 8,000,
  # min(5,000, 20,000) = 5,000) = 8,000, then capped at 40% x 15,000 = 6,000
  run_case('IL', 2024, list(agi = 60000, kg_lt = 20000, txbl_inc = 15000),
           expect = list(st_subtractions = 6000),
           law_overrides = list(st_agi.cap_gains_excl_flat = 5000,
                                st_agi.cap_gains_excl_share = 0.40,
                                st_agi.cap_gains_excl_txbl_share = 0.40),
           label = 'MACH-2 greater-of exclusion under the taxable-income ceiling')

  # MACH-3: charitable contribution CREDIT on capped contributions, available
  # without itemizing (VT 5822(d)(3): 5% of the first $20,000, max $1,000).
  # 30,000 of contributions -> 5% x 20,000 = 1,000
  run_case('IL', 2024, list(agi = 60000, char_cash = 30000),
           expect = list(st_char_credit = 1000),
           law_overrides = list(st_credits.char_credit_rate = 0.05,
                                st_credits.char_credit_base_cap = 20000),
           label = 'MACH-3 charitable credit on capped contributions')

  # MACH-4/MACH-4b: flat-dollar itemized cap with exempt components
  # (OK 68 O.S. 2358(E)(3)(b): $17,000, charity and medical exempt). Host
  # MD 2019, whose itemized total for this unit is medical 10,000 + mortgage
  # 20,000 + charity 30,000 + property min(15,000, 10,000) = 70,000.
  # With medical and charity exempt: exempt 40,000, remainder 30,000 capped to
  # 17,000 -> 57,000. With nothing exempt: min(17,000, 70,000) = 17,000
  md_item_unit = list(agi = 200000, itemizing = 1, item_ded = 70000,
                      item_ded_ex_limits = 70000, med_item_ded = 10000,
                      mort_int_item_ded = 20000, char_item_ded = 30000,
                      salt_item_ded = 10000, salt_inc_sales = 25000,
                      salt_prop = 15000, std_ded = 24400)
  run_case('MD', 2019, md_item_unit,
           expect = list(st_item_ded = 57000),
           law_overrides = list(st_ded.item_flat_cap = 17000,
                                st_ded.item_flat_cap_excl_medical = 1,
                                st_ded.item_flat_cap_excl_charity = 1),
           label = 'MACH-4 flat itemized cap with medical and charity exempt')
  run_case('MD', 2019, md_item_unit,
           expect = list(st_item_ded = 17000),
           law_overrides = list(st_ded.item_flat_cap = 17000),
           label = 'MACH-4b flat itemized cap with nothing exempt')

  # MACH-5: per-dependent deduction excluding the FIRST dependent
  # (NM 7-2-39: "Subtract 1 from total dependents"). Host NC 2024, whose
  # table gives 2,500 per child at 50,000 of joint AGI: 3 dependents pay
  # 7,500 without the offset and 5,000 with it
  run_case('NC', 2024,
           list(filing_status = 2, age2 = 40, agi = 50000, n_dep = 3,
                n_dep_ctc = 3, dep_age1 = 4, dep_age2 = 8, dep_age3 = 10),
           expect = list(st_child_ded = 5000),
           law_overrides = list(st_child_ded.count_offset = 1),
           label = 'MACH-5 child deduction excluding the first dependent')

  # MACH-6: upper age bound on the childless earned-income credit (DC's
  # worksheet: "at least age 25, but not age 65"). Host CA 2024, where a
  # childless 70-year-old with 10,000 of wages otherwise receives $202 of
  # CalEITC; the ceiling makes them ineligible
  run_case('CA', 2024, list(agi = 10000, age1 = 70, wages1 = 10000,
                            ei1 = 10000),
           expect = list(st_earned_credit = 0),
           law_overrides = list(st_credits.earned_credit_age_max = 64),
           label = 'MACH-6 childless earned-credit age ceiling')

  # MACH-7: a SEVEN-tier AGI-tiered child credit (NM 7-2-18.34 publishes seven
  # bands where the calculator used to hard-code three). Host NC 2017, whose
  # own ladder is replaced here by NM's TY2023 table. AGI 120,000 lands in the
  # fifth band (100,001-200,000) at $75 per child, x 2 children = 150.
  # Before the n-tier generalization a fourth bound was accepted by the
  # parameter-name validator and then silently ignored, so this unit would
  # have received 0
  nm_tiers = list(st_credits.ctc_tier1_bound = 25000,
                  st_credits.ctc_tier2_bound = 50000,
                  st_credits.ctc_tier3_bound = 75000,
                  st_credits.ctc_tier4_bound = 100000,
                  st_credits.ctc_tier5_bound = 200000,
                  st_credits.ctc_tier6_bound = 350000,
                  st_credits.ctc_tier7_bound = Inf,
                  st_credits.ctc_tier_amounts1 = 600,
                  st_credits.ctc_tier_amounts2 = 400,
                  st_credits.ctc_tier_amounts3 = 200,
                  st_credits.ctc_tier_amounts4 = 100,
                  st_credits.ctc_tier_amounts5 = 75,
                  st_credits.ctc_tier_amounts6 = 50,
                  st_credits.ctc_tier_amounts7 = 25)
  run_case('NC', 2017,
           list(filing_status = 2, age2 = 40, agi = 120000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, std_ded = 12700),
           expect = list(st_ctc = 150),
           law_overrides = nm_tiers,
           label = 'MACH-7 seven-tier child credit selects the fifth band')

  # MACH-7b: the top tier is unbounded (NM's seventh band is "over $350,000"),
  # so a $2,000,000 unit still receives $25 per child rather than dropping to
  # zero the way a state with a finite top bound does. This is the semantic
  # that stops st_band_index_upper from being usable here: CO must fall to
  # zero above its last bound, NM must not
  run_case('NC', 2017,
           list(filing_status = 2, age2 = 40, agi = 2000000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, std_ded = 12700),
           expect = list(st_ctc = 50),
           law_overrides = nm_tiers,
           label = 'MACH-7b unbounded top tier stays eligible')

  # MACH-7c: the same host with only THREE tiers declared must still fall to
  # zero above its third bound -- the case that a naive tier count would break
  # by selecting a fourth tier out of a frame widened by another state
  run_case('NC', 2017,
           list(filing_status = 2, age2 = 40, agi = 120000, n_dep = 2,
                n_dep_ctc = 2, dep_age1 = 5, dep_age2 = 8, std_ded = 12700),
           expect = list(st_ctc = 0),
           law_overrides = list(st_credits.ctc_tier1_bound = 25000,
                                st_credits.ctc_tier2_bound = 50000,
                                st_credits.ctc_tier3_bound = 75000,
                                st_credits.ctc_tier_amounts1 = 600,
                                st_credits.ctc_tier_amounts2 = 400,
                                st_credits.ctc_tier_amounts3 = 200),
           label = 'MACH-7c three declared tiers stay ineligible above the top')

  # MACH-8: per-child phase-out (VT's CTC pays $1,000 per child age 5 or under,
  # reduced by $20 per $1,000 of AGI over $125,000, the reduction applied to
  # EACH child's amount -- research/source_packets/vt.md). Host NY 2025, the style-2
  # state, with VT's table substituted. MFJ, two children aged 2 and 4, AGI
  # $145,000: excess 20,000 -> 20 steps x $20 = $400 reduction, so per-child
  # gives 2 x (1000 - 400) = 1,200 where reducing the aggregate once gives
  # 2,000 - 400 = 1,600
  vt_ctc = list(st_credits.ctc_style = 2,
                st_credits.ctc_tier1_bound = NA_real_,
                st_credits.ctc_young_age_limit = 5,
                st_credits.ctc_young_amount = 1000,
                st_credits.ctc_old_amount = 0,
                st_credits.ctc_max_child_age = 16,
                st_credits.ctc_po_thresh = 125000,
                st_credits.ctc_po_rate = 0.02,
                st_credits.ctc_po_base = 1,
                st_credits.ctc_po_per_child = 1)
  vt_unit = function(agi) {
    list(filing_status = 2, age2 = 40, agi = agi, wages1 = agi, ei1 = agi,
         n_dep = 2, n_dep_ctc = 2, dep_age1 = 2, dep_age2 = 4)
  }
  run_case('NY', 2025, vt_unit(145000),
           expect = list(st_ctc = 1200),
           law_overrides = vt_ctc,
           label = 'MACH-8 per-child phase-out reduces each child separately')

  # MACH-8b: the floor is what makes the distinction matter. At AGI $185,000 the
  # reduction is 60 x $20 = $1,200, exceeding one child's $1,000, so per-child
  # zeroes the credit -- matching the statute's full phase-out at $175,000.
  # Reducing the aggregate would still pay 2,000 - 1,200 = $800 to a filer VT
  # has phased out entirely
  run_case('NY', 2025, vt_unit(185000),
           expect = list(st_ctc = 0),
           law_overrides = vt_ctc,
           label = 'MACH-8b per-child phase-out floors at zero per child')

  # MACH-8c: VT reduces "$20 for each $1,000, OR FRACTION THEREOF" while NY 2025
  # rounds the style-2 excess down, so the two need separate control. AGI
  # $145,500 is a partial 21st step: rounding up gives 21 x $20 = $420 and
  # 2 x (1000 - 420) = 1,160; MACH-8's exact-multiple case cannot see the
  # difference, which is why this one uses a fraction
  run_case('NY', 2025, vt_unit(145500),
           expect = list(st_ctc = 1160),
           law_overrides = c(vt_ctc, list(st_credits.ctc_po_round_up = 1)),
           label = 'MACH-8c stepped phase-out counts a partial step whole')

  # MACH-8d: the same return with the default rounding stays on 20 whole steps
  # ($400), so the flag is shown changing the answer rather than merely parsing
  run_case('NY', 2025, vt_unit(145500),
           expect = list(st_ctc = 1200),
           law_overrides = vt_ctc,
           label = 'MACH-8d default rounding drops the partial step')

  # MACH-9: child and care credits as ALTERNATIVES (OK 68 O.S. 2357.43 grants
  # the greater of 20% of the federal CDCC and 5% of the federal CTC). Same unit
  # in both directions, so the election is shown choosing each leg in turn.
  # NY 2025's style-2 CTC pays 1,330 against a 1,320 care credit (the IT-216
  # base: .22 x 6,000 of expenses at federal AGI 40,000, share 1.00), so the
  # care leg is zeroed
  greater_of_unit = list(filing_status = 2, age2 = 40, agi = 40000,
                         wages1 = 25000, ei1 = 25000, wages2 = 15000,
                         ei2 = 15000, n_dep = 2, n_dep_ctc = 2, dep_age1 = 2,
                         dep_age2 = 4, care_exp = 6000, cdctc_nonref = 1200,
                         cdctc_ref = 0, ctc_nonref = 4000, ctc_ref = 0)
  run_case('NY', 2025, greater_of_unit,
           expect = list(st_ctc = 1330, st_cdctc = 0),
           law_overrides = list(st_credits.ctc_cdctc_greater_of = 1),
           label = 'MACH-9 greater-of keeps the larger child credit')

  # MACH-9b: the same unit under NY 2017, whose style-1 CTC pays only 330, so
  # the election runs the other way and the child leg is zeroed. Both legs stay
  # reported as claimed, which is what lets the downstream refundable /
  # nonrefundable split stay ignorant of the election
  run_case('NY', 2017, greater_of_unit,
           expect = list(st_ctc = 0, st_cdctc = 1320),
           law_overrides = list(st_credits.ctc_cdctc_greater_of = 1),
           label = 'MACH-9b greater-of keeps the larger care credit')

  #--------------------------------------------------------------------------
  # Structural smoke test: a coarse grid of units through every broad-IIT
  # baseline state and several years must produce finite, non-NA results
  #--------------------------------------------------------------------------

  grid = expand_grid(
    filing_status = c(1, 2, 3, 4),
    agi_level     = c(-5000, 0, 15000, 60000, 250000, 1500000, 30000000),
    age1          = c(30, 68),
    n_dep         = c(0, 2)
  ) %>%
    pmap_dfr(function(filing_status, agi_level, age1, n_dep) {
      st_test_unit(list(
        filing_status = filing_status, agi = agi_level,
        txbl_inc = pmax(0, agi_level - 15000), age1 = age1,
        age2 = if (filing_status == 2) age1 else NA_integer_,
        n_dep = n_dep,
        dep_age1 = if (n_dep > 0) 3L else NA_integer_,
        dep_age2 = if (n_dep > 1) 9L else NA_integer_,
        eitc = if (agi_level > 0 & agi_level < 40000 & n_dep > 0) 4000 else 0,
        txbl_ss = if (age1 >= 65) 10000 else 0,
        salt_prop = if (agi_level >= 60000) 6000 else 0,
        itemizing = agi_level >= 250000,
        item_ded = if (agi_level >= 250000) 50000 else 0,
        item_ded_ex_limits = if (agi_level >= 250000) 50000 else 0,
        salt_item_ded = if (agi_level >= 250000) 10000 else 0,
        char_item_ded = if (agi_level >= 250000) 20000 else 0,
        # Earner split and care expenses so two-earner machinery (JFC,
        # marriage/two-earner credits, combined_sep) and CDCTC families
        # activate in the coverage layer below
        wages1 = pmax(0, agi_level) * if (filing_status == 2) 0.6 else 1,
        wages2 = pmax(0, agi_level) * if (filing_status == 2) 0.4 else 0,
        ei1    = pmax(0, agi_level) * if (filing_status == 2) 0.6 else 1,
        ei2    = pmax(0, agi_level) * if (filing_status == 2) 0.4 else 0,
        cdctc_nonref = if (n_dep > 0 & agi_level > 0) 400 else 0,
        care_exp     = if (n_dep > 0 & agi_level > 0) 3000 else 0,
        std_ded = 14600
      ))
    })

  # NH/TN (narrow investment taxes) and WA (LTCG excise + WFTC) are swept
  # with everyone else; their structural assertion runs on the net
  # individual liability, which routes through their special programs
  smoke_states = c('IL', 'CO', 'NY', 'AZ', 'GA', 'NC', 'IN', 'KY', 'MI',
                   'CA', 'ND', 'SC', 'CT', 'VA', 'UT', 'OH', 'PA', 'ID',
                   'MN', 'MD', 'WI', 'NH', 'TN', 'WA', 'KS', 'DE', 'RI',
                   'WV', 'NM', 'VT', 'OK', 'DC', 'NE', 'HI', 'ME', 'MO', 'AL', 'OR',
                   'MA', 'NJ', 'AR', 'MS', 'MT', 'LA', 'IA')
  smoke_active = list()
  for (st in smoke_states) {
    active = character()
    for (yr in c(2017, 2021, 2024, 2026, 2030)) {
      law_slice = law %>%
        filter(state == st, year == yr) %>%
        select(-state, -year)
      out = grid %>%
        left_join(law_slice, by = 'filing_status') %>%
        do_state_taxes(law_mfs = law_slice %>%
                                   filter(filing_status == 3) %>%
                                   select(-filing_status))
      stopifnot(
        'smoke: NA liability'  = !anyNA(out$liab_st_iit),
        'smoke: infinite liab' = all(is.finite(out$liab_st_iit)),
        'smoke: NA net liab'   = !anyNA(out$liab_st_individual_net),
        'smoke: infinite net'  = all(is.finite(out$liab_st_individual_net)),
        'smoke: NA filer flag' = !anyNA(out$st_filer)
      )
      active = union(active, coverage_outputs[
        map_lgl(coverage_outputs, ~ any(abs(out[[.x]]) > 1e-9, na.rm = T))
      ])
    }
    smoke_active[[st]] = active
  }
  message('test_state_calc smoke grid: PASSED (', nrow(grid), ' units x ',
          length(smoke_states), ' states x 5 years)')

  #--------------------------------------------------------------------------
  # Worksheet coverage (review item #9a): any credit family the smoke grid
  # activates for a state must also be exercised (nonzero) by at least one
  # of that state's hand-computed worksheet cases. Waivers name pairs where
  # the family is pinned some other way or synthetic inputs cannot reach
  # it; each carries a reason and the list should shrink over time.
  #--------------------------------------------------------------------------
  coverage_waivers = list()
  coverage_gaps = character()
  for (st in smoke_states) {
    exercised = c(case_exercised$sets[[st]], coverage_waivers[[st]])
    missing = setdiff(smoke_active[[st]], exercised)
    if (length(missing) > 0) {
      coverage_gaps = c(coverage_gaps,
                        paste0(st, ': ', paste(missing, collapse = ' ')))
    }
  }
  if (length(coverage_gaps) > 0) {
    stop('worksheet coverage gaps (smoke-active credit families with no ',
         'exercising hand-computed case):\n  ',
         paste(coverage_gaps, collapse = '\n  '))
  }
  message('test_state_calc worksheet coverage: PASSED')

  #--------------------------------------------------------------------------
  # Continuity sweep (review item #9b): pre-refundable-transfer liability
  # for a single wage-only filer must move by no more than a per-state
  # jump allowance per $500 of AGI. The default allowance covers the
  # steepest legitimate combined slope (bracket rate + credit phase-out,
  # e.g. MN's 5.35% + 9% childless WFC phase-out); states with published
  # discontinuities carry documented allowances. Anything larger is a
  # mis-encoded bracket bound, band edge, or cliff.
  #--------------------------------------------------------------------------
  sweep_step = 500
  sweep_agis = seq(0, 300000, by = sweep_step)
  sweep_grid = map_dfr(sweep_agis, function(x) {
    st_test_unit(list(agi = x, txbl_inc = pmax(0, x - 14600),
                      age1 = 30, wages1 = x, ei1 = x, std_ded = 14600))
  })
  sweep_allow = c(
    IL = 175,   # exemption disallowance cliff at $250k (2,775 x 4.95% + step)
    NY = 350,   # recapture segment entry at the 215,400 bracket: +327.45
                #   verified worksheet-true 2026-08-11 (supplemental-tax
                #   incremental benefit 1,830.90 x 0.162 phase + rate step;
                #   our endpoints match the IT-201 computation exactly and
                #   PE 1.775.7 concurs within cents)
    KY = 160,   # Table C family-size band edges at low MGI
    CT = 200,   # Table A exemption steps + Table D stepped recapture
                #   ($122.50/segment observed, pinned by CT-8)
    VA = 320,   # no-tax-below cliff (full tax owed at the VAGI threshold)
    NJ = 150,   # no-tax-below cliff (N.J.S.A. 54A:2-4): at the single
                #   $10,000 threshold the full tax on gross income less the
                #   $1,000 exemption falls due at once, 1.4% x 9,500 = 133.
                #   Pinned by NJ-1c/1e
    RI = 225,   # stepped std-deduction AND exemption phase-out (R.I.G.L.
                #   44-30-2.6: 20% of each per increment of modified AGI over
                #   one shared threshold, so both drop together at every
                #   boundary): 0.20 x (10,550 + 4,950) = 3,100 of base at
                #   5.99% = 185.69 in 2024, plus the marginal step; four such
                #   boundaries plus the zero-out cliff. Pinned by RI-2/RI-2b
    KS = 175,   # statutory low-income zero-tax cliff through 2023 (K.S.A.
                #   79-32,110: "not over $X: 0%", next band taxes the FULL
                #   amount; single $145 at TI 5,000 in 2017, $77.50 at
                #   2,500 in 2018-23; booklet-table-verified; KS-2/2b)
    OH = 400,   # zero-bracket base-amount cliff (statutory; tax owed on
                #   the first taxed dollar from 2019, OH-3)
    IA = 200,   # single filers' low-income tax reduction (form 41-146):
                #   tax capped at income less $9,000, a 100% phase-in, so
                #   just above the threshold tax rises $1 per $1 until the
                #   cap meets the schedule tax ($107.80 across $9,000 ->
                #   $9,500 in 2017). Pinned by IA-16
    MD = 500,   # poverty level credit CLIFF (10-709, Worksheet 18B: income
                #   must be below the guideline; no taper), so the whole
                #   credit, capped at tax, vanishes at the one-person
                #   guideline -- $300 in 2017, $460 in 2024 across the $15,000 -> $15,500 step (tax at
                #   $15,060 less the 50% EIC). Was 130 for the banded
                #   exemption steps at $100k/$125k/$150k. Pinned by MD-12
    HI = 450,   # Worksheet A-2 CLIFF at $100,000 single: the whole state
                #   income tax deduction (the unit's own Hawaii tax, ~$5,300 at
                #   that income, against a $2,200 standard deduction) is denied
                #   in one step -- $421 in 2017 for the sweep unit including the
                #   8.25% bracket slope (raised from 160 on 2026-10-15 with
                #   st_ded.salt_own_tax_impute; HI-10). The N-311 food-credit
                #   band edges ($110 at most) sit well inside it
    AR = 150,   # recapture-tail cliffs: through TY2021 the DFA bracket memo's
                #   minus adjustment drops $100 at each tail-row boundary, so a
                #   $500 sweep step spanning one boundary jumps $100 plus
                #   6.9% x 500 = $134.50. Published law, not a modelling
                #   artefact -- pinned by AR-5. (The larger whole-income table
                #   NOTCH, about $180 in TY2020, falls in a year the sweep does
                #   not visit; it is pinned by AR-2a/AR-2b instead)
    OR = 300    # exemption credit CLIFF at $100,000 of federal AGI (ORS
                #   316.085: the credit "isn't allowed" above the threshold,
                #   with no taper), so the whole per-exemption credit vanishes
                #   in one step -- $197 in 2017 rising to $249 in 2024 for the
                #   one-exemption sweep unit, plus the within-step bracket
                #   slope. Pinned exactly by OR-3a/OR-3b
  )
  sweep_default = sweep_step * 0.20 + 5
  for (st in smoke_states) {
    allow = max(sweep_default, sweep_allow[st], na.rm = T)
    for (yr in c(2017, 2024)) {
      law_slice = law %>%
        filter(state == st, year == yr) %>%
        select(-state, -year)
      out = sweep_grid %>%
        left_join(law_slice, by = 'filing_status') %>%
        do_state_taxes(
          credit_tables = state_credit_tables_for_year(credit_tables, st, yr)
        )
      liab = out$liab_st_iit + out$liab_st_narrow_iit + out$liab_st_ltcg_excise
      jumps = abs(diff(liab))
      if (any(jumps > allow)) {
        b = which.max(jumps)
        stop(sprintf(
          'continuity: %s %s jumps %.2f (> allowance %.0f) at AGI %d -> %d',
          st, yr, jumps[b], allow, sweep_agis[b], sweep_agis[b + 1]))
      }
    }
  }
  message('test_state_calc continuity sweep: PASSED (',
          length(sweep_agis), ' points x ', length(smoke_states),
          ' states x 2 years)')

  # Subset-states regression: a law table built WITHOUT a given state lacks
  # that state's feature columns entirely (not just NA cells); the calculator
  # must handle both shapes (real-run failure: IL+NY slice missing CO's
  # ctc_tier_shares columns)
  for (subset_states in list(c('IL', 'NY'), 'CO', 'NY', c('AZ', 'NC'))) {
    law_sub = build_state_tax_law(
      states  = subset_states,
      years   = 2024,
      indexes = expand_grid(series = c('cpi', 'chained_cpi'), year = 1980:2036) %>%
                mutate(growth = 0.025)
    )
    for (st in subset_states) {
      out = grid %>%
        left_join(law_sub %>%
                    filter(state == st) %>%
                    select(-state, -year),
                  by = 'filing_status') %>%
        do_state_taxes(law_mfs = law_sub %>%
                                   filter(state == st, filing_status == 3) %>%
                                   select(-state, -year, -filing_status))
      stopifnot('subset-states: NA liability' = !anyNA(out$liab_st_iit))
    }
  }
  message('test_state_calc subset-states regression: PASSED')

  # No-broad-IIT zero stubs: these jurisdictions are safe to include in
  # states = all because they generate no state IIT liability and no state
  # filer flag across the model window. NH/TN/WA are intentionally excluded:
  # they have special non-broad taxes or credits that need custom modeling.
  no_broad_zero_states = c('AK', 'FL', 'NV', 'SD', 'TX', 'WY')
  law_zero = build_state_tax_law(
    states  = no_broad_zero_states,
    years   = 2017:2035,
    indexes = expand_grid(series = c('cpi', 'chained_cpi'), year = 1980:2036) %>%
              mutate(growth = 0.025)
  )
  for (st in no_broad_zero_states) {
    for (yr in c(2017, 2021, 2024, 2026, 2030)) {
      out = grid %>%
        left_join(law_zero %>%
                    filter(state == st, year == yr) %>%
                    select(-state, -year),
                  by = 'filing_status') %>%
        do_state_taxes(law_mfs = law_zero %>%
                                   filter(state == st, year == yr,
                                          filing_status == 3) %>%
                                   select(-state, -year, -filing_status))
      stopifnot(
        'no-broad-IIT stub: nonzero liability' = all(out$liab_st_iit == 0),
        'no-broad-IIT stub: state filer flagged' = !any(out$st_filer)
      )
    }
  }
  message('test_state_calc no-broad-IIT zero stubs: PASSED')

  #--------------------------------------------------------------------------
  # Pass-through entity taxes (calc_st_ptet; design in
  # research/state_tax/ptet/ptet_methodology.md sections 3 to 5, decision S48)
  #--------------------------------------------------------------------------

  # One owner, single, REPORTING $1,000,000 of S-corporation income and
  # nothing else, itemizing with $50,000 of state income tax against a
  # $10,000 SALT cap, at the 37% federal bracket. If the entity elected in a
  # state with PTET rate r, the reported income is net of the PTET, so the
  # PTET is r / (1 - r) x 1,000,000. Electing always gains here: none of the
  # state tax would have been deductible. Each state is compared with the
  # same owner under the legacy mode, where the state calculator has no PTET.
  ptet_case = function(st, yr, mode, overrides = list(), ptet_law = law) {
    unit = st_test_unit(modifyList(list(
      agi = 1000000, txbl_inc = 950000, scorp = 1000000, part_scorp = 1000000,
      sch_e = 1000000, sstb_scorp = 0, sstb_part = NA_real_,
      itemizing = 1, salt_inc_sales = 50000, r.salt_workaround = 0.5,
      ptet.mode = mode, ptet.gain_threshold = 0, ptet.takeup_part = 1,
      ptet.takeup_scorp = 1, item.salt_limit = 10000, item.salt_floor = 10000,
      item.salt_floor_thresh = Inf, item.salt_po_rate = 0,
      item.salt_workaround_allowed_part = 1,
      item.salt_workaround_allowed_sstb = 1,
      item.salt_workaround_allowed_non_sstb = 1,
      ord.brackets1 = 0, ord.rates1 = 0.10,
      ord.brackets2 = 609350, ord.rates2 = 0.37), overrides))
    law_of = function(fs) ptet_law %>%
      filter(state == st, year == yr, filing_status == fs) %>%
      select(-state, -year, -filing_status)
    unit %>%
      bind_cols(law_of(1)) %>%
      do_state_taxes(
        credit_tables = state_credit_tables_for_year(credit_tables, st, yr),
        law_mfs       = law_of(3))
  }
  ptet_check = function(label, got, expected, tol = 0.01) {
    if (abs(got - expected) > tol) {
      stop(sprintf('%s: got %.4f, expected %.4f', label, got, expected))
    }
  }

  for (st in c('NY', 'CT', 'WI', 'PA')) {
    legacy  = ptet_case(st, 2024, PTET_MODE_LEGACY)
    elected = ptet_case(st, 2024, PTET_MODE_REPORTED)

    expected = switch(st,
      # Credit state with a statutory add-back: 0.109 / 0.891 x 1,000,000 =
      # 122,334.46; state income rises by it and the credit is all of it
      NY = list(st_ptet = 122334.46, st_ptet_credit = 122334.46,
                agi_change = 122334.46),
      # Credit state without an add-back: 0.0699 / 0.9301 x 1,000,000 =
      # 75,153.21; state income stays as reported; the credit is 87.5% of it
      CT = list(st_ptet = 75153.21, st_ptet_credit = 65759.06, agi_change = 0),
      # Exclusion state: 0.079 / 0.921 x 1,000,000 = 85,776.33 paid by the
      # entity; the owner excludes the reported 1,000,000 and gets no credit
      WI = list(st_ptet = 85776.33, st_ptet_credit = 0, agi_change = -1000000),
      # No PTET: nothing happens
      PA = list(st_ptet = 0, st_ptet_credit = 0, agi_change = 0)
    )
    ptet_check(paste(st, 'st_ptet'), elected$st_ptet, expected$st_ptet)
    ptet_check(paste(st, 'st_ptet_credit'), elected$st_ptet_credit,
               expected$st_ptet_credit)
    ptet_check(paste(st, 'st_agi change'), elected$st_agi - legacy$st_agi,
               expected$agi_change)
    ptet_check(paste(st, 'legacy st_ptet'), legacy$st_ptet, 0)
    if (st == 'PA' && !isTRUE(all.equal(elected, legacy))) {
      stop('PA: a state without a PTET changed under ptet.mode 1')
    }
  }

  # The same record elects in New York and not in Texas, which has no income
  # tax: its Texas share is untouched
  law_tx = build_state_tax_law(
    states  = 'TX', years = 2024,
    indexes = expand_grid(series = 'cpi', year = 2015:2036) %>%
              mutate(growth = 0.025))
  ptet_check('TX st_ptet',
             ptet_case('TX', 2024, PTET_MODE_REPORTED, ptet_law = law_tx)$st_ptet, 0)

  # No election: before enactment (NY's PTET starts in 2021); with a draw
  # above take-up; with no SALT cap, where the owner would deduct the state
  # tax anyway (credit of 100%, so the gain is zero); for a standard-deduction
  # filer the gain is the whole PTET, so the election stands
  ptet_check('NY 2020', ptet_case('NY', 2020, PTET_MODE_REPORTED)$st_ptet, 0)
  ptet_check('NY draw above take-up',
             ptet_case('NY', 2024, PTET_MODE_REPORTED,
                       list(ptet.takeup_scorp = 0.4))$st_ptet, 0)
  ptet_check('NY no SALT cap',
             ptet_case('NY', 2024, PTET_MODE_REPORTED,
                       list(item.salt_limit = Inf, item.salt_floor = 0))$st_ptet, 0)
  ptet_check('NY standard deduction',
             ptet_case('NY', 2024, PTET_MODE_REPORTED,
                       list(itemizing = 0, item.salt_limit = Inf,
                            item.salt_floor = 0))$st_ptet, 122334.46)
  ptet_check('NY scenario switch off',
             ptet_case('NY', 2024, PTET_MODE_REPORTED,
                       list(item.salt_workaround_allowed_non_sstb = 0))$st_ptet, 0)
  message('test_state_calc pass-through entity taxes: PASSED')

  message('test_state_calc: ALL TESTS PASSED')
  invisible(TRUE)
}



st_test_unit = function(overrides = list()) {

  #----------------------------------------------------------------------------
  # Builds a one-row synthetic post-federal tax unit with neutral defaults
  # for every variable the state calculator requires; overrides applied on
  # top.
  #
  # Parameters:
  #   - overrides (list) : named values replacing the defaults
  #
  # Returns: one-row tibble (df).
  #----------------------------------------------------------------------------

  # 0/1 numerics for flag variables, mirroring the production microdata
  # (the calculator must accept both; regression for a real-data failure)
  unit = list(
    filing_status = 1, filer = 1, dep_status = 0,
    age1 = 40, age2 = NA_integer_, blind1 = 0, blind2 = NA_real_,
    n_dep = 0, n_dep_ctc = 0, dep_age1 = NA_integer_, dep_age2 = NA_integer_,
    dep_age3 = NA_integer_,
    agi = 0, txbl_inc = 0, itemizing = 0,
    exempt_int = 0, state_ref = 0, gross_ss = 0, txbl_ss = 0,
    txbl_int = 0, div_ord = 0, div_pref = 0, kg_lt = 0, kg_st = 0,
    kg_lt_carryover = 0, kg_st_carryover = 0,
    txbl_kg = 0, kg_pref = 0, wages1 = 0, wages2 = 0, sole_prop = 0, part_active = 0,
    sole_prop1 = 0, sole_prop2 = 0, farm1 = 0, farm2 = 0, part_se1 = 0, part_se2 = 0,
    part_passive = 0, scorp = 0, farm = 0, rent = 0, other_gains = 0,
    part = 0, part_active_loss = 0, part_passive_loss = 0, net_rent = 0, rent_loss = 0,
    net_estate = 0,
    # federal childless EITC parameters (TY2022), for the state age-band credit
    eitc.pi_rate_0 = 0.0765, eitc.pi_end_0 = 7320, eitc.po_rate_0 = 0.0765,
    eitc.po_thresh_0 = 9160, eitc.min_age = 25, eitc.max_age = 64, eitc.inv_inc_limit = 10300,
    # federal 1/2/3+-child EITC parameters (TY2022), for state recomputations
    eitc.pi_rate_1 = 0.34, eitc.pi_end_1 = 10980, eitc.po_rate_1 = 0.1598,
    eitc.pi_rate_2 = 0.40, eitc.pi_end_2 = 15410, eitc.po_rate_2 = 0.2106,
    eitc.pi_rate_3 = 0.45, eitc.pi_end_3 = 15410, eitc.po_rate_3 = 0.2106,
    alimony = 0, other_inc = 0,
    sch_e = 0, part_scorp = 0, trad_contr_ira = 0, keogh_contr = 0, early_penalty = 0,
    alimony_exp = 0, se_health = 0, ei1 = 0, ei2 = 0, n_dep_eitc = 0,
    txbl_pens_dist = 0,
    txbl_ira_dist = 0, ot_ded = 0, tip_ded = 0, senior_ded = 0, auto_int_ded = 0, hsa_contr = 0,
    tips1 = 0, tips2 = 0, tips_lh1 = 0, tips_lh2 = 0, ot1 = 0, ot2 = 0,
    sl_int_ded = 0, ed_exp = 0,
    char_cash = 0, char_noncash = 0,
    item_ded = 0, item_ded_ex_limits = 0, salt_item_ded = 0,
    salt_inc_sales = 0, salt_prop = 0, salt_pers = 0,
    med_item_ded = 0, mort_int_item_ded = 0, inv_int_item_ded = 0,
    casualty_item_ded = 0, char_item_ded = 0, misc_item_ded = 0,
    other_item_ded = 0, std_ded = 0,
    eitc = 0, ctc_nonref = 0, ctc_ref = 0, cdctc_nonref = 0,
    cdctc_ref = 0, cdctc_potential = 0, cdctc_takeup = 1L, care_exp = 0, ui = 0,
    ftc = 0, ed_nonref = 0, savers_nonref = 0,
    liab_bc = 0, nonref = 0, ed_ref = 0, net_ptc = 0,
    liab_pr_ee = 0, liab_seca = 0, liab_seca_er = 0, liab_add_med = 0, liab_niit = 0, excess_ptc = 0,
    rebate = 0
  )
  for (v in names(overrides)) {
    unit[[v]] = overrides[[v]]
  }
  # Federal earned income follows the per-spouse amounts unless set
  if (is.null(unit$ei)) {
    unit$ei = unit$ei1 + unit$ei2
  }
  # As-if-itemizing amounts mirror the plain component overrides unless a
  # case sets the _potential name itself (production: do_taxes.R preserves
  # these before zeroing the as-claimed columns for non-itemizers)
  for (v in c('item_ded', 'item_ded_ex_limits', 'salt_item_ded',
              'med_item_ded', 'mort_int_item_ded', 'inv_int_item_ded',
              'casualty_item_ded', 'char_item_ded', 'misc_item_ded',
              'other_item_ded', 'std_ded')) {
    pot = paste0(v, '_potential')
    if (is.null(unit[[pot]])) {
      unit[[pot]] = unit[[v]]
    }
  }
  as_tibble(unit)
}
