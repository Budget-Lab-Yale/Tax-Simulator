#---------------------------------------------------------------
# Unit tests: Schedule D netting with capital loss carryovers
#
# Verifies that calc_kg() and the state calculator subtract each
# prior-year loss carryover from this year's net gain of the same
# term, and that read_microdata() sets carryovers to zero for
# files without them.
#
# Defines functions only. Run manually:
#   module load R/4.4.2-gfbf-2024a
#   Rscript -e "
#     suppressPackageStartupMessages(invisible(capture.output(
#       lapply(readLines('./requirements.txt'), library, character.only = T))));
#     return_vars = list();
#     list.files('./src', recursive = T, pattern = '\\.[Rr]$') %>%
#       walk(~ if (. != 'main.R' && !startsWith(., 'slurm/') && !startsWith(., 'behavior/')) source(file.path('./src/', .)));
#     test_kg()"
#---------------------------------------------------------------


test_carryover_netting = function() {

  # Construct a return with:
  #   - $5,000 short-term gain this year
  #   - $20,000 short-term loss carried over from prior years
  #   - $10,000 long-term gain this year
  #
  # Expected (Schedule D):
  #   - short-term net = 5,000 - 20,000 = -15,000 (line 7)
  #   - long-term net  = 10,000             (line 15)
  #   - overall net    = -5,000             (line 16)
  #   - amount in AGI  = -3,000 after the loss limit
  #   - preferred-rate amount = max(0, min(10,000, -5,000)) = 0
  tax_unit = tibble(
    kg_st             = 5000,
    kg_lt             = 10000,
    kg_st_carryover   = 20000,
    kg_lt_carryover   = 0,
    year              = 2019,
    agi.kg_loss_limit = 3000
  )

  limited   = calc_kg(tax_unit, fill_missings = T)
  unlimited = calc_kg(tax_unit %>% mutate(agi.kg_loss_limit = Inf), fill_missings = T)

  cat("Test: carryover is subtracted from its own term before netting\n")
  cat(sprintf("  Schedule D net (no loss limit): %.0f (expected -5000)\n", unlimited$txbl_kg))
  cat(sprintf("  Amount in AGI:                  %.0f (expected -3000)\n", limited$txbl_kg))
  cat(sprintf("  Preferred-rate amount:          %.0f (expected 0)\n", limited$kg_pref))

  stopifnot(
    "Schedule D net should be -5,000" = unlimited$txbl_kg == -5000,
    "Amount in AGI should be -3,000"  = limited$txbl_kg == -3000,
    "Preferred amount should be 0"    = limited$kg_pref == 0
  )

  cat("  PASSED\n\n")
}


test_long_term_carryover = function() {

  # A long-term carryover reduces the preferred-rate amount:
  # $10,000 long-term gain less a $4,000 long-term carryover leaves
  # $6,000, all of it preferred-rate and all of it in AGI
  tax_unit = tibble(
    kg_st             = 0,
    kg_lt             = 10000,
    kg_st_carryover   = 0,
    kg_lt_carryover   = 4000,
    year              = 2019,
    agi.kg_loss_limit = 3000
  )

  result = calc_kg(tax_unit, fill_missings = T)

  cat("Test: long-term carryover reduces the preferred-rate amount\n")
  cat(sprintf("  Amount in AGI:         %.0f (expected 6000)\n", result$txbl_kg))
  cat(sprintf("  Preferred-rate amount: %.0f (expected 6000)\n", result$kg_pref))

  stopifnot(
    "Amount in AGI should be 6,000"      = result$txbl_kg == 6000,
    "Preferred amount should be 6,000"   = result$kg_pref == 6000
  )

  cat("  PASSED\n\n")
}


test_missing_carryover_columns = function() {

  # A file without the carryover columns (production Tax-Data) reads
  # with both carryovers set to zero; a file with them keeps its values
  root = tempfile()
  dir.create(root)
  without = tibble(id = 1:2, kg_st = c(100, -50), kg_lt = c(0, 200))
  with    = without %>% mutate(kg_st_carryover = c(0, 70), kg_lt_carryover = c(30, 0))

  fwrite(without, file.path(root, 'tax_units_2019.csv'))
  fwrite(with,    file.path(root, 'tax_units_2020.csv'))

  read_without = read_microdata(root, 2019)
  read_with    = read_microdata(root, 2020)

  cat("Test: files without carryover columns read with zero carryovers\n")

  stopifnot(
    "Missing carryovers should read as zero" =
      all(read_without$kg_st_carryover == 0) & all(read_without$kg_lt_carryover == 0),
    "Other columns should be unchanged" =
      all(read_without$kg_st == without$kg_st) & all(read_without$kg_lt == without$kg_lt),
    "Supplied carryovers should be kept" =
      all(read_with$kg_st_carryover == with$kg_st_carryover) &
      all(read_with$kg_lt_carryover == with$kg_lt_carryover)
  )

  unlink(root, recursive = T)
  cat("  PASSED\n\n")
}


test_state_schedule_d = function() {

  #----------------------------------------------------------------------------
  # Checks that state taxes see capital gains as on the federal Schedule D: a
  # return with this year's gains and a carryover pays the same state tax as
  # one whose gains already have the carryover subtracted. Covers the states
  # with their own capital gains rules, in a year before and after the rules
  # added from 2022 (WA excise, MD surtax, MT preferred rate, MN investment
  # income tax).
  #
  # Returns: TRUE invisibly if all tests pass (throws otherwise).
  #----------------------------------------------------------------------------

  states = c('WA', 'MD', 'MT', 'MN', 'ND', 'SC', 'VT', 'WI', 'MI', 'GA', 'MA',
             'PA', 'NJ', 'AL', 'AR', 'MS', 'NM', 'MO', 'DE', 'NY')
  years  = c(2019, 2025)
  law = build_state_tax_law(
    states  = states,
    years   = years,
    indexes = expand_grid(series = c('cpi', 'chained_cpi'), year = 1980:2036) %>%
              mutate(growth = 0.025)
  )
  credit_tables = attr(law, 'credit_tables')

  # Two married couples aged 70: one with a large long-term gain, one whose
  # short-term carryover turns a small gain into a net loss
  base = bind_rows(
    st_test_unit(list(filing_status = 2, age2 = 70, wages1 = 150000,
                      wages2 = 50000, ei1 = 150000, ei2 = 50000,
                      agi = 1500000, txbl_inc = 1450000)),
    st_test_unit(list(filing_status = 2, age2 = 70, wages1 = 60000,
                      wages2 = 20000, ei1 = 60000, ei2 = 20000,
                      agi = 77000, txbl_inc = 50000))
  ) %>%
    mutate(age1 = 70, blind2 = 0, txbl_int = 5000)

  with_carryover = base %>%
    mutate(kg_st = c(20000, 1000), kg_lt = c(1500000, 2000),
           kg_st_carryover = c(30000, 10000), kg_lt_carryover = c(200000, 0))
  netted = with_carryover %>%
    mutate(kg_st = kg_st - kg_st_carryover, kg_lt = kg_lt - kg_lt_carryover,
           kg_st_carryover = 0, kg_lt_carryover = 0)
  ignored = with_carryover %>%
    mutate(kg_st_carryover = 0, kg_lt_carryover = 0)

  run = function(units, st, yr) {
    law_st = law %>% filter(state == st, year == yr) %>% select(-state, -year)
    units %>%
      left_join(law_st, by = 'filing_status') %>%
      do_state_taxes(
        credit_tables = state_credit_tables_for_year(credit_tables, st, yr),
        law_mfs       = law_st %>%
                          filter(filing_status == 3) %>%
                          select(-filing_status)
      )
  }

  cat("Test: state taxes see capital gains net of carryovers\n")
  n_differ = 0
  for (st in states) {
    for (yr in years) {
      a = run(with_carryover, st, yr)
      b = run(netted, st, yr)
      z = run(ignored, st, yr)
      for (v in names(a)) {
        if (is.numeric(a[[v]]) && any(abs(a[[v]] - b[[v]]) > 1e-9)) {
          stop(sprintf('%s %d: %s differs with and without the carryover netted',
                       st, yr, v))
        }
      }
      n_differ = n_differ + (abs(sum(a$liab_st_individual_net) -
                                 sum(z$liab_st_individual_net)) > 1e-9)
    }
  }
  cat(sprintf("  %d state-years where the carryover changes state tax\n", n_differ))
  stopifnot("Carryovers should change some state's tax" = n_differ > 0)

  cat("  PASSED\n\n")
  invisible(TRUE)
}


test_kg = function() {

  #----------------------------------------------------------------------------
  # Runs all capital gains carryover tests.
  #
  # Returns: TRUE invisibly if all tests pass (throws otherwise).
  #----------------------------------------------------------------------------

  test_carryover_netting()
  test_long_term_carryover()
  test_missing_carryover_columns()
  test_state_schedule_d()
  cat("All capital gains tests passed.\n")
  invisible(TRUE)
}
