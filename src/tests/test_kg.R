#---------------------------------------------------------------
# Unit test: Schedule D netting with capital loss carryovers
#
# Verifies that calc_kg() subtracts each prior-year loss carryover
# from this year's net gain of the same term before netting the
# two terms, and that read_microdata() sets carryovers to zero for
# files without them. main.R sources this file with the rest of
# src/, which runs the tests.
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


# Run tests
test_carryover_netting()
test_long_term_carryover()
test_missing_carryover_columns()
cat("All capital gains tests passed.\n")
