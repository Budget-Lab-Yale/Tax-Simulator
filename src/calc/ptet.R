#------------------------------------------------------------------
# ptet.R
#
# Pass-through entity taxes (PTET): elective state income taxes paid
# by partnerships and S corporations on their owners' shares, which
# move owners' state tax out from under the federal SALT cap.
# Design: research/state_tax/ptet/ptet_methodology.md (decision S48)
# and research/state_tax/plan.md section 3.2. The state side is
# src/calc/state/st_ptet.R
#------------------------------------------------------------------

# Values of ptet.mode (config/scenarios/tax_law/default/ptet.yaml)
PTET_MODE_LEGACY   = 0   # do_salt_workaround_baseline(): a share of itemized SALT
PTET_MODE_REPORTED = 1   # microdata are reported amounts; no federal adjustment


calc_ptet = function(tax_units) {

  #----------------------------------------------------------------------------
  # Federal side of pass-through entity taxes in the baseline data prep.
  #
  # ptet.mode selects the method:
  #   0 : do_salt_workaround_baseline(), unchanged
  #   1 : nothing is moved. The microdata's pass-through income and itemized
  #       state income tax are reported amounts, already net of the PTET for
  #       owners whose entity elected (decision S48), so the file is the
  #       federal baseline as it stands. Who elected, and in which state, is
  #       attributed by the state calculator (calc_st_ptet())
  #
  # Parameters:
  #   - tax_units (df) : tibble of tax unit data, with tax law joined
  #
  # Returns: tibble of updated tax unit data, with salt_workaround_part and
  #          salt_workaround_scorp holding the amounts moved (df).
  #----------------------------------------------------------------------------

  mode = unique(tax_units$ptet.mode)
  if (length(mode) != 1 || !(mode %in% c(PTET_MODE_LEGACY, PTET_MODE_REPORTED))) {
    stop('calc_ptet(): ptet.mode must be ', PTET_MODE_LEGACY, ' or ',
         PTET_MODE_REPORTED, ' and constant within a year; got ',
         paste(mode, collapse = ', '))
  }
  if (mode == PTET_MODE_LEGACY) {
    return(do_salt_workaround_baseline(tax_units))
  }

  tax_units %>%
    mutate(salt_workaround_part = 0, salt_workaround_scorp = 0) %>%
    return()
}



# State PTET parameters the election reads (config/scenarios/tax_law/default/state/)
PTET_ELECTION_STATE_PARAMS = c('st_ptet.available', 'st_ptet.method',
                               'st_ptet.rate', 'st_ptet.rate_scorp',
                               'st_ptet.credit_share')


ptet_federal_position = function(tax_units) {

  #----------------------------------------------------------------------------
  # The two federal quantities that decide a record's gain from a PTET
  # election, taken from a federal calculation and the law it ran under:
  # the ordinary bracket rate on the last dollar of taxable income, and how
  # much more state and local tax the record could deduct (zero for a record
  # at the SALT cap, and for one taking the standard deduction, which is
  # assumed to keep taking it). Approximations: the bracket rate ignores the
  # AMT, the QBI deduction and preferential rates.
  #
  # Parameters:
  #   - tax_units (df) : tibble of tax units after a federal calculation, with
  #                      that calculation's tax law joined
  #
  # Returns: tibble of ptet_mtr and ptet_cap_room, one row per tax unit (df).
  #----------------------------------------------------------------------------

  bracket_cols = names(tax_units) %>% str_subset('^ord\\.brackets\\d+$')
  if (length(bracket_cols) == 0) {
    stop('ptet_federal_position(): federal ord.brackets columns are missing')
  }
  ptet_mtr = rep(0, nrow(tax_units))
  for (i in seq_along(bracket_cols)) {
    above    = tax_units$txbl_inc > tax_units[[paste0('ord.brackets', i)]]
    ptet_mtr = if_else(above, tax_units[[paste0('ord.rates', i)]], ptet_mtr)
  }

  # Effective SALT cap as calc_item_ded() computes it
  salt_cap = pmax(tax_units$item.salt_floor,
                  tax_units$item.salt_limit - tax_units$item.salt_po_rate *
                    pmax(0, tax_units$agi - tax_units$item.salt_floor_thresh))
  salt_paid = tax_units$salt_inc_sales + tax_units$salt_prop + tax_units$salt_pers

  tibble(
    ptet_mtr      = ptet_mtr,
    ptet_cap_room = if_else(tax_units$itemizing == 1,
                            pmax(0, salt_cap - salt_paid), 0)
  )
}



ptet_election = function(tax_unit, fill_missings = F) {

  #----------------------------------------------------------------------------
  # Whether a record's partnership and S corporation elected a state's PTET,
  # and the PTET if so (design: research/state_tax/ptet/ptet_methodology.md
  # sections 3 and 4). The single definition of the election, used by the
  # state calculator and by the counterfactual election changes.
  #
  # Pass-through income is the REPORTED amount, already net of the PTET if
  # the entity elected, so by entity type
  #
  #   PTET = rate / (1 - rate) x max(0, reported income)
  #
  # at the state's top PTET rate, where a PTET is in effect. The record
  # elects when its federal gain exceeds ptet.gain_threshold and its
  # r.salt_workaround draw is below ptet.takeup_{part,scorp}. The gain is what
  # not electing would cost federally: the owner would pay the state's relief
  # (the credit share of the PTET; all of it in an exclusion state) directly
  # as state income tax and deduct what fits in ptet_cap_room, so
  #
  #   gain = ptet_mtr x (PTET - min(relief, ptet_cap_room))
  #
  # The item.salt_workaround_allowed_* switches turn the election off where a
  # scenario sets them to zero.
  #
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - ptet_amount_part (dbl)  : PTET on the partnership share if it elected
  #   - ptet_amount_scorp (dbl) : PTET on the S-corporation share if it elected
  #   - ptet_rate_part (dbl)    : PTET rate on partnership income (0 = none)
  #   - ptet_rate_scorp (dbl)   : PTET rate on S-corporation income (0 = none)
  #   - ptet_relief_share (dbl) : state relief as a share of the PTET
  #   - ptet_gain (dbl)         : federal gain from electing both
  #   - ptet_elect_part (lgl)   : whether the partnership elected
  #   - ptet_elect_scorp (lgl)  : whether the S corporation elected
  #----------------------------------------------------------------------------

  req_vars = c(

    # Tax unit attributes
    'part',              # (dbl) reported net partnership income
    'scorp',             # (dbl) reported net S-corporation income
    'sstb_part',         # (int) whether the partnership is an SSTB; NA = no partnership income
    'sstb_scorp',        # (int) whether the S corporation is an SSTB; NA = no S-corporation income
    'r.salt_workaround', # (dbl) the record's draw for the election
    'ptet_mtr',          # (dbl) federal bracket rate (ptet_federal_position())
    'ptet_cap_room',     # (dbl) further deductible SALT (ptet_federal_position())

    # Federal tax law attributes
    'ptet.gain_threshold',   # (dbl) federal gain above which an owner elects
    'ptet.takeup_part',      # (dbl) share of partnership owners with a gain who elect
    'ptet.takeup_scorp',     # (dbl) share of S-corporation owners with a gain who elect
    'item.salt_workaround_allowed_part',     # (dbl) 0 = no partnership PTET
    'item.salt_workaround_allowed_sstb',     # (dbl) 0 = no PTET for SSTBs
    'item.salt_workaround_allowed_non_sstb', # (dbl) 0 = no PTET for other businesses

    # State tax law attributes
    PTET_ELECTION_STATE_PARAMS
  )

  tax_unit %>%
    parse_calc_fn_input(req_vars, fill_missings) %>%
    mutate(

      # PTET if the entity elected, by entity type
      in_effect  = st_ptet.available == 1 & st_ptet.method != 0,
      ptet_rate_part  = in_effect * st_ptet.rate,
      ptet_rate_scorp = in_effect * coalesce(st_ptet.rate_scorp, st_ptet.rate),
      ptet_amount_part  = ptet_rate_part  / (1 - ptet_rate_part)  * pmax(0, part),
      ptet_amount_scorp = ptet_rate_scorp / (1 - ptet_rate_scorp) * pmax(0, scorp),

      # Federal gain from electing
      ptet_relief_share = if_else(st_ptet.method == 1, st_ptet.credit_share, 1),
      potential = ptet_amount_part + ptet_amount_scorp,
      ptet_gain = ptet_mtr * (potential - pmin(ptet_relief_share * potential,
                                               ptet_cap_room)),

      # Election. A missing SSTB flag means no income of that type
      allowed_part  = !is.na(sstb_part) &
                      item.salt_workaround_allowed_part > 0 &
                      if_else(coalesce(sstb_part, 0) == 1,
                              item.salt_workaround_allowed_sstb > 0,
                              item.salt_workaround_allowed_non_sstb > 0),
      allowed_scorp = !is.na(sstb_scorp) &
                      if_else(coalesce(sstb_scorp, 0) == 1,
                              item.salt_workaround_allowed_sstb > 0,
                              item.salt_workaround_allowed_non_sstb > 0),
      gains = ptet_gain > ptet.gain_threshold,
      ptet_elect_part  = gains & allowed_part  & ptet_amount_part  > 0 &
                         r.salt_workaround < ptet.takeup_part,
      ptet_elect_scorp = gains & allowed_scorp & ptet_amount_scorp > 0 &
                         r.salt_workaround < ptet.takeup_scorp
    ) %>%
    select(ptet_amount_part, ptet_amount_scorp, ptet_rate_part, ptet_rate_scorp,
           ptet_relief_share, ptet_gain, ptet_elect_part, ptet_elect_scorp) %>%
    return()
}



ptet_state_elections = function(tax_units_calc, state_law) {

  #----------------------------------------------------------------------------
  # PTET elections of every record in one state, from a federal calculation
  # and that state's PTET law. The federal calculation must be the scenario's
  # own, not a state's reference-law context: the gain from electing depends
  # on the federal law actually in force.
  #
  # Parameters:
  #   - tax_units_calc (df) : tibble of tax units after the scenario's federal
  #                           calculation, with its tax law joined
  #   - state_law (df)      : one state's law for the year, one row per filing
  #                           status. A state with no PTET parameters has no
  #                           PTET
  #
  # Returns: tibble of id, the ptet_election() variables and reported part and
  #          scorp income, in the row order of tax_units_calc (df).
  #----------------------------------------------------------------------------

  defaults = st_param_defaults()[PTET_ELECTION_STATE_PARAMS]
  ptet_law = state_law %>%
    select(filing_status, any_of(PTET_ELECTION_STATE_PARAMS))
  for (p in setdiff(PTET_ELECTION_STATE_PARAMS, names(ptet_law))) {
    ptet_law[[p]] = defaults[[p]]
  }
  # A parameter the state leaves out takes its schema default, except the
  # S-corporation rate, whose default NA means "same as the partnership rate"
  for (p in setdiff(PTET_ELECTION_STATE_PARAMS, 'st_ptet.rate_scorp')) {
    ptet_law[[p]] = coalesce(ptet_law[[p]], defaults[[p]])
  }

  elections = tax_units_calc %>%
    select(-any_of(PTET_ELECTION_STATE_PARAMS)) %>%
    bind_cols(ptet_federal_position(tax_units_calc)) %>%
    left_join(ptet_law, by = 'filing_status') %>%
    ptet_election()
  if (nrow(elections) != nrow(tax_units_calc)) {
    stop('ptet_state_elections(): state law is not one row per filing status')
  }
  elections %>%
    mutate(id = tax_units_calc$id, part = tax_units_calc$part,
           scorp = tax_units_calc$scorp) %>%
    relocate(id)
}




ptet_election_changes = function(base, reform) {

  #----------------------------------------------------------------------------
  # What a counterfactual's PTET elections change on the federal return,
  # relative to the baseline's (methodology section 6). Reported pass-through
  # income is net of the baseline's PTET where the entity elected, so income
  # before the PTET is inferred from the baseline election, and the
  # counterfactual's PTET is taken from that:
  #
  #   income before = reported + elected0 x PTET0
  #   PTET1         = elected1 x rate1 x income before
  #   reported1     = income before - PTET1
  #
  # by entity type. The owner's itemizable state income tax moves the other
  # way by the change in the state's relief (credit share x PTET; all of the
  # PTET in an exclusion state, an approximation of the state tax on the
  # income no longer excluded). A pair whose election and PTET law are the
  # same in both is not returned, so a counterfactual that changes no
  # election changes nothing.
  #
  # Parameters:
  #   - base (df)   : id, state and the ptet_election() variables under the
  #                   baseline, one row per record and state, plus part and
  #                   scorp (reported income)
  #   - reform (df) : the same under the counterfactual, same rows
  #
  # Returns: tibble with one row per record and state whose election or PTET
  #          law differs: id, state, and the changes in reported partnership
  #          income (d_inc_part), reported S-corporation income (d_inc_scorp)
  #          and itemizable state income tax (d_salt) (df).
  #----------------------------------------------------------------------------

  stopifnot(identical(base$id, reform$id), identical(base$state, reform$state))

  entity_change = function(income, elect0, amount0, rate0, share0,
                           elect1, rate1, share1) {
    changed = elect0 != elect1 |
              (elect0 & elect1 & (rate0 != rate1 | share0 != share1))
    income_before = pmax(0, income) + elect0 * amount0
    ptet1         = elect1 * rate1 * income_before
    tibble(changed = changed,
           d_inc   = if_else(changed, elect0 * amount0 - ptet1, 0),
           d_salt  = if_else(changed,
                             elect0 * share0 * amount0 - share1 * ptet1, 0))
  }

  part_change = entity_change(
    base$part, base$ptet_elect_part, base$ptet_amount_part, base$ptet_rate_part,
    base$ptet_relief_share, reform$ptet_elect_part, reform$ptet_rate_part,
    reform$ptet_relief_share)
  scorp_change = entity_change(
    base$scorp, base$ptet_elect_scorp, base$ptet_amount_scorp,
    base$ptet_rate_scorp, base$ptet_relief_share, reform$ptet_elect_scorp,
    reform$ptet_rate_scorp, reform$ptet_relief_share)

  tibble(id          = base$id,
         state       = base$state,
         d_inc_part  = part_change$d_inc,
         d_inc_scorp = scorp_change$d_inc,
         d_salt      = part_change$d_salt + scorp_change$d_salt,
         changed     = part_change$changed | scorp_change$changed) %>%
    filter(changed) %>%
    select(-changed)
}



ptet_state_groups = function(changes, n_groups) {

  #----------------------------------------------------------------------------
  # Groups the states with election changes into at most n_groups groups of
  # similar size of change, so that federal tax is computed once per record
  # and group rather than once per record and state. States are ordered by
  # their mean change in reported income per dollar that moves anywhere and
  # cut into contiguous groups; with n_groups at or above the number of such
  # states, every state is its own group and nothing is approximated.
  #
  # Parameters:
  #   - changes (df)    : output of ptet_election_changes()
  #   - n_groups (int)  : maximum number of groups
  #
  # Returns: tibble of state and ptet_group (1..n_groups) (df).
  #----------------------------------------------------------------------------

  changes %>%
    group_by(state) %>%
    summarise(size = mean(d_inc_part + d_inc_scorp), .groups = 'drop') %>%
    arrange(size, state) %>%
    mutate(ptet_group = ceiling(row_number() * min(n_groups, n()) / n())) %>%
    select(state, ptet_group)
}



ptet_stack = function(tax_units, changes, state_weights, n_groups) {

  #----------------------------------------------------------------------------
  # Builds the rows on which federal tax is recomputed for records whose PTET
  # election changes in some state (methodology section 7). A changed record
  # gets one row per group of states in which its election changes, carrying
  # the weight it has in those states and the weighted-average change in its
  # reported income and itemizable state tax there, plus one row with no
  # change for the rest of its weight. Because the change is averaged with the
  # weights, the record's total change is exact for any grouping.
  #
  # The change is applied to the inputs: reported income through the active
  # income or loss of the entity type, itemizable state income tax floored at
  # zero. salt_workaround_{part,scorp} take the opposite of the income change,
  # so that expanded income, which adds them, does not move with an election.
  #
  # Parameters:
  #   - tax_units (df)     : tibble of tax unit inputs, one row per record
  #   - changes (df)       : output of ptet_election_changes()
  #   - state_weights (df) : id, state, weight for every state in changes
  #   - n_groups (int)     : maximum number of state groups
  #
  # Returns: list of
  #   - rows (df)       : the stacked inputs for changed records only. id is a
  #                       new unique key; id_record and weight_record keep
  #                       the record's own; weight is the row's weight;
  #                       ptet_group is 0 for the no-change row
  #   - pair_rows (df)  : id_record, state and the row id each changed
  #                       record-state pair reads its federal results from
  #----------------------------------------------------------------------------

  groups = ptet_state_groups(changes, n_groups)

  # Weight and weighted-average change by record and group
  group_rows = changes %>%
    left_join(state_weights, by = c('id', 'state')) %>%
    mutate(weight = replace_na(weight, 0)) %>%
    filter(weight > 0) %>%
    left_join(groups, by = 'state') %>%
    group_by(id, ptet_group) %>%
    summarise(across(c(d_inc_part, d_inc_scorp, d_salt),
                     ~ sum(weight * .x) / sum(weight)),
              weight = sum(weight),
              .groups = 'drop')

  # The rest of each changed record's weight, unchanged. Dropped where the
  # elections change in every state the record has weight in
  PTET_MIN_WEIGHT_SHARE = 1e-9
  rest_rows = group_rows %>%
    group_by(id) %>%
    summarise(changed_weight = sum(weight), .groups = 'drop') %>%
    left_join(tax_units %>% select(id, weight_record = weight), by = 'id') %>%
    mutate(weight = weight_record - changed_weight) %>%
    filter(weight > PTET_MIN_WEIGHT_SHARE * weight_record) %>%
    transmute(id, ptet_group = 0, d_inc_part = 0, d_inc_scorp = 0, d_salt = 0,
              weight)

  rows = bind_rows(rest_rows, group_rows) %>%
    arrange(id, ptet_group) %>%
    rename(row_weight = weight) %>%
    inner_join(tax_units, by = 'id') %>%
    mutate(
      id_record     = id,
      weight_record = weight,
      weight        = row_weight,
      part_active       = part_active       + pmax(0,  d_inc_part),
      part_active_loss  = part_active_loss  + pmax(0, -d_inc_part),
      scorp_active      = scorp_active      + pmax(0,  d_inc_scorp),
      scorp_active_loss = scorp_active_loss + pmax(0, -d_inc_scorp),
      salt_inc_sales    = pmax(0, salt_inc_sales + d_salt),
      salt_workaround_part  = salt_workaround_part  - d_inc_part,
      salt_workaround_scorp = salt_workaround_scorp - d_inc_scorp,
      # Row keys sit above every record id, so they collide with none
      id = RNG_ID_SPACE + row_number()
    ) %>%
    select(-row_weight, -d_inc_part, -d_inc_scorp, -d_salt) %>%
    relocate(id, id_record, ptet_group, weight, weight_record)

  pair_rows = changes %>%
    select(id_record = id, state) %>%
    left_join(groups, by = 'state') %>%
    inner_join(rows %>% select(id_record, ptet_group, id),
               by = c('id_record', 'ptet_group'))

  list(rows = rows, pair_rows = pair_rows)
}



ptet_collapse = function(rows) {

  #----------------------------------------------------------------------------
  # Returns stacked rows to one row per record: numeric variables become the
  # row-weighted mean, so a flag such as itemizing is the share of the
  # record's weight for which it holds; anything else is taken from the
  # record's first row. id and weight are the record's own again.
  #
  # Parameters:
  #   - rows (df) : calculated rows from do_taxes_ptet(); returned as they
  #                 are if no record was stacked
  #
  # Returns: tibble with one row per record (df).
  #----------------------------------------------------------------------------

  if (!('id_record' %in% names(rows))) {
    return(rows)
  }

  key_vars = c('id', 'id_record', 'ptet_group', 'weight', 'weight_record')
  numeric_vars = rows %>%
    select(-all_of(key_vars)) %>%
    select(where(is.numeric)) %>%
    names()

  dt = as.data.table(rows)
  means = dt[, lapply(.SD, function(x) sum(x * weight) / sum(weight)),
             by = id_record, .SDcols = numeric_vars]
  first = dt[, .SD[1], by = id_record,
             .SDcols = setdiff(names(dt), c(numeric_vars, 'id_record'))]

  first[, c('id', 'ptet_group', 'weight') := NULL]
  merge(first, means, by = 'id_record', sort = FALSE) %>%
    as_tibble() %>%
    rename(id = id_record, weight = weight_record) %>%
    select(all_of(setdiff(names(rows), c('id_record', 'ptet_group',
                                         'weight_record'))))
}




ptet_counterfactual_context = function(tax_units, year, scenario_info,
                                       indexes, state_tax_law, state_weights) {

  #----------------------------------------------------------------------------
  # Everything a counterfactual year needs to know about the baseline's PTET
  # elections, or NULL where elections cannot change: a baseline run, a
  # federal-only run, or the legacy treatment (ptet.mode 0).
  #
  # The baseline's elections are rebuilt from the baseline's own outputs: its
  # federal AGI, taxable income and itemizing status from its static detail
  # file, and its federal law from supplemental/tax_law.csv, with the
  # baseline's state PTET law. The baseline's state law is taken to be the
  # default layer's.
  #
  # Stops for a scenario using the capital gains, wealth or corporate incidence
  # channels or changing employer payroll law: those passes match records row by
  # row, which stacked rows would break.
  #
  # Parameters:
  #   - tax_units (df)     : this year's tax unit inputs, before any
  #                          behavioral feedback, with the scenario's law
  #   - year (int)         : simulation year
  #   - scenario_info (list) : scenario info object
  #   - indexes (df)       : index series, for parsing state law
  #   - state_tax_law (df) : the scenario's state law, NULL if federal-only
  #   - state_weights (df) : id, state, weight
  #
  # Returns: NULL, or a list of
  #   - base (df)            : id, state and ptet_election() variables under
  #                            the baseline, for pass-through owners in states
  #                            with a PTET in either law
  #   - state_tax_law (df)   : the scenario's state law
  #   - state_weights (df)   : id, state, weight
  #   - n_groups (int)       : maximum number of state groups
  #----------------------------------------------------------------------------

  if (scenario_info$ID == 'baseline' || is.null(state_tax_law) ||
      all(tax_units$ptet.mode == PTET_MODE_LEGACY)) {
    return(NULL)
  }

  if (scenario_uses_kg_dynamics(scenario_info) ||
      scenario_runs_mechanical(scenario_info)) {
    stop('Scenario ', scenario_info$ID, ' sets ptet.mode 1 with state taxes and ',
         'also uses the capital gains, wealth, corporate incidence or employer ',
         'payroll channel; changed PTET elections are not supported with these')
  }

  # Baseline federal law and results for this year
  base_root = file.path(globals$baseline_root, 'baseline', 'static')
  base_law  = file.path(base_root, 'supplemental', 'tax_law.csv') %>%
    fread() %>%
    tibble() %>%
    filter(year == !!year) %>%
    select(-year)
  if (any(base_law$ptet.mode != PTET_MODE_REPORTED)) {
    stop('ptet.mode is 1 in scenario ', scenario_info$ID, ' but not in its ',
         'baseline; PTET elections cannot be compared across treatments')
  }
  base_detail = file.path(base_root, 'detail', paste0(year, '.csv')) %>%
    fread() %>%
    tibble() %>%
    select(id, filing_status, agi, txbl_inc, itemizing)

  # Pass-through owners on baseline inputs, baseline results and baseline law
  base_frame = tax_units %>%
    derive_vars() %>%
    filter(part > 0 | scorp > 0) %>%
    select(id, part, scorp, sstb_part, sstb_scorp, r.salt_workaround,
           salt_inc_sales, salt_prop, salt_pers) %>%
    inner_join(base_detail, by = 'id') %>%
    left_join(base_law, by = 'filing_status')

  base_state_law = build_state_tax_law(
    states  = unique(state_tax_law$state),
    years   = year,
    indexes = indexes
  )

  # States with a PTET under either law
  has_ptet = function(law) {
    if (!('st_ptet.available' %in% names(law))) return(character(0))
    law %>%
      filter(year == !!year, coalesce(st_ptet.available, 0) == 1) %>%
      pull(state) %>%
      unique()
  }
  states = union(has_ptet(base_state_law), has_ptet(state_tax_law))

  base = map_dfr(states, function(st) {
    ptet_state_elections(base_frame,
                         base_state_law %>% filter(state == st, year == !!year)) %>%
      mutate(state = st)
  })

  list(base          = base,
       states        = states,
       state_tax_law = state_tax_law %>% filter(year == !!year),
       state_weights = state_weights,
       n_groups      = unique(tax_units$ptet.n_rate_groups))
}



do_taxes_ptet = function(tax_units, baseline_pr_er, vars_1040, vars_payroll,
                         ptet_ctx) {

  #----------------------------------------------------------------------------
  # do_taxes(), plus the federal effect of PTET elections that change under a
  # counterfactual (methodology sections 6 and 7). The counterfactual's
  # elections are decided from its own federal calculation of the unchanged
  # file. Records whose election differs from the baseline's in some state are
  # recalculated on stacked rows (ptet_stack()), one per group of states,
  # with reported income and itemizable state tax moved; every other record
  # keeps its first calculation. With no context, or no changed election, this
  # is exactly do_taxes().
  #
  # Parameters:
  #   - tax_units (df)       : tibble of tax units, exogenous variables only
  #   - baseline_pr_er (df)  : baseline employer-side payroll liabilities, NULL
  #                            if baseline
  #   - vars_1040 (str[])    : names of 1040 variables to return
  #   - vars_payroll (str[]) : names of payroll tax variables to return
  #   - ptet_ctx (list)      : output of ptet_counterfactual_context(), or NULL
  #
  # Returns: list of
  #   - tax_units (df) : calculated tax units. Where records were stacked,
  #                      one row per record and state group: id is a row key,
  #                      weight the row's weight, and id_record, weight_record
  #                      and ptet_group identify the record (ptet_collapse()
  #                      returns one row per record)
  #   - ptet (list)    : NULL without a context; otherwise `elections` (id,
  #                      state, ptet_elect_part, ptet_elect_scorp under the
  #                      counterfactual, for the context's owners and states)
  #                      and `pair_rows` (id_record, state, row id; NULL if no
  #                      record was stacked)
  #----------------------------------------------------------------------------

  calc = tax_units %>%
    do_taxes(baseline_pr_er = baseline_pr_er,
             vars_1040      = vars_1040,
             vars_payroll   = vars_payroll)
  if (is.null(ptet_ctx)) {
    return(list(tax_units = calc, ptet = NULL))
  }

  # Counterfactual elections, for the same owners and states as the baseline's
  owners = calc %>% filter(id %in% ptet_ctx$base$id)
  reform = map_dfr(ptet_ctx$states, function(st) {
    ptet_state_elections(owners,
                         ptet_ctx$state_tax_law %>% filter(state == st)) %>%
      mutate(state = st)
  })
  base = ptet_ctx$base %>% arrange(state, id)
  reform %<>% arrange(state, id)
  # Reported income is the baseline's: behavioral feedback may have moved
  # the counterfactual's
  changes = ptet_election_changes(base, reform %>% mutate(part  = base$part,
                                                          scorp = base$scorp))
  elections = reform %>%
    select(id, state, ptet_elect_part, ptet_elect_scorp)

  # Only changes in states where the record has weight matter
  changes %<>%
    semi_join(ptet_ctx$state_weights %>% filter(weight > 0),
              by = c('id', 'state'))
  if (nrow(changes) == 0) {
    return(list(tax_units = calc,
                ptet      = list(elections = elections, pair_rows = NULL)))
  }

  # Recalculate the changed records on stacked rows
  stacked = tax_units %>%
    filter(id %in% changes$id) %>%
    ptet_stack(changes, ptet_ctx$state_weights, ptet_ctx$n_groups)
  if (!is.null(baseline_pr_er)) {
    baseline_pr_er = stacked$rows %>%
      select(id, id_record) %>%
      left_join(baseline_pr_er, by = c('id_record' = 'id')) %>%
      select(-id_record)
  }
  recalc = stacked$rows %>%
    do_taxes(baseline_pr_er = baseline_pr_er,
             vars_1040      = vars_1040,
             vars_payroll   = vars_payroll)

  rows = calc %>%
    filter(!(id %in% changes$id)) %>%
    mutate(id_record = id, ptet_group = 0, weight_record = weight) %>%
    bind_rows(recalc)

  list(tax_units = rows,
       ptet      = list(elections = elections, pair_rows = stacked$pair_rows))
}



ptet_rows_for_state = function(rows, st, pair_rows) {

  #----------------------------------------------------------------------------
  # One row per record for a state's calculation, from rows that may be
  # stacked: the row of the state group the record's election changed in, or
  # otherwise the record's unchanged row. id and weight are the record's own.
  #
  # Parameters:
  #   - rows (df)      : calculated rows from do_taxes_ptet(), or a
  #                      reference-law calculation of them
  #   - st (str)       : state
  #   - pair_rows (df) : id_record, state, row id for changed pairs; NULL if
  #                      nothing was stacked
  #
  # Returns: tibble with one row per record (df).
  #----------------------------------------------------------------------------

  if (!('id_record' %in% names(rows))) {
    return(rows)
  }

  # The unchanged row, or the first where the record has none (it then has no
  # weight in any state where its election did not change)
  chosen = rows %>%
    select(id, id_record, ptet_group) %>%
    arrange(id_record, ptet_group) %>%
    distinct(id_record, .keep_all = TRUE) %>%
    select(id_record, id)
  if (!is.null(pair_rows)) {
    chosen %<>%
      left_join(pair_rows %>%
                  filter(state == st) %>%
                  select(id_record, pair_id = id),
                by = 'id_record') %>%
      mutate(id = coalesce(pair_id, id)) %>%
      select(-pair_id)
  }

  chosen %>%
    select(id) %>%
    left_join(rows, by = 'id') %>%
    mutate(id = id_record, weight = weight_record) %>%
    select(-id_record, -weight_record, -ptet_group)
}
