#------------------------------------------------------------------------------
# research/state_tax/ptet/02_check_counterfactual.R
#
# Checks a run of config/runscripts/tests/ptet_counterfactual.csv: the new
# PTET treatment (ptet.mode 1) in a baseline, in a reform identical to the
# baseline (`same`), and in a reform with no SALT cap (`no_salt_cap`), where
# owners in states with a full credit stop electing.
#
# Gates (plan section 3.2 step 5):
#   1. `same` changes no election: its detail and state totals match the
#      baseline's to rounding
#   2. `no_salt_cap` keeps the weighted number of returns
# and it reports what moves under `no_salt_cap`.
#
# Usage (repo root), after
#   Rscript src/main.R tests/ptet_counterfactual NULL user_test 1 <vintage> 0.1 0 NULL 0 none
#
#   Rscript research/state_tax/ptet/02_check_counterfactual.R <vintage>
#
# Reads the local output root from TAXSIM_LOCAL_ROOT.
#------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(data.table)
})

RUN_YEARS = 2023:2024

args = commandArgs(trailingOnly = T)
if (length(args) != 1) stop('usage: 02_check_counterfactual.R <vintage>')
local_root = Sys.getenv('TAXSIM_LOCAL_ROOT')
if (local_root == '') stop('TAXSIM_LOCAL_ROOT is unset')
version = yaml::read_yaml('./config/interfaces/interface_versions.yaml')$`Tax-Simulator`$version
root = file.path(local_root, 'model_data', 'Tax-Simulator', paste0('v', version), args[1])
if (!dir.exists(root)) stop('no run at ', root)

read_out = function(scenario, ...) {
  path = file.path(root, scenario, ...)
  if (!file.exists(path)) stop('missing output: ', path)
  as_tibble(fread(path))
}


#--------------------------------------------
# Gate 1: an identical reform changes nothing
#--------------------------------------------

# Not bit-identical by construction: any counterfactual rescales wages for
# the change in employer payroll tax, which leaves rounding noise of about
# 1e-8 dollars per record even when nothing changes, and that noise can tip
# the odd record over a step in a credit schedule (one record in 2023 on the
# 10% sample, by $7). So the gate is: the PTET totals, where an election
# change would show, agree to PTET_REL_TOL; every other state total agrees
# to STATE_REL_TOL; and no more than KNIFE_EDGE_MAX records a year move by
# more than DETAIL_TOL.
DETAIL_TOL     = 1e-4   # dollars per record
KNIFE_EDGE_MAX = 5      # records per year
PTET_REL_TOL   = 1e-12
STATE_REL_TOL  = 1e-6

for (type in c('static', 'conventional')) {
  for (yr in RUN_YEARS) {
    f = paste0('detail/', yr, '.csv')
    base = read_out('baseline', 'static', f)
    same = read_out('same', type, f)
    if (!identical(base$id, same$id) || !identical(names(base), names(same))) {
      stop('`same` has different records or columns in ', type, '/', f)
    }
    dollar_vars = names(base)[map_lgl(base, is.double)]
    moved = reduce(map(dollar_vars, ~ abs(base[[.x]] - same[[.x]]) > DETAIL_TOL), `|`)
    if (sum(moved) > KNIFE_EDGE_MAX) {
      stop('`same` moves ', sum(moved), ' records in ', type, '/', f)
    }
  }
  base = read_out('baseline', 'static', 'totals/state.csv')
  same = read_out('same', type, 'totals/state.csv')
  if (!identical(base[c('year', 'state', 'variable')],
                 same[c('year', 'state', 'variable')])) {
    stop('`same` has different rows in ', type, '/totals/state.csv')
  }
  rel  = abs(same$value - base$value) / pmax(1, abs(base$value))
  ptet = base$variable %in% c('st_ptet', 'st_ptet_credit')
  if (sum(base$value[ptet]) <= 0) {
    stop('the baseline has no PTET; the gate would pass vacuously')
  }
  if (max(rel[ptet]) > PTET_REL_TOL || max(rel[!ptet]) > STATE_REL_TOL) {
    stop('`same` differs from the baseline in ', type, '/totals/state.csv')
  }
}
cat('GATE 1 PASSED: `same` keeps every PTET total and matches the baseline',
    'on all but knife-edge records\n')


#-----------------------------------------------
# Gate 2 and report: the reform with no SALT cap
#-----------------------------------------------

totals = function(scenario, file) {
  read_out(scenario, 'static', 'totals', file) %>% mutate(scenario = scenario)
}

# Weighted returns are kept: stacked rows carry their record's whole weight
returns = bind_rows(totals('baseline', '1040.csv'), totals('no_salt_cap', '1040.csv')) %>%
  select(scenario, year, any_of(c('n_returns', 'n_tax_units', 'returns')))
count_var = setdiff(names(returns), c('scenario', 'year'))[1]
if (is.na(count_var)) stop('no return-count column found in totals/1040.csv')
wide = returns %>%
  select(scenario, year, n = all_of(count_var)) %>%
  pivot_wider(names_from = scenario, values_from = n)
if (any(abs(wide$no_salt_cap / wide$baseline - 1) > 1e-9)) {
  stop('`no_salt_cap` does not keep the weighted count ', count_var)
}
cat('GATE 2 PASSED: `no_salt_cap` keeps the weighted count', count_var, '\n\n')

# Federal: individual income tax and the pieces an election moves
fed = bind_rows(totals('baseline', '1040.csv'), totals('no_salt_cap', '1040.csv')) %>%
  select(scenario, year, any_of(c('liab_iit_net', 'agi', 'salt_item_ded', 'part_scorp'))) %>%
  pivot_longer(-c(scenario, year)) %>%
  pivot_wider(names_from = scenario, values_from = value) %>%
  mutate(change = no_salt_cap - baseline)
cat('Federal totals, $ billions as written in totals/1040.csv:\n')
print(as.data.frame(fed), digits = 6)

# State: the entity tax, the owner credit and liability, by state
st = bind_rows(totals('baseline', 'state.csv'), totals('no_salt_cap', 'state.csv')) %>%
  filter(variable %in% c('st_ptet', 'st_ptet_credit', 'liab_st_iit', 'st_agi'),
         year == max(RUN_YEARS)) %>%
  pivot_wider(names_from = scenario, values_from = value) %>%
  mutate(across(c(baseline, no_salt_cap), ~ .x / 1e9),
         change = no_salt_cap - baseline) %>%
  arrange(variable, state)
cat('\nState totals,', max(RUN_YEARS), ', $ billions:\n')
print(as.data.frame(st), digits = 5)

cat('\nPTET_COUNTERFACTUAL_CHECK_SUCCESS\n')
