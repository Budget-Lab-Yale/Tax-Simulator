#---------------------------------------------------------------------------
# st_split.R
#
# The MARRIED-SEPARATE ELECTION: a generic minimum-liability pass for states
# that let a couple filing jointly for federal purposes compute state tax in
# two per-spouse columns and keep whichever result is cheaper.
#
# Four encoded states need it, and they need the same thing: the WHOLE state
# pipeline rerun per spouse, not just the rate schedule. st_ord.combined_sep
# (KY, DE, IA) reruns the ladder alone, which is enough where the only
# per-spouse quantity is the standard deduction. It is not enough where a
# state computes the deduction, exemption or federal-tax deduction on each
# spouse's own income:
#
#   - MT filing status 2a: a percentage-of-own-AGI standard deduction with its
#     own floor and cap, a per-spouse pension exemption whose phase-out runs
#     on own federal AGI, and a per-spouse $5,000 federal-tax deduction cap,
#     all against a ladder whose bounds do not vary by filing status
#   - AL separate returns: the ladder is split-neutral, but the standard
#     deduction slide and the dependent exemption tiers key on each spouse's
#     own Alabama AGI
#   - AR filing status 4: the schedule applied once per column with a
#     per-spouse standard deduction, itemized deductions pooled then prorated
#   - MS combined returns: two columns, so a two-earner couple shelters two
#     zero brackets
#
# NOT in scope here, because it is a different mechanism: an ALTERNATIVE
# COMPUTATION replacing the schedule rather than splitting the unit. That
# covers AR's five Low Income Tax Tables (used instead of the schedule AND
# instead of any deduction) and the WI Act 15 retirement election.
#---------------------------------------------------------------------------


# Inputs whose ownership is UNOBSERVED, divided evenly between the columns.
# This is the VA spouse-tax-adjustment / KY combined-return convention, but
# applied at the INPUT level rather than to state AGI, so that each column's
# own means tests see the right income. Listed explicitly rather than by
# exclusion: a federal variable added to the state calculator later must be
# classified deliberately, not swept into a half by default.
ST_SPLIT_HALVE = c(
  # Income
  'txbl_int', 'exempt_int', 'div_ord', 'div_pref', 'kg_lt', 'kg_st',
  'kg_pref', 'txbl_kg', 'other_gains', 'sole_prop', 'part_active',
  'part_passive', 'scorp', 'rent', 'farm', 'sch_e',
  'part', 'part_active_loss', 'part_passive_loss', 'net_rent', 'rent_loss',
  'ptet_amount_part', 'ptet_amount_scorp',
  'net_estate',
  'txbl_ira_dist', 'txbl_pens_dist', 'gross_ss', 'txbl_ss', 'ui',
  'alimony', 'other_inc', 'state_ref',
  'trad_contr_ira', 'keogh_contr', 'early_penalty', 'alimony_exp', 'se_health',
  # Above-the-line and below-the-line federal amounts
  'hsa_contr', 'ot_ded', 'tip_ded', 'senior_ded', 'auto_int_ded', 'std_ded', 'char_cash', 'char_noncash', 'care_exp',
  # Itemized deductions, as claimed and as-if. Halved rather than prorated by
  # income share: Montana's rule is that a deduction "attributable to one
  # spouse must be claimed by that spouse", which is unobservable, so an even
  # division is as defensible as any. Arkansas status 4 differs -- it pools
  # itemized deductions and prorates them by AGI share, which
  # st_ord.split_item_by_agi_share applies after the halving
  'item_ded', 'item_ded_potential', 'item_ded_ex_limits_potential',
  'med_item_ded_potential', 'mort_int_item_ded_potential',
  'inv_int_item_ded_potential', 'casualty_item_ded_potential',
  'char_item_ded_potential', 'misc_item_ded_potential',
  'other_item_ded_potential', 'salt_item_ded', 'salt_item_ded_potential',
  'salt_prop', 'salt_pers', 'salt_inc_sales',
  # Federal tax and credit quantities, which feed the federal-tax deduction
  'liab_bc', 'nonref', 'liab_niit', 'liab_pr_ee', 'liab_seca',
  'liab_seca_er', 'liab_add_med', 'excess_ptc',
  'eitc', 'ctc_nonref', 'ctc_ref', 'cdctc_nonref', 'cdctc_ref',
  'cdctc_potential', 'ed_ref',
  'net_ptc'
)

# Person-indexed wage components: each column holds one spouse's own amount
ST_SPLIT_PERSON = c('tips', 'tips_lh', 'ot')

# Inputs split WAGE-ANCHORED: own wages plus half of the joint remainder.
# Federal AGI and federal taxable income already contain each spouse's own
# wages, so halving them outright would hand half of one spouse's earnings to
# the other and misplace every means test keyed on them -- MT's pension
# phase-out reads own federal AGI directly.
ST_SPLIT_WAGE_ANCHORED = c('agi', 'txbl_inc')


st_split_spouse_unit = function(tax_unit, spouse, law_mfs) {

  #----------------------------------------------------------------------------
  # Builds the per-spouse half-unit for one column of a married-separate
  # election. Filing status becomes married-filing-separately, the chosen
  # spouse's person-indexed values move into the primary slots, the secondary
  # slots are emptied, jointly-held amounts are halved, and federal AGI and
  # taxable income are rebuilt as own wages plus half the non-wage remainder.
  #
  # The LAW columns are replaced wholesale with the married-separate row.
  # This is the step that cannot be skipped: the filing-status mapper is
  # resolved when the law is joined to the unit, so relabelling
  # filing_status here would leave every mapped parameter -- Montana's
  # standard-deduction floor and cap, its federal-tax deduction cap -- still
  # holding the JOINT value, and each column would silently claim a joint-size
  # deduction. Everything on tax_unit prefixed st_ at this point is a law
  # parameter, since the state outputs do not exist until the pipeline runs.
  #
  # The dependent block rides WHOLE with the first column. The forms let a
  # couple allocate dependents between columns but not divide them, and the
  # allocation that minimizes tax is its own optimization, documented as an
  # approximation per state rather than solved here.
  #
  # Parameters:
  #   - tax_unit (df) : units with law columns joined and params backfilled
  #   - spouse (int)  : 1 or 2, which spouse's column to build
  #   - law_mfs (df)  : one row of the state-year law at filing status 3
  #
  # Returns: tibble of the same shape as tax_unit (df).
  #----------------------------------------------------------------------------

  stopifnot(spouse %in% c(1, 2))
  col = tax_unit

  # law_mfs is the RAW law row, so a parameter the state does not encode sits
  # there as NA. Swapping those in would undo the backfill the joint unit
  # already had, so the column is re-backfilled: a parameter absent from the
  # married-separate row must fall back to its schema default, not to the
  # joint value it happened to be resolved to
  law_cols = intersect(names(law_mfs), names(col))
  for (v in law_cols) {
    col[[v]] = law_mfs[[v]][1]
  }
  col %<>% ensure_st_params()

  own_wages = if (spouse == 1) tax_unit$wages1 else tax_unit$wages2
  own_ei    = if (spouse == 1) tax_unit$ei1    else tax_unit$ei2
  own_age   = if (spouse == 1) tax_unit$age1   else tax_unit$age2
  own_blind = if (spouse == 1) tax_unit$blind1 else tax_unit$blind2

  joint_wages = coalesce(tax_unit$wages1, 0) + coalesce(tax_unit$wages2, 0)
  for (v in intersect(ST_SPLIT_WAGE_ANCHORED, names(col))) {
    col[[v]] = coalesce(own_wages, 0) + (col[[v]] - joint_wages) / 2
  }

  for (v in intersect(ST_SPLIT_HALVE, names(col))) {
    col[[v]] = col[[v]] / 2
  }

  # Optional data columns (config/interfaces/supplemental_inputs_schema.yaml)
  # follow the split class declared with them: `halve` here, `person` with the
  # wage slots below; `whole` and the has_<v> flags ride whole
  sup_split = supplemental_split_classes()
  for (v in intersect(sup_split$halve, names(col))) {
    col[[v]] = col[[v]] / 2
  }

  # Itemized deductions prorated by each column's share of AGI instead of
  # halved, where the state says so (AR Form AR3 lines 30-33: "you must
  # prorate your itemized deductions between spouses", the share being each
  # spouse's AGI over the total, rounded to the nearest whole percent). The
  # column's wage-anchored AGI stands in for the state's per-spouse AGI line
  if (any(tax_unit$st_ord.split_item_by_agi_share == 1)) {
    share = if_else(tax_unit$agi > 0,
                    pmin(1, pmax(0, round(100 * col$agi / tax_unit$agi) / 100)),
                    0.5)
    item_vars = grep('item_ded|^salt_', intersect(ST_SPLIT_HALVE, names(col)), value = TRUE)
    for (v in item_vars) {
      col[[v]] = if_else(tax_unit$st_ord.split_item_by_agi_share == 1,
                         tax_unit[[v]] * share, col[[v]])
    }
  }

  # Federal tax apportioned by each column's share of federal AGI instead of
  # halved, where the state says so (AL Form 40 instructions, line 12: on
  # separate Alabama returns from a joint federal return "the federal income
  # tax liability must be determined by a ratio of each spouse's federal
  # adjusted gross income to total joint federal adjusted gross income").
  # The column's wage-anchored AGI stands in for each spouse's federal AGI
  if (any(tax_unit$st_ord.split_fed_tax_by_agi_share == 1)) {
    share = if_else(tax_unit$agi > 0, pmin(1, pmax(0, col$agi / tax_unit$agi)), 0.5)
    fed_tax_vars = intersect(c('liab_bc', 'nonref', 'liab_niit', 'excess_ptc', 'eitc',
                               'ctc_ref', 'ed_ref', 'net_ptc'), names(col))
    for (v in fed_tax_vars) {
      col[[v]] = if_else(tax_unit$st_ord.split_fed_tax_by_agi_share == 1,
                         tax_unit[[v]] * share, col[[v]])
    }
  }

  col$filing_status = 3L
  col$wages1 = own_wages
  col$ei1    = own_ei
  col$age1   = own_age
  col$blind1 = own_blind
  col$wages2 = 0
  col$ei2    = 0
  col$age2   = NA_real_
  col$blind2 = NA
  for (base in ST_SPLIT_PERSON) {
    v1 = paste0(base, 1); v2 = paste0(base, 2)
    col[[v1]] = if (spouse == 1) tax_unit[[v1]] else tax_unit[[v2]]
    col[[v2]] = 0
  }
  for (base in sup_split$person_bases) {
    v1 = paste0(base, 1); v2 = paste0(base, 2)
    if (!all(c(v1, v2) %in% names(col))) next
    col[[v1]] = if (spouse == 1) tax_unit[[v1]] else tax_unit[[v2]]
    col[[v2]] = sup_split$person_empty[[v2]]
  }
  # A half-unit's spouse is the other half, which the split nets itself:
  # the spouse's-AGI overlay (and its presence flag) must not ride along
  if ('spouse_agi_mfs' %in% names(col)) {
    col$spouse_agi_mfs     = 0
    col$has_spouse_agi_mfs = FALSE
  }

  if (spouse == 2) {
    for (v in intersect(c('n_dep', 'n_dep_ctc', 'n_dep_eitc'), names(col))) {
      col[[v]] = 0L
    }
    for (v in intersect(c('dep_age1', 'dep_age2', 'dep_age3'), names(col))) {
      col[[v]] = NA_real_
    }
  }

  return(col)
}


st_split_election = function(tax_units, joint, credit_tables = NULL,
                             law_mfs = NULL) {

  #----------------------------------------------------------------------------
  # Runs the whole state pipeline again on each spouse's half-unit, sums the
  # two columns, and gives each electing couple whichever total is lower.
  #
  # Only a married unit under an electing law can benefit, so the two extra
  # passes run on THAT SUBSET of rows rather than the whole frame. This matters
  # because a mixed law slice carries every state at once: gating the passes on
  # the slice would triple the cost of every run containing one electing state.
  #
  # DOLLAR outputs come from the winning basis -- summed across columns where
  # the split wins. Logical and INTEGER outputs stay on the joint basis, since
  # they are return-level concepts (whether the unit files, whether it
  # itemized, whether an exclusivity package was taken) that splitting the
  # income does not redefine, and summing a pair of 0/1 flags would produce a
  # meaningless 2. Hence the selection below is on is.double(), not
  # is.numeric(): the integer flags st_age_package_taken/_forgone are numeric.
  #
  # Parameters:
  #   - tax_units (df)     : units with law columns joined and params filled
  #   - joint (df)         : the joint-basis result from st_pipeline()
  #   - credit_tables (df) : dense credit schedules
  #
  # Returns: tibble of state-calculated variables (df), same shape as joint.
  #----------------------------------------------------------------------------

  electing = which(tax_units$st_ord.split_election == 1 &
                     tax_units$filing_status == 2)
  if (length(electing) == 0) {
    return(joint)
  }

  # Fail loudly rather than silently computing the columns on joint-resolved
  # parameters, which would understate the couple's tax
  if (is.null(law_mfs) || nrow(law_mfs) != 1) {
    stop('st_ord.split_election is on but law_mfs was not supplied as one ',
         'married-separate law row; pass it through do_state_taxes()')
  }

  sub  = tax_units[electing, ]
  col1 = st_pipeline(st_split_spouse_unit(sub, 1, law_mfs), credit_tables)
  col2 = st_pipeline(st_split_spouse_unit(sub, 2, law_mfs), credit_tables)

  # Where the return pools the columns BEFORE credits (AR1000F line 30 adds
  # the two column taxes and the credits come off the total), a column whose
  # credits exceed its own tax hands the excess to the other. Summing column
  # liabilities would floor each at zero and lose it (2026-10-02 AR triage:
  # a retired couple's $476 of credits against a small second column)
  col_net  = pmax(0, col1$st_tax_pre_credit - col1$st_credits_nonref) +
             pmax(0, col2$st_tax_pre_credit - col2$st_credits_nonref)
  pool_net = pmax(0, col1$st_tax_pre_credit + col2$st_tax_pre_credit -
                     col1$st_credits_nonref - col2$st_credits_nonref)
  pool_adj = if_else(sub$st_ord.split_credits_pooled == 1, pool_net - col_net, 0)
  split_liab = col1$liab_st_iit + col2$liab_st_iit + pool_adj

  wins = coalesce(split_liab < joint$liab_st_iit[electing], FALSE)
  rows = electing[wins]
  if (length(rows) == 0) {
    return(joint)
  }

  joint_liab = joint$liab_st_iit[rows]
  for (v in setdiff(names(joint)[map_lgl(joint, is.double)], 'st_split_gain')) {
    joint[[v]][rows] = (col1[[v]] + col2[[v]])[wins]
  }
  for (v in intersect(c('liab_st_iit', 'liab_st_individual_net'), names(joint))) {
    joint[[v]][rows] = joint[[v]][rows] + pool_adj[wins]
  }
  joint$st_split_used[rows] = TRUE
  joint$st_split_gain[rows] = joint_liab - joint$liab_st_iit[rows]

  return(joint)
}
