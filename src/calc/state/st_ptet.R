#---------------------------------------------------------------------
# Function to calculate the state side of pass-through entity taxes
#---------------------------------------------------------------------

# Set return variables for function
return_vars$calc_st_ptet = c('st_ptet', 'st_ptet_addback', 'st_ptet_credit')


st_ptet_active = function(tax_unit) {

  #----------------------------------------------------------------------------
  # Whether the state PTET treatment applies: only under ptet.mode 1
  # (src/calc/ptet.R). Under the legacy federal workaround the state
  # calculator is unchanged.
  #
  # Parameters:
  #   - tax_unit (df) : tibble of tax units
  #
  # Returns: TRUE if the state PTET treatment applies (bool).
  #----------------------------------------------------------------------------

  'ptet.mode' %in% names(tax_unit) && all(tax_unit$ptet.mode == PTET_MODE_REPORTED)
}



calc_st_ptet = function(tax_unit, fill_missings = F) {

  #----------------------------------------------------------------------------
  # Applies a state's treatment of a pass-through entity tax (PTET) to the
  # records whose entities elected it (design:
  # research/state_tax/ptet/ptet_methodology.md sections 3 to 5; decision
  # S48). The record's pass-through income is the REPORTED amount, already
  # net of the PTET where the entity elected.
  #
  # The election and the PTET come from ptet_election() (src/calc/ptet.R).
  # In a simulation they arrive as columns, computed from the scenario's own
  # federal calculation (ptet_state_elections(), attached in
  # get_state_totals()), because the gain from electing depends on the federal
  # law in force and not on the state's reference-law context. Where they are
  # not supplied (worksheet tests), they are computed from this frame.
  #
  # State treatment where the record elects:
  #   - credit state (st_ptet.method 1): a credit of credit_share x PTET;
  #     where owners must add the entity's deduction back (st_ptet.addback 1)
  #     state income rises by the PTET, to income before it
  #   - exclusion state (st_ptet.method 2): the owner excludes the reported
  #     pass-through income the entity paid on; no credit
  #
  # Not modeled: PTET paid to another state and the resident credit for it,
  # graduated entity schedules, local entity taxes, carryforward of a
  # nonrefundable credit.
  #
  # Parameters:
  #   - tax_unit (df | list) : either a dataframe or list containing required
  #                            variables (listed below)
  #   - fill_missings (bool) : whether to populate any unsupplied variables
  #                            with 0s (used in testing, not in simulation)
  #
  # Returns: dataframe of following variables:
  #   - st_ptet (dbl)         : this state's entity tax on the owner's share
  #                             (collected from the entity, outside
  #                             liab_st_iit)
  #   - st_ptet_addback (dbl) : net addition to state income (negative in an
  #                             exclusion state)
  #   - st_ptet_credit (dbl)  : owner's credit for the entity tax
  #----------------------------------------------------------------------------

  if (!st_ptet_active(tax_unit)) {
    return(tibble(st_ptet = rep(0, nrow(tax_unit)), st_ptet_addback = 0,
                  st_ptet_credit = 0))
  }

  election_vars = c('ptet_amount_part', 'ptet_amount_scorp',
                    'ptet_elect_part', 'ptet_elect_scorp')
  if (!all(election_vars %in% names(tax_unit))) {
    tax_unit = tax_unit %>%
      select(-any_of(election_vars)) %>%
      bind_cols(ptet_federal_position(tax_unit)) %>%
      (\(d) bind_cols(d, ptet_election(d) %>% select(all_of(election_vars))))
  }

  req_vars = c(

    # Tax unit attributes
    'part',              # (dbl) reported net partnership income
    'scorp',             # (dbl) reported net S-corporation income
    'ptet_amount_part',  # (dbl) PTET on the partnership share if it elected
    'ptet_amount_scorp', # (dbl) PTET on the S-corporation share if it elected
    'ptet_elect_part',   # (lgl) whether the partnership elected
    'ptet_elect_scorp',  # (lgl) whether the S corporation elected

    # State tax law attributes
    'st_ptet.method',        # (int) owner relief: 0 none, 1 credit, 2 exclusion
    'st_ptet.credit_share',  # (dbl) credit as a share of the entity tax
    'st_ptet.addback'        # (int) whether owners add back the entity's deduction
  )

  tax_unit %>%
    parse_calc_fn_input(req_vars, fill_missings) %>%
    mutate(

      # This state's entity tax on the owner's share
      st_ptet = ptet_elect_part * ptet_amount_part +
                ptet_elect_scorp * ptet_amount_scorp,

      # State income: up by the PTET where owners add it back; down by the
      # reported income the entity paid on in an exclusion state
      st_ptet_addback = case_when(
        st_ptet.method == 1 & st_ptet.addback == 1 ~ st_ptet,
        st_ptet.method == 2 ~ -(ptet_elect_part * pmax(0, part) +
                                ptet_elect_scorp * pmax(0, scorp)),
        TRUE ~ 0
      ),

      st_ptet_credit = (st_ptet.method == 1) * st_ptet.credit_share * st_ptet
    ) %>%
    select(all_of(return_vars$calc_st_ptet)) %>%
    return()
}
