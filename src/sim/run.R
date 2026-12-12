#-----------------------------------------------
# run.R
#
# Contains functions to execute full simulation
#-----------------------------------------------



mc_cores = function(cap = 32) {

  #----------------------------------------------------------------------------
  # Worker count for mclapply(), scheduler-aware.
  #
  # Honors an explicit MC_CORES override, then the SLURM allocation
  # (SLURM_CPUS_PER_TASK), before falling back to the machine's physical core
  # count. detectCores() reports the whole machine, not the cores the scheduler
  # granted, so on a shared SLURM node the two diverge and the job oversubscribes
  # the node. Guards against unset / non-numeric / non-positive env values.
  #
  # Origin: AI-Fiscal Tax-Simulator patch Issue 3, filed upstream as
  # Budget-Lab-Yale/Tax-Simulator#130 (see AI-Fiscal docs/tax_simulator_patches.md).
  #
  # Parameters:
  #   - cap (int) : maximum worker count for the physical-core fallback
  #
  # Returns: positive integer worker count (int).
  #----------------------------------------------------------------------------

  env = Sys.getenv('MC_CORES', Sys.getenv('SLURM_CPUS_PER_TASK', ''))
  n   = suppressWarnings(as.integer(env))
  if (!is.na(n) && n >= 1) return(n)
  min(cap, detectCores(logical = FALSE))
}



do_scenario = function(ID, baseline_mtrs) {
  
  #----------------------------------------------------------------------------
  # Executes full simulation for a given scenario. 
  # 
  # Parameters:
  #   - ID (str)           : scenario ID
  #   - baseline_mtrs (df) : tibble of baseline MTRs indexed by year/tax unit 
  #                          ID; NULL if this scenario is the baseline or if 
  #                          no MTR variables were specified 
  #
  # Returns: tibble of baseline MTRs if this scenario is the baseline (df); 
  #          NULL otherwise.
  #----------------------------------------------------------------------------
  
  if (globals$multicore != 'scenario') {
    print(paste0("Running scenario ", "'", ID, "'"))
  }
  
  # Get scenario info
  scenario_info = get_scenario_info(ID)

  
  #-----------------
  # Initialize data
  #-----------------

  # Calculate VAT price offset 
  vat_price_offset = get_vat_price_offset(
    macro_root = scenario_info$interface_paths$`Macro-Projections`, 
    vat_root   = scenario_info$interface_paths$`Value-Added-Tax-Model`, 
    years      = scenario_info$years
  )
  
  # Calculate excess growth offset
  excess_growth_offset = get_excess_growth_offset(
    excess_growth = scenario_info$excess_growth, 
    start_year    = scenario_info$excess_growth_start_year, 
    years         = scenario_info$years
  )
  
  # Get price and wage index series
  indexes = generate_indexes(
    macro_root           = scenario_info$interface_paths$`Macro-Projections`, 
    vat_price_offset     = vat_price_offset, 
    excess_growth_offset = excess_growth_offset
  )
  
  # Build (and write) tax law
  tax_law = build_tax_law(scenario_info, indexes)
  
  
  #----------------
  # Run simulation
  #----------------
  
  # Run fused static/conventional simulation
  static_mtrs = run_sim(scenario_info        = scenario_info,
                        tax_law              = tax_law,
                        baseline_mtrs        = baseline_mtrs,
                        indexes              = indexes,
                        vat_price_offset     = vat_price_offset,
                        excess_growth_offset = excess_growth_offset)
  
  
  #--------------------
  # Do post-processing
  #--------------------
  
  if (ID != 'baseline') {
    
    # Formatted 1040 report
    build_1040_report(ID)
    
    # Revenue estimates
    calc_rev_est(ID)
    
    # Distribution tables
    build_distribution_tables(ID, baseline_id = 'baseline')
    
    # Time burden tables
    # (Formerly disabled — segfaulted under --multicore scenario via a fork x
    # multithreaded-BLAS interaction. Root-caused and fixed in calc_time_burden();
    # AI-Fiscal Issue 1 / upstream Budget-Lab-Yale/Tax-Simulator#128.)
    build_timeburden_table(ID)

    # Horizontal equity
    # (Formerly disabled — cut() "breaks are not unique" on counterfactual
    # point-mass income. Root-caused and fixed in build_horizontal_table();
    # AI-Fiscal Issue 2 / upstream Budget-Lab-Yale/Tax-Simulator#129.)
    build_horizontal_table(ID)

    # State revenue estimates (no-op when state mode is off)
    build_state_rev_est(ID)
  }
  
  # Return MTRs if running baseline
  if (ID == 'baseline') {

    # CBO baseline benchmark (baseline-only post-processing)
    build_cbo_comparison(ID)

    return(static_mtrs)
  }
}



run_sim = function(scenario_info, tax_law, baseline_mtrs,
                   indexes, vat_price_offset, excess_growth_offset) {

  #----------------------------------------------------------------------------
  # Runs full simulation for a given scenario, producing both static and
  # conventional results in a single pass over the data.
  #
  # Parameters:
  #   - scenario_info (list)      : scenario info object; see get_scenario_info()
  #   - tax_law (df)              : tax law tibble; see build_tax_law()
  #   - baseline_mtrs             : tibble of baseline MTRs indexed by year/tax
  #                                 unit  ID; NULL if this scenario is the
  #                                 baseline or if no MTR variables were specified
  #   - indexes (df)              : tibble of growth rates for various economic
  #                                 indexes ; see generate_indexes()
  #   - vat_price_offset (df)     : series of price level adjustment factors to
  #                                 reflect introduction of a VAT
  #   - excess_growth_offset (df) : income adjustment factors reflecting excess
  #                                 real GDP growth scenario
  #
  # Returns: tibble of marginal tax rates (df).
  #----------------------------------------------------------------------------

  # Run simulation for all years (parallel or sequential depending on settings)
  if (globals$multicore == 'year') {

    # Parallel execution of years
    output = mclapply(
      X = scenario_info$years,
      FUN = function(year) {
        run_one_year(year                 = year,
                     scenario_info        = scenario_info,
                     tax_law              = tax_law,
                     baseline_mtrs        = baseline_mtrs,
                     indexes              = indexes,
                     vat_price_offset     = vat_price_offset,
                     excess_growth_offset = excess_growth_offset)
      },
      mc.cores = mc_cores()   # scheduler-aware; see mc_cores() above (upstream #130)
    )
  } else {

    # Sequential execution
    output = list()
    for (t in seq_along(scenario_info$years)) {

      year = scenario_info$years[t]

      # Run simulation of year
      output[[t]] = run_one_year(year                 = year,
                                 scenario_info        = scenario_info,
                                 tax_law              = tax_law,
                                 baseline_mtrs        = baseline_mtrs,
                                 indexes              = indexes,
                                 vat_price_offset     = vat_price_offset,
                                 excess_growth_offset = excess_growth_offset)
    }
  }

  # --- Write static outputs ---
  static_root = file.path(scenario_info$output_path, 'static')

  vat_price_offset %>%
    write_csv(file.path(static_root, 'supplemental', 'vat_price_offset.csv'))
  excess_growth_offset %>%
    write_csv(file.path(static_root, 'supplemental', 'excess_growth_offset.csv'))

  static_totals_pr = output %>%
    map(.f = ~.x$static_totals$pr) %>%
    bind_rows() %>%
    write_csv(file.path(static_root, 'totals', 'payroll.csv'))

  static_totals_1040 = output %>%
    map(.f = ~.x$static_totals$`1040`) %>%
    bind_rows() %>%
    write_csv(file.path(static_root, 'totals', '1040.csv'))

  output %>%
    map(.f = ~.x$static_totals$`1040_by_agi`) %>%
    bind_rows() %>%
    write_csv(file.path(static_root, 'totals', '1040_by_agi.csv'))

  # State mode: write state totals and the parsed state tax law
  if (!is.null(scenario_info$states)) {
    output %>%
      map(.f = ~.x$static_totals$state) %>%
      bind_rows() %>%
      write_csv(file.path(static_root, 'totals', 'state.csv'))
    build_state_tax_law(
      states           = scenario_info$states,
      years            = scenario_info$years,
      indexes          = indexes,
      state_tax_law_id = scenario_info$state_tax_law_id,
      output_path      = scenario_info$output_path
    )
    write_supplemental_coverage(output, static_root)
  }

  static_totals_pr %>%
    left_join(static_totals_1040, by = 'year') %>%
    calc_receipts(
      scenario_root         = static_root,
      vat_root              = scenario_info$interface_paths$`Value-Added-Tax-Model`,
      other_root            = scenario_info$interface_paths$`Macro-Projections`,
      cost_recovery_root    = scenario_info$interface_paths$`Cost-Recovery-Simulator`,
      off_model_root        = scenario_info$interface_paths$`Off-Model-Estimates`,
      excess_growth_all_rev = scenario_info$excess_growth_all_rev
    )

  # --- Write conventional outputs (skip for baseline) ---
  if (scenario_info$ID != 'baseline') {

    conv_root = file.path(scenario_info$output_path, 'conventional')

    vat_price_offset %>%
      write_csv(file.path(conv_root, 'supplemental', 'vat_price_offset.csv'))
    excess_growth_offset %>%
      write_csv(file.path(conv_root, 'supplemental', 'excess_growth_offset.csv'))

    conv_totals_pr = output %>%
      map(.f = ~.x$conventional_totals$pr) %>%
      bind_rows() %>%
      write_csv(file.path(conv_root, 'totals', 'payroll.csv'))

    conv_totals_1040 = output %>%
      map(.f = ~.x$conventional_totals$`1040`) %>%
      bind_rows() %>%
      write_csv(file.path(conv_root, 'totals', '1040.csv'))

    output %>%
      map(.f = ~.x$conventional_totals$`1040_by_agi`) %>%
      bind_rows() %>%
      write_csv(file.path(conv_root, 'totals', '1040_by_agi.csv'))

    # State mode: write conventional state totals
    if (!is.null(scenario_info$states)) {
      output %>%
        map(.f = ~.x$conventional_totals$state) %>%
        bind_rows() %>%
        write_csv(file.path(conv_root, 'totals', 'state.csv'))
    }

    conv_totals_pr %>%
      left_join(conv_totals_1040, by = 'year') %>%
      calc_receipts(
        scenario_root         = conv_root,
        vat_root              = scenario_info$interface_paths$`Value-Added-Tax-Model`,
        other_root            = scenario_info$interface_paths$`Macro-Projections`,
        cost_recovery_root    = scenario_info$interface_paths$`Cost-Recovery-Simulator`,
        off_model_root        = scenario_info$interface_paths$`Off-Model-Estimates`,
        excess_growth_all_rev = scenario_info$excess_growth_all_rev
      )
  }

  # Return MTRs
  output %>%
    map(.f = ~ .x$mtrs) %>%
    bind_rows() %>%
    return()
}



run_one_year = function(year, scenario_info, tax_law, baseline_mtrs,
                        indexes, vat_price_offset, excess_growth_offset) {

  #----------------------------------------------------------------------------
  # Runs a single year of tax simulation, producing both static and
  # conventional results in a single pass over the data.
  #
  # Parameters:
  #   - year (int)                : year to run
  #   - scenario_info (list)      : scenario info object; see get_scenario_info()
  #   - tax_law (df)              : tax law tibble; see build_tax_law()
  #   - baseline_mtrs             : tibble of baseline MTRs indexed by year/tax
  #                                 unit ID; NULL if this scenario is the baseline
  #                                 or if no MTR variables were specified
  #   - indexes (df)              : tibble of growth rates for various economic
  #                                 indexes ; see generate_indexes()
  #   - vat_price_offset (df)     : series of price level adjustment factors to
  #                                 reflect introduction of a VAT
  #   - excess_growth_offset (df) : income adjustment factors reflecting excess
  #                                 real GDP growth scenario
  #
  # Returns: list of:
  #  - mtrs (df)                  : tibble of static marginal tax rates for this
  #                                 year
  #  - static_totals (list)       : list of tibbles for this year's static tax
  #                                 aggregates
  #  - conventional_totals (list) : list of tibbles for this year's conventional
  #                                 tax aggregates (NULL for baseline)
  #----------------------------------------------------------------------------

  if (globals$multicore != 'year') {
    print(paste0('Running ', year, ' for scenario ', "'", scenario_info$ID, "'"))
  }



  #--------------------------------
  # Load and process tax unit data
  #--------------------------------

  # Read data
  tax_units = scenario_info$interface_paths$`Tax-Data` %>%
    read_microdata(year) %>%

    # Subset records if running with a sample of the full data. Design C:
    # membership is a rule keyed on the record's id, evaluated against THIS
    # year's ids, because each year emits only its own live records.
    filter(in_subsample(id, globals$pct_sample)) %>%
    mutate(weight = weight / globals$pct_sample,
           year   = year) %>%

    # Assign random numbers, built for this year's own ids. S23 makes every
    # draw a function of the id alone, so a record gets the same values here
    # as it would in any other year or vintage.
    (\(d) bind_cols(d, build_random_numbers(d$id))) %>%

    # Preserve the filed status so a reference-law context can apply its own
    # filing-status rules instead of inheriting a scenario-only recode.
    mutate(filing_status_input = filing_status) %>%

    # Recode filing status if tax law departs from traditional options
    left_join(tax_law %>%
                distinct(year, filing.repeal_hoh),
              by = 'year') %>%
    mutate(filing_status = if_else(filing.repeal_hoh == 1 & filing_status == 4,
                                   1,
                                   filing_status)) %>%

    # Join tax law
    left_join(tax_law, by = c('year', 'filing_status')) %>%

    # Pass-through entity taxes on the federal side (ptet.mode 0: the legacy
    # SALT workaround; 1: none, the microdata are reported amounts)
    calc_ptet() %>%

    # Adjust Social Security benefits for VAT-driven price level increase
    do_ss_cola(year, vat_price_offset) %>%

    # Adjust capital income for VAT-drive price level increase
    do_capital_adjustment(year, vat_price_offset) %>%

    # Adjust intensive-margin variables for excess real GDP growth
    do_excess_growth(scenario_info, excess_growth_offset) %>%

    # Compute CPI ratio for capital gains basis indexation
    calc_kg_cpi_ratio(indexes, year)


  #----------
  # Do taxes
  #----------

  # Read baseline payroll taxes
  baseline_pr_er = NULL
  if (scenario_info$ID != 'baseline') {
    baseline_pr_er = globals$baseline_root %>%
      file.path('baseline/static/detail', paste0(year, '.csv')) %>%
      fread() %>%
      tibble() %>%
      select(id, baseline1 = liab_fica_er1, baseline2 = liab_fica_er2)
  }

  # List calculated tax variables (federal only; state vars are computed in a
  # separate downstream pass, plan §2.4)
  vars_1040 = fed_calc_vars(incl_payroll = F)


  # --- STATE MODE PREP ---
  # Built per year inside run_one_year (cheap YAML parse) so the function
  # signature is unchanged and the SLURM worker needs no sync (CLAUDE.md)
  state_tax_law = NULL
  state_weights = NULL
  state_conformity_groups = NULL
  state_reference_tax_laws = list()
  supplemental = NULL
  if (!is.null(scenario_info$states)) {
    state_tax_law = build_state_tax_law(
      states           = scenario_info$states,
      years            = year,
      indexes          = indexes,
      state_tax_law_id = scenario_info$state_tax_law_id
    )
    state_conformity_groups = load_state_conformity_groups()
    validate_state_federal_conformity(
      state_tax_law, scenario_info$tax_law_id, state_conformity_groups
    )
    state_reference_tax_laws = build_state_reference_tax_laws(
      state_tax_law, indexes, state_conformity_groups
    )
    state_weights = build_state_weights(
      tax_units  = tax_units,
      year       = year,
      method     = scenario_info$state_weights_method,
      states     = scenario_info$states,
      root       = scenario_info$interface_paths$`State-Weights`,
      pct_sample = globals$pct_sample
    )
    # Optional data columns for the state calculator (decision S43): read once
    # per year, joined per state inside get_state_totals(); NULL when the row
    # did not opt in, so the federal pass never sees them
    supplemental = build_supplemental_inputs(
      tax_units     = tax_units,
      year          = year,
      variables     = scenario_info$supplemental_inputs,
      roots         = scenario_info$interface_paths[intersect(supplemental_input_interfaces(),
                                                              names(scenario_info$interface_paths))],
      states        = scenario_info$states,
      state_weights = state_weights,
      pct_sample    = globals$pct_sample
    )
  }


  # --- STATIC PASS ---
  # Use %>% (not %<>%) so original tax_units stays unmodified for conventional pass
  # PTET elections that change under a counterfactual are recalculated on
  # stacked rows (do_taxes_ptet()); with no changed election, in a baseline
  # run and under ptet.mode 0 this is exactly do_taxes()
  ptet_ctx = ptet_counterfactual_context(tax_units, year, scenario_info,
                                         indexes, state_tax_law, state_weights)
  static_calc = tax_units %>%
    do_taxes_ptet(baseline_pr_er = baseline_pr_er,
                  vars_1040      = vars_1040,
                  vars_payroll   = return_vars$calc_pr,
                  ptet_ctx       = ptet_ctx)
  tax_units_static = static_calc$tax_units
  static_state_contexts = build_state_reference_contexts(
    tax_units_calc       = tax_units_static,
    normal_tax_law       = tax_law,
    reference_tax_laws   = state_reference_tax_laws,
    vars_1040            = vars_1040
  )

  # Calculate static marginal tax rates
  static_mtrs_year = NULL
  if (!is.null(scenario_info$mtr_vars)) {
    static_mtrs_year = scenario_info$mtr_vars %>%
      map2(.y = scenario_info$mtr_types,
           .f = ~ calc_mtrs(
             tax_units       = tax_units_static %>%
                                 select(-all_of(fed_calc_vars())),
             actual_liab_iit = tax_units_static$liab_iit_net,
             actual_liab_pr  = tax_units_static$liab_pr,
             var             = .x,
             pr              = F,
             type            = .y
          )
      ) %>%
      bind_cols() %>%
      mutate(id   = tax_units_static$id,
             year = year) %>%
      relocate(id, year)

    # Add MTRs to static tax units dataframe
    tax_units_static %<>%
      left_join(static_mtrs_year %>%
                  select(-year),
                by = 'id')
  }

  # Totals read the calculated rows, which are one per record unless PTET
  # elections changed; everything else reads one row per record
  tax_units_static_rows = tax_units_static
  tax_units_static      = ptet_collapse(tax_units_static_rows)
  if (!is.null(static_mtrs_year) && 'id_record' %in% names(tax_units_static_rows)) {
    static_mtrs_year = tax_units_static %>%
      select(id, all_of(setdiff(names(static_mtrs_year), c('id', 'year')))) %>%
      mutate(year = year) %>%
      relocate(id, year)
  }

  # Write static detail
  tax_units_static %>%
    select(all_of(globals$detail_vars), starts_with('mtr_')) %>%
    write_csv(file.path(scenario_info$output_path, 'static', 'detail',
                        paste0(year, '.csv')))

  # Get static totals (state totals NULL unless state mode is on); when
  # state_detail is on, the compact per-year state liability matrix is
  # written in the same pass; state_detail = 2 adds the long (id, state)
  # component file
  static_state_detail_path = NULL
  static_state_components_path = NULL
  if (!is.null(scenario_info$states) && scenario_info$state_detail >= 1) {
    static_state_detail_path = file.path(scenario_info$output_path, 'static',
                                         'detail', 'state',
                                         paste0(year, '.csv'))
  }
  if (!is.null(scenario_info$states) && scenario_info$state_detail == 2) {
    static_state_components_path = file.path(scenario_info$output_path,
                                             'static', 'detail', 'state',
                                             'components',
                                             paste0(year, '.csv.gz'))
  }
  static_totals = list(pr            = get_pr_totals(tax_units_static_rows, year),
                        `1040`        = get_1040_totals(tax_units_static_rows, year),
                        `1040_by_agi` = get_1040_totals(tax_units_static_rows, year, T),
                        state         = get_state_totals(tax_units_static_rows,
                                                         state_tax_law,
                                                         state_weights, year,
                                                         static_state_detail_path,
                                                         static_state_contexts,
                                                         state_conformity_groups,
                                                         supplemental = supplemental,
                                                         components_path = static_state_components_path,
                                                         ptet = static_calc$ptet),
                        supplemental_coverage = if (is.null(supplemental)) NULL else
                                                supplemental$coverage)


  # --- CONVENTIONAL PASS ---
  has_behavior        = length(scenario_info$behavior_modules) > 0
  conventional_totals = NULL

  if (has_behavior) {

    # Behavioral feedback on original (unmodified) tax_units
    conv_calc = tax_units %>%
      do_behavioral_feedback(behavior_modules = scenario_info$behavior_modules,
                             baseline_mtrs    = baseline_mtrs,
                             static_mtrs      = static_mtrs_year,
                             scenario_info    = scenario_info,
                             indexes          = indexes) %>%
      do_taxes_ptet(baseline_pr_er = baseline_pr_er,
                    vars_1040      = vars_1040,
                    vars_payroll   = return_vars$calc_pr,
                    ptet_ctx       = ptet_ctx)
    tax_units_conv = conv_calc$tax_units
    conv_state_contexts = build_state_reference_contexts(
      tax_units_calc       = tax_units_conv,
      normal_tax_law       = tax_law,
      reference_tax_laws   = state_reference_tax_laws,
      vars_1040            = vars_1040
    )

    # Calculate conventional marginal tax rates
    if (!is.null(scenario_info$mtr_vars)) {
      conv_mtrs = scenario_info$mtr_vars %>%
        map2(.y = scenario_info$mtr_types,
             .f = ~ calc_mtrs(
               tax_units       = tax_units_conv %>%
                                   select(-all_of(fed_calc_vars())),
               actual_liab_iit = tax_units_conv$liab_iit_net,
               actual_liab_pr  = tax_units_conv$liab_pr,
               var             = .x,
               pr              = F,
               type            = .y
            )
        ) %>%
        bind_cols() %>%
        mutate(id   = tax_units_conv$id,
               year = year) %>%
        relocate(id, year)

      tax_units_conv %<>%
        left_join(conv_mtrs %>%
                    select(-year),
                  by = 'id')
    }

    tax_units_conv_rows = tax_units_conv
    tax_units_conv      = ptet_collapse(tax_units_conv_rows)

    # Write conventional detail
    tax_units_conv %>%
      select(all_of(globals$detail_vars), starts_with('mtr_')) %>%
      write_csv(file.path(scenario_info$output_path, 'conventional', 'detail',
                          paste0(year, '.csv')))

    # Get conventional totals (state totals NULL unless state mode is on)
    conv_state_detail_path = NULL
    conv_state_components_path = NULL
    if (!is.null(scenario_info$states) && scenario_info$state_detail >= 1) {
      conv_state_detail_path = file.path(scenario_info$output_path,
                                         'conventional', 'detail', 'state',
                                         paste0(year, '.csv'))
    }
    if (!is.null(scenario_info$states) && scenario_info$state_detail == 2) {
      conv_state_components_path = file.path(scenario_info$output_path,
                                             'conventional', 'detail', 'state',
                                             'components',
                                             paste0(year, '.csv.gz'))
    }
    conventional_totals = list(pr            = get_pr_totals(tax_units_conv_rows, year),
                                `1040`        = get_1040_totals(tax_units_conv_rows, year),
                                `1040_by_agi` = get_1040_totals(tax_units_conv_rows, year, T),
                                state         = get_state_totals(tax_units_conv_rows,
                                                                 state_tax_law,
                                                                 state_weights, year,
                                                                 conv_state_detail_path,
                                                                 conv_state_contexts,
                                                                 state_conformity_groups,
                                                                 supplemental = supplemental,
                                                                 components_path = conv_state_components_path,
                                                                 ptet = conv_calc$ptet))

  } else if (scenario_info$ID != 'baseline') {

    # No behavior: write static data to conventional output (replaces file copy)
    tax_units_static %>%
      select(all_of(globals$detail_vars), starts_with('mtr_')) %>%
      write_csv(file.path(scenario_info$output_path, 'conventional', 'detail',
                          paste0(year, '.csv')))

    # Mirror the static state detail matrix, if written
    if (!is.null(static_state_detail_path) &&
        file.exists(static_state_detail_path)) {
      conv_state_dir = file.path(scenario_info$output_path, 'conventional',
                                 'detail', 'state')
      dir.create(conv_state_dir, recursive = T, showWarnings = F)
      file.copy(static_state_detail_path,
                file.path(conv_state_dir, paste0(year, '.csv')),
                overwrite = T)
    }

    conventional_totals = static_totals
  }

  # Return required data
  return(list(mtrs                = static_mtrs_year,
              static_totals       = static_totals,
              conventional_totals = conventional_totals))
}
