# Copyright 2019 Battelle Memorial Institute; see the LICENSE file.

# GCAM-Korea 9.1: adaptation of zgcamusa_L222.en_transformation.R.
# Keep legacy _USA output names for the existing XML and other downstream chunks.
# Replace the original USA chunk; do not load both versions.
# No new CSV required: use 2021 province coal/gas production from Korea L111.
# Future CTL/GTL siting follows the original domestic production proxy.
# If a fuel has zero domestic production everywhere, use neutral shareweights
# (1 in every province), rather than 0/0 or implicitly prohibiting imports.
# Historical CTL/GTL weights remain zero; original global technology options remain.
# Korea nationwide fuel market = South Korea; single grid market from states_subregions.
#' module_gcamkorea_L222.en_transformation
#' Prepare Korean provincial refining sectors, technologies and calibration.
#' @param command Data system API command.
#' @param ... Additional arguments.
#' @return Declared inputs/outputs or 22 legacy Level 2 data tables.
#' @importFrom dplyr bind_rows distinct filter if_else group_by left_join mutate one_of pull select summarise
#' @importFrom tidyr separate unite
module_gcamkorea_L222.en_transformation <- function(command, ...) {
  if(command == driver.DECLARE_INPUTS) {
    return(c(FILE = "gcam-usa/states_subregions",
             FILE = "energy/calibrated_techs",
             "L111.Prod_EJ_R_F_Yh_USA",
             "L222.Supplysector_en",
             "L222.SubsectorLogit_en",
             "L222.StubTech_en",
             "L222.StubTechCoef_refining",
             "L222.GlobalTechInterp_en",
             "L222.GlobalTechCoef_en",
             "L222.GlobalTechCost_en",
             "L222.GlobalTechShrwt_en",
             "L222.GlobalTechCapture_en",
             "L222.GlobalTechSCurve_en",
             "L222.GlobalTechProfitShutdown_en",
             "L122.out_EJ_state_refining_F",
             "L202.CarbonCoef"))
  } else if(command == driver.DECLARE_OUTPUTS) {
    return(c("L222.DeleteStubTech_USAen",
             "L222.PassThroughSector_USAen",
             "L222.Tech_USAen",
             "L222.TechShrwt_USAen",
             "L222.TechInterp_USAen",
             "L222.TechCoef_USAen",
             "L222.Production_USArefining",
             "L222.Supplysector_en_USA",
             "L222.SubsectorShrwtFllt_en_USA",
             "L222.StubTechProd_refining_USA",
             "L222.StubTechMarket_en_USA",
             "L222.CarbonCoef_en_USA",
             "L222.GlobalTechSCurve_en_USA",
             "L222.GlobalTechProfitShutdown_en_USA",
             "L222.GlobalTechCost_en_USA",
             "L222.SubsectorLogit_en_USA",
             "L222.StubTech_en_USA",
             "L222.StubTechCoef_refining_USA",
             "L222.GlobalTechInterp_en_USA",
             "L222.GlobalTechCoef_en_USA",
             "L222.GlobalTechShrwt_en_USA",
             "L222.GlobalTechCapture_en_USA"))
  } else if(command == driver.MAKE) {

    all_data <- list(...)[[1]]

    # Load required inputs
    states_subregions <- get_data(all_data, "gcam-usa/states_subregions")
    calibrated_techs <- get_data(all_data, "energy/calibrated_techs")
    L111.Prod_EJ_R_F_Yh_USA <- get_data(all_data, "L111.Prod_EJ_R_F_Yh_USA", strip_attributes = TRUE)
    L222.Supplysector_en <- get_data(all_data, "L222.Supplysector_en")
    L222.SubsectorLogit_en <- get_data(all_data, "L222.SubsectorLogit_en", strip_attributes = TRUE)
    L222.StubTech_en <- get_data(all_data, "L222.StubTech_en", strip_attributes = TRUE)
    L222.StubTechCoef_refining <- get_data(all_data, "L222.StubTechCoef_refining", strip_attributes = TRUE)
    L222.GlobalTechInterp_en <- get_data(all_data, "L222.GlobalTechInterp_en", strip_attributes = TRUE)
    L222.GlobalTechCoef_en <- get_data(all_data, "L222.GlobalTechCoef_en", strip_attributes = TRUE)
    L222.GlobalTechCost_en <- get_data(all_data, "L222.GlobalTechCost_en", strip_attributes = TRUE)
    L222.GlobalTechShrwt_en <- get_data(all_data, "L222.GlobalTechShrwt_en", strip_attributes = TRUE)
    L222.GlobalTechCapture_en <- get_data(all_data, "L222.GlobalTechCapture_en", strip_attributes = TRUE)
    L222.GlobalTechSCurve_en <- get_data(all_data, "L222.GlobalTechSCurve_en", strip_attributes = TRUE)
    L222.GlobalTechProfitShutdown_en <- get_data(all_data, "L222.GlobalTechProfitShutdown_en", strip_attributes = TRUE)
    L122.out_EJ_state_refining_F <- get_data(all_data, "L122.out_EJ_state_refining_F", strip_attributes = TRUE)
    L202.CarbonCoef <- get_data(all_data, "L202.CarbonCoef")

    # silence check package notes
    logit.year.fillout <- year <- from.year <- to.year <- region <- supplysector <- subsector <-
      technology <- sector.name <- subsector.name <- sector <- state <- fuel <- value <- market.name <-
      trash <- calOutputValue <- minicam.energy.input <- supplysector.x <- supplysector.y <-
      calibration <- grid_region <- stub.technology <- key <- coal <- natural_gas <- coal_fract <-
      share.weight <- gas_fract <- coefficient <- NULL

    # ---- Korea configuration, historical feedstock proxy and L122 audit ----
    if (!exists("gcamkorea.KOR_REGION", inherits = TRUE) ||
        !identical(gcamkorea.KOR_REGION, "South Korea")) {
      stop("Set gcamkorea.KOR_REGION <- 'South Korea' in constants.R.", call. = FALSE)
    }
    refining_sector <- "refining"
    if (!all(c("state", "grid_region") %in% names(states_subregions))) {
      stop("states_subregions must contain state and grid_region.", call. = FALSE)
    }
    provinces <- as.character(states_subregions$state)
    stopifnot(length(provinces) == 17L, !anyNA(provinces),
              all(nzchar(provinces)), !anyDuplicated(provinces),
              !anyNA(states_subregions$grid_region),
              setequal(as.character(states_subregions$grid_region), "Korea_grid"),
              !gcamkorea.KOR_REGION %in% provinces)
    # Fuel production from Korea L111 is in EJ. Ratios are unitless.
    # The L111 output is sparse: no row for a province/resource means no
    # modeled production, not an observation to be interpolated.
    fossil <- L111.Prod_EJ_R_F_Yh_USA
    stopifnot(all(c("region", "resource", "reserve.subresource", "year", "value") %in% names(fossil)),
              all(fossil$region %in% provinces), !anyNA(fossil),
              all(is.finite(fossil$value)), all(fossil$value >= 0),
              !anyDuplicated(fossil[c("region", "resource", "reserve.subresource", "year")]))
    feedstock_year <- MODEL_FINAL_BASE_YEAR
    stopifnot(feedstock_year == 2021L, feedstock_year %in% fossil$year)
    fossil_2021 <- fossil %>%
      filter(year == feedstock_year, resource %in% c("coal", "natural gas")) %>%
      group_by(region, resource) %>%
      summarise(value = sum(value), .groups = "drop")
    feedstock <- tidyr::crossing(region = provinces, resource = c("coal", "natural gas")) %>%
      left_join(fossil_2021, by = c("region", "resource")) %>%
      tidyr::replace_na(list(value = 0)) %>%
      tidyr::pivot_wider(names_from = resource, values_from = value) %>%
      rename(state = region, natural_gas = `natural gas`)
    normalize_feedstock <- function(x, fuel_label) {
      stopifnot(length(x) == length(provinces), all(is.finite(x)), all(x >= 0))
      if (max(x) == 0) {
        message("KOR L222: zero domestic ", fuel_label,
                " production; using neutral future location weights (1) in all provinces.")
        return(rep(1, length(x)))
      }
      x / max(x)
    }
    feedstock$coal_fract <- normalize_feedstock(feedstock$coal, "coal")
    feedstock$gas_fract <- normalize_feedstock(feedstock$natural_gas, "natural gas")
    stopifnot(nrow(feedstock) == length(provinces),
              setequal(feedstock$state, provinces),
              all(is.finite(feedstock$coal_fract)), all(is.finite(feedstock$gas_fract)))
    message("KOR L222: 2021 feedstock location proxy (EJ and normalized weights):")
    print(feedstock, n = Inf)

    refining_history <- L122.out_EJ_state_refining_F
    stopifnot(all(c("state", "sector", "fuel", "year", "value") %in% names(refining_history)),
              !anyNA(refining_history), all(refining_history$state %in% provinces),
              all(is.finite(refining_history$value)), all(refining_history$value >= 0),
              !anyDuplicated(refining_history[c("state", "sector", "fuel", "year")]),
              setequal(unique(refining_history$sector), c("oil refining", "biodiesel")))
    # Require a complete historical panel produced by Korea L122.
    stopifnot(nrow(refining_history) == length(provinces) * length(HISTORICAL_YEARS) * 2L,
              setequal(refining_history$year, HISTORICAL_YEARS),
              all(table(refining_history$state, refining_history$year, refining_history$sector) == 1L))
    # The national A_regions file may retain corn ethanol as an available stub.
    # Korea L122 omitted it only after checking all national historical flows
    # were zero. Add explicit zero output calibrations if the stub exists,
    # without inventing historical biomass production or removing future options.
    corn_stub <- L222.StubTech_en %>%
      filter(region == gcamkorea.KOR_REGION, supplysector == refining_sector,
             stub.technology == "corn ethanol")
    if (nrow(corn_stub) > 0L) {
      refining_history <- bind_rows(refining_history,
        tidyr::crossing(state = provinces, year = MODEL_BASE_YEARS) %>%
          mutate(sector = "corn ethanol", fuel = "corn", value = 0))
    }

    # Correct some of the inputs
    L222.Supplysector_en %>%
      mutate(logit.year.fillout = as.integer(logit.year.fillout)) -> # was character
      L222.Supplysector_en

    L222.SubsectorLogit_en  %>%
      mutate(logit.year.fillout = as.integer(logit.year.fillout)) -> # was character
      L222.SubsectorLogit_en

    L222.StubTechCoef_refining %>%
      mutate(year = as.integer(year)) -> # was double
      L222.StubTechCoef_refining

    L222.GlobalTechInterp_en %>%
      mutate(from.year = as.integer(from.year), # was character
             to.year = as.integer(to.year)) ->
      L222.GlobalTechInterp_en

    L222.GlobalTechCoef_en %>%
      mutate(year  = as.integer(year)) -> # was character
      L222.GlobalTechCoef_en

    L222.GlobalTechCost_en %>%
      mutate(year = as.integer(year)) -> # was double
      L222.GlobalTechCost_en

    L222.GlobalTechCapture_en %>%
      mutate(year = as.integer(year)) -> # was character
      L222.GlobalTechCapture_en

    L222.GlobalTechSCurve_en %>%
      mutate(year = as.integer(year)) -> # was character
      L222.GlobalTechSCurve_en

    # Some helpful functions:
    #
    # global_energy_to_KOR_nonGlobalTech - takes global energy inputs for non global tech
    # from L222.en_transformation.R and processes for use in South Korea
    global_energy_to_KOR_nonGlobalTech <- function(data) {
      data %>%
        filter(region == gcamkorea.KOR_REGION,
               supplysector %in% refining_sector) %>%
        write_to_all_states(names = unique(c(names(data), "region")), region_list = provinces) %>%
        filter((subsector == "oil refining" & region %in% oil_refining_states) |
                 subsector != "oil refining") %>%
        mutate(supplysector = subsector)
    } # global_energy_to_KOR_nonGlobalTech

    # global_energy_to_KOR_GlobalTech - takes global energy inputs for global tech
    # from L222.en_transformation.R and processes for use in South Korea
    global_energy_to_KOR_GlobalTech <- function(data) {
      data %>%
        filter(sector.name %in% refining_sector) %>%
        mutate(sector.name = subsector.name)
    } # global_energy_to_KOR_GlobalTech

    # Oil refining sectors are only created in states where the production is > 0 in the historical period.
    # Collect these states. Other techs are available everywhere
    L122.out_EJ_state_refining_F %>%
      filter(sector == "oil refining",
             year %in% HISTORICAL_YEARS) %>%
      group_by(state, sector, fuel) %>%
      summarise(value = sum(value)) %>%
      ungroup %>%
      filter(value > 0) %>%
      pull(state) ->
      oil_refining_states
    oil_refining_states <- unique(oil_refining_states)
    stopifnot(length(oil_refining_states) > 0L, all(oil_refining_states %in% provinces))
    message("KOR L222: oil refining provinces: ", paste(sort(oil_refining_states), collapse = ", "))

    # L222.DeleteStubTech_USAen: remove existing stub technologies in the South Korea region.
    # The supplysector and subsector structure in the sectors defined in refining_sector are retained
    L222.StubTech_en %>%
      filter(region == gcamkorea.KOR_REGION,
             supplysector %in% refining_sector) ->
      L222.DeleteStubTech_USAen

    # L222.Tech_USAen: Just the technology pass-throughs used to set the proper node name, South Korea region
    L222.SubsectorLogit_en %>%
      select(region, supplysector, subsector) %>%
      filter(region == gcamkorea.KOR_REGION,
             supplysector %in% refining_sector) %>%
      repeat_add_columns(tibble(state = provinces)) %>%
      filter((subsector == "oil refining" & state %in% oil_refining_states) |
               subsector != "oil refining") %>%
      mutate(technology = paste(state, subsector, sep = gcamusa.STATE_SUBSECTOR_DELIMITER)) ->
      L222.Tech_USAen

    # save some of this information for the PassThroughSector information
    # L222.PassThroughSector_USAen: PassThroughSector information to send vintaging info from states to South Korea.
    L222.Tech_USAen %>%
      select(state, subsector, supplysector, region) %>%
      rename(marginal.revenue.market = region,
             region = state,
             pass.through.sector = subsector,
             marginal.revenue.sector = supplysector) ->
      L222.PassThroughSector_USAen

    # select only relevant columns for L222.Tech_USAen, particularly dropping state
    L222.Tech_USAen %>%
      select(one_of(LEVEL2_DATA_NAMES[["Tech"]])) ->
      L222.Tech_USAen

    # L222.TechInterp_USAen: technology shareweights, South Korea region
    # Technology interpolation only applies to calibrated technologies.
    # Preserve original fixed interpolation for oil refining and biomass liquids
    # provincial pass-through shares from final base year through max model year.
    L222.Tech_USAen %>%
      filter(subsector %in% c("oil refining", "biomass liquids")) %>%
      mutate(apply.to = "share-weight",
             from.year = MODEL_FINAL_BASE_YEAR,
             to.year = max(MODEL_YEARS),
             interpolation.function = "fixed") ->
      L222.TechInterp_USAen

    # L222.TechShrwt_USAen: technology shareweights in each year, South Korea region
    L222.Tech_USAen %>%
      repeat_add_columns(tibble::tibble(year = MODEL_YEARS)) %>%
      # Split the state names out and because the refining tech names have spaces drop the extra
      separate(technology, c("state"), sep = " ", remove = F, extra = "drop") %>%
      left_join_error_no_match(select(feedstock, state, coal_fract, gas_fract), by = "state") %>%
      mutate(share.weight = gcamusa.DEFAULT_SHAREWEIGHT,
             # Scale future CTL/GTL location weights to Korean 2021 domestic production.
             share.weight = if_else(grepl("coal", subsector), coal_fract, share.weight),
             share.weight = if_else(grepl("gas", subsector), gas_fract, share.weight),
             # Default the base year shareweights to 0. This will be over-ridden in calibration,
             share.weight = if_else(year %in% MODEL_BASE_YEARS, 0, round(share.weight, energy.DIGITS_SHRWT))) %>%
      select(region, supplysector, subsector, technology, year, share.weight) -> L222.TechShrwt_USAen


    # L222.TechCoef_USAen: technology coefficients and market names, South Korea region
    L222.TechShrwt_USAen %>%
      select(one_of(LEVEL2_DATA_NAMES[["TechYr"]])) %>%
      mutate(minicam.energy.input = subsector,
             coefficient = gcamusa.DEFAULT_COEFFICIENT,
             market.name = technology) %>%
      separate(market.name, c("market.name", "trash"), extra = "merge", sep = gcamusa.STATE_SUBSECTOR_DELIMITER) %>%
      select(-trash) ->
      L222.TechCoef_USAen

    # L222.Production_USArefining: calibrated refinery production in South Korea (consuming output of states)
    # Aggregated to the supplysector/subsector/technology level
      refining_history %>%
        filter(year %in% MODEL_BASE_YEARS) %>%
        rename(calOutputValue = value) %>%
        mutate(calOutputValue = round(calOutputValue, gcamusa.DIGITS_CALOUTPUT),
               region = gcamkorea.KOR_REGION) %>%
        left_join_error_no_match(distinct(select(calibrated_techs, sector, supplysector, subsector)), by = "sector") %>%
        mutate(technology = paste(state, subsector, sep = gcamusa.STATE_SUBSECTOR_DELIMITER),
               minicam.energy.input = subsector) %>%
        filter((subsector == "oil refining" & state %in% oil_refining_states) |
                 subsector != "oil refining") %>%
        # Aggregate
        group_by(region, supplysector, subsector, technology, minicam.energy.input, year) %>%
        summarise(calOutputValue = sum(calOutputValue)) %>%
        ungroup %>%
        mutate(share.weight.year = year) %>%
        set_subsector_shrwt %>%
        # The following line is equivalent to (but slightly faster than): mutate(tech.share.weight = if_else(calOutputValue == 0, 0, 1)) %>%
        mutate(tech.share.weight = abs(sign(calOutputValue))) %>%
        select(one_of(LEVEL2_DATA_NAMES[["Production"]])) ->
        L222.Production_USArefining

      # Process energy files from L222.en_transformation.R for use in South Korea,
      # slightly differently processing for global tech vs not inputs
      L222.SubsectorLogit_en_USA      <- global_energy_to_KOR_nonGlobalTech(L222.SubsectorLogit_en)
      L222.StubTech_en_USA            <- global_energy_to_KOR_nonGlobalTech(L222.StubTech_en)
      L222.StubTechCoef_refining_USA  <- global_energy_to_KOR_nonGlobalTech(L222.StubTechCoef_refining)
      L222.GlobalTechInterp_en_USA    <- global_energy_to_KOR_GlobalTech(L222.GlobalTechInterp_en)
      L222.GlobalTechCoef_en_USA      <- global_energy_to_KOR_GlobalTech(L222.GlobalTechCoef_en)
      L222.GlobalTechCost_en_USA      <- global_energy_to_KOR_GlobalTech(L222.GlobalTechCost_en)
      L222.GlobalTechShrwt_en_USA     <- global_energy_to_KOR_GlobalTech(L222.GlobalTechShrwt_en)
      L222.GlobalTechCapture_en_USA   <- global_energy_to_KOR_GlobalTech(L222.GlobalTechCapture_en)
      L222.GlobalTechSCurve_en_USA    <- global_energy_to_KOR_GlobalTech(L222.GlobalTechSCurve_en)

      if(!is.null(L222.GlobalTechProfitShutdown_en)) {
        L222.GlobalTechProfitShutdown_en_USA <- global_energy_to_KOR_GlobalTech(L222.GlobalTechProfitShutdown_en)
      }

      # TODO: figure out a better strategy.  We need to have at least one technology be available in the final
      # calibration year so we can get a base cost for the absolute cost logit.  Having a share weight of zero
      # at the subsector is sufficient then to ensure we get no production in the calibration years
      L222.GlobalTechShrwt_en_USA %>%
        mutate(share.weight = if_else(technology == "coal to liquids" & year == MODEL_FINAL_BASE_YEAR, 1.0, share.weight),
               share.weight = if_else(technology == "gas to liquids" & year == MODEL_FINAL_BASE_YEAR, 1.0, share.weight)) ->
        L222.GlobalTechShrwt_en_USA

      # L222.Supplysector_en_USA: Supplysector information, replace name of supplysector with the subsector names
      L222.SubsectorLogit_en_USA %>%
        select(one_of(LEVEL2_DATA_NAMES[["Subsector"]])) %>%
        left_join_error_no_match(distinct(select(filter(L222.SubsectorLogit_en, region == gcamkorea.KOR_REGION), supplysector, subsector)),
                                 by = "subsector") %>%
        rename(supplysector = supplysector.x,
               old_supplysector = supplysector.y) %>%
        left_join_error_no_match(distinct(select(filter(L222.Supplysector_en, region == gcamkorea.KOR_REGION), -region)),
                                 by = c("old_supplysector" = "supplysector")) %>%
        select(one_of(LEVEL2_DATA_NAMES[["Supplysector"]])) ->
        L222.Supplysector_en_USA

      # L222.Supplysector_en_USA_logit.type - Note there is no competition here so just use the default logit type
      L222.Supplysector_en_USA %>%
        mutate(logit.type = gcamusa.DEFAULT_LOGIT_TYPE) ->
        L222.Supplysector_en_USA_logit.type

      # L222.SubsectorShrwtFllt_en_USA: Subsector shareweights, there is no competition here, so just fill out with 1s
      # (will be over-ridden by base year calibration where necessary)
      L222.SubsectorLogit_en_USA %>%
        select(one_of(LEVEL2_DATA_NAMES[["Subsector"]])) %>%
        mutate(year = min(MODEL_YEARS),
               share.weight = gcamusa.DEFAULT_SHAREWEIGHT) ->
        L222.SubsectorShrwtFllt_en_USA

      # L222.StubTechProd_refining_USA: calibrated fuel production by state.
      # Only take the tech IDs where the calibration is identified as output.
      #
      # Step 1, process the table of calibrated_techs to only include calibration=output and relevant columns
      calibrated_techs %>%
        filter(calibration == "output") %>%
        select(sector, supplysector, subsector, technology) %>%
        distinct ->
        calibrated_techs_tmp

      # Step 2, process L122.out_EJ_state_refining_F, joining the processed table of calibrated_techs from step 1,
      # to create L222.StubTechProd_refining_USA. Note the supplysector is the same as the subsector within the states.
      refining_history %>%
        filter(year %in% MODEL_BASE_YEARS) %>%
        rename(region = state,
               calOutputValue = value) %>%
        mutate(calOutputValue = round(calOutputValue, gcamusa.DIGITS_CALOUTPUT)) %>%
        left_join_error_no_match(calibrated_techs_tmp, by = "sector") %>%
        mutate(supplysector = subsector,
               stub.technology = technology,
               share.weight.year = year) %>%
        set_subsector_shrwt() %>%
        mutate(tech.share.weight = if_else(calOutputValue > 0, 1, 0)) %>%
        select(one_of(LEVEL2_DATA_NAMES[["StubTechProd"]])) %>%
        filter((subsector == "oil refining" & region %in% oil_refining_states) |
                 subsector != "oil refining") ->
        L222.StubTechProd_refining_USA

      # L222.StubTechMarket_en_USA: market names of inputs to state refining sectors
      L222.GlobalTechCoef_en_USA %>%
        select(one_of(LEVEL2_DATA_NAMES[["GlobalTechInput"]])) %>%
        write_to_all_states(names = c(LEVEL2_DATA_NAMES[["GlobalTechInput"]], "region"), region_list = provinces) %>%
        rename(supplysector = sector.name,
               subsector = subsector.name,
               stub.technology = technology) %>%
        mutate(market.name = gcamkorea.KOR_REGION) %>%
        # switch designated fuel market names to the regional markets
        left_join_error_no_match(states_subregions %>%
                                   select(state, grid_region),
                                 by = c("region" = "state")) %>%
        mutate(market.name = if_else(minicam.energy.input %in% gcamusa.REGIONAL_FUEL_MARKETS,
                                     grid_region, market.name)) %>%
        select(-grid_region) -> L222.StubTechMarket_en_USA

      # Historical stub IO coefficients can specify a market themselves.
      # Assign the same markets as the later StubTechMarket table.
      L222.StubTechCoef_refining_USA <- L222.StubTechCoef_refining_USA %>%
        left_join_error_no_match(select(states_subregions, state, grid_region),
                                 by = c("region" = "state")) %>%
        mutate(market.name = dplyr::case_when(
          minicam.energy.input %in% gcamusa.STATE_FUEL_MARKETS ~ region,
          minicam.energy.input %in% gcamusa.REGIONAL_FUEL_MARKETS ~ grid_region,
          TRUE ~ gcamkorea.KOR_REGION)) %>%
        select(-grid_region) %>%
        select(one_of(LEVEL2_DATA_NAMES[["StubTechYr"]]), minicam.energy.input, coefficient, market.name)

      # Finish L222.StubTechMarket_en_USA by assigning state fuel markets
      L222.StubTechMarket_en_USA %>%
        filter(minicam.energy.input %in% gcamusa.STATE_FUEL_MARKETS) %>%
        mutate(market.name = region) ->
        tmp

      # create a key for filtering
      L222.StubTech_en_USA %>%
        select(supplysector, subsector, stub.technology) %>%
        unite(key, supplysector, subsector, stub.technology, sep = "~") %>%
        distinct ->
        L222.StubTech_en_USA_key

      L222.StubTechMarket_en_USA %>%
        filter(!(minicam.energy.input %in% gcamusa.STATE_FUEL_MARKETS)) %>%
        bind_rows(tmp) %>%
        select(one_of(LEVEL2_DATA_NAMES[["StubTechMarket"]])) %>%
        unite(key, supplysector, subsector, stub.technology, sep = "~") %>%
        filter(key %in% L222.StubTech_en_USA_key$key) %>%
        separate(key, c("supplysector", "subsector", "stub.technology"), sep = "~") %>%
        filter((subsector == "oil refining" & region %in% oil_refining_states) |
                 subsector != "oil refining") ->
        L222.StubTechMarket_en_USA

      # L222.CarbonCoef_en_USA: energy carbon coefficients in South Korea
      #
      # Step 1, process L202.CarbonCoef for joining
      L202.CarbonCoef %>%
        filter(region == gcamkorea.KOR_REGION) %>%
        select(-region) %>%
        distinct ->
        L202.CarbonCoef_tmp

      # Step 2, create L222.CarbonCoef_en_USA by joining the table from step 1.
      L222.Supplysector_en_USA %>%
        select(region, supplysector) %>%
        distinct %>%
        left_join_error_no_match(distinct(select(L222.TechShrwt_USAen, subsector, supplysector)),
                                 by = c("supplysector" = "subsector")) %>%
        left_join_error_no_match(L202.CarbonCoef_tmp, by =  c("supplysector.y" = "PrimaryFuelCO2Coef.name")) %>%
        select(-supplysector.y) %>%
        rename(PrimaryFuelCO2Coef.name = supplysector) ->
        L222.CarbonCoef_en_USA

    # ---- Verify Korea market assignments and calibration consistency ----
    # The two production tables are different levels of the same physical flow:
    # sum either one, never add them together.
    expected <- refining_history %>%
      filter(year %in% MODEL_BASE_YEARS) %>%
      left_join_error_no_match(distinct(select(calibrated_techs, sector, supplysector, subsector)),
                               by = "sector") %>%
      group_by(subsector, year) %>%
      summarise(expected = sum(value), .groups = "drop")

    check_calibration <- function(data, label) {
      stopifnot(!anyNA(data$calOutputValue), all(is.finite(data$calOutputValue)),
                all(data$calOutputValue >= 0))
      actual <- data %>% group_by(subsector, year) %>%
        summarise(actual = sum(calOutputValue), .groups = "drop")
      check <- dplyr::full_join(expected, actual, by = c("subsector", "year"))
      # 7-decimal rounding happens per province/technology in original GCAM.
      tolerance <- 10^(-gcamusa.DIGITS_CALOUTPUT) * length(provinces) + 1e-10
      stopifnot(!anyNA(check), all(abs(check$actual - check$expected) <= tolerance))
      message("KOR L222 ", label, ": maximum calibration difference (EJ) = ",
              signif(max(abs(check$actual - check$expected)), 8))
    }
    check_calibration(L222.Production_USArefining, "national pass-through")
    check_calibration(L222.StubTechProd_refining_USA, "provincial stub production")
    local_cal <- L222.StubTechProd_refining_USA %>%
      group_by(region, subsector, year) %>%
      summarise(local = sum(calOutputValue), .groups = "drop") %>%
      mutate(technology = paste(region, subsector, sep = gcamusa.STATE_SUBSECTOR_DELIMITER)) %>%
      select(technology, subsector, year, local)
    national_cal <- L222.Production_USArefining %>%
      select(technology, subsector, year, calOutputValue)
    pair_check <- dplyr::full_join(local_cal, national_cal,
                                  by = c("technology", "subsector", "year"))
    stopifnot(!anyNA(pair_check),
              all(abs(pair_check$local - pair_check$calOutputValue) <= 1e-10))
    stopifnot(all(L222.TechShrwt_USAen$region == gcamkorea.KOR_REGION),
              all(is.finite(L222.TechShrwt_USAen$share.weight)),
              all(L222.TechShrwt_USAen$share.weight >= 0),
              all(L222.TechShrwt_USAen$share.weight[L222.TechShrwt_USAen$year %in% MODEL_BASE_YEARS] == 0),
              all(L222.StubTechProd_refining_USA$region %in% provinces),
              all(L222.StubTechMarket_en_USA$market.name %in% c(gcamkorea.KOR_REGION, provinces, "Korea_grid")),
              all(L222.StubTechCoef_refining_USA$market.name %in% c(gcamkorea.KOR_REGION, provinces, "Korea_grid")),
              !anyDuplicated(L222.Tech_USAen[c("region", "supplysector", "subsector", "technology")]),
              !anyDuplicated(L222.StubTechProd_refining_USA[c("region", "supplysector", "subsector", "stub.technology", "year")]))
    message("KOR L222: 2021 provincial calibrated refinery output totals (EJ):")
    print(L222.StubTechProd_refining_USA %>% filter(year == feedstock_year) %>%
            group_by(subsector) %>% summarise(value = sum(calOutputValue), .groups = "drop"))
    message("KOR L222: 22 output tables prepared; national/provincial calibration checked.")

    # Produce outputs
    L222.DeleteStubTech_USAen %>%
      mutate(region = region) %>%  # strip off attributes so we can re-write title, etc.
      add_title("Removes existing stub technologies in the South Korea region") %>%
      add_units("NA") %>%
      add_comments("Removes existing stub technologies in the South Korea region from L222.StubTech_en.") %>%
      add_comments("The supplysector and subsector structure in the sectors defined in refining_sector are retained")  %>%
      add_legacy_name("L222.DeleteStubTech_USAen") %>%
      add_precursors("L222.StubTech_en") ->
      L222.DeleteStubTech_USAen

    L222.PassThroughSector_USAen %>%
      add_title("PassThroughSector information to send vintaging info from states to South Korea") %>%
      add_units("NA") %>%
      add_comments("state, subsector, supplysector, and region fromj L222.Tech_USAen is renamed.") %>%
      add_legacy_name("L222.PassThroughSector_USAen") %>%
      same_precursors_as(L222.Tech_USAen) ->
      L222.PassThroughSector_USAen

    L222.Tech_USAen %>%
      add_title("The technology pass-throughs used to set the proper node name, South Korea region.") %>%
      add_units("units") %>%
      add_comments("USA supplysector and subsector information from L222.SubsectorLogit_en is") %>%
      add_comments("repeated for all Korean provinces and updated.") %>%
      add_legacy_name("L222.Tech_USAen") %>%
      add_precursors("L222.SubsectorLogit_en",
                     "gcam-usa/states_subregions",
                     "L122.out_EJ_state_refining_F",
                     "L111.Prod_EJ_R_F_Yh_USA") ->
      L222.Tech_USAen

    L222.TechShrwt_USAen %>%
      add_title("Technology shareweights in each year, South Korea region") %>%
      add_units("NA") %>%
      add_comments("L222.Tech_USAen is repeated for model base year and future years and shareweights of 0 and") %>%
      add_comments("1 are added for each, respectively. Overwritten in calibration.") %>%
      add_comments("Future CTL/GTL location weights use 2021 Korean L111 coal/gas production divided by maximum; zero national production uses neutral weights.") %>%
      add_legacy_name("L222.TechShrwt_USAen") %>%
      same_precursors_as(L222.Tech_USAen) ->
      L222.TechShrwt_USAen

    L222.TechInterp_USAen %>%
      add_title("Technology shareweights, South Korea region") %>%
      add_units("NA") %>%
      add_comments("Oil refining and biomass liquids provincial pass-through shareweights use the original fixed interpolation from the final base year.") %>%
      add_legacy_name("L222.TechInterp_USAen")  %>%
      same_precursors_as(L222.Tech_USAen) ->
      L222.TechInterp_USAen

    L222.TechCoef_USAen %>%
      add_title("Technology coefficients and market names, South Korea region") %>%
      add_units("units") %>%
      add_comments("Data from L222.TechShrwt_USAen is renamed and filled out.") %>%
      add_legacy_name("L222.TechCoef_USAen") %>%
      same_precursors_as(L222.TechShrwt_USAen) ->
      L222.TechCoef_USAen

    L222.Production_USArefining %>%
      add_title("Calibrated refinery production in South Korea (consuming output of states)") %>%
      add_units("NA") %>%
      add_comments("L122.out_EJ_state_refining_F is aggregated to the supplysector/subsector/technology level.") %>%
      add_legacy_name("L222.Production_USArefining") %>%
      add_precursors("energy/calibrated_techs",
                      "L122.out_EJ_state_refining_F",
                      "L222.StubTech_en") ->
      L222.Production_USArefining

    L222.Supplysector_en_USA_logit.type %>%
      add_title("Supplysector information, replace name of supplysector with the subsector names") %>%
      add_units("Varies") %>%
      add_comments("L222.Supplysector_en and L222.SubsectorLogit_en is repeated and filtered for use in South Korea states.") %>%
      add_comments("can be multiple lines") %>%
      add_legacy_name("L222.Supplysector_en_USA") %>%
      add_precursors("L222.Supplysector_en",
                     "L222.SubsectorLogit_en") ->
      L222.Supplysector_en_USA

    L222.SubsectorShrwtFllt_en_USA %>%
      add_title("Subsector shareweights for energy in South Korea") %>%
      add_units("NA") %>%
      add_comments("Korean energy subsector shareweights. There is no competition here, so shareweights are defaulted to 1.") %>%
      add_comments("Shareweights will be over-ridden by base year calibration.") %>%
      add_legacy_name("L222.SubsectorShrwtFllt_en_USA") %>%
      same_precursors_as(L222.SubsectorLogit_en_USA) ->
      L222.SubsectorShrwtFllt_en_USA

    L222.StubTechProd_refining_USA %>%
      add_title("Korea Calibrated fuel production by state.") %>%
      add_units("varies") %>%
      add_comments("Tech IDs where the calibration is identified as output in the calibrated_techs file are") %>%
      add_comments("are used to adjust data from L122.out_EJ_state_refining_F.") %>%
      add_legacy_name("L222.StubTechProd_refining_USA") %>%
      add_precursors("energy/calibrated_techs",
                     "L122.out_EJ_state_refining_F") ->
      L222.StubTechProd_refining_USA

    L222.StubTechMarket_en_USA %>%
      add_title("Market names of inputs to state refining sectors") %>%
      add_units("varies") %>%
      add_comments("Data from L222.GlobalTechCoef_en is adjusted for use in Korean provinces, depending") %>%
      add_comments("on whether regional markets are used.") %>%
      add_legacy_name("L222.StubTechMarket_en_USA") %>%
      add_precursors("gcam-usa/states_subregions",
                     "L222.GlobalTechCoef_en") ->
      L222.StubTechMarket_en_USA

    L222.CarbonCoef_en_USA %>%
      add_title("Energy carbon coefficients in South Korea") %>%
      add_units("varies") %>%
      add_comments("Carbon coefficients from L202.CarbonCoef are updated with Korean energy tech shareweights to") %>%
      add_comments("produce energy carbon coefficients in South Korea.") %>%
      add_legacy_name("L222.CarbonCoef_en_USA") %>%
      add_precursors("L222.SubsectorLogit_en",
                     "L202.CarbonCoef")  ->
      L222.CarbonCoef_en_USA

    L222.SubsectorLogit_en_USA %>%
      add_title("Subsector logit competition info for Korean energy states and sectors") %>%
      add_units("NA") %>%
      add_comments("Subsector logit data from L222.SubsectorLogit_en are filtered and repeated") %>%
      add_comments("for Korea sectors in each state.") %>%
      add_legacy_name("L222.SubsectorLogit_en_USA") %>%
      add_precursors("L222.SubsectorLogit_en") ->
      L222.SubsectorLogit_en_USA

    L222.StubTech_en_USA %>%
      add_title("Stub technology map for Korean energy states and sectors.") %>%
      add_units("NA") %>%
      add_comments("The stub technology table from L222.StubTech_en is filtered and repeated") %>%
      add_comments("for Korean energy sectors in each state.") %>%
      add_legacy_name("L222.StubTech_en_USA") %>%
      add_precursors("L222.StubTech_en") ->
      L222.StubTech_en_USA

    L222.StubTechCoef_refining_USA %>%
      add_title("Refining stub tech coefficients for Korean energy states and sectors") %>%
      add_units("NA") %>%
      add_comments("Coefficients for refining stub technologies in L222.StubTechCoef_refining are filtered and repeated") %>%
      add_comments("for Korean energy sectors in each state.") %>%
      add_legacy_name("L222.StubTechCoef_refining_USA") %>%
      add_precursors("L222.StubTechCoef_refining", "gcam-usa/states_subregions",
                     "L122.out_EJ_state_refining_F") ->
      L222.StubTechCoef_refining_USA

    L222.GlobalTechSCurve_en_USA %>%
      add_title("Tech S curve parameters for Korean energy sectors.") %>%
      add_units("varies") %>%
      add_comments("S curve parameters from L222.GlobalTechScurve_en are filtered for Korea sectors.") %>%
      add_legacy_name("L222.GlobalTechSCurve_en_USA") %>%
      add_precursors("L222.GlobalTechSCurve_en") ->
      L222.GlobalTechSCurve_en_USA

    if(exists("L222.GlobalTechProfitShutdown_en_USA")) {
      L222.GlobalTechProfitShutdown_en_USA %>%
        add_title("Global tech profit shutdown decider and parameters for Korean energy sectors") %>%
        add_units("Unitless, used to determine shape of the function defining the relationship between shutdown rate and profitability") %>%
        add_comments("Profit-based shutdown from L222.GlobalTechProfitShutdown_en_USA are filtered for Korea sectors.") %>%
        add_precursors("L222.GlobalTechProfitShutdown_en") ->
        L222.GlobalTechProfitShutdown_en_USA
    } else {
      missing_data() ->
        L222.GlobalTechProfitShutdown_en_USA
    }

    L222.GlobalTechCost_en_USA %>%
      add_title("Tech costs for Korean energy sectors.") %>%
      add_units("varies") %>%
      add_comments("Tech cost data from L222.GlobalTechCost_en are filtered for Korea sectors.") %>%
      add_legacy_name("L222.GlobalTechCost_en_USA") %>%
      add_precursors("L222.GlobalTechCost_en") ->
      L222.GlobalTechCost_en_USA

    L222.GlobalTechInterp_en_USA %>%
      add_title("Interpolation function key for Korean energy sectors.") %>%
      add_units("units") %>%
      add_comments("Interpolation function key from L222.GlobalTechInterp_en are filtered for Korea sectors.") %>%
      add_legacy_name("L222.GlobalTechInterp_en_USA") %>%
      add_precursors("L222.GlobalTechInterp_en") ->
      L222.GlobalTechInterp_en_USA

    L222.GlobalTechCoef_en_USA %>%
      add_title("Technology coefficients for Korean energy sectors.") %>%
      add_units("NA") %>%
      add_comments("Global technology coefficients from L222.GlobalTechCoef_en are filtered for Korea sectors.") %>%
      add_legacy_name("L222.GlobalTechCoef_en_USA") %>%
      add_precursors("L222.GlobalTechCoef_en") ->
      L222.GlobalTechCoef_en_USA

    L222.GlobalTechShrwt_en_USA %>%
      add_title("Technology shareweights for Korean energy sectors") %>%
      add_units("NA") %>%
      add_comments("Shareweights from L222.GlobalTechShrwt_en are filtered for Korean energy sectors.") %>%
      add_legacy_name("L222.GlobalTechShrwt_en_USA") %>%
      add_precursors("L222.GlobalTechShrwt_en") ->
      L222.GlobalTechShrwt_en_USA

    L222.GlobalTechCapture_en_USA %>%
      add_title("Carbon capture data for Korean energy sectors") %>%
      add_units("NA") %>%
      add_comments("Carbon capture data  from L222.GlobalTechCapture_en are filtered for Korean energy sectors.") %>%
      add_legacy_name("L222.GlobalTechCapture_en_USA") %>%
      add_precursors("L222.GlobalTechCapture_en") ->
      L222.GlobalTechCapture_en_USA

    return_data(L222.DeleteStubTech_USAen, L222.PassThroughSector_USAen, L222.Tech_USAen,
                L222.TechShrwt_USAen, L222.TechInterp_USAen, L222.TechCoef_USAen, L222.Production_USArefining,
                L222.Supplysector_en_USA, L222.SubsectorShrwtFllt_en_USA, L222.StubTechProd_refining_USA, L222.StubTechMarket_en_USA,
                L222.CarbonCoef_en_USA, L222.GlobalTechSCurve_en_USA, L222.GlobalTechProfitShutdown_en_USA,
                L222.GlobalTechCost_en_USA,
                L222.SubsectorLogit_en_USA,
                L222.StubTech_en_USA,
                L222.StubTechCoef_refining_USA,
                L222.GlobalTechInterp_en_USA,
                L222.GlobalTechCoef_en_USA,
                L222.GlobalTechShrwt_en_USA,
                L222.GlobalTechCapture_en_USA)
  } else {
    stop("Unknown command")
  }
}
